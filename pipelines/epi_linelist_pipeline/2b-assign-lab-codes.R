#!/usr/bin/env Rscript
# Step 2b: Assign lab codes for the epi linelist pipeline.
#   - Reads dhis2_linelist_with_imputed_onset.csv (2-date_imputation.R's output)
#   - Keeps the lab code exactly as reported in a new original_lab_name column
#   - Rewrites lab_name: rows whose reported lab is "AUT" (Autre) or blank get a
#     lab code inferred from context clues in the rules file
#     assets/maps/lab_identifier_maps.csv (e.g. a laboratory_identifier
#     containing "ELK" -> LabCME). Rows that already have a real lab code are
#     never changed, and rows no rule matches keep their original value.
#   - Adds lab_name_rule: the priority of the rule that set lab_name (NA if none)
#   - Writes the result back to dhis2_linelist_with_imputed_onset.csv in place,
#     so steps 3, 4, 6, 9 and the summary report need no change: they keep
#     reading lab_name, which now holds the inferred code.
#   - Writes lab_code_assignment_summary.csv: rows changed per rule
#
# Safe to re-run: when original_lab_name already exists it is used as the source
# (never overwritten), and lab_name is recomputed from it.
#
# Rules file columns (one row per rule, applied in ascending priority; the first
# rule that matches a row wins):
#   priority, match_field (laboratory_identifier | health_zone),
#   match_type (regex | exact), pattern (regex is case-insensitive, PCRE),
#   condition_health_zone / condition_province (optional extra filters),
#   condition_other (not supported yet -- the step stops if it is filled in),
#   applies_to_lab_name (must be "AUT or blank"), lab_code_inferred,
#   confidence, source, notes
# Also needs lab_location_map.csv and lab_name_map.csv (assets/maps/) to know
# every lab_code_inferred; unknown codes only produce a warning.

# ------------------------- Check if initialised -------------------------------
if (!exists("setup_complete")) {
  source("pipelines/0-setup.R")
} else if (!setup_complete) {
  source("pipelines/0-setup.R")
}

cfg <- pipeline_configs$epi_linelist

# --------------- Determine which processed dir to handle ----------------------
epi_dir <- resolve_epi_latest_dir()
epi_outputs_dir <- file.path(data_root, "outputs", basename(epi_dir))

message("======== Lab code assignment: ", basename(epi_dir), " =========")

# ------------------------------ Helpers ----------------------------------------
# Read a CSV from assets/maps/ as all-character, dropping a UTF-8 BOM if present
# (same approach as load_lab_location_map() in 0-setup.R). Blanks stay "".
read_maps_csv <- function(name, maps_dir = file.path(data_root, "assets", "maps")) {
  path <- file.path(maps_dir, paste0(name, ".csv"))
  if (!file.exists(path)) stop("Map CSV not found: ", path, call. = FALSE)
  raw <- readBin(path, what = "raw", n = file.size(path))
  if (length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    raw <- raw[-(1:3)]
  }
  text <- iconv(rawToChar(raw), from = "UTF-8", to = "UTF-8")
  read.csv(text = text, stringsAsFactors = FALSE, colClasses = "character",
           na.strings = character(0))
}

is_blank_or_aut <- function(x) {
  x <- trimws(x)
  is.na(x) | !nzchar(x) | toupper(x) == "AUT"
}

# ----------------------------- Load linelist -----------------------------------
message("")
message("A. LOADING LINELIST FILE")
linelist_csv <- file.path(epi_outputs_dir, cfg$data$files$linelist_with_imputed_onset)
if (!file.exists(linelist_csv)) {
  stop("Run 2-date_imputation.R first: ", linelist_csv, " not found", call. = FALSE)
}
# Everything is read as text and written back as text so no other column is
# retyped or reformatted (leading zeros, dates, etc. are left exactly as step 2
# wrote them).
df <- read.csv(linelist_csv, stringsAsFactors = FALSE, colClasses = "character",
               na.strings = character(0), check.names = FALSE)
message("  Loaded ", nrow(df), " rows")

if (!"lab_name" %in% names(df) && !"original_lab_name" %in% names(df)) {
  message("  Skipping lab code assignment -- no lab_name column in ", basename(epi_dir))
} else {
  # ------------------------------ Load rules -------------------------------------
  message("")
  message("B. LOADING RULES")
  rules <- read_maps_csv("lab_identifier_maps")
  required <- c("priority", "match_field", "match_type", "pattern",
                "applies_to_lab_name", "lab_code_inferred")
  missing_cols <- setdiff(required, names(rules))
  if (length(missing_cols)) {
    stop("lab_identifier_maps.csv missing columns: ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  for (optional in c("condition_health_zone", "condition_province", "condition_other")) {
    if (!optional %in% names(rules)) rules[[optional]] <- ""
  }
  rules <- rules[order(as.integer(rules$priority)), , drop = FALSE]
  message("  ", nrow(rules), " rules")

  known_codes <- unique(c(names(load_map_csv("lab_name_map")),
                          load_lab_location_map()$lab_code))
  unknown <- setdiff(unique(rules$lab_code_inferred), known_codes)
  if (length(unknown)) {
    warning("lab_code_inferred not in lab_name_map / lab_location_map: ",
            paste(unknown, collapse = ", "), call. = FALSE)
  }

  # ----------------------------- Apply rules -------------------------------------
  message("")
  message("C. ASSIGNING LAB CODES")
  # Keep the reported value; on a re-run it is already stored in original_lab_name.
  if (!"original_lab_name" %in% names(df)) {
    df$original_lab_name <- df$lab_name
  }
  original <- df$original_lab_name
  new_lab <- original
  rule_hit <- rep(NA_character_, nrow(df))
  open_rows <- is_blank_or_aut(original)   # rows still eligible for a rule

  summary_rows <- list()
  for (i in seq_len(nrow(rules))) {
    r <- rules[i, ]
    if (nzchar(trimws(r$condition_other))) {
      stop("Rule ", r$priority, ": condition_other is not supported yet (",
           r$condition_other, ")", call. = FALSE)
    }
    if (!identical(trimws(r$applies_to_lab_name), "AUT or blank")) {
      stop("Rule ", r$priority, ": applies_to_lab_name must be 'AUT or blank', got '",
           r$applies_to_lab_name, "'", call. = FALSE)
    }
    if (!r$match_type %in% c("regex", "exact")) {
      stop("Rule ", r$priority, ": match_type must be regex or exact", call. = FALSE)
    }
    field <- df[[r$match_field]]
    if (is.null(field)) {
      warning("Rule ", r$priority, ": column '", r$match_field, "' not in linelist -- skipped",
              call. = FALSE)
      next
    }
    field <- ifelse(is.na(field), "", field)
    hit <- if (r$match_type == "regex") {
      grepl(r$pattern, field, ignore.case = TRUE, perl = TRUE)
    } else {
      tolower(trimws(field)) == tolower(trimws(r$pattern))
    }
    if (nzchar(trimws(r$condition_province))) {
      hit <- hit & !is.na(df$province) & df$province == trimws(r$condition_province)
    }
    if (nzchar(trimws(r$condition_health_zone))) {
      hit <- hit & !is.na(df$health_zone) & df$health_zone == trimws(r$condition_health_zone)
    }
    matched <- sum(hit & open_rows)
    hit <- hit & open_rows
    new_lab[hit] <- r$lab_code_inferred
    rule_hit[hit] <- r$priority
    open_rows <- open_rows & !hit
    message("  Rule ", r$priority, " -> ", r$lab_code_inferred, ": ", matched, " rows")
    summary_rows[[length(summary_rows) + 1]] <- data.frame(
      priority = r$priority, lab_code_inferred = r$lab_code_inferred,
      rows_assigned = matched, stringsAsFactors = FALSE
    )
  }

  df$lab_name <- new_lab
  df$lab_name_rule <- ifelse(is.na(rule_hit), "", rule_hit)

  n_changed <- sum(!is.na(rule_hit))
  message("  Changed lab_name on ", n_changed, " rows (",
          sum(is_blank_or_aut(original) & nzchar(trimws(original))), " were AUT; ",
          sum(is_blank_or_aut(df$lab_name) & nzchar(trimws(df$lab_name))), " still AUT)")

  # ----------------------------- Write output ------------------------------------
  message("")
  message("D. WRITING OUTPUT FILES")
  # Put the new columns next to lab_name.
  cols <- names(df)
  extra <- c("original_lab_name", "lab_name_rule")
  cols <- c(setdiff(cols, extra), extra)
  lab_pos <- match("lab_name", setdiff(cols, extra))
  cols <- append(setdiff(cols, extra), extra, after = lab_pos)
  df <- df[, cols, drop = FALSE]

  write.table(df, linelist_csv, sep = ",", row.names = FALSE, col.names = TRUE,
              quote = TRUE, na = "", qmethod = "double")
  message("  Wrote: ", linelist_csv)

  summary_csv <- file.path(epi_outputs_dir, "lab_code_assignment_summary.csv")
  write.csv(do.call(rbind, summary_rows), summary_csv, row.names = FALSE)
  message("  Wrote: ", summary_csv)
}

# --------------------------------- Cleanup ------------------------------------
lab_code_assignment_complete <- TRUE
keep_objects <- c(keep_objects, "lab_code_assignment_complete")
rm(list = setdiff(ls(), keep_objects), envir = .GlobalEnv)
