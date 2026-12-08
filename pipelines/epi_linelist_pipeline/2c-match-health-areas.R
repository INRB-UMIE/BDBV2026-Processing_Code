#!/usr/bin/env Rscript
# Step 2c: Match the reported health area to the shapefile's health areas.
#   - Reads dhis2_linelist_with_imputed_onset.csv (step 2, or step 2b's rewrite of it)
#   - Matches every row's (province, health_zone, health_area) as REPORTED against the reference list of
#     shapefile health areas, assets/maps/health_area_reference.csv (province, health_zone, health_area,
#     as_uid, zs_uid, grid3id). If that file does not exist, this step makes it first from the GRID3
#     shapefile named in BDBV_AREA_SHP (needs the sf package for that one-off step).
#   - Adds four columns next to health_area and leaves health_area itself untouched, so the
#     aggregates in step 3 and everything else that reads health_area do not change:
#       health_zone_shp     the zone the matched area is in (normally the row's own zone; differs only for a
#                           deliberate cross-zone alias rule)
#       health_area_shp     the shapefile's name for the area (blank if not matched)
#       health_area_id      the shapefile's area ID (as_uid); blank if not matched or the name is not
#                           unique within its zone
#       health_area_match   how it matched: exact | exact_ambiguous | alias | facility | unmatched |
#                           no_area_name
#   - Writes the result back to dhis2_linelist_with_imputed_onset.csv in place (as step 2b does).
#   - Writes, to outputs/<DATE>/:
#       health_area_match_summary.csv   rows and distinct areas per match status
#       health_area_unmatched.csv       every unmatched area, with row count, a suggested shapefile name
#                                       where one is close (a SUGGESTION ONLY, never applied) and the reason
#       lab_map_area_check.csv          the same check for the health_area column of lab_location_map.csv
#
# How a row is matched (in this order; first hit wins). Names are compared after ignoring case, accents,
# apostrophes and punctuation, and within the same province AND health zone (a trailing bracket such as
# "Lubunga (Tshopo)" is ignored for the zone):
#   1. exact      same name in that zone of the reference. If two DIFFERENT areas (different as_uid) in the
#                 zone have the same name the row is "exact_ambiguous" and gets no ID. An area stored as
#                 several pieces in the shapefile (repeated reference rows, same as_uid) is one area: exact.
#   2. alias      a row of health_area_aliases.csv (observed_name -> canonical_nom, optionally limited to a
#                 province / health_zone, and ignored if confirmed is anything but blank or yes). The target
#                 must be an area of the row's own province and zone.
#   3. facility   the reported name looks like a treatment centre / point of entry / hospital rather than a
#                 health area (health_area_matching.facility_pattern in pipeline_configs.json). Exact and
#                 alias matches are tried first, so a real area with such a word in its name still matches.
#   4. unmatched  anything else. Close names are never applied automatically: add them to the alias file.
#
# Safe to re-run: health_area is never changed, and the four columns are recomputed each time.
# Needs no sf/GDAL: it reads the reference CSV, not the shapefile.

# ------------------------- Check if initialised -------------------------------
if (!exists("setup_complete")) {
  source("pipelines/0-setup.R")
} else if (!setup_complete) {
  source("pipelines/0-setup.R")
}

cfg  <- pipeline_configs$epi_linelist
mcfg <- cfg$health_area_matching

# --------------- Determine which processed dir to handle ----------------------
epi_dir <- resolve_epi_latest_dir()
epi_outputs_dir <- file.path(data_root, "outputs", basename(epi_dir))

message("======== Health area matching: ", basename(epi_dir), " =========")

# ------------------------------ Helpers ----------------------------------------
# Read a CSV from assets/maps/ as all-character: drops a UTF-8 BOM, and reads files saved on a Mac
# (Mac Roman rather than UTF-8) too. Blanks stay "". Returns NULL if the file is missing and not required.
read_maps_csv <- function(name, required = TRUE, maps_dir = file.path(data_root, "assets", "maps")) {
  path <- file.path(maps_dir, paste0(name, ".csv"))
  if (!file.exists(path)) {
    if (required) stop("Map CSV not found: ", path, call. = FALSE)
    return(NULL)
  }
  raw <- readBin(path, what = "raw", n = file.size(path))
  if (length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) raw <- raw[-(1:3)]
  txt <- rawToChar(raw)
  txt_u <- iconv(txt, from = "UTF-8", to = "UTF-8")
  if (is.na(txt_u)) txt_u <- iconv(txt, from = "macintosh", to = "UTF-8")
  read.csv(text = txt_u, stringsAsFactors = FALSE, colClasses = "character", na.strings = character(0))
}

# Name key: ignore case, accents, apostrophes and punctuation (same idea as clean_key() in step 5).
clean_key <- function(x) {
  out <- trimws(as.character(x))
  out[is.na(out)] <- ""
  out <- iconv(out, from = "UTF-8", to = "ASCII//TRANSLIT")
  out[is.na(out)] <- ""
  out <- gsub("['`‘’^~\"]", "", out)      # apostrophes, and the marks some platforms leave after accents
  out <- gsub("[^[:alnum:] ]", " ", out)
  out <- gsub("[[:space:]]+", " ", out)
  tolower(trimws(out))
}
# Zone key: as above, ignoring a trailing bracket ("Lubunga (Tshopo)" -> "lubunga").
zone_key <- function(x) clean_key(sub("[[:space:]]*\\(.*\\)[[:space:]]*$", "", as.character(x)))

# ------------------------------ Load reference ---------------------------------
message("")
message("A. LOADING THE REFERENCE LIST OF SHAPEFILE HEALTH AREAS")
ref_csv <- file.path(data_root, "assets", "maps", paste0(mcfg$reference_map, ".csv"))

# If the reference list does not exist yet, make it from the health-area shapefile (GRID3 schema: province,
# zonesante, airesante, as_uid, zs_uid, grid3id; or the older Province, ZS, AS_ schema, which has no IDs).
# Give the .shp path with the environment variable BDBV_AREA_SHP. Needs the sf package, only for this one-off
# step. To rebuild after the shapefile changes, delete the reference CSV and run this step again.
if (!file.exists(ref_csv)) {
  shp_path <- Sys.getenv("BDBV_AREA_SHP", unset = "")
  if (!nzchar(shp_path) || !file.exists(shp_path)) {
    stop(basename(ref_csv), " not found in assets/maps/. To make it, set BDBV_AREA_SHP to the path of the ",
         "health-area .shp (e.g. GRID3_COD_health_areas_v9_0.shp) and run this step again.", call. = FALSE)
  }
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("Making the reference list from a shapefile needs the sf package: install.packages(\"sf\")", call. = FALSE)
  }
  message("  ", basename(ref_csv), " not found -- making it from ", shp_path)
  shp <- sf::st_drop_geometry(sf::st_read(shp_path, quiet = TRUE))
  shp_col <- function(nm) if (nm %in% names(shp)) trimws(as.character(shp[[nm]])) else rep("", nrow(shp))
  if (all(c("province", "zonesante", "airesante") %in% names(shp))) {
    new_ref <- data.frame(province = shp_col("province"), health_zone = shp_col("zonesante"),
                          health_area = shp_col("airesante"), as_uid = shp_col("as_uid"),
                          zs_uid = shp_col("zs_uid"), grid3id = shp_col("grid3id"), stringsAsFactors = FALSE)
  } else if (all(c("Province", "ZS", "AS_") %in% names(shp))) {
    new_ref <- data.frame(province = shp_col("Province"), health_zone = shp_col("ZS"),
                          health_area = shp_col("AS_"), as_uid = "", zs_uid = "", grid3id = "", stringsAsFactors = FALSE)
  } else {
    stop("Unrecognised shapefile columns: ", paste(names(shp), collapse = ", "), call. = FALSE)
  }
  new_ref <- new_ref[nzchar(new_ref$health_area), , drop = FALSE]
  dir.create(dirname(ref_csv), recursive = TRUE, showWarnings = FALSE)
  write.csv(new_ref, ref_csv, row.names = FALSE, fileEncoding = "UTF-8")
  message("  Wrote ", nrow(new_ref), " health areas to ", ref_csv)
}

ref <- read_maps_csv(mcfg$reference_map)
need_ref <- c("province", "health_zone", "health_area", "as_uid")
if (length(setdiff(need_ref, names(ref)))) {
  stop(mcfg$reference_map, ".csv missing columns: ", paste(setdiff(need_ref, names(ref)), collapse = ", "),
       ". Delete it and run this step again with BDBV_AREA_SHP set to rebuild it from the shapefile.", call. = FALSE)
}
ref$pk  <- clean_key(ref$province)
ref$zk  <- zone_key(ref$health_zone)
ref$ak  <- clean_key(ref$health_area)
ref$grp <- paste(ref$pk, ref$zk, ref$ak, sep = "|")
# The shapefile can hold one area as several separate pieces, so the reference can list the same area
# (same name AND same as_uid) on more than one row. That is one area, not an ambiguous name: keep one row.
# Only a name shared by DIFFERENT as_uids within a zone is truly ambiguous (exact_ambiguous below).
n_ref_rows <- nrow(ref)
ref <- ref[!duplicated(paste(ref$grp, ref$as_uid, sep = "|")), , drop = FALSE]
ref_n   <- table(ref$grp)                      # how many different reference areas share a name within a zone
message("  ", n_ref_rows, " reference rows -> ", nrow(ref), " health areas (", n_ref_rows - nrow(ref),
        " repeated pieces of the same area dropped) in ", length(unique(paste(ref$pk, ref$zk))), " zones; ",
        sum(ref_n > 1), " names are used by different areas within a zone")


# ------------------------------ Alias file -------------------------------------
# health_area_aliases.csv (BDBV_HEALTH_AREA_ALIASES, or BDBV2026-Data/data/ by default): hand-checked fixes for
# reported names that differ from the shapefile.
#   observed_name  the name as reported                          (required)
#   canonical_nom  the shapefile's name for that area             (required)
#   province       limit the rule to this province (blank = any)  (optional)
#   health_zone    limit the rule to this zone     (blank = any)  (optional)
#   confirmed      blank or yes = apply the row; anything else (e.g. "no", "check") = ignore it  (optional)
#   canonical_zone the zone canonical_nom is in, ONLY for a deliberate cross-zone rule, e.g. a treatment
#                  centre reported under one zone but located in an area of another (blank = the row's own zone)
# A rule only applies to a row if canonical_nom is an area of the row's own province and zone, so a name can
# never be rewritten to another province or zone by accident. The one exception is a row that fills in
# canonical_zone: then canonical_nom must be an area of that zone (same province). health_zone_shp records
# the zone of the matched area, so a cross-zone match is visible.
al <- data.frame(ok = character(), tk = character(), apk = character(), azk = character(), czk = character(), stringsAsFactors = FALSE)
alias_path <- Sys.getenv("BDBV_HEALTH_AREA_ALIASES", unset = "")
if (!nzchar(alias_path)) {
  pub <- Sys.getenv("BDBV_PUBLIC_DATA", unset = file.path(dirname(code_root), "BDBV2026-Data"))
  alias_path <- file.path(pub, "data", "health_area_aliases.csv")
}
if (file.exists(alias_path)) {
  raw_al <- read.csv(alias_path, stringsAsFactors = FALSE, colClasses = "character", na.strings = character(0), fileEncoding = "UTF-8-BOM")
  if (all(c("observed_name", "canonical_nom") %in% names(raw_al)) && nrow(raw_al) > 0) {
    opt <- function(nm) if (nm %in% names(raw_al)) raw_al[[nm]] else rep("", nrow(raw_al))
    keep <- nzchar(trimws(raw_al$observed_name)) & nzchar(trimws(raw_al$canonical_nom)) &
      (!nzchar(trimws(opt("confirmed"))) | tolower(trimws(opt("confirmed"))) %in% c("yes", "y", "true", "1"))
    n_ignored <- nrow(raw_al) - sum(keep)
    al <- data.frame(ok = clean_key(raw_al$observed_name), tk = clean_key(raw_al$canonical_nom),
                     apk = clean_key(opt("province")), azk = zone_key(opt("health_zone")),
                     czk = zone_key(opt("canonical_zone")), stringsAsFactors = FALSE)[keep, , drop = FALSE]
    if (anyDuplicated(al[c("ok", "apk", "azk")])) {
      stop("Alias file has the same observed_name twice for the same province / health_zone: ", alias_path, call. = FALSE)
    }
    message("  Aliases: ", nrow(al), " rows applied from ", alias_path, " (", n_ignored, " blank or not confirmed, ignored)")
  } else {
    message("  Alias file has no rows or lacks observed_name / canonical_nom (", alias_path, ") -- no aliases applied")
  }
} else {
  message("  No health_area_aliases.csv found (", alias_path, ") -- no aliases applied")
}
al$spec <- (nzchar(al$apk)) + (nzchar(al$azk))   # a rule limited to a province / zone beats a general one

# ------------------------------ The matcher ------------------------------------
facility_re <- mcfg$facility_pattern
min_sim <- as.numeric(mcfg$min_similarity_for_suggestion)

match_areas <- function(prov, zone, area) {
  # "Sukisa 2 / Paris Village", "Binase / Mabakese PoC", "Aero / Karibuni wa mama Clinique": the area, then a
  # village, a point of control / entry (PoC / PoE) or a clinic inside it. Match on the part before the
  # first " / " (the village part may itself contain a slash, e.g. "Mongbwalu / Q/DCVI Village").
  area <- ifelse(grepl(" / .*\\b(village|poc|poe|clinique)$", area, ignore.case = TRUE, perl = TRUE), sub(" / .*$", "", area), area)
  n   <- length(area)
  pk  <- clean_key(prov); zk <- zone_key(zone); ak <- clean_key(area)
  grp <- paste(pk, zk, ak, sep = "|")
  out <- data.frame(health_zone_shp = rep("", n), health_area_shp = rep("", n), health_area_id = rep("", n),
                    health_area_match = rep(NA_character_, n),
                    unmatched_reason = rep("", n), suggestion = rep("", n), stringsAsFactors = FALSE)

  blank <- !nzchar(ak)
  out$health_area_match[blank] <- "no_area_name"

  # 1. exact
  ri <- match(grp, ref$grp)
  ex <- !blank & !is.na(ri)
  nn <- as.integer(ref_n[grp[ex]])
  out$health_zone_shp[ex]   <- ref$health_zone[ri[ex]]
  out$health_area_shp[ex]   <- ref$health_area[ri[ex]]
  out$health_area_id[ex]    <- ifelse(nn == 1L, ref$as_uid[ri[ex]], "")
  out$health_area_match[ex] <- ifelse(nn == 1L, "exact", "exact_ambiguous")

  # 2. alias file. A rule applies if its observed_name matches, its province / zone (when given) match the
  #    row, and its canonical_nom is an area of the row's own province and zone. If several rules fit, the
  #    one limited to the most specific place wins.
  todo <- which(is.na(out$health_area_match))
  if (nrow(al) > 0 && length(todo) > 0) {
    for (i in todo) {
      cand <- which(al$ok == ak[i] & (!nzchar(al$apk) | al$apk == pk[i]) & (!nzchar(al$azk) | al$azk == zk[i]))
      if (!length(cand)) next
      cand <- cand[order(-al$spec[cand])]
      tz <- ifelse(nzchar(al$czk[cand]), al$czk[cand], zk[i])   # target zone: the row's own unless canonical_zone is set
      rj <- match(paste(pk[i], tz, al$tk[cand], sep = "|"), ref$grp)
      hit <- which(!is.na(rj))
      if (!length(hit)) next
      rj <- rj[hit[1]]
      nn <- as.integer(ref_n[ref$grp[rj]])
      out$health_zone_shp[i]   <- ref$health_zone[rj]
      out$health_area_shp[i]   <- ref$health_area[rj]
      out$health_area_id[i]    <- if (nn == 1L) ref$as_uid[rj] else ""
      out$health_area_match[i] <- "alias"
    }
  }

  # 3. facility-like names
  todo <- is.na(out$health_area_match)
  fac  <- todo & grepl(facility_re, ak, perl = TRUE)
  out$health_area_match[fac] <- "facility"

  # 4. unmatched: say why, and suggest the closest name in the same zone (never applied)
  un <- which(is.na(out$health_area_match))
  out$health_area_match[un] <- "unmatched"
  for (i in un) {
    cand <- which(ref$pk == pk[i] & ref$zk == zk[i])
    if (!length(cand)) {
      out$unmatched_reason[i] <- if (any(ref$pk == pk[i])) "zone_not_in_reference" else "province_not_in_reference"
      next
    }
    d <- utils::adist(ak[i], ref$ak[cand])[1, ] / pmax(nchar(ak[i]), nchar(ref$ak[cand]))
    if (min(d) <= 1 - min_sim) {
      out$unmatched_reason[i] <- "close_name_in_zone"
      out$suggestion[i] <- ref$health_area[cand[which.min(d)]]
    } else {
      out$unmatched_reason[i] <- "area_not_in_reference"
    }
  }
  out
}

# ----------------------------- Load linelist -----------------------------------
message("")
message("B. LOADING LINELIST FILE")
linelist_csv <- file.path(epi_outputs_dir, cfg$data$files$linelist_with_imputed_onset)
if (!file.exists(linelist_csv)) {
  stop("Run 2-date_imputation.R first: ", linelist_csv, " not found", call. = FALSE)
}
# Read and written back as text, so no other column is retyped or reformatted.
df <- read.csv(linelist_csv, stringsAsFactors = FALSE, colClasses = "character",
               na.strings = character(0), check.names = FALSE)
message("  Loaded ", nrow(df), " rows")

if (!all(c("province", "health_zone", "health_area") %in% names(df))) {
  message("  Skipping health area matching -- needs province, health_zone and health_area columns in ", basename(epi_dir))
} else {
  # ----------------------------- Match -------------------------------------------
  message("")
  message("C. MATCHING HEALTH AREAS")
  row_key <- function(d) paste(d$province, d$health_zone, d$health_area, sep = "\r")
  combos  <- unique(df[c("province", "health_zone", "health_area")])
  res     <- match_areas(combos$province, combos$health_zone, combos$health_area)
  combos  <- cbind(combos, res)
  m       <- match(row_key(df), row_key(combos))
  combos$n_rows <- tabulate(m, nbins = nrow(combos))

  df$health_zone_shp   <- combos$health_zone_shp[m]
  df$health_area_shp   <- combos$health_area_shp[m]
  df$health_area_id    <- combos$health_area_id[m]
  df$health_area_match <- combos$health_area_match[m]

  status_levels <- c("exact", "exact_ambiguous", "alias", "facility", "unmatched", "no_area_name")
  summ <- do.call(rbind, lapply(status_levels, function(s) data.frame(
    health_area_match = s, rows = sum(df$health_area_match == s),
    pct_rows = round(100 * sum(df$health_area_match == s) / nrow(df), 2),
    distinct_areas = sum(combos$health_area_match == s), stringsAsFactors = FALSE)))
  for (i in seq_len(nrow(summ))) {
    message(sprintf("  %-16s %7d rows (%5.1f%%)  %5d distinct areas",
                    summ$health_area_match[i], summ$rows[i], summ$pct_rows[i], summ$distinct_areas[i]))
  }
  with_area <- sum(df$health_area_match != "no_area_name")
  message("  Of rows with an area name: ", round(100 * sum(df$health_area_match %in% c("exact", "alias")) / with_area, 1),
          "% matched to a shapefile area; ", round(100 * sum(df$health_area_match == "facility") / with_area, 1),
          "% look like facilities; ", round(100 * sum(df$health_area_match == "unmatched") / with_area, 1), "% unmatched")

  # ----------------------------- Write output ------------------------------------
  message("")
  message("D. WRITING OUTPUT FILES")
  new_cols <- c("health_zone_shp", "health_area_shp", "health_area_id", "health_area_match")
  cols <- setdiff(names(df), new_cols)
  cols <- append(cols, new_cols, after = match("health_area", cols))
  df <- df[, cols, drop = FALSE]
  write.table(df, linelist_csv, sep = ",", row.names = FALSE, col.names = TRUE,
              quote = TRUE, na = "", qmethod = "double")
  message("  Wrote: ", linelist_csv)

  summary_csv <- file.path(epi_outputs_dir, "health_area_match_summary.csv")
  write.csv(summ, summary_csv, row.names = FALSE)
  message("  Wrote: ", summary_csv)

  un <- combos[combos$health_area_match == "unmatched",
               c("province", "health_zone", "health_area", "n_rows", "unmatched_reason", "suggestion")]
  un <- un[order(-un$n_rows, un$province, un$health_zone, un$health_area), , drop = FALSE]
  unmatched_csv <- file.path(epi_outputs_dir, "health_area_unmatched.csv")
  write.csv(un, unmatched_csv, row.names = FALSE)
  message("  Wrote: ", unmatched_csv, " (", nrow(un), " areas; suggestions are NOT applied -- add confirmed ones to the alias file)")
}

# ----------------------- Check the lab map's health areas ------------------------
message("")
message("E. CHECKING lab_location_map.csv")
lab <- read_maps_csv("lab_location_map", required = FALSE)
if (is.null(lab) || !all(c("lab_code", "health_zone", "health_area") %in% names(lab))) {
  message("  lab_location_map.csv missing or without lab_code / health_zone / health_area -- skipped")
} else {
  lab_prov <- if ("province" %in% names(lab)) lab$province else ref$province[match(zone_key(lab$health_zone), ref$zk)]
  lab_res  <- match_areas(lab_prov, lab$health_zone, lab$health_area)
  lab_chk  <- cbind(lab[c("lab_code", "health_zone", "health_area")], province = lab_prov, lab_res)
  lab_chk  <- lab_chk[, c("lab_code", "province", "health_zone", "health_area", "health_area_match",
                          "health_area_shp", "health_area_id", "unmatched_reason", "suggestion")]
  lab_csv <- file.path(epi_outputs_dir, "lab_map_area_check.csv")
  write.csv(lab_chk, lab_csv, row.names = FALSE)
  bad_lab <- lab_chk[!lab_chk$health_area_match %in% c("exact", "alias"), , drop = FALSE]
  message("  ", nrow(lab_chk) - nrow(bad_lab), " of ", nrow(lab_chk), " lab health areas match a shapefile area; wrote: ", lab_csv)
  if (nrow(bad_lab)) {
    message("  Not matched: ", paste0(bad_lab$lab_code, " (", bad_lab$health_zone, " / ", bad_lab$health_area, ")", collapse = "; "))
  }
}

# --------------------------------- Cleanup ------------------------------------
health_area_matching_complete <- TRUE
keep_objects <- c(keep_objects, "health_area_matching_complete")
rm(list = setdiff(ls(), keep_objects), envir = .GlobalEnv)
