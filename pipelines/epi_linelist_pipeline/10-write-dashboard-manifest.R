#!/usr/bin/env Rscript
# Step 10: Write outputs/manifest.json -- always the LAST pipeline step.
#   A single stable (un-dated) file that tells the dashboard which dated
#   outputs/<DATE>/ folder is the latest run, plus the chart series colours
#   and the "reporting likely incomplete" window it draws the Trends charts
#   with. It is rewritten on every run (generated_at changes each time), and
#   that commit is what triggers trigger-dashboard-rebuild.yml, so it must run
#   after every other step has written its outputs.
#   Needs only outputs/<DATE>/status_aggregated.csv (step 3). Does not draw
#   any plots (step 4 is no longer part of the automatic run).

if (!exists("setup_complete")) {
  source("pipelines/0-setup.R")
} else if (!setup_complete) {
  source("pipelines/0-setup.R")
}

DATA_ROOT <- data_root
EPI_LATEST_DIR <- resolve_epi_latest_dir()
RUN_DATE <- basename(EPI_LATEST_DIR)
EPI_OUTPUTS_DIR <- file.path(DATA_ROOT, "outputs", RUN_DATE)
STATUS_AGGREGATED_CSV <- file.path(EPI_OUTPUTS_DIR, "status_aggregated.csv")
MANIFEST_PATH <- file.path(DATA_ROOT, "outputs", "manifest.json")

if (!file.exists(STATUS_AGGREGATED_CSV)) {
  stop("Cannot write manifest: ", STATUS_AGGREGATED_CSV, " not found (run step 3 first).", call. = FALSE)
}

# Same window step 4 used: nowcasting test_days from pipeline_configs.json,
# falling back to 7 days.
incomplete_reporting_days <- suppressWarnings(as.integer(pipeline_configs$epi_linelist$nowcasting$test_days))
if (!length(incomplete_reporting_days) || is.na(incomplete_reporting_days) || incomplete_reporting_days <= 0L) {
  incomplete_reporting_days <- 7L
}

# Series ids/labels/colours the dashboard's Trends charts use (kept identical
# to the values in 4-make-dashboard-plots.R).
SERIES_DEFS <- data.frame(
  id = c("d_pos", "d_neg", "d_inv", "d_blk"),
  label = c("Confirmed", "Negative", "Invalid Result", "Unclassified"),
  color = c("#9B7D4E", "#5b86b3", "#d08163", "#9c968b"),
  stringsAsFactors = FALSE
)

manifest <- list(
  date = RUN_DATE,
  generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  source_csv = sub(paste0("^", file.path(DATA_ROOT, "outputs"), "/?"), "", STATUS_AGGREGATED_CSV),
  series = lapply(seq_len(nrow(SERIES_DEFS)), function(i) {
    list(id = SERIES_DEFS$id[i], label = SERIES_DEFS$label[i], color = SERIES_DEFS$color[i])
  }),
  incomplete_styling = list(
    days = incomplete_reporting_days,
    color = "#9c968b",
    label = "Reporting likely incomplete"
  ),
  plots = list()
)

dir.create(dirname(MANIFEST_PATH), recursive = TRUE, showWarnings = FALSE)
writeLines(jsonlite::toJSON(manifest, pretty = TRUE, auto_unbox = TRUE), MANIFEST_PATH, useBytes = TRUE)
message("Wrote outputs/manifest.json (date: ", RUN_DATE, ")")

rm(list = setdiff(ls(), keep_objects), envir = .GlobalEnv)
