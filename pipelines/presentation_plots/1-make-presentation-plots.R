#!/usr/bin/env Rscript
# Presentation plots pipeline, step 1: Figure 1 (overview) for slides/talks.
#   - A single multi-panel figure built with patchwork from outputs the epi
#     linelist pipeline has already written for this run's date:
#
#       Row A  Cases and deaths
#                left   cumulative confirmed deaths, national (full row height)
#                right  daily confirmed cases by symptom onset (observed +
#                       imputed onset dates), one facet per province (Ituri,
#                       Nord Kivu, Haut-Uele; free y), stacked and coloured by
#                       health zone
#       Row B  Samples tested and 5-day rolling test positivity for the three
#                labs with the highest *current* positivity (one facet each)
#       Row C  left   age-sex pyramid of confirmed cases
#                right  distribution of length of hospital stay, alive vs dead
#                       at sampling
#
#   - Style follows 4-make-dashboard-plots.R (same palette, theme, shaded
#     "reporting likely incomplete" band, ribbon + line positivity overlay).
#   - Inputs (all under outputs/<DATE>/, written by steps 2, 3 and 9):
#       dhis2_linelist_with_imputed_onset.csv   (counted by province x health
#                                                zone x onset date, then dropped)
#       cumulative_positive_deaths.csv          (national rows)
#       lab_positivity_aggregated.csv
#       clinical/clinical_age_sex.csv           (national rows)
#       clinical/clinical_length_of_stay.csv    (national rows)
#   - Row C reads step 9's tables, so it inherits their small-count
#     suppression (counts of 1..min_cell_count-1 are hidden, not drawn).
#
#   Figure 3 (reporting completeness; Figure 2 is not defined yet): % of
#   eventually-reported confirmed cases already reported N days after symptom
#   onset -- the dashboard Surveillance tab's reporting-completeness curve --
#   national (grey, solid) and each province (colours, dotted), all on one
#   plot, with the national epidemic curve as seen in successive past exports
#   (the dashboard's "same curve, seen in successive exports") as a left
#   panel, from across_exports/status_aggregated_national_by_export.csv.
#   Lines are the MEDIAN across onset dates; ribbons are the 10th-90th
#   percentile across onset dates. Reads step 6's
#   reporting_backfill/backfill_completeness_by_lag.csv; skipped (with a log
#   message) if step 6 hasn't been run for this date.
#
#   - Outputs: outputs/<DATE>/presentation_plots/fig1_overview.{png,svg} (light
#     grey background) and fig1_overview_white.{png,svg}; likewise
#     fig3_reporting_completeness[_white].{png,svg}
#     Does NOT touch outputs/manifest.json, so it never triggers a dashboard
#     rebuild. Manual only -- not run by CI.
#   - Run steps 2, 3 and 9 (and 6, for Figure 3) for the same date first (see README).
#   - Pin a date with EPI_PIPELINE_DATE, as for every other step.

# ------------------------- Check if initialised -------------------------------
if (!exists("setup_complete")) {
  source("pipelines/0-setup.R")
} else if (!setup_complete) {
  source("pipelines/0-setup.R")
}

suppressPackageStartupMessages(library(patchwork))

# ------------------------------- Settings -------------------------------------
# Figure: roughly square, slightly wider than tall.
FIG_WIDTH_IN   <- 13
FIG_HEIGHT_IN  <- 12
FIG_DPI        <- 300
BASE_FONT_SIZE <- 11
POINT_SIZE     <- 1.6
DEATH_POINT_SIZE <- POINT_SIZE * 0.5   # points on the cumulative deaths line

# Panel A (right): provinces shown as facets, health zones named in the legend.
# Other provinces are reported in the log and caption; other zones are lumped
# into "Other health zones".
# Provinces shown (in this order), matched ignoring case, accents, spaces and
# hyphens ("Nord Kivu" matches "Nord-Kivu"). The top health zone of each shown
# province always gets its own colour; remaining legend slots (up to
# MAX_HEALTH_ZONES_LEGEND) go to the next-largest zones overall.
PROVINCES_SHOWN         <- c("Ituri", "Nord Kivu", "Haut-Uele")
MAX_HEALTH_ZONES_LEGEND <- 10L

# Panel B: "highest positivity at the moment" = pooled positivity (confirmed /
# samples analysed) over the last LAB_RECENT_DAYS days of lab data, among labs
# with at least LAB_MIN_RECENT_SAMPLES samples in that window (so a lab with
# 2 samples, 2 positive, can't win).
TOP_N_LABS             <- 3L
LAB_RECENT_DAYS        <- 14L
LAB_MIN_RECENT_SAMPLES <- 20L

# Figure 3: size, and which provinces get a line. Provinces need at least
# reporting_backfill.min_location_cases_for_plot reference cases (the same rule
# as the dashboard's comparison plots). Set FIG3_PROVINCES to a vector of names
# to show only those; NULL = every province that passes.
FIG3_WIDTH_IN  <- 15      # both panels; narrower automatically if only one can be drawn
FIG3_HEIGHT_IN <- 6.5
FIG3_PROVINCES <- NULL

# ------------------------------ Paths / config --------------------------------
EPI_LATEST_DIR  <- resolve_epi_latest_dir()
REFERENCE_DATE  <- as.Date(basename(EPI_LATEST_DIR))
EPI_OUTPUTS_DIR <- file.path(data_root, "outputs", basename(EPI_LATEST_DIR))
CLINICAL_DIR    <- file.path(EPI_OUTPUTS_DIR, "clinical")
OUTPUT_DIR      <- file.path(EPI_OUTPUTS_DIR, "presentation_plots")

LINELIST_IMPUTED_CSV <- file.path(EPI_OUTPUTS_DIR, pipeline_configs$epi_linelist$data$files$linelist_with_imputed_onset)
CUMULATIVE_DEATHS_CSV <- file.path(EPI_OUTPUTS_DIR, "cumulative_positive_deaths.csv")
LAB_POSITIVITY_CSV    <- file.path(EPI_OUTPUTS_DIR, "lab_positivity_aggregated.csv")
AGE_SEX_CSV           <- file.path(CLINICAL_DIR, "clinical_age_sex.csv")
LOS_CSV               <- file.path(CLINICAL_DIR, "clinical_length_of_stay.csv")
BACKFILL_CSV          <- file.path(EPI_OUTPUTS_DIR, "reporting_backfill", "backfill_completeness_by_lag.csv")
BACKFILL_CFG          <- pipeline_configs$epi_linelist$reporting_backfill
ACROSS_EXPORTS_CFG    <- pipeline_configs$epi_linelist$across_exports
NATIONAL_BY_EXPORT_CSV <- file.path(data_root, "outputs", ACROSS_EXPORTS_CFG$dir,
                                    ACROSS_EXPORTS_CFG$files$status_aggregated_national)

EPIDEMIC_START      <- as.Date(pipeline_configs$epi_linelist$qc$epidemic_start)
CASE_CLASSIFICATION <- as.character(pipeline_configs$epi_linelist$clinical$classification)
MIN_CELL            <- as.integer(pipeline_configs$epi_linelist$clinical$min_cell_count)

# Same "reporting likely incomplete" window as the dashboard plots, but counted
# back from this run's data date rather than today (so a pinned past date
# shades the right days).
INCOMPLETE_DAYS <- suppressWarnings(as.integer(pipeline_configs$epi_linelist$nowcasting$test_days))
if (!length(INCOMPLETE_DAYS) || is.na(INCOMPLETE_DAYS) || INCOMPLETE_DAYS <= 0L) INCOMPLETE_DAYS <- 7L

# ------------------------------ Aesthetics ------------------------------------
# Palette from 4-make-dashboard-plots.R (and the dashboard's Clinical tab for
# the pyramid).
BACKGROUND_COLOR <- "#f4f4f4"
COLOR_INK        <- "#2a2a27"
COLOR_MUTED      <- "#9c968b"
COLOR_INCOMPLETE <- "#9c968b"
COLOR_DEATHS     <- "#7c1d1d"
COLOR_POSITIVITY <- "#5b86b3"
COLOR_SAMPLES    <- COLOR_MUTED
COLOR_OTHER      <- "#d8d3c9"
COLOR_FEMALE     <- "#7a5c99"
COLOR_MALE       <- "#1a8c99"
# Length of stay: dead at sampling reuses the deaths maroon (as in panel A);
# alive uses the dashboard's confirmed-case brown.
COLOR_LOS_ALIVE  <- "#9B7D4E"
COLOR_LOS_DEAD   <- COLOR_DEATHS
# Older exports lighter, latest darkest (the dashboard's export ramp).
EXPORT_PALETTE   <- c("#b9d7da", "#94c2c7", "#6eacb3", "#4a959f", "#2a7d89", "#145f6b", "#01454f")
ROLLING_DAYS     <- 7L   # centred average on the trajectory panel, as in step 6
COLOR_NATIONAL   <- "#6b6b6b"   # national line in Figure 3 (grey)
# Province lines in Figure 3, in order of reference cases (largest first).
PROVINCE_PALETTE <- c("#b23b2e", "#5b86b3", "#9B7D4E", "#7a5c99",
                      "#1a8c99", "#d08163", "#7c4a12", "#C9A266")

# Health-zone colours, in order of case count (largest zone first), drawn from
# the dashboard palette and ordered so neighbouring stack segments contrast.
HZ_PALETTE <- c("#5b86b3", "#9B7D4E", "#b23b2e", "#B3DEE2", "#7a5c99",
                "#C9A266", "#1a8c99", "#d08163", "#7c4a12", "#f1ccc6")

POSITIVITY_LABEL <- "5-day rolling test positivity (95% CI)"
SAMPLES_LABEL    <- "Samples tested"
INCOMPLETE_NOTE  <- sprintf("Shaded: last %d days (reporting likely incomplete).", INCOMPLETE_DAYS)

presentation_theme <- function() {
  theme_minimal(base_size = BASE_FONT_SIZE) +
    theme(
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.key.size = grid::unit(0.4, "cm"),
      legend.text = element_text(size = BASE_FONT_SIZE - 2),
      plot.title = element_text(face = "bold", size = BASE_FONT_SIZE + 1),
      plot.title.position = "plot",
      plot.caption = element_text(hjust = 0, color = COLOR_MUTED),
      strip.text = element_text(hjust = 0, face = "bold"),
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = BACKGROUND_COLOR, color = NA),
      panel.background = element_rect(fill = BACKGROUND_COLOR, color = NA)
    )
}

# Dashboard plots rotate date labels 45 degrees; same here for date axes.
date_axis_theme <- function() theme(axis.text.x = element_text(angle = 45, hjust = 1))
date_axis <- function() scale_x_date(date_labels = "%d %b", breaks = scales::breaks_pretty(n = 6))

# ------------------------------- Helpers --------------------------------------
to_num <- function(x) suppressWarnings(as.numeric(x))

# ISO dates only (the pipeline writes dates as YYYY-MM-DD). Anything else, or a
# year outside 2020-2035 (same plausibility window as step 4), becomes NA.
parse_iso_date <- function(x) {
  d <- as.Date(substr(trimws(as.character(x)), 1, 10), format = "%Y-%m-%d")
  yr <- as.integer(format(d, "%Y"))
  d[!is.na(yr) & (yr < 2020L | yr > 2035L)] <- as.Date(NA)
  d
}

# Lower-case, accent-free, letters/digits only, for matching province names.
normalise_name <- function(x) {
  x <- trimws(as.character(x))
  ascii <- suppressWarnings(iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT"))
  x <- ifelse(is.na(ascii), x, ascii)
  tolower(gsub("[^[:alnum:]]+", "", x))
}

# Read a pipeline CSV with lower-cased, trimmed column names; NULL when the
# file is missing/empty or lacks the required columns (logged, not fatal -- the
# affected panel becomes a placeholder).
read_pipeline_csv <- function(path, required = character()) {
  if (!file.exists(path)) {
    message("  Missing: ", path)
    return(NULL)
  }
  df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  names(df) <- tolower(trimws(names(df)))
  if (!nrow(df)) {
    message("  Empty: ", path)
    return(NULL)
  }
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols)) {
    message("  ", basename(path), " is missing columns: ", paste(missing_cols, collapse = ", "))
    return(NULL)
  }
  df
}

placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0, y = 0, label = msg, color = COLOR_MUTED, size = 4) +
    theme_void() +
    theme(plot.background = element_rect(fill = BACKGROUND_COLOR, color = NA))
}

# Grey band over the most recent days, drawn underneath the data. Returns NULL
# (a no-op when added to a plot) if the band would fall outside the x range.
add_incomplete_band <- function(x_max) {
  from <- REFERENCE_DATE - INCOMPLETE_DAYS
  if (is.na(x_max) || from > x_max) return(NULL)
  annotate("rect", xmin = from - 0.5, xmax = x_max + 0.5, ymin = -Inf, ymax = Inf,
           fill = COLOR_INCOMPLETE, alpha = 0.25)
}

# ------------------------------ Loaders ---------------------------------------
# Confirmed cases counted by province x health zone x onset date (imputed onset
# dates included, as in the dashboard's onset curves). Reads only four columns
# of the linelist and keeps just the counts.
load_case_counts <- function(path) {
  if (!file.exists(path)) {
    message("  Missing: ", path)
    return(NULL)
  }
  want <- c("province", "health_zone", "date_of_symptom_onset_imputed", "final_mve_case_classification")
  ll <- readr::read_csv(
    path, col_select = dplyr::any_of(want),
    col_types = readr::cols(.default = readr::col_character()),
    na = c("", "NA", "N/A"), show_col_types = FALSE, progress = FALSE
  )
  missing_cols <- setdiff(want, names(ll))
  if (length(missing_cols)) {
    message("  ", basename(path), " is missing columns: ", paste(missing_cols, collapse = ", "))
    return(NULL)
  }

  ll <- ll |>
    dplyr::filter(final_mve_case_classification %in% CASE_CLASSIFICATION) |>
    dplyr::mutate(
      date = parse_iso_date(date_of_symptom_onset_imputed),
      province = trimws(province),
      health_zone = trimws(health_zone)
    ) |>
    # Same exclusion as step 3: onset dates before the epidemic start are
    # treated as errors. Dates after the data date can't be real either.
    dplyr::filter(!is.na(date), date >= EPIDEMIC_START, date <= REFERENCE_DATE)

  no_province <- is.na(ll$province) | !nzchar(ll$province)
  if (any(no_province)) {
    message("  ", sum(no_province), " ", CASE_CLASSIFICATION,
            " rows have no province and can't be placed in a province facet; excluded from panel A (right).")
  }
  ll <- ll[!no_province, , drop = FALSE]
  ll$health_zone[is.na(ll$health_zone) | !nzchar(ll$health_zone)] <- "Unknown health zone"

  dplyr::count(ll, province, health_zone, date, name = "n_cases")
}

# National cumulative confirmed deaths by onset date, filled to a gapless daily
# series (cumulative carried forward over days with no deaths).
load_national_deaths <- function(path) {
  raw <- read_pipeline_csv(path)
  if (is.null(raw)) return(NULL)
  # Older outputs used reporting_date; step 4 accepts either.
  if (!"date_of_symptom_onset_imputed" %in% names(raw) && "reporting_date" %in% names(raw)) {
    raw$date_of_symptom_onset_imputed <- raw$reporting_date
  }
  required <- c("spatial_scale", "date_of_symptom_onset_imputed", "daily_deaths", "cumulative_deaths")
  if (length(setdiff(required, names(raw)))) {
    message("  ", basename(path), " is missing columns: ", paste(setdiff(required, names(raw)), collapse = ", "))
    return(NULL)
  }
  nat <- raw[raw$spatial_scale == "national", , drop = FALSE]
  nat$date <- parse_iso_date(nat$date_of_symptom_onset_imputed)
  nat <- nat[!is.na(nat$date), , drop = FALSE]
  if (!nrow(nat)) return(NULL)
  nat <- nat |>
    dplyr::transmute(date, daily_deaths = to_num(daily_deaths), cumulative_deaths = to_num(cumulative_deaths)) |>
    dplyr::distinct(date, .keep_all = TRUE)

  tibble::tibble(date = seq(min(nat$date), max(nat$date), by = "day")) |>
    dplyr::left_join(nat, by = "date") |>
    dplyr::arrange(date) |>
    tidyr::fill(cumulative_deaths, .direction = "down") |>
    dplyr::mutate(
      daily_deaths = dplyr::coalesce(daily_deaths, 0),
      cumulative_deaths = dplyr::coalesce(cumulative_deaths, 0)
    )
}

# ------------------------------ Panel A ---------------------------------------
make_deaths_panel <- function(deaths, x_limits) {
  if (is.null(deaths)) return(placeholder_plot("Cumulative deaths not available"))
  death_days <- deaths[deaths$daily_deaths > 0, , drop = FALSE]
  last_row <- deaths[nrow(deaths), , drop = FALSE]

  p <- ggplot(deaths, aes(x = date, y = cumulative_deaths, group = 1)) +
    add_incomplete_band(x_limits[[2]]) +
    geom_line(color = COLOR_DEATHS, linewidth = 0.9)
  if (nrow(death_days)) {
    p <- p + geom_point(data = death_days, color = COLOR_DEATHS, size = DEATH_POINT_SIZE)
  }
  p +
    geom_text(
      data = last_row,
      aes(label = format(cumulative_deaths, big.mark = ",", trim = TRUE)),
      color = COLOR_DEATHS, fontface = "bold", size = 4.5, hjust = 1, vjust = -0.8
    ) +
    date_axis() +
    scale_y_continuous(name = "Cumulative deaths", labels = scales::label_comma(),
                       expand = expansion(mult = c(0.02, 0.1))) +
    coord_cartesian(xlim = x_limits, expand = TRUE, clip = "on") +
    labs(
      title = "Cumulative confirmed deaths (national)",
      x = NULL,
      caption = "By date of symptom onset"
    ) +
    presentation_theme() + date_axis_theme()
}

make_cases_panel <- function(case_counts, x_limits) {
  if (is.null(case_counts) || !nrow(case_counts)) {
    return(placeholder_plot("Confirmed cases by onset not available"))
  }

  province_totals <- case_counts |>
    dplyr::count(province, wt = n_cases, name = "total") |>
    dplyr::arrange(dplyr::desc(total))
  shown <- vapply(PROVINCES_SHOWN, function(want) {
    hit <- province_totals$province[normalise_name(province_totals$province) == normalise_name(want)]
    if (length(hit)) hit[[1]] else NA_character_
  }, character(1), USE.NAMES = FALSE)
  if (anyNA(shown)) {
    message("  Panel A (right): no confirmed cases found for: ", paste(PROVINCES_SHOWN[is.na(shown)], collapse = ", "),
            ". Provinces in the data: ", paste(province_totals$province, collapse = ", "))
  }
  shown <- shown[!is.na(shown)]
  if (!length(shown)) return(placeholder_plot("None of the requested provinces have confirmed cases"))
  omitted <- province_totals[!province_totals$province %in% shown, , drop = FALSE]
  if (nrow(omitted)) {
    message("  Panel A (right): not shown: ", paste0(omitted$province, " (", omitted$total, ")", collapse = ", "))
  }

  d <- case_counts[case_counts$province %in% shown, , drop = FALSE]

  # Largest health zones keep their own colour; the rest are lumped together.
  zone_totals <- d |>
    dplyr::count(health_zone, wt = n_cases, name = "total") |>
    dplyr::arrange(dplyr::desc(total))
  # Guaranteed: the biggest zone in each shown province. Then fill up to the
  # legend cap with the next-largest zones overall.
  top_per_province <- d |>
    dplyr::group_by(province, health_zone) |>
    dplyr::summarise(total = sum(n_cases), .groups = "drop") |>
    dplyr::group_by(province) |>
    dplyr::slice_max(total, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
  guaranteed <- unique(top_per_province$health_zone)
  fill_n <- max(0L, MAX_HEALTH_ZONES_LEGEND - length(guaranteed))
  extra <- head(setdiff(zone_totals$health_zone, guaranteed), fill_n)
  keep_zones <- zone_totals$health_zone[zone_totals$health_zone %in% c(guaranteed, extra)]  # largest first
  other_label <- "Other health zones"
  d$zone <- ifelse(d$health_zone %in% keep_zones, d$health_zone, other_label)
  d <- d |>
    dplyr::group_by(province, zone, date) |>
    dplyr::summarise(n_cases = sum(n_cases), .groups = "drop")

  has_other <- any(d$zone == other_label)
  zone_levels <- c(keep_zones, if (has_other) other_label)
  zone_cols <- c(rep_len(HZ_PALETTE, length(keep_zones)), if (has_other) COLOR_OTHER)
  names(zone_cols) <- zone_levels
  d$zone <- factor(d$zone, levels = zone_levels)
  d$province <- factor(d$province, levels = shown)

  caption <- paste0("Confirmed cases by date of symptom onset, observed and imputed. ", INCOMPLETE_NOTE)
  if (nrow(omitted)) {
    caption <- paste0(caption, sprintf(" %d other province(s) not shown (%s cases).",
                                       nrow(omitted), format(sum(omitted$total), big.mark = ",")))
  }

  ggplot(d, aes(x = date, y = n_cases, fill = zone)) +
    add_incomplete_band(x_limits[[2]]) +
    geom_col(width = 0.9, position = position_stack(reverse = TRUE)) +
    facet_wrap(ggplot2::vars(province), ncol = 1, scales = "free_y") +
    scale_fill_manual(values = zone_cols, breaks = zone_levels) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    date_axis() +
    scale_y_continuous(name = "Cases", expand = expansion(mult = c(0, 0.08))) +
    coord_cartesian(xlim = x_limits, expand = TRUE, clip = "on") +
    labs(title = "Daily confirmed cases by province and health zone", x = NULL, caption = caption) +
    presentation_theme() + date_axis_theme()
}

# ------------------------------ Panel B ---------------------------------------
# Picks the labs with the highest pooled positivity over the last
# LAB_RECENT_DAYS days of lab data. Returns a data frame (one row per chosen
# lab, best first) or NULL.
select_top_labs <- function(lab) {
  latest <- max(lab$lab_analysis_date, na.rm = TRUE)
  window_start <- latest - (LAB_RECENT_DAYS - 1L)

  ranking <- lab |>
    dplyr::filter(lab_analysis_date >= window_start) |>
    dplyr::group_by(lab_name) |>
    dplyr::summarise(
      recent_confirmed = sum(confirmed_case, na.rm = TRUE),
      recent_samples = sum(total_samples_analysed_daily, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(recent_samples >= LAB_MIN_RECENT_SAMPLES) |>
    dplyr::mutate(recent_positivity = recent_confirmed / recent_samples) |>
    dplyr::arrange(dplyr::desc(recent_positivity), dplyr::desc(recent_samples))

  if (!nrow(ranking)) {
    message("  No lab has at least ", LAB_MIN_RECENT_SAMPLES, " samples in the last ", LAB_RECENT_DAYS,
            " days of lab data (to ", format(latest), ").")
    return(NULL)
  }
  top <- head(ranking, TOP_N_LABS)
  if (nrow(top) < TOP_N_LABS) {
    message("  Only ", nrow(top), " lab(s) meet the minimum-sample rule; panel B will have fewer than ", TOP_N_LABS, " facets.")
  }
  message("  Panel B labs (positivity over the ", LAB_RECENT_DAYS, " days to ", format(latest), "): ",
          paste0(top$lab_name, " ", sprintf("%.1f%%", 100 * top$recent_positivity),
                 " (", top$recent_samples, " samples)", collapse = "; "))
  top$window_end <- latest
  top
}

make_labs_panel <- function(lab_raw) {
  required <- c("lab_name", "lab_analysis_date", "confirmed_case", "total_samples_analysed_daily",
                "daily_positivity_mean", "daily_positivity_lower", "daily_positivity_upper")
  if (is.null(lab_raw) || length(setdiff(required, names(lab_raw)))) {
    if (!is.null(lab_raw)) message("  lab_positivity_aggregated.csv is missing columns: ", paste(setdiff(required, names(lab_raw)), collapse = ", "))
    return(placeholder_plot("Lab positivity not available"))
  }

  lab <- lab_raw
  lab$lab_analysis_date <- parse_iso_date(lab$lab_analysis_date)
  for (col in c("confirmed_case", "total_samples_analysed_daily",
                "daily_positivity_mean", "daily_positivity_lower", "daily_positivity_upper")) {
    lab[[col]] <- to_num(lab[[col]])
  }
  lab <- lab[!is.na(lab$lab_analysis_date) & !is.na(lab$lab_name) & nzchar(lab$lab_name), , drop = FALSE]
  if (!nrow(lab)) return(placeholder_plot("Lab positivity not available"))
  if (!"lab_name_long" %in% names(lab)) lab$lab_name_long <- NA_character_

  top <- select_top_labs(lab)
  if (is.null(top)) return(placeholder_plot("No lab has enough recent samples to rank"))

  # Facet label: lab name plus the figure it was ranked on.
  lab_label <- vapply(seq_len(nrow(top)), function(i) {
    long <- lab$lab_name_long[match(top$lab_name[i], lab$lab_name)]
    nm <- if (is.na(long) || !nzchar(long)) top$lab_name[i] else long
    paste0(stringr::str_wrap(nm, width = 34), "\n",
           sprintf("%.0f%% positive over the last %d days", 100 * top$recent_positivity[i], LAB_RECENT_DAYS))
  }, character(1))

  d <- lab[lab$lab_name %in% top$lab_name, , drop = FALSE]
  d$lab_label <- factor(lab_label[match(d$lab_name, top$lab_name)], levels = lab_label)
  d <- d |>
    dplyr::mutate(
      pos_mean  = pmin(1, pmax(0, daily_positivity_mean)),
      pos_lower = pmin(1, pmax(0, daily_positivity_lower)),
      pos_upper = pmin(1, pmax(0, daily_positivity_upper))
    )

  # One shared y-axis (samples) across the three facets so labs are comparable.
  # Positivity is drawn on the same axis via a fixed rescaling, with a
  # secondary axis in percent (as in the dashboard's lab plots, but one scale
  # for all three facets). Axis top = highest upper CI, rounded up to 10%.
  pos_top <- min(1, max(0.1, ceiling(max(d$pos_upper, na.rm = TRUE) * 10) / 10))
  samples_top <- max(1, max(d$total_samples_analysed_daily, na.rm = TRUE))
  k <- samples_top / pos_top
  d <- d |>
    dplyr::mutate(mean_scaled = pos_mean * k, lower_scaled = pos_lower * k, upper_scaled = pos_upper * k)

  x_limits <- c(min(d$lab_analysis_date), max(d$lab_analysis_date))

  ggplot(d, aes(x = lab_analysis_date)) +
    add_incomplete_band(x_limits[[2]]) +
    geom_col(aes(y = total_samples_analysed_daily, fill = SAMPLES_LABEL), width = 0.9) +
    geom_ribbon(aes(ymin = lower_scaled, ymax = upper_scaled), fill = COLOR_POSITIVITY, alpha = 0.35) +
    geom_line(aes(y = mean_scaled, color = POSITIVITY_LABEL), linewidth = 0.9) +
    geom_point(aes(y = mean_scaled, color = POSITIVITY_LABEL), size = POINT_SIZE) +
    facet_wrap(ggplot2::vars(lab_label), nrow = 1) +
    scale_fill_manual(values = stats::setNames(COLOR_SAMPLES, SAMPLES_LABEL)) +
    scale_color_manual(values = stats::setNames(COLOR_POSITIVITY, POSITIVITY_LABEL)) +
    date_axis() +
    scale_y_continuous(
      name = "Samples tested",
      limits = c(0, NA), expand = expansion(mult = c(0, 0.05)),
      sec.axis = sec_axis(~ . / k * 100, name = "Test positivity (%)",
                          labels = function(x) paste0(round(x), "%"))
    ) +
    coord_cartesian(xlim = x_limits, expand = TRUE, clip = "on") +
    labs(
      title = sprintf("Samples tested and test positivity: the %d labs with the highest current positivity", nrow(top)),
      x = NULL,
      caption = paste0("By lab analysis date. ", INCOMPLETE_NOTE)
    ) +
    presentation_theme() + date_axis_theme()
}

# ------------------------------ Panel C ---------------------------------------
make_pyramid_panel <- function(age_sex) {
  required <- c("spatial_scale", "age_band", "sex", "n")
  if (is.null(age_sex) || length(setdiff(required, names(age_sex)))) {
    return(placeholder_plot("Age-sex data not available"))
  }
  nat <- age_sex[age_sex$spatial_scale == "national", , drop = FALSE]
  if (!nrow(nat)) return(placeholder_plot("Age-sex data not available"))

  nat$n <- to_num(nat$n)                       # suppressed cells arrive as NA
  band_levels <- unique(nat$age_band)          # step 9 writes bands youngest -> oldest
  n_hidden <- sum(is.na(nat$n))
  vis <- nat[!is.na(nat$n) & nat$sex %in% c("female", "male"), , drop = FALSE]
  if (!nrow(vis)) return(placeholder_plot("No age-sex cells above the suppression threshold"))

  vis$age_band <- factor(vis$age_band, levels = band_levels)
  vis$sex <- factor(vis$sex, levels = c("female", "male"), labels = c("Female", "Male"))
  vis$n_signed <- ifelse(vis$sex == "Female", -vis$n, vis$n)
  lim <- max(vis$n) * 1.2

  caption <- "Confirmed cases by age (years) and sex."
  if (n_hidden > 0) {
    caption <- paste0(caption, sprintf(" Bars not drawn where fewer than %d cases.", MIN_CELL))
  }

  ggplot(vis, aes(x = age_band, y = n_signed, fill = sex)) +
    geom_col(width = 0.85) +
    geom_hline(yintercept = 0, color = COLOR_INK, linewidth = 0.3) +
    geom_text(aes(label = n, hjust = ifelse(sex == "Female", 1.15, -0.15)),
              color = COLOR_INK, size = 3.2) +
    coord_flip() +
    scale_fill_manual(values = c(Female = COLOR_FEMALE, Male = COLOR_MALE)) +
    scale_y_continuous(name = "Confirmed cases", limits = c(-lim, lim), labels = abs) +
    labs(title = "Age and sex of confirmed cases", x = "Age (years)", caption = caption) +
    presentation_theme()
}

make_los_panel <- function(los_raw) {
  required <- c("spatial_scale", "status_at_sampling", "bin_lo", "n")
  if (is.null(los_raw) || length(setdiff(required, names(los_raw)))) {
    return(placeholder_plot("Length-of-stay data not available"))
  }
  los <- los_raw[los_raw$spatial_scale == "national" & los_raw$status_at_sampling %in% c("alive", "deceased"), , drop = FALSE]
  if (!nrow(los)) return(placeholder_plot("Length-of-stay data not available"))

  los$n <- to_num(los$n)                       # suppressed cells arrive as NA
  los$bin_lo <- to_num(los$bin_lo)
  n_hidden <- sum(is.na(los$n))
  los <- los |>
    dplyr::group_by(status_at_sampling) |>
    # Share of each group's (visible) stays, so alive and dead -- very
    # different group sizes -- can be compared on one axis.
    dplyr::mutate(share = n / sum(n, na.rm = TRUE)) |>
    dplyr::ungroup()
  if (!any(!is.na(los$share))) return(placeholder_plot("No length-of-stay bins above the suppression threshold"))

  los$status <- factor(los$status_at_sampling, levels = c("alive", "deceased"),
                       labels = c("Alive at sampling", "Dead at sampling"))

  # Last bin is open-ended (everything from its lower edge up to the maximum
  # delay), so label it "N+".
  last_lo <- max(los$bin_lo, na.rm = TRUE)
  x_breaks <- sort(unique(c(seq(min(los$bin_lo, na.rm = TRUE), last_lo, by = 4), last_lo)))
  x_labels <- ifelse(x_breaks == last_lo, paste0(last_lo, "+"), as.character(x_breaks))

  caption <- sprintf("Admission to discharge, confirmed cases. Bins are 2 days wide from the lower edge shown; last bin is %d+ days.", last_lo)
  if (n_hidden > 0) {
    caption <- paste0(caption, sprintf(" Bins with fewer than %d stays are hidden, so lines break there.", MIN_CELL))
  }

  ggplot(los, aes(x = bin_lo, y = share, color = status, group = status)) +
    geom_line(linewidth = 0.9, na.rm = TRUE) +
    geom_point(size = POINT_SIZE, na.rm = TRUE) +
    scale_color_manual(values = c("Alive at sampling" = COLOR_LOS_ALIVE, "Dead at sampling" = COLOR_LOS_DEAD)) +
    scale_x_continuous(name = "Days in hospital", breaks = x_breaks, labels = x_labels) +
    scale_y_continuous(name = "Share of hospital stays", labels = scales::label_percent(accuracy = 1),
                       limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
    labs(title = "Length of hospital stay", caption = stringr::str_wrap(caption, width = 70)) +
    presentation_theme()
}

# ------------------------------ Figure 3 --------------------------------------
# Completeness curve: median across onset dates of (count reported N days after
# onset / eventual count), national vs provinces.
make_completeness_figure <- function(backfill_raw) {
  required <- c("spatial_scale", "location", "classification", "days_since_onset",
                "reference_count", "median_completeness", "p10_completeness", "p90_completeness")
  if (is.null(backfill_raw) || length(setdiff(required, names(backfill_raw)))) {
    if (!is.null(backfill_raw)) message("  ", basename(BACKFILL_CSV), " is missing columns: ", paste(setdiff(required, names(backfill_raw)), collapse = ", "))
    return(NULL)
  }
  classification <- as.character(BACKFILL_CFG$classifications)[1]
  if (is.na(classification)) classification <- CASE_CLASSIFICATION
  min_cases <- as.integer(BACKFILL_CFG$min_location_cases_for_plot)
  thresholds <- to_num(unlist(BACKFILL_CFG$completeness_thresholds))

  d <- backfill_raw[backfill_raw$classification == classification &
                      backfill_raw$spatial_scale %in% c("national", "province"), , drop = FALSE]
  d$days_since_onset <- to_num(d$days_since_onset)
  d$reference_count <- to_num(d$reference_count)
  d$median_completeness <- to_num(d$median_completeness)
  d$p10_completeness <- to_num(d$p10_completeness)
  d$p90_completeness <- to_num(d$p90_completeness)
  d <- d[!is.na(d$days_since_onset), , drop = FALSE]
  nat <- d[d$spatial_scale == "national", , drop = FALSE]
  if (!nrow(nat)) {
    message("  No national rows for '", classification, "' in ", basename(BACKFILL_CSV))
    return(NULL)
  }

  # Reference cases per province: the largest summed reference count at any lag
  # (at a given lag each onset date is counted once, so this is close to the
  # province's total settled cases). Used for the minimum-cases rule and order.
  prov <- d[d$spatial_scale == "province", , drop = FALSE]
  prov_cases <- prov |>
    dplyr::group_by(location) |>
    dplyr::summarise(ref_cases = max(reference_count, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(ref_cases))
  if (is.null(FIG3_PROVINCES)) {
    prov_cases <- prov_cases[prov_cases$ref_cases >= min_cases, , drop = FALSE]
  } else {
    prov_cases <- prov_cases[normalise_name(prov_cases$location) %in% normalise_name(FIG3_PROVINCES), , drop = FALSE]
  }
  dropped <- setdiff(unique(prov$location), prov_cases$location)
  if (length(dropped)) message("  Figure 3: provinces not shown: ", paste(dropped, collapse = ", "))
  message("  Figure 3: provinces shown: ", if (nrow(prov_cases)) paste0(prov_cases$location, collapse = ", ") else "(none)")

  nat_label <- "National"
  series_levels <- c(nat_label, prov_cases$location)
  d <- rbind(nat, prov[prov$location %in% prov_cases$location, , drop = FALSE])
  d$series <- factor(ifelse(d$spatial_scale == "national", nat_label, d$location), levels = series_levels)
  line_cols <- c(COLOR_NATIONAL, rep_len(PROVINCE_PALETTE, nrow(prov_cases)))
  names(line_cols) <- series_levels
  line_types <- c("solid", rep("dotted", nrow(prov_cases)))
  names(line_types) <- series_levels

  max_days <- max(d$days_since_onset, na.rm = TRUE)
  y_top <- max(105, min(150, 100 * max(d$median_completeness, na.rm = TRUE) + 5))
  thr_txt <- paste0(round(100 * thresholds), "%", collapse = " / ")

  ggplot(d, aes(x = days_since_onset, y = 100 * median_completeness, color = series, linetype = series)) +
    annotate("rect", xmin = 0, xmax = INCOMPLETE_DAYS, ymin = -Inf, ymax = Inf,
             fill = COLOR_INCOMPLETE, alpha = 0.25) +
    geom_hline(yintercept = 100 * thresholds, linetype = "dashed", color = COLOR_MUTED, linewidth = 0.3) +
    # Uncertainty: 10th-90th percentile across onset dates (only onset dates with
    # enough reference cases, per step 6). Drawn first, beneath the lines.
    geom_ribbon(aes(x = days_since_onset, ymin = 100 * p10_completeness, ymax = 100 * p90_completeness,
                    fill = series, group = series),
                inherit.aes = FALSE, alpha = 0.15, color = NA, na.rm = TRUE) +
    # National first so it sits underneath the province lines.
    geom_line(data = d[d$series == nat_label, , drop = FALSE], linewidth = 1.4, na.rm = TRUE) +
    geom_line(data = d[d$series != nat_label, , drop = FALSE], linewidth = 1.2, na.rm = TRUE) +
    scale_color_manual(values = line_cols, aesthetics = c("colour", "fill")) +
    scale_linetype_manual(values = line_types) +
    guides(fill = "none",
           color = guide_legend(nrow = 1, override.aes = list(linewidth = 1.2)),
           linetype = guide_legend(nrow = 1)) +
    scale_x_continuous(name = "Days between symptom onset and report", expand = c(0, 0)) +
    scale_y_continuous(name = paste0("% of eventual ", gsub("_", " ", classification), "s reported"),
                       labels = function(x) paste0(x, "%")) +
    coord_cartesian(xlim = c(0, max_days), ylim = c(0, y_top)) +
    labs(
      title = "How complete is a day's case count, by days since symptom onset?",
      caption = paste0("Line = median across onset dates; ribbon = 10th-90th percentile across onset dates. Compared with the ", format(REFERENCE_DATE, "%d %b %Y"),
                       " export. Shaded: current \"incomplete\" window (", INCOMPLETE_DAYS, " days). Dashed lines at ",
                       thr_txt, ". Above 100% = an earlier export counted more than this one.")
    ) +
    presentation_theme()
}

# Left panel of Figure 3: the national confirmed-case curve (7-day centred
# average by onset date) as it looked in successive past exports, from step 6's
# running file across_exports/status_aggregated_national_by_export.csv. Exports
# are spaced reporting_backfill.snapshot_spacing_days apart back from this run
# (n_snapshots of them), as in step 6's own plot. Each curve drops off before
# its export date (dotted line) and fills in later: that's late reporting, not a
# real decline.
make_trajectory_panel <- function(by_export) {
  classification <- as.character(BACKFILL_CFG$classifications)[1]
  if (is.na(classification)) classification <- CASE_CLASSIFICATION
  required <- c("export_date", "date_of_symptom_onset_imputed", classification)
  if (is.null(by_export) || length(setdiff(required, names(by_export)))) {
    if (!is.null(by_export)) message("  ", basename(NATIONAL_BY_EXPORT_CSV), " is missing columns: ", paste(setdiff(required, names(by_export)), collapse = ", "))
    return(NULL)
  }
  d <- data.frame(
    export_date = parse_iso_date(by_export$export_date),
    onset_date = parse_iso_date(by_export$date_of_symptom_onset_imputed),
    n = to_num(by_export[[classification]])
  )
  # Observed and imputed onset rows are separate in the file; summed below.
  d <- d[!is.na(d$export_date) & !is.na(d$onset_date) & d$export_date <= REFERENCE_DATE, , drop = FALSE]
  if (!nrow(d)) return(NULL)

  onset_start <- as.Date(BACKFILL_CFG$onset_start)
  spacing <- as.integer(BACKFILL_CFG$snapshot_spacing_days)
  n_snapshots <- as.integer(BACKFILL_CFG$n_snapshots)
  export_dates <- sort(unique(d$export_date))
  targets <- REFERENCE_DATE - spacing * (seq_len(n_snapshots) - 1L)
  snap <- unique(as.Date(vapply(targets, function(t) {
    cand <- export_dates[export_dates <= t]
    if (!length(cand)) NA_real_ else as.numeric(max(cand))
  }, numeric(1)), origin = "1970-01-01"))
  # Each needs at least ROLLING_DAYS onset dates for the rolling average.
  snap <- sort(snap[!is.na(snap) & snap >= onset_start + ROLLING_DAYS - 1L])
  if (!length(snap)) {
    message("  Trajectory panel: no past exports far enough back to plot.")
    return(NULL)
  }
  message("  Trajectory panel: exports ", paste(format(snap), collapse = ", "))

  curves <- dplyr::bind_rows(lapply(snap, function(e) {
    sub <- d[d$export_date == e & !is.na(d$n), , drop = FALSE]
    daily <- tapply(sub$n, sub$onset_date, sum)
    grid <- data.frame(onset_date = seq(onset_start, e, by = "day"))
    grid$count <- as.numeric(daily[format(grid$onset_date)])
    grid$count[is.na(grid$count)] <- 0     # no row = none reported by then
    grid$rolling <- as.numeric(stats::filter(grid$count, rep(1 / ROLLING_DAYS, ROLLING_DAYS), sides = 2))
    grid$export_date <- e
    grid
  }))
  export_labels <- format(snap, "Export %d %b")
  curves$export_label <- factor(format(curves$export_date, "Export %d %b"), levels = export_labels)
  cols <- stats::setNames(grDevices::colorRampPalette(EXPORT_PALETTE)(length(snap)), export_labels)
  latest <- export_labels[length(export_labels)]

  ggplot(curves, aes(x = onset_date, y = rolling, color = export_label)) +
    geom_vline(data = dplyr::distinct(curves, export_date, export_label),
               aes(xintercept = export_date, color = export_label),
               linetype = "dotted", linewidth = 0.4, show.legend = FALSE) +
    geom_line(data = curves[curves$export_label != latest, , drop = FALSE], linewidth = 0.9, na.rm = TRUE) +
    geom_line(data = curves[curves$export_label == latest, , drop = FALSE], linewidth = 1.4, na.rm = TRUE) +
    scale_color_manual(values = cols) +
    guides(color = guide_legend(nrow = 2, byrow = TRUE)) +
    date_axis() +
    scale_y_continuous(name = paste0("Confirmed cases per day (", ROLLING_DAYS, "-day average)"),
                       limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
    labs(
      title = "The same epidemic curve, seen in successive exports (national)",
      x = "Date of symptom onset",
      caption = stringr::str_wrap("Each curve drops off before its export date (dotted line) and fills in later; that drop is late reporting, not a real decline.", width = 60)
    ) +
    presentation_theme() + date_axis_theme()
}

# Saves `plot` as <stem>.{png,svg} (background BACKGROUND_COLOR) and
# <stem>_white.{png,svg} (plain white). Works for a single ggplot or a
# patchwork; the white version overrides the background on every panel and on
# the whole figure.
save_figure_versions <- function(plot, stem, width, height) {
  white_bg <- element_rect(fill = "white", color = NA)
  white_plot <- plot & theme(plot.background = white_bg, panel.background = white_bg)
  if (inherits(plot, "patchwork")) {
    white_plot <- white_plot + plot_annotation(theme = theme(plot.background = white_bg))
  }
  versions <- list(
    list(name = stem,                  plot = plot,       bg = BACKGROUND_COLOR),
    list(name = paste0(stem, "_white"), plot = white_plot, bg = "white")
  )
  for (v in versions) {
    png_path <- file.path(OUTPUT_DIR, paste0(v$name, ".png"))
    svg_path <- file.path(OUTPUT_DIR, paste0(v$name, ".svg"))
    ggsave(png_path, plot = v$plot, width = width, height = height, units = "in", dpi = FIG_DPI, bg = v$bg)
    ggsave(svg_path, plot = v$plot, device = "svg", width = width, height = height, units = "in", bg = v$bg)
    message("  Wrote: ", png_path)
    message("  Wrote: ", svg_path)
  }
}

# ------------------------------ Build -----------------------------------------
message("======== Presentation plots: ", basename(EPI_LATEST_DIR), " =========")
message("")
message("A. LOADING DATA")

case_counts <- load_case_counts(LINELIST_IMPUTED_CSV)
deaths      <- load_national_deaths(CUMULATIVE_DEATHS_CSV)
lab_raw     <- read_pipeline_csv(LAB_POSITIVITY_CSV)
age_sex_raw <- read_pipeline_csv(AGE_SEX_CSV)
los_raw     <- read_pipeline_csv(LOS_CSV)

if (!is.null(case_counts)) {
  message("  Confirmed-case counts: ", format(sum(case_counts$n_cases), big.mark = ","), " cases across ",
          length(unique(case_counts$province)), " provinces / ", length(unique(case_counts$health_zone)), " health zones")
}
if (!is.null(deaths)) {
  message("  National cumulative deaths: ", max(deaths$cumulative_deaths), " (to ", format(max(deaths$date)), ")")
}

if (is.null(case_counts) && is.null(deaths) && is.null(lab_raw) && is.null(age_sex_raw) && is.null(los_raw)) {
  stop("None of the inputs for Figure 1 were found under ", EPI_OUTPUTS_DIR,
       ". Run steps 2, 3 and 9 of the epi linelist pipeline for this date first.", call. = FALSE)
}

# Shared x-range for the two row-A time-series panels.
a_dates <- c(if (!is.null(case_counts)) case_counts$date, if (!is.null(deaths)) deaths$date)
a_dates <- as.Date(a_dates, origin = "1970-01-01")
x_limits_a <- if (length(a_dates)) c(min(a_dates), max(a_dates)) else c(EPIDEMIC_START, REFERENCE_DATE)

message("")
message("B. BUILDING PANELS")
p_deaths  <- make_deaths_panel(deaths, x_limits_a)
p_cases   <- make_cases_panel(case_counts, x_limits_a)
p_labs    <- make_labs_panel(lab_raw)
p_pyramid <- make_pyramid_panel(age_sex_raw)
p_los     <- make_los_panel(los_raw)

row_a <- (p_deaths | p_cases) + plot_layout(widths = c(1, 1.7))
row_c <- (p_pyramid | p_los) + plot_layout(widths = c(1, 1))

fig1 <- (row_a / p_labs / row_c) +
  plot_layout(heights = c(1.7, 0.9, 1.0)) +
  plot_annotation(
    caption = paste0("Data to ", format(REFERENCE_DATE, "%d %B %Y"), ". Confirmed cases only."),
    theme = theme(
      plot.caption = element_text(hjust = 0, color = COLOR_MUTED, size = BASE_FONT_SIZE - 1),
      plot.background = element_rect(fill = BACKGROUND_COLOR, color = NA)
    )
  )

message("")
message("C. WRITING FIGURES")
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
save_figure_versions(fig1, "fig1_overview", FIG_WIDTH_IN, FIG_HEIGHT_IN)

message("")
message("D. FIGURE 3: REPORTING COMPLETENESS")
backfill_raw  <- read_pipeline_csv(BACKFILL_CSV)
by_export_raw <- read_pipeline_csv(NATIONAL_BY_EXPORT_CSV)
p_traj <- make_trajectory_panel(by_export_raw)
p_comp <- make_completeness_figure(backfill_raw)

if (is.null(p_traj) && is.null(p_comp)) {
  message("  Skipping Figure 3 (run 6-reporting-backfill.R for this date first).")
} else {
  if (is.null(p_traj)) message("  Figure 3: trajectory panel unavailable; drawing the completeness panel only.")
  if (is.null(p_comp)) message("  Figure 3: completeness panel unavailable; drawing the trajectory panel only.")
  if (!is.null(p_traj) && !is.null(p_comp)) {
    fig3 <- (p_traj | p_comp) +
      plot_layout(widths = c(1, 1.3)) +
      plot_annotation(theme = theme(plot.background = element_rect(fill = BACKGROUND_COLOR, color = NA)))
    fig3_width <- FIG3_WIDTH_IN
  } else {
    fig3 <- if (is.null(p_traj)) p_comp else p_traj
    fig3_width <- FIG3_WIDTH_IN * 0.6
  }
  save_figure_versions(fig3, "fig3_reporting_completeness", fig3_width, FIG3_HEIGHT_IN)
}

# --------------------------------- Cleanup ------------------------------------
presentation_plots_complete <- TRUE
keep_objects <- c(keep_objects, "presentation_plots_complete")
rm(list = setdiff(ls(), keep_objects), envir = .GlobalEnv)
