# =============================================================================
# R/data_io.R
#
# Generic data loading / preparation utilities. Nothing in this file should
# ever need to change between studies — study-specific behaviour lives in
# config.R and is passed in as `cfg`.
# =============================================================================

#' Load and prepare the study sample data
load_sample_data <- function(cfg) {
  df <- readr::read_csv(cfg$sample_file, show_col_types = FALSE) %>%
    as.data.frame() %>%
    janitor::clean_names()

  rownames(df) <- df[[cfg$id_var]]
  df$source <- cfg$study_name
  if (cfg$id_var %in% names(df)) {
    df[[cfg$id_var]] <- as.character(df[[cfg$id_var]])
  }

  apply_derived_vars(df, cfg$derived_vars)
}

#' Load and prepare the reference population data
load_population_data <- function(cfg) {
  df <- readr::read_csv(cfg$population_file, show_col_types = FALSE) %>%
    janitor::clean_names()

  df$source <- cfg$population_name
  if (cfg$id_var %in% names(df)) {
    df[[cfg$id_var]] <- as.character(df[[cfg$id_var]])
  }

  apply_derived_vars(df, cfg$derived_vars)
}

#' Apply a named list of `function(df) -> vector` derived-variable definitions
#'
#' If a derived variable's source columns aren't present in this particular
#' dataset (e.g. a new sample file doesn't have Weight/Stature, so a `bmi`
#' derived var can't be computed), that variable is skipped with a warning
#' rather than crashing the whole pipeline. It will then simply be absent
#' from that data frame, and common_anthro_columns() will correctly leave it
#' out of any sample-vs-population comparison.
apply_derived_vars <- function(df, derived_vars) {
  for (nm in names(derived_vars)) {
    result <- tryCatch(derived_vars[[nm]](df), error = function(e) e)

    if (inherits(result, "error")) {
      warning(sprintf("Skipping derived variable '%s': %s", nm, conditionMessage(result)), call. = FALSE)
      next
    }
    if (length(result) != nrow(df)) {
      warning(sprintf(
        "Skipping derived variable '%s': got %d value(s) for %d row(s). This usually means one of its source columns (e.g. weight/stature) isn't present in this dataset.",
        nm, length(result), nrow(df)
      ), call. = FALSE)
      next
    }
    df[[nm]] <- result
  }
  df
}

#' Apply the config's per-group population filter (if any) for one group level
filter_population <- function(pop, cfg, level) {
  f <- cfg$population_filters[[as.character(level)]]
  if (is.null(f) || isTRUE(f)) return(pop)
  dplyr::filter(pop, !!f)
}

#' Anthropometric columns shared by sample & population, minus excluded columns
common_anthro_columns <- function(sample, population, exclude = character()) {
  cols <- intersect(names(sample), names(population))
  sort(setdiff(cols, exclude))
}

#' Write a data frame to the configured output directory as CSV
write_study_csv <- function(df, name, cfg) {
  dir.create(cfg$output_dir, showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(df, file.path(cfg$output_dir, paste0(name, ".csv")))
  invisible(df)
}
