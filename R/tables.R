# =============================================================================
# R/tables.R
# =============================================================================

#' Combine raw sample values with their population percentiles into one
#' display table, e.g. "644 (72.3%)"
#'
#' @param sample_data  data frame of raw sample values (with id/sex etc. kept)
#' @param percentiles  data frame of percentiles (0-1), same rows/cols as the
#'                       anthropometric columns in sample_data
#' @param digits       decimal places to round the percentile to
percentile_table <- function(sample_data, percentiles, digits = 1) {
  common_cols <- intersect(names(sample_data), names(percentiles))

  sample_data %>%
    dplyr::mutate(dplyr::across(
      dplyr::all_of(common_cols),
      ~ paste0(.x, " (", round(percentiles[[dplyr::cur_column()]] * 100, digits), "%)"),
      .names = "{.col} (%)"
    )) %>%
    dplyr::select(-dplyr::all_of(common_cols))
}
