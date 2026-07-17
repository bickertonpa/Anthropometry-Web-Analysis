# =============================================================================
# R/scaling_stats.R
#
# Replaces three overlapping functions from the original AccomodationFunctions.R
# (ScaleToPopulation, PercentileSample, scale_sample_based_on_population), which
# all did the same job with hand-written O(rows x cols) for-loops. This is one
# vectorized function that returns everything the report needs.
# =============================================================================

#' Z-score and percentile a sample against a reference population
#'
#' @param sample     data frame of sample records (rows = participants)
#' @param population data frame of reference population records
#' @param cols       columns to score; defaults to the intersection of names
#'                    in `sample` and `population`
#' @return list(z_scores, percentiles, population_mean, population_sd)
score_against_population <- function(sample, population, cols = NULL) {
  sample <- as.data.frame(sample)
  population <- as.data.frame(population)

  if (is.null(cols)) cols <- intersect(names(sample), names(population))
  cols <- sort(cols)
  if (length(cols) == 0) stop("No matching columns between sample and population.")

  pop_cols <- population[cols]
  mu  <- vapply(pop_cols, mean, numeric(1), na.rm = TRUE)
  sdv <- vapply(pop_cols, stats::sd, numeric(1), na.rm = TRUE)

  samp_mat <- as.matrix(sample[cols])
  z <- sweep(sweep(samp_mat, 2, mu, "-"), 2, sdv, "/")
  pct <- stats::pnorm(z)

  z <- as.data.frame(z)
  pct <- as.data.frame(pct)
  rownames(z) <- rownames(sample)
  rownames(pct) <- rownames(sample)

  list(z_scores = z, percentiles = pct, population_mean = mu, population_sd = sdv)
}

#' Coordinates of an accommodation (chi-squared) ellipse for a given % level
#'
#' Same formula as the original AccommodationEllipse(), kept unchanged
#' (per the DRDC-T PCA notes) but tidied up and documented.
#'
#' @param accommodation_level percent, e.g. 90
accommodation_ellipse <- function(accommodation_level, n_points = 300) {
  a <- sqrt(stats::qchisq(accommodation_level / 100, df = 2))
  theta <- seq(0, 2 * pi, length.out = n_points)
  data.frame(x = a * cos(theta), y = a * sin(theta))
}
