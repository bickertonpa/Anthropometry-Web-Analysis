# =============================================================================
# R/pca.R
#
# Fits PCA on the reference population, restricted to whatever anthropometric
# columns the sample and population have in common (the same set
# common_anthro_columns() computes for the percentile step), then projects
# the sample into that PC space. Controlled entirely by study_config$pca
# (rotate / nfactors) -- nothing here is study-specific.
# =============================================================================

#' Fit PCA on population data for a set of variables
#'
#' @param population data frame containing at least `vars`
#' @param vars       character vector of column names to include
#' @param nfactors   number of components/factors to retain
#' @param rotate     TRUE to apply a varimax rotation, FALSE for none
run_population_pca <- function(population, vars, nfactors, rotate = TRUE) {
  pop_vars <- population[vars] %>% stats::na.omit()
  scaled   <- scale(pop_vars)
  method   <- if (isTRUE(rotate)) "varimax" else "none"
  
  psych::principal(scaled, nfactors = nfactors, covar = TRUE, rotate = method)
}

#' Tidy loadings from a psych::principal() fit: one row per variable.
#'
#' NOTE: the original script sliced this with
#' `loadings[1:(nrow(loadings)/6), ]`, apparently working around a display
#' quirk -- but psych::principal()$loadings already returns exactly one row
#' per variable, so that slicing silently dropped variables whenever
#' `nfactors` wasn't 6. It isn't reproduced here.
pca_loadings_df <- function(pca_fit) {
  as.data.frame(unclass(pca_fit$loadings))
}

#' Names of the retained components/factors, in order -- e.g. c("RC1","RC2")
#' after a varimax rotation, or c("PC1","PC2") with no rotation.
pca_component_names <- function(pca_fit) {
  colnames(unclass(pca_fit$loadings))
}

#' Eigenvalue, percent of variance, and cumulative percent of variance for
#' each retained component.
#'
#' Pulled from psych::principal()$Vaccounted, which reports these per
#' *retained* (and, if rotate = "varimax", rotated) component -- this is the
#' standard "SS loadings" / "Proportion Var" / "Cumulative Var" breakdown,
#' the same convention used by tools like SPSS. It is not the full eigenvalue
#' spectrum of every original variable (that's pca_fit$values) -- just the
#' components you actually retained via `nfactors`.
pca_variance_table <- function(pca_fit) {
  vac <- pca_fit$Vaccounted
  
  # A single retained component (nfactors = 1) comes back as a plain named
  # vector rather than a matrix, and has no separate "Cumulative Var" row
  # since it's trivially equal to "Proportion Var".
  if (is.null(dim(vac))) {
    return(data.frame(
      component            = pca_component_names(pca_fit),
      eigenvalue            = round(unname(vac["SS loadings"]), 2),
      percent_variance      = round(unname(vac["Proportion Var"]) * 100, 1),
      cumulative_variance    = round(unname(vac["Proportion Var"]) * 100, 1)
    ))
  }
  
  vac <- as.data.frame(unclass(vac))
  cumulative <- if ("Cumulative Var" %in% rownames(vac)) {
    as.numeric(vac["Cumulative Var", ])
  } else {
    cumsum(as.numeric(vac["Proportion Var", ]))
  }
  
  data.frame(
    component           = colnames(vac),
    eigenvalue           = round(as.numeric(vac["SS loadings", ]), 2),
    percent_variance     = round(as.numeric(vac["Proportion Var", ]) * 100, 1),
    cumulative_variance   = round(cumulative * 100, 1),
    row.names = NULL
  )
}

#' Project standardized (z-scored) data onto a PCA fit's factor-score weights
#'
#' Same two-step approach as the original ScaleToPopulation() + ScaleToPC():
#' z-score against the population, then multiply by the factor score weight
#' matrix (psych::principal()$weights, NOT $loadings -- weights are what map
#' standardized variables to estimated component scores).
#'
#' @param z_scores data frame/matrix of z-scores (e.g. from score_against_population())
#' @param weights  factor score weight matrix, e.g. psych::principal(...)$weights
scale_to_pc <- function(z_scores, weights) {
  z_scores <- as.matrix(z_scores)
  z_sorted <- z_scores[, order(colnames(z_scores)), drop = FALSE]
  weights_sorted <- weights[order(rownames(weights)), , drop = FALSE]
  as.data.frame(z_sorted %*% weights_sorted)
}

#' Project a sample into a population-fit PCA space
#'
#' @param sample     sample data frame (rownames used as record ids)
#' @param population population data frame the PCA was fit on
#' @param vars       variables the PCA was fit on
#' @param pca_fit    result of run_population_pca()
#' @param id_var     if supplied, attaches this column (from sample's
#'                    rownames) to the returned scores so plots can label points
project_sample_scores <- function(sample, population, vars, pca_fit, id_var = NULL) {
  z <- score_against_population(sample[vars], population[vars])$z_scores
  scores <- scale_to_pc(z, pca_fit$weights)
  if (!is.null(id_var)) scores[[id_var]] <- rownames(sample)
  scores
}
