# =============================================================================
# R/pca_plots.R
#
# Plots for the PCA section. Reuses theme_study(), STUDY_ACCENT, and the
# STUDY_POINT_* constants from R/plots.R so these look like part of the same
# report rather than a bolted-on analysis.
# =============================================================================

#' Variable loadings on two components, e.g. RC1 vs RC2
#'
#' Loadings plots typically have one point per anthropometric variable (a
#' handful, not hundreds), so unlike the scatter plots in R/plots.R these
#' points are drawn near-opaque -- there's no meaningful density to reveal
#' with transparency here, just a few labeled points to read clearly.
#'
#' NOTE: variable labels are NOT drawn here -- ggplotly() unreliably converts
#' geom_text/geom_label layers, especially once a plot has multiple layers.
#' Labeling for the interactive version is added by the caller (see app.R)
#' as plotly annotations directly on the converted plotly object.
pca_loadings_plot <- function(loadings_df, pc_x, pc_y, title = "", subtitle = "") {
  ggplot2::ggplot(loadings_df, ggplot2::aes(x = .data[[pc_x]], y = .data[[pc_y]])) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dotted", color = "grey50") +
    ggplot2::geom_hline(yintercept = 0, linetype = "dotted", color = "grey50") +
    ggplot2::geom_point(
      shape = STUDY_POINT_SHAPE, size = STUDY_POINT_SIZE, stroke = STUDY_POINT_STROKE,
      fill = STUDY_ACCENT, color = "white", alpha = 0.9
    ) +
    ggplot2::coord_equal(xlim = c(-1, 1), ylim = c(-1, 1)) +
    ggplot2::labs(x = pc_x, y = pc_y, title = title, subtitle = subtitle) +
    theme_study()
}

#' Population PC scores (as a density-revealing point cloud) with the sample
#' overlaid, plus an accommodation ellipse boundary
pca_scores_plot <- function(population_scores, study_scores, pc_x, pc_y,
                            ellipse_level = 0.9, id_var = NULL, title = "", subtitle = "") {
  ellipse_frame <- accommodation_ellipse(ellipse_level * 100)
  
  p <- ggplot2::ggplot() +
    ggplot2::geom_path(
      data = ellipse_frame, ggplot2::aes(x = x, y = y),
      color = "grey40", linetype = "dashed", linewidth = 0.6
    ) +
    ggplot2::geom_point(
      data = population_scores,
      ggplot2::aes(x = .data[[pc_x]], y = .data[[pc_y]]),
      shape = STUDY_POINT_SHAPE, size = STUDY_POINT_SIZE, stroke = STUDY_POINT_STROKE,
      fill = STUDY_ACCENT, color = "white", alpha = STUDY_POINT_ALPHA
    ) +
    ggplot2::geom_point(
      data = study_scores,
      ggplot2::aes(x = .data[[pc_x]], y = .data[[pc_y]]),
      shape = 4, size = 3, stroke = 1.1, color = "grey15"
    ) +
    #ggplot2::coord_equal(xlim = c(-3, 3), ylim = c(-3, 3)) +
    ggplot2::labs(x = pc_x, y = pc_y, title = title, subtitle = subtitle) +
    theme_study()
  
  # NOTE: point labels (id_var) are NOT drawn here -- see note in
  # pca_loadings_plot(). Labeling for the interactive version is added by
  # the caller (see app.R) as plotly annotations.
  p
}