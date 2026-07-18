# =============================================================================
# R/plots.R
#
# All functions take column names as strings and use tidy-eval (.data[[...]])
# instead of hard-coding a specific study's variable names, so the same code
# works for any pair of anthropometric dimensions.
#
# Styling: rather than each plot picking its own ad-hoc colors and calling
# theme_minimal() bare, every plot here routes through theme_study() and a
# shared discrete palette (study_scale_color()/study_scale_fill()), so the
# whole report looks like one deliberately-designed set of figures instead of
# several different default ggplots. Labels use ggrepel so they spread out
# instead of stacking on top of each other.
# =============================================================================

#' Shared plot theme. A restrained version of theme_minimal(): quieter
#' gridlines, a real title hierarchy, and a bottom legend so multi-panel
#' reports stay compact.
theme_study <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "") +
    ggplot2::theme(
      plot.title      = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.15), margin = ggplot2::margin(b = 4)),
      plot.subtitle   = ggplot2::element_text(color = "grey35", size = ggplot2::rel(0.9), margin = ggplot2::margin(b = 10)),
      plot.caption    = ggplot2::element_text(color = "grey45", size = ggplot2::rel(0.75), hjust = 0),
      axis.title      = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.9)),
      axis.text       = ggplot2::element_text(color = "grey25"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "grey90", linewidth = 0.4),
      legend.position = "bottom",
      legend.title    = ggplot2::element_blank(),
      legend.text     = ggplot2::element_text(size = ggplot2::rel(0.85)),
      strip.text      = ggplot2::element_text(face = "bold")
    )
}

# -----------------------------------------------------------------------
# Shared palette + point styling. Every plot in this file pulls from these
# constants/functions so scatter points look identical everywhere: filled
# circles (shape 21) with a thin white edge and enough transparency that
# overlapping points visibly darken, showing where records cluster instead
# of one point silently hiding behind another.
# -----------------------------------------------------------------------
STUDY_POINT_SHAPE  <- 21
STUDY_POINT_SIZE   <- 3
STUDY_POINT_STROKE <- 0.3
STUDY_POINT_ALPHA  <- 0.55

#' Discrete color/fill scales shared by every multi-group plot. Viridis reads
#' cleanly whether there are 2 groups (sample vs. population) or many
#' (several sexes x several sources), and stays colorblind-safe throughout.
study_scale_color <- function(...) ggplot2::scale_color_viridis_d(option = "viridis", end = 0.85, ...)
study_scale_fill  <- function(...) ggplot2::scale_fill_viridis_d(option = "viridis", end = 0.85, ...)

# Single-series accent color for plots with no grouping variable (e.g.
# bivariate_plot()). Pulled from the same viridis family as
# study_scale_fill()/study_scale_color() so it reads as part of the same
# palette rather than an unrelated one-off color.
STUDY_ACCENT <- "#31688E"

#' Turn a snake_case column name into a readable axis label, e.g.
#' "buttock_knee_length" -> "Buttock Knee Length". Only used as a fallback
#' when a caller doesn't supply an explicit label.
pretty_label <- function(x) {
  tools::toTitleCase(gsub("_", " ", x))
}

#' Simple scatter + regression line + correlation, with optional point labels
#'
#' Replaces the original bivariate_plot() in Plots.R, which was defined but
#' never actually called anywhere in the .Rmd, and which referenced a
#' hard-coded "ID" column that wouldn't exist after janitor::clean_names().
bivariate_plot <- function(df, x, y, id_var = NULL, title = "", subtitle_prefix = "") {
  cor_result <- stats::cor.test(df[[x]], df[[y]], method = "pearson")
  cor_value <- round(unname(cor_result$estimate), 2)
  
  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, level = 0.95,
                         color = "grey40", fill = "grey40", alpha = 0.12, linewidth = 0.9) +
    ggplot2::geom_point(
      shape = STUDY_POINT_SHAPE, size = STUDY_POINT_SIZE, stroke = STUDY_POINT_STROKE,
      fill = STUDY_ACCENT, color = "white", alpha = STUDY_POINT_ALPHA
    ) +
    ggplot2::labs(
      title = title,
      subtitle = paste0(subtitle_prefix, ": r = ", cor_value),
      x = pretty_label(x), y = pretty_label(y)
    ) +
    theme_study()
  
  if (!is.null(id_var) && id_var %in% names(df)) {
    # Plain geom_text (not geom_text_repel) -- ggplotly() silently drops
    # ggrepel layers, so repelled labels never showed up in the interactive
    # version. Plain geom_text converts cleanly; labels may sit closer
    # together than a repelled layout would, but they're visible.
    p <- p + ggplot2::geom_text(
      ggplot2::aes(label = .data[[id_var]]),
      size = 3, color = "grey30", vjust = -0.8
    )
  }
  p
}

#' Sample overlaid on a reference population, with a confidence ellipse
#'
#' Replaces the two near-identical "Bivariate Plot Male/Female" blocks in the
#' original .Rmd.
sample_vs_population_plot <- function(sample, population, x, y, id_var = NULL,
                                      ellipse_level = 0.9, title = "", subtitle = "") {
  combined <- dplyr::bind_rows(population, sample)
  
  p <- ggplot2::ggplot(combined, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
    ggplot2::stat_ellipse(level = ellipse_level, color = "grey40", linewidth = 0.6, linetype = "dashed") +
    ggplot2::geom_point(
      ggplot2::aes(fill = source),
      shape = STUDY_POINT_SHAPE, size = STUDY_POINT_SIZE, stroke = STUDY_POINT_STROKE,
      color = "white", alpha = STUDY_POINT_ALPHA
    ) +
    study_scale_fill() +
    ggplot2::labs(title = title, subtitle = subtitle, x = pretty_label(x), y = pretty_label(y)) +
    theme_study()
  
  if (!is.null(id_var) && id_var %in% names(sample)) {
    # Plain geom_label (not geom_label_repel) -- see note above.
    p <- p + ggplot2::geom_label(
      data = sample,
      ggplot2::aes(label = .data[[id_var]], x = .data[[x]], y = .data[[y]]),
      size = 3, label.size = 0, fill = "white", alpha = 0.9, vjust = -0.5
    )
  }
  p
}

#' Multi-group comparison: population ellipses per group + study overlay as crosses
#'
#' Replaces the final combined plot in the original .Rmd. NOTE: the original
#' filtered ellipse data with `group %in% c("Male", "Female")`, but the groups
#' it actually built were named things like "RCAF Male" / "CAF Female" /
#' "Study Male" — so that filter matched zero rows and no population ellipses
#' were ever drawn in that plot. This version draws one ellipse per
#' population group by default (pass `ellipse_group_levels` to restrict it).
#'
#' The study overlay stays a small "x" marker rather than a semi-transparent
#' circle on purpose: these are the individual measured participants, and the
#' point of this plot is to see exactly where each one sits against the
#' population cloud, not to blend them into it.
#'
#' Population and study points are both mapped through the SAME color/fill/
#' shape aesthetic (`group`) and a single manual scale, rather than the study
#' overlay being a second `inherit.aes = FALSE` layer with a hard-coded
#' color. Previously the study points were *also* included in the shared
#' `combined` data used by the main viridis-colored geom_point layer, so they
#' were drawn twice -- once as a (usually hidden) translucent viridis circle,
#' once as the visible black "x" on top -- and the legend reflected the
#' hidden viridis layer instead of the black "x" that was actually visible.
group_comparison_plot <- function(population_groups, study_groups, x, y, id_var = NULL,
                                  ellipse_level = 0.9, ellipse_group_levels = NULL,
                                  title = "", subtitle = "") {
  combined <- dplyr::bind_rows(population_groups, study_groups)
  
  ellipse_data <- if (!is.null(ellipse_group_levels)) {
    combined %>% dplyr::filter(group %in% ellipse_group_levels)
  } else {
    population_groups
  }
  
  pop_group_names   <- unique(population_groups$group)
  study_group_names <- unique(study_groups$group)
  
  # Viridis palette for population groups; every study/sample group is
  # forced to solid black + an "x" shape, matching what's drawn below --
  # so the legend key always matches the marker actually on the plot.
  palette_colors <- viridis::viridis(length(pop_group_names), option = "viridis", end = 0.85)
  names(palette_colors) <- pop_group_names
  color_values <- c(palette_colors,
                    stats::setNames(rep("grey15", length(study_group_names)), study_group_names))
  shape_values <- c(stats::setNames(rep(STUDY_POINT_SHAPE, length(pop_group_names)), pop_group_names),
                    stats::setNames(rep(4, length(study_group_names)), study_group_names))
  
  p <- ggplot2::ggplot(combined, ggplot2::aes(x = .data[[x]], y = .data[[y]],
                                              color = group, fill = group, shape = group)) +
    ggplot2::stat_ellipse(data = ellipse_data, level = ellipse_level, linewidth = 0.8, alpha = 0.8) +
    ggplot2::geom_point(
      data = population_groups,
      size = STUDY_POINT_SIZE - 0.5, stroke = STUDY_POINT_STROKE, alpha = STUDY_POINT_ALPHA
    ) +
    ggplot2::geom_point(
      data = study_groups,
      size = 3, stroke = 1.1
    ) +
    ggplot2::scale_color_manual(values = color_values) +
    ggplot2::scale_fill_manual(values = color_values) +
    ggplot2::scale_shape_manual(values = shape_values)
  
  # NOTE: point labels (id_var) are intentionally NOT drawn here. ggplotly()
  # has proven unreliable at converting geom_label / geom_text layers that
  # use a separate `data=` argument from the base plot -- they render fine
  # as a static ggplot but silently vanish once converted. Labeling for the
  # interactive version is instead added by the caller (see app.R) as
  # plotly annotations directly on the converted plotly object.
  p + ggplot2::labs(x = pretty_label(x), y = pretty_label(y), title = title, subtitle = subtitle) +
    theme_study(base_size = 12)
}