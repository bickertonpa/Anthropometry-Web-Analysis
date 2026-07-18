# =============================================================================
# app.R — Anthropometric Accommodation Study (browser-based, shinylive-ready)
#
# Users upload:
#   - one Sample dataset (CSV)
#   - one Population dataset (CSV), with a full per-column filter GUI
#   - optionally a second "overlay" Population dataset, with its own
#     independent filter GUI, for side-by-side comparison
#
# Percentiles, comparison plots, PCA, data loading, and table formatting are
# all wired to the real modules — nothing here is study-specific. Only
# config.R should need edits to point this at a different study.
#
# Expected folder layout:
#   app.R
#   config.R
#   R/
#     filter_module.R   (included below)
#     data_io.R
#     scaling_stats.R
#     tables.R
#     plots.R
#     pca.R
#     pca_plots.R
# =============================================================================

library(shiny)
library(dplyr)
library(readr)
library(janitor)
library(ggplot2)
library(ggrepel)
library(plotly)
library(viridis)   # used by group_comparison_plot() for the population/sample palette
library(MASS)      # transitive dep of ggplot2::stat_ellipse(type = "t"), used in group_comparison_plot()/pca_scores_plot()
library(psych)   # used by run_population_pca(); confirm a WASM build exists at repo.r-wasm.org

source("R/filter_module.R")
source("R/data_io.R")
source("R/scaling_stats.R")
source("R/tables.R")
source("R/plots.R")
source("R/pca.R")
source("R/pca_plots.R")
source("config.R")   # defines study_config

# Not provided by any module — small helper to tag rows with which
# population/sample group they belong to, for the multi-group comparison plot.
add_group_col <- function(df, label) dplyr::mutate(df, group = label)

# Not provided by any module — labels points on a converted plotly object.
# Used instead of ggrepel/geom_text/geom_label layers on the ggplot itself,
# since ggplotly() unreliably converts those (see notes in plots.R /
# pca_plots.R). Alternates the vertical offset between rows as a lightweight
# stand-in for ggrepel's collision avoidance -- not as good as true
# repelling, but keeps adjacent labels from stacking directly on top of
# each other.
add_point_labels <- function(plotly_obj, df, x, y, label_col, yshift = 12) {
  if (is.null(label_col) || !(label_col %in% names(df)) || nrow(df) == 0) return(plotly_obj)
  offsets <- rep(c(yshift, -yshift), length.out = nrow(df))
  plotly::add_annotations(
    plotly_obj,
    x = df[[x]], y = df[[y]], text = as.character(df[[label_col]]),
    showarrow = FALSE, yshift = offsets,
    font = list(size = 10, color = "grey20"),
    bgcolor = "rgba(255,255,255,0.75)"
  )
}

# Not provided by any module — most frequent raw value. For continuous
# anthropometric measurements this is a fairly blunt statistic (it's exact-
# value frequency, not a density-based mode), but it's what "mode" means
# for a plain summary table without pulling in an extra package.
calc_mode <- function(x) {
  x <- stats::na.omit(x)
  if (length(x) == 0) return(NA_real_)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Not provided by any module — Fisher-Pearson skewness (population moments,
# not the bias-corrected sample version). Implemented directly rather than
# adding a dependency (e.g. e1071/moments) just for one statistic, given how
# many otherwise-invisible package gaps have already turned up getting this
# app running under webR.
calc_skewness <- function(x) {
  x <- stats::na.omit(x)
  n <- length(x)
  if (n < 3) return(NA_real_)
  m <- mean(x)
  s <- sqrt(sum((x - m)^2) / n)
  if (s == 0) return(NA_real_)
  (sum((x - m)^3) / n) / s^3
}

# Not provided by any module — one row of summary stats per numeric column.
population_summary_table <- function(df, cols, digits = 2) {
  cols <- intersect(cols, names(df))
  rows <- lapply(cols, function(col) {
    x <- df[[col]]
    data.frame(
      variable = col,
      mean     = mean(x, na.rm = TRUE),
      median   = stats::median(x, na.rm = TRUE),
      mode     = calc_mode(x),
      min      = min(x, na.rm = TRUE),
      max      = max(x, na.rm = TRUE),
      sd       = stats::sd(x, na.rm = TRUE),
      skewness = calc_skewness(x)
    )
  })
  out <- dplyr::bind_rows(rows)
  dplyr::mutate(out, dplyr::across(dplyr::where(is.numeric), ~ round(.x, digits)))
}

# Not provided by any module — 2D density contour with marginal histograms
# on the top/right edges. This is a native plotly::plot_ly() construction,
# not a ggplot -- there's no ggplot2 equivalent of Histogram2dContour, so
# unlike every other plot in this app it's built directly against plotly's
# trace/axis-domain API rather than going through ggplotly(). The axis
# layout (shared "x"/"y" for the main panel at domain [0,0.85], narrow
# "x2"/"y2" for the marginal histograms at domain [0.85,1]) mirrors the
# standard plotly Histogram2dContour subplot recipe.
contour_histogram_plot <- function(df, x, y, title = "") {
  keep <- !is.na(df[[x]]) & !is.na(df[[y]])
  xvals <- df[[x]][keep]
  yvals <- df[[y]][keep]
  
  plotly::plot_ly() %>%
    plotly::add_histogram2dcontour(
      x = xvals, y = yvals, colorscale = "Blues", reversescale = TRUE,
      xaxis = "x", yaxis = "y"
    ) %>%
    plotly::add_markers(
      x = xvals, y = yvals, xaxis = "x", yaxis = "y",
      marker = list(color = "rgba(0,0,0,0.3)", size = 3)
    ) %>%
    plotly::add_histogram(
      y = yvals, xaxis = "x2", marker = list(color = "rgba(0,0,0,1)")
    ) %>%
    plotly::add_histogram(
      x = xvals, yaxis = "y2", marker = list(color = "rgba(0,0,0,1)")
    ) %>%
    plotly::layout(
      title = title,
      xaxis = list(title = pretty_label(x), zeroline = FALSE, domain = c(0, 0.85), showgrid = FALSE),
      yaxis = list(title = pretty_label(y), zeroline = FALSE, domain = c(0, 0.85), showgrid = FALSE),
      xaxis2 = list(zeroline = FALSE, domain = c(0.85, 1), showgrid = FALSE),
      yaxis2 = list(zeroline = FALSE, domain = c(0.85, 1), showgrid = FALSE),
      bargap = 0,
      hovermode = "closest",
      showlegend = FALSE
    )
}

ui <- fluidPage(
  titlePanel("Anthropometric Accommodation Study"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      fileInput("sample_file", "Upload Sample Data (CSV)", accept = ".csv"),
      fileInput("pop1_file", "Upload Population Data (CSV)", accept = ".csv"),
      hr(),
      checkboxInput("add_overlay", "Add second comparison population", value = FALSE),
      conditionalPanel(
        condition = "input.add_overlay == true",
        fileInput("pop2_file", "Upload Overlay Population (CSV)", accept = ".csv")
      )
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        tabPanel("Population 1 Filters", filterSetUI("pop1")),
        tabPanel(
          "Population 2 Filters",
          conditionalPanel(
            condition = "input.add_overlay == true",
            filterSetUI("pop2")
          ),
          conditionalPanel(
            condition = "input.add_overlay == false",
            p(em("Enable 'Add second comparison population' in the sidebar to filter an overlay dataset."))
          )
        ),
        tabPanel(
          "Percentile Tables",
          radioButtons("pct_format", "Cell format",
                       choices = c("Raw number" = "raw", "Raw number + percentile" = "both"),
                       selected = "both", inline = TRUE),
          uiOutput("pct_tables_ui")
        ),
        tabPanel(
          "Population Statistics",
          h4("Summary Statistics"),
          uiOutput("popstat_tables_ui"),
          hr(),
          h4("Histogram"),
          uiOutput("hist_controls"),
          plotlyOutput("hist_plot", height = "500px")
        ),
        tabPanel(
          "Comparison Plot",
          fluidRow(
            column(4, uiOutput("xy_controls")),
            column(8, plotlyOutput("comparison_plot", height = "550px"))
          )
        ),
        tabPanel(
          "Contour Plot",
          uiOutput("contour_controls"),
          uiOutput("contour_plots_ui")
        ),
        tabPanel(
          "PCA",
          uiOutput("pca_vars_control"),
          helpText("PCA is fit on Population 1. If an overlay population is enabled, ",
                   "it is shown as additional context but does not affect the PCA fit."),
          h4("Correlation Matrix"),
          tableOutput("pca_cor_matrix"),
          uiOutput("pca_nfactors_control"),
          uiOutput("pca_rotate_control"),
          uiOutput("pca_axis_control"),
          h4("Factor Loadings"),
          tableOutput("pca_loadings_table"),
          div(style = "max-width: 550px; margin: 0 auto;",
              plotlyOutput("pca_loadings_plot", height = "550px")),
          h4("Eigenvalues"),
          tableOutput("pca_variance_table"),
          uiOutput("pca_id_var_control"),
          uiOutput("pca_accommodation_control"),
          plotlyOutput("pca_scores_plot", height = "1125px")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # --- Raw uploads, loaded via the real config-driven pipeline functions.
  # We override only the file path in a local copy of study_config, so
  # id_var/derived_vars/source labels etc. all come from config.R unchanged.
  sample_data <- reactive({
    req(input$sample_file)
    cfg <- study_config
    cfg$sample_file <- input$sample_file$datapath
    load_sample_data(cfg)
  })
  
  pop1_raw <- reactive({
    req(input$pop1_file)
    cfg <- study_config
    cfg$population_file <- input$pop1_file$datapath
    load_population_data(cfg)
  })
  
  pop2_raw <- reactive({
    req(input$add_overlay, input$pop2_file)
    cfg <- study_config
    cfg$population_file <- input$pop2_file$datapath
    load_population_data(cfg)
  })
  
  # --- Per-population filter GUIs (independent instances of the same module) ---
  pop1_filtered <- filterSetServer("pop1", data = pop1_raw)
  pop2_filtered <- filterSetServer("pop2", data = pop2_raw)
  
  # Convenience: named list of active populations (1 or 2 entries) for
  # anything downstream that needs to loop/overlay across populations.
  active_populations <- reactive({
    req(pop1_filtered())
    pops <- list(Population1 = pop1_filtered())
    if (isTRUE(input$add_overlay) && !is.null(input$pop2_file) && nrow(pop2_filtered()) > 0) {
      pops$Population2 <- pop2_filtered()
    }
    pops
  })
  
  # Columns common to sample + population 1, minus config's excluded
  # (non-anthropometric) columns — drives every variable picker below.
  common_cols <- reactive({
    req(sample_data(), pop1_filtered())
    common_anthro_columns(sample_data(), pop1_filtered(), exclude = study_config$exclude_cols)
  })
  
  # ===========================================================================
  # --- Percentile Tables (scaling_stats.R::score_against_population +
  #     tables.R::percentile_table) — one table per active population ---
  # ===========================================================================
  build_pct_table <- function(pop_df) {
    req(sample_data(), common_cols())
    if (identical(input$pct_format, "raw")) {
      dplyr::select(sample_data(), -dplyr::any_of("source"))
    } else {
      scored <- score_against_population(sample_data(), pop_df, cols = common_cols())
      percentile_table(sample_data(), scored$percentiles, digits = 1)
    }
  }
  
  output$pct_tables_ui <- renderUI({
    req(active_populations())
    tagList(lapply(names(active_populations()), function(pop_name) {
      tagList(h4(pop_name), tableOutput(paste0("pct_table_", pop_name)), hr())
    }))
  })
  
  observe({
    pops <- active_populations()
    req(pops)
    for (pop_name in names(pops)) {
      local({
        nm <- pop_name
        output[[paste0("pct_table_", nm)]] <- renderTable({
          build_pct_table(active_populations()[[nm]])
        }, rownames = FALSE)
      })
    }
  })
  
  # ===========================================================================
  # --- Population Statistics: summary table (one per active population) +
  #     histogram with variable/bin controls ---
  # ===========================================================================
  
  # Numeric columns available in the population data itself -- these
  # describe the population(s), so intentionally not restricted to columns
  # also present in the sample (unlike common_cols()).
  population_numeric_cols <- reactive({
    req(pop1_filtered())
    cols <- names(pop1_filtered())[vapply(pop1_filtered(), is.numeric, logical(1))]
    setdiff(cols, study_config$exclude_cols)
  })
  
  output$popstat_tables_ui <- renderUI({
    req(active_populations())
    tagList(lapply(names(active_populations()), function(pop_name) {
      tagList(h5(pop_name), tableOutput(paste0("popstat_table_", pop_name)), hr())
    }))
  })
  
  observe({
    pops <- active_populations()
    req(pops, population_numeric_cols())
    for (pop_name in names(pops)) {
      local({
        nm <- pop_name
        output[[paste0("popstat_table_", nm)]] <- renderTable({
          population_summary_table(active_populations()[[nm]], population_numeric_cols())
        }, rownames = FALSE)
      })
    }
  })
  
  output$hist_controls <- renderUI({
    req(population_numeric_cols())
    tagList(
      selectInput("hist_var", "Variable", choices = population_numeric_cols()),
      sliderInput("hist_bins", "Number of bins", min = 5, max = 100, value = 30)
    )
  })
  
  output$hist_plot <- renderPlotly({
    req(active_populations(), input$hist_var, input$hist_bins)
    
    hist_data <- Map(add_group_col, active_populations(), names(active_populations())) |>
      dplyr::bind_rows()
    hist_data <- hist_data[!is.na(hist_data[[input$hist_var]]), ]
    
    p <- ggplot2::ggplot(hist_data, ggplot2::aes(x = .data[[input$hist_var]], fill = group)) +
      ggplot2::geom_histogram(position = "identity", alpha = 0.55, bins = input$hist_bins, color = "white") +
      ggplot2::scale_fill_viridis_d(option = "viridis", end = 0.85) +
      ggplot2::labs(x = pretty_label(input$hist_var), y = "Count", fill = NULL,
                    title = paste("Distribution of", pretty_label(input$hist_var))) +
      theme_study()
    
    ggplotly(p)
  })
  
  # ===========================================================================
  # --- Comparison Plot (plots.R::group_comparison_plot) ---
  # ===========================================================================
  output$xy_controls <- renderUI({
    req(common_cols())
    default_pair <- study_config$bivariate_pairs[[1]]
    default_x <- if (!is.null(default_pair) && default_pair$x %in% common_cols()) default_pair$x else common_cols()[1]
    default_y <- if (!is.null(default_pair) && default_pair$y %in% common_cols()) default_pair$y else common_cols()[min(2, length(common_cols()))]
    default_id <- if (study_config$id_var %in% names(sample_data())) study_config$id_var else "(none)"
    
    tagList(
      selectInput("cmp_x", "X variable", choices = common_cols(), selected = default_x),
      selectInput("cmp_y", "Y variable", choices = common_cols(), selected = default_y),
      selectInput("cmp_id_var", "Label points by (optional)",
                  choices = c("(none)", names(sample_data())), selected = default_id),
      sliderInput("cmp_ellipse", "Ellipse level (%)", min = 50, max = 99,
                  value = study_config$accommodation_level)
    )
  })
  
  output$comparison_plot <- renderPlotly({
    req(sample_data(), active_populations(), input$cmp_x, input$cmp_y)
    
    population_groups <- Map(add_group_col, active_populations(), names(active_populations())) |>
      dplyr::bind_rows()
    study_groups <- add_group_col(sample_data(), "Sample")
    
    id_var <- if (identical(input$cmp_id_var, "(none)")) NULL else input$cmp_id_var
    
    p <- group_comparison_plot(
      population_groups, study_groups,
      x = input$cmp_x, y = input$cmp_y, id_var = id_var,
      ellipse_level = input$cmp_ellipse / 100,
      title = "Sample vs. Population Comparison"
    )
    ggplotly(p) %>%
      layout(legend = list(orientation = "h", y = -0.2)) %>%
      add_point_labels(study_groups, input$cmp_x, input$cmp_y, id_var)
  })
  
  # ===========================================================================
  # --- Contour Plot: 2D density contour + marginal histograms, one plot
  #     per active population ---
  # ===========================================================================
  output$contour_controls <- renderUI({
    req(population_numeric_cols())
    default_pair <- study_config$bivariate_pairs[[1]]
    cols <- population_numeric_cols()
    default_x <- if (!is.null(default_pair) && default_pair$x %in% cols) default_pair$x else cols[1]
    default_y <- if (!is.null(default_pair) && default_pair$y %in% cols) default_pair$y else cols[min(2, length(cols))]
    
    tagList(
      selectInput("contour_x", "X variable", choices = cols, selected = default_x),
      selectInput("contour_y", "Y variable", choices = cols, selected = default_y)
    )
  })
  
  output$contour_plots_ui <- renderUI({
    req(active_populations())
    tagList(lapply(names(active_populations()), function(pop_name) {
      tagList(
        h5(pop_name),
        div(style = "max-width: 650px;",
            plotlyOutput(paste0("contour_plot_", pop_name), height = "600px")),
        hr()
      )
    }))
  })
  
  observe({
    pops <- active_populations()
    req(pops, input$contour_x, input$contour_y)
    for (pop_name in names(pops)) {
      local({
        nm <- pop_name
        output[[paste0("contour_plot_", nm)]] <- renderPlotly({
          req(input$contour_x, input$contour_y)
          validate(need(input$contour_x != input$contour_y,
                        "Choose two different variables for X and Y."))
          contour_histogram_plot(active_populations()[[nm]], input$contour_x, input$contour_y,
                                 title = nm)
        })
      })
    }
  })
  
  # ===========================================================================
  # --- PCA (pca.R + pca_plots.R) ---
  # ===========================================================================
  default_pca_id <- reactive({
    req(sample_data())
    if (study_config$id_var %in% names(sample_data())) study_config$id_var else "(none)"
  })
  
  output$pca_vars_control <- renderUI({
    req(common_cols())
    checkboxGroupInput("pca_vars", "Variables to include in PCA",
                       choices = common_cols(), selected = common_cols())
  })
  
  output$pca_nfactors_control <- renderUI({
    numericInput("pca_nfactors", "Number of components",
                 value = study_config$pca$nfactors, min = 1, max = 10)
  })
  
  output$pca_rotate_control <- renderUI({
    checkboxInput("pca_rotate", "Apply varimax rotation", value = study_config$pca$rotate)
  })
  
  output$pca_id_var_control <- renderUI({
    req(sample_data())
    selectInput("pca_id_var", "Label sample points by (optional)",
                choices = c("(none)", names(sample_data())), selected = default_pca_id())
  })
  
  output$pca_accommodation_control <- renderUI({
    sliderInput("pca_accommodation", "Accommodation level (%)", min = 50, max = 99,
                value = study_config$accommodation_level)
  })
  
  # Component axis pickers, shared by the loadings plot and the PC scores
  # plot below -- choices are rebuilt from the current PCA fit's retained
  # components, so selecting e.g. 3 components makes "PC3"/"RC3" available
  # to plot against any other retained component.
  output$pca_axis_control <- renderUI({
    req(pca_fit())
    comps <- pca_component_names(pca_fit())
    if (length(comps) < 2) {
      return(helpText("Select at least 2 components to choose plot axes."))
    }
    tagList(
      selectInput("pca_pc_x", "X-axis component", choices = comps, selected = comps[1]),
      selectInput("pca_pc_y", "Y-axis component", choices = comps,
                  selected = comps[min(2, length(comps))])
    )
  })
  
  pca_fit <- reactive({
    req(pop1_filtered(), input$pca_vars, input$pca_nfactors)
    validate(need(length(input$pca_vars) >= input$pca_nfactors,
                  "Select at least as many variables as components."))
    run_population_pca(pop1_filtered(), vars = input$pca_vars,
                       nfactors = input$pca_nfactors, rotate = input$pca_rotate)
  })
  
  # Correlation/covariance of the variables available for PCA, computed on
  # Population 1 (the same data the PCA is fit on).
  pca_var_data <- reactive({
    req(pop1_filtered(), input$pca_vars)
    validate(need(length(input$pca_vars) >= 2, "Select at least 2 variables."))
    pop1_filtered()[input$pca_vars]
  })
  
  output$pca_cor_matrix <- renderTable({
    req(pca_var_data())
    round(stats::cor(pca_var_data(), use = "pairwise.complete.obs"), 2)
  }, rownames = TRUE)
  
  # Loadings after rotation (varimax, if selected) — one row per variable,
  # one column per retained component (e.g. RC1/RC2 if rotated, PC1/PC2 if not).
  output$pca_loadings_table <- renderTable({
    req(pca_fit())
    round(pca_loadings_df(pca_fit()), 2)
  }, rownames = TRUE)
  
  output$pca_variance_table <- renderTable({
    req(pca_fit())
    pca_variance_table(pca_fit())
  }, rownames = FALSE)
  
  output$pca_loadings_plot <- renderPlotly({
    req(pca_fit(), input$pca_pc_x, input$pca_pc_y)
    validate(need(input$pca_pc_x != input$pca_pc_y, "Choose two different components for X and Y."))
    loadings_df <- pca_loadings_df(pca_fit())
    loadings_df$variable <- rownames(loadings_df)
    
    p <- pca_loadings_plot(loadings_df, pc_x = input$pca_pc_x, pc_y = input$pca_pc_y,
                           title = "Variable Loadings")
    ggplotly(p) %>%
      layout(
        xaxis = list(range = c(-1, 1), scaleanchor = "y", scaleratio = 1),
        yaxis = list(range = c(-1, 1))
      ) %>%
      add_point_labels(loadings_df, input$pca_pc_x, input$pca_pc_y, "variable")
  })
  
  output$pca_scores_plot <- renderPlotly({
    req(pca_fit(), sample_data(), pop1_filtered(), input$pca_vars, input$pca_pc_x, input$pca_pc_y)
    validate(need(input$pca_pc_x != input$pca_pc_y, "Choose two different components for X and Y."))
    
    id_var <- if (identical(input$pca_id_var, "(none)")) NULL else input$pca_id_var
    
    pop_scores <- as.data.frame(pca_fit()$scores)
    # project_sample_scores()'s id_var attaches rownames(sample) regardless
    # of which column name is passed -- that's correct only when id_var is
    # the study's actual ID column. Since this control lets you label by any
    # column, we call it with id_var = NULL and attach the real column
    # ourselves, by row position (project_sample_scores preserves sample's
    # row order throughout).
    study_scores <- project_sample_scores(sample_data(), pop1_filtered(),
                                          vars = input$pca_vars, pca_fit = pca_fit(),
                                          id_var = NULL)
    if (!is.null(id_var)) {
      study_scores[[id_var]] <- sample_data()[[id_var]]
    }
    
    p <- pca_scores_plot(pop_scores, study_scores, pc_x = input$pca_pc_x, pc_y = input$pca_pc_y,
                         ellipse_level = req(input$pca_accommodation) / 100,
                         id_var = id_var, title = "Sample Scores in PC Space")
    ggplotly(p) %>% add_point_labels(study_scores, input$pca_pc_x, input$pca_pc_y, id_var)
  })
}

shinyApp(ui, server)
