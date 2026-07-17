# =============================================================================
# filter_module.R
#
# Reusable Shiny module that auto-generates a filter control for every column
# in a data frame, and returns a reactive filtered version of that data.
#
# One filter row per column:
#   - Numeric columns get:  Equal to / Not equal to / Greater than /
#                            Greater or equal / Less than / Less or equal / Between
#   - Character/factor cols get: Equal to / Not equal to / Contains / Is in list
#
# Because this is a module, you can instantiate it more than once on the same
# page (e.g. "pop1", "pop2") without input-id collisions.
#
# Usage:
#   ui:     filterSetUI("pop1")
#   server: pop1_filtered <- filterSetServer("pop1", data = reactive(pop1_raw()))
#
#   pop1_filtered() returns the filtered data.frame, recomputed whenever the
#   user clicks "Apply Filters" or the upstream data() changes.
# =============================================================================

filter_ops_numeric <- c(
  "Equal to"        = "eq",
  "Not equal to"     = "neq",
  "Greater than"     = "gt",
  "Greater or equal" = "gte",
  "Less than"        = "lt",
  "Less or equal"    = "lte",
  "Between"          = "between"
)

filter_ops_character <- c(
  "Equal to"     = "eq",
  "Not equal to" = "neq",
  "Contains"     = "contains",
  "Is in list"   = "in"
)

filterSetUI <- function(id) {
  ns <- NS(id)
  
  # Buttons + live row count sit together in one bar, reused at top and bottom.
  button_bar <- function(apply_id, reset_id) {
    div(
      style = "display:flex; align-items:center; gap:10px; margin: 10px 0;",
      actionButton(ns(apply_id), "Apply Filters", class = "btn-primary"),
      actionButton(ns(reset_id), "Reset Filters"),
      span(style = "font-weight:bold; margin-left:15px;",
           textOutput(ns("row_count"), inline = TRUE))
    )
  }
  
  tagList(
    button_bar("apply_top", "reset_top"),
    fluidRow(
      column(3, tags$b("Column")),
      column(3, tags$b("Filter")),
      column(6, tags$b("Value"))
    ),
    uiOutput(ns("filter_controls")),
    button_bar("apply_bottom", "reset_bottom")
  )
}

filterSetServer <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # --- Build one filter row per column, driven entirely by the uploaded data ---
    output$filter_controls <- renderUI({
      df <- data()
      req(df)
      
      rows <- lapply(names(df), function(col) {
        col_id <- make.names(col)
        is_num <- is.numeric(df[[col]])
        ops <- if (is_num) filter_ops_numeric else filter_ops_character
        
        op_input <- selectInput(
          ns(paste0("op_", col_id)), label = NULL,
          choices = c("(no filter)" = "none", ops), selected = "none"
        )
        
        value_input <- if (is_num) {
          tagList(
            div(style = "display:inline-block; width:48%;",
                numericInput(ns(paste0("val1_", col_id)), label = NULL, value = NA)),
            div(style = "display:inline-block; width:48%;",
                numericInput(ns(paste0("val2_", col_id)), label = NULL, value = NA) |>
                  htmltools::tagAppendAttributes(placeholder = "2nd value (Between)", .cssSelector = "input"))
          )
        } else {
          textInput(ns(paste0("val1_", col_id)), label = NULL,
                    placeholder = "value, or comma-separated list for 'Is in list'")
        }
        
        fluidRow(
          column(3, col),
          column(3, op_input),
          column(6, value_input)
        )
      })
      
      do.call(tagList, rows)
    })
    
    # --- Apply all active filters when either "Apply Filters" button is
    #     clicked (top or bottom) or data changes ---
    apply_clicks <- reactive({ input$apply_top + input$apply_bottom })
    
    filtered <- eventReactive(list(apply_clicks(), data()), {
      df <- data()
      req(df)
      
      for (col in names(df)) {
        col_id <- make.names(col)
        op <- input[[paste0("op_", col_id)]]
        if (is.null(op) || op == "none") next
        
        val1 <- input[[paste0("val1_", col_id)]]
        val2 <- input[[paste0("val2_", col_id)]]
        is_num <- is.numeric(df[[col]])
        if (is.null(val1) || (is.character(val1) && val1 == "")) next
        if (is_num && is.na(val1)) next
        
        df <- switch(op,
                     eq       = df[df[[col]] == (if (is_num) as.numeric(val1) else val1), , drop = FALSE],
                     neq      = df[df[[col]] != (if (is_num) as.numeric(val1) else val1), , drop = FALSE],
                     gt       = df[df[[col]] >  as.numeric(val1), , drop = FALSE],
                     gte      = df[df[[col]] >= as.numeric(val1), , drop = FALSE],
                     lt       = df[df[[col]] <  as.numeric(val1), , drop = FALSE],
                     lte      = df[df[[col]] <= as.numeric(val1), , drop = FALSE],
                     between  = if (!is.na(val2)) {
                       df[df[[col]] >= as.numeric(val1) & df[[col]] <= as.numeric(val2), , drop = FALSE]
                     } else df,
                     contains = df[grepl(val1, df[[col]], ignore.case = TRUE, fixed = TRUE), , drop = FALSE],
                     `in`     = df[df[[col]] %in% trimws(strsplit(val1, ",")[[1]]), , drop = FALSE],
                     df
        )
      }
      df
    }, ignoreNULL = FALSE)
    
    output$row_count <- renderText({
      req(data())
      paste(nrow(filtered()), "of", nrow(data()), "rows after filtering")
    })
    
    # --- Reset from either button (top or bottom) ---
    reset_clicks <- reactive({ input$reset_top + input$reset_bottom })
    
    observeEvent(reset_clicks(), {
      df <- data(); req(df)
      for (col in names(df)) {
        updateSelectInput(session, paste0("op_", make.names(col)), selected = "none")
      }
    }, ignoreInit = TRUE)
    
    filtered
  })
}