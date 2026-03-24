# app.R - Pay Band Explorer (Shiny App)
# Two-step wizard: 1. Upload & Map Fields, 2. Analyse
# Interactive pay band visualization with editable employee data

library(shiny)
library(shinydashboard)
library(shinyjs)
library(dplyr)
library(plotly)
library(DT)
library(crosstalk)
library(writexl)

source("R/data_loading.R")

# Field definitions for mapping
required_fields <- list(
  emp_id        = list(label = "Employee ID",    pattern = "^(id|emp|employee)"),
  job_title     = list(label = "Job Title",      pattern = "(title|titel|job.*title)"),
  pay           = list(label = "Base Pay",       pattern = "(base.*pay|^pay|^sal|^lon)"),
  range_min     = list(label = "Range Min",      pattern = "(range.*min|band.*min|min.*range|min.*band)"),
  range_mid     = list(label = "Range Mid",      pattern = "(range.*mid|band.*mid|mid.*range|mid.*band|midpoint)"),
  range_max     = list(label = "Range Max",      pattern = "(range.*max|band.*max|max.*range|max.*band)"),
  career_stream = list(label = "Career Stream",  pattern = "(stream|career|family|track|category)"),
  level         = list(label = "Level",          pattern = "(level|grade|band)"),
  fte           = list(label = "FTE",            pattern = "^fte"),
  job_family    = list(label = "Job Family",     pattern = "(job.*fam|family)"),
  ind_level     = list(label = "Indicated Level", pattern = "(ind.*level|indicated)"),
  review        = list(label = "Review",         pattern = "^review")
)

auto_match <- function(cols) {
  result <- list()
  cols_lower <- tolower(cols)
  for (field in names(required_fields)) {
    match_idx <- grep(required_fields[[field]]$pattern, cols_lower)
    result[[field]] <- if (length(match_idx) > 0) cols[match_idx[1]] else ""
  }
  result
}

# UI
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Pay Band Explorer"),
  dashboardSidebar(disable = TRUE),
  dashboardBody(
    useShinyjs(),
    tags$head(
      tags$link(href = "https://fonts.googleapis.com/css2?family=Sora:wght@300;400;600;700&family=Open+Sans:wght@400;500;600;700&display=swap", rel = "stylesheet"),
      tags$style(HTML("
        body, .content-wrapper, .box-body, .form-control, .selectize-input, .selectize-dropdown {
          font-family: 'Open Sans', sans-serif;
          color: #333;
        }
        .content-wrapper { background-color: #f7f8fa; }
        .main-header .logo, .main-header .navbar {
          font-family: 'Sora', sans-serif;
        }
        h1, h2, h3, h4, h5, .box-title, .section-title {
          font-family: 'Sora', sans-serif;
        }
        .section-title {
          font-size: 16px; font-weight: 600; color: #333; margin-bottom: 4px;
        }
        .section-subtitle {
          font-size: 12px; font-weight: 400; color: #888; margin-bottom: 16px;
        }
        .step-indicator { display: flex; gap: 12px; margin-bottom: 24px; }
        .step-badge {
          padding: 6px 16px; border-radius: 20px; font-size: 13px; font-weight: 600;
          font-family: 'Sora', sans-serif;
          background: #e9ecef; color: #666;
        }
        .step-badge.active { background: #3c8dbc; color: #fff; }
        .step-badge.done { background: #e6f4ea; color: #1e7e34; }
        .data-preview {
          max-height: 280px; overflow-y: auto; margin-top: 12px;
          border: 1px solid #e0e0e0; border-radius: 8px;
        }
        .data-preview table { margin-bottom: 0; font-size: 12px; }
        .data-preview table th {
          font-family: 'Sora', sans-serif;
          font-size: 11px;
          font-weight: 600;
          color: #555;
        }
        .mapping-row .form-group {
          margin-bottom: 8px;
        }
        .mapping-row label {
          font-size: 11px;
          margin-bottom: 2px;
        }
        .mapping-row .selectize-input {
          min-height: 30px;
          padding: 4px 8px;
          font-size: 12px;
        }
        .upload-area {
          padding: 12px 0;
        }
        .upload-area .btn-file, .upload-area .form-control {
          font-size: 12px;
        }
        .filter-row .form-group {
          margin-bottom: 8px;
        }
        .filter-row label {
          font-size: 11px;
          margin-bottom: 2px;
        }
        .filter-row .selectize-input {
          min-height: 30px;
          padding: 4px 8px;
          font-size: 12px;
        }
        .btn-primary {
          background-color: #3c8dbc; border-color: #3c8dbc; color: #fff;
        }
        .btn-primary:hover { background-color: #337ab7; border-color: #337ab7; color: #fff; }
        .btn-default { color: #555; }
        .btn-success {
          background-color: #1e7e34; border-color: #1e7e34; color: #fff;
        }
        .btn-success:hover { background-color: #176a2b; border-color: #176a2b; color: #fff; }
        table.dataTable thead th {
          font-family: 'Sora', sans-serif;
          font-size: 12px;
          font-weight: 600;
          color: #555;
          border-bottom: 2px solid #e0e0e0;
        }
        table.dataTable tbody td {
          font-size: 13px;
        }
      "))
    ),

    fluidRow(
      column(10, offset = 1,
        div(class = "step-indicator",
          div(id = "badge_1", class = "step-badge active", "1. Upload & Map"),
          div(id = "badge_2", class = "step-badge", "2. Analyse")
        ),

        div(id = "step_1",
          box(title = NULL, width = 12,
            div(class = "section-title", "Upload data"),
            div(class = "section-subtitle", "Choose a CSV or Excel file to get started"),
            div(class = "upload-area",
              fileInput("data_file", NULL,
                        accept = c(".csv", ".xlsx", ".xls"), width = "400px")
            ),
            uiOutput("field_mapping_ui"),
            uiOutput("preview_ui"),
            br(),
            actionButton("btn_next", "Next", class = "btn-primary", style = "float: right;")
          )
        ),

        hidden(div(id = "step_2",
          box(title = NULL, width = 12,
            uiOutput("filter_ui"),
            div(class = "section-title", "Pay bands"),
            div(class = "section-subtitle", "Employees plotted against pay band ranges by level"),
            plotlyOutput("band_plot", height = "500px"),
            tags$hr(),
            div(class = "section-title", "Employee data"),
            div(class = "section-subtitle", "Double-click level or job title to edit"),
            DT::dataTableOutput("band_table"),
            br(),
            div(style = "display: flex; justify-content: space-between; align-items: center;",
              actionButton("btn_back", "Back", class = "btn-default"),
              downloadButton("btn_export", "Export to Excel", class = "btn-success")
            )
          )
        ))
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  rv <- reactiveValues(raw_data = NULL, edits = data.frame(
    id = character(), field = character(),
    old_value = character(), new_value = character(),
    stringsAsFactors = FALSE
  ))

  observeEvent(input$btn_next, {
    hide("step_1")
    show("step_2")
    removeClass("badge_1", "active")
    addClass("badge_1", "done")
    addClass("badge_2", "active")
  })

  observeEvent(input$btn_back, {
    hide("step_2")
    show("step_1")
    removeClass("badge_2", "active")
    removeClass("badge_1", "done")
    addClass("badge_1", "active")
  })

  observeEvent(input$data_file, {
    req(input$data_file)
    rv$raw_data <- load_data(input$data_file$datapath)
  })

  output$field_mapping_ui <- renderUI({
    req(rv$raw_data)
    cols <- names(rv$raw_data)
    guesses <- auto_match(cols)
    choices <- c("(none)" = "", setNames(cols, cols))

    tagList(
      tags$hr(style = "border-color: #e0e0e0;"),
      div(class = "section-title", "Map fields"),
      div(class = "section-subtitle", "Match your columns to the required fields"),
      div(class = "mapping-row",
        fluidRow(
          lapply(names(required_fields), function(field) {
            column(3, selectInput(
              paste0("map_", field),
              required_fields[[field]]$label,
              choices = choices,
              selected = guesses[[field]],
              width = "100%"
            ))
          })
        )
      )
    )
  })

  output$preview_ui <- renderUI({
    req(rv$raw_data)
    tagList(
      tags$hr(style = "border-color: #e0e0e0;"),
      div(class = "section-title", "Data preview"),
      div(class = "section-subtitle", paste0(nrow(rv$raw_data), " rows, ", ncol(rv$raw_data), " columns")),
      div(class = "data-preview", tableOutput("data_preview"))
    )
  })

  output$data_preview <- renderTable({
    req(rv$raw_data)
    head(rv$raw_data, 5)
  }, striped = TRUE, bordered = TRUE, spacing = "s", width = "100%")

  # ---- Build base plot_df from raw data (fires once on upload/remap) ----
  observeEvent({
    rv$raw_data
    input$map_pay
    input$map_level
    input$map_fte
    input$map_emp_id
    input$map_job_title
    input$map_range_min
    input$map_range_mid
    input$map_range_max
    input$map_career_stream
    input$map_job_family
    input$map_ind_level
    input$map_review
  }, {
    req(rv$raw_data, input$map_emp_id, input$map_job_title, input$map_pay,
        input$map_level, input$map_fte, input$map_range_min,
        input$map_range_mid, input$map_range_max, input$map_career_stream)

    df <- rv$raw_data
    pay_raw <- as.numeric(df[[input$map_pay]])
    fte_val <- as.numeric(df[[input$map_fte]])
    fte_val[fte_val == 0 | is.na(fte_val)] <- NA

    plot_df <- data.frame(
      id        = as.character(df[[input$map_emp_id]]),
      title     = df[[input$map_job_title]],
      adj_pay   = pay_raw / fte_val,
      ind_level = if (!is.null(input$map_ind_level) && input$map_ind_level != "") as.character(df[[input$map_ind_level]]) else "",
      stream    = df[[input$map_career_stream]],
      family    = if (!is.null(input$map_job_family) && input$map_job_family != "") df[[input$map_job_family]] else "",
      level     = as.character(df[[input$map_level]]),
      review    = if (!is.null(input$map_review) && input$map_review != "") as.character(df[[input$map_review]]) else "",
      range_min = as.numeric(df[[input$map_range_min]]),
      range_mid = as.numeric(df[[input$map_range_mid]]),
      range_max = as.numeric(df[[input$map_range_max]]),
      stringsAsFactors = FALSE
    )
    plot_df <- plot_df[!is.na(plot_df$adj_pay), ]
    rv$plot_df <- plot_df
    rv$edits <- data.frame(id = character(), field = character(),
                           old_value = character(), new_value = character(),
                           stringsAsFactors = FALSE)

    # Store original bands (fixed, not affected by level edits)
    bands <- plot_df[!duplicated(plot_df$level),
                     c("level", "range_min", "range_mid", "range_max")]
    bands <- bands[order(as.numeric(bands$level)), ]
    rv$bands <- bands
  })

  # ---- Display data: y_pos + shapes (recomputed when rv$plot_df changes, including edits) ----
  display_data <- reactive({
    req(rv$plot_df, nrow(rv$plot_df) > 0, rv$bands)
    df <- rv$plot_df

    # Levels from original bands (stable axis even if edits create empty levels)
    bands <- rv$bands
    lvls <- sort(as.numeric(bands$level))
    fmtk <- function(x) paste0(round(x / 1000), "k")
    bands_sorted <- bands[order(as.numeric(bands$level)), ]
    lvl_labels <- paste0("<b>L", lvls, "</b><br>",
                         fmtk(bands_sorted$range_min), "-",
                         fmtk(bands_sorted$range_max))
    set.seed(42)
    df$y_pos <- match(as.numeric(df$level), lvls) +
      runif(nrow(df), -0.3, 0.3)

    # Build edited indicator per row
    edits <- rv$edits
    df$edited <- sapply(df$id, function(eid) {
      fields <- edits$field[edits$id == eid]
      if (length(fields) == 0) "" else paste(fields, collapse = ", ")
    })

    bands$t1 <- bands$range_min + (bands$range_max - bands$range_min) / 3
    bands$t2 <- bands$range_min + 2 * (bands$range_max - bands$range_min) / 3

    shapes <- list()
    for (i in seq_along(lvls)) {
      b <- bands[i, ]
      y0 <- i - 0.45
      y1 <- i + 0.45
      shapes[[length(shapes) + 1]] <- list(
        type = "rect", xref = "x", yref = "y",
        x0 = b$range_min, x1 = b$range_max, y0 = y0, y1 = y1,
        fillcolor = "rgba(173, 206, 234, 0.3)",
        line = list(color = "rgba(150,180,210,0.5)", width = 1),
        layer = "below"
      )
      shapes[[length(shapes) + 1]] <- list(
        type = "rect", xref = "x", yref = "y",
        x0 = b$t1, x1 = b$t2, y0 = y0, y1 = y1,
        fillcolor = "rgba(173, 206, 234, 0.5)",
        line = list(width = 0),
        layer = "below"
      )
      shapes[[length(shapes) + 1]] <- list(
        type = "line", xref = "x", yref = "y",
        x0 = b$range_mid, x1 = b$range_mid, y0 = y0, y1 = y1,
        line = list(color = "rgba(0,0,0,0.4)", width = 1, dash = "dash"),
        layer = "below"
      )
    }

    list(plot_df = df, shapes = shapes, lvls = lvls, lvl_labels = lvl_labels)
  })

  # ---- Handle cell edits from DT (title and level) ----
  observeEvent(input$band_table_cell_edit, {
    info <- input$band_table_cell_edit
    fdf <- filtered_df()
    emp_id <- fdf$id[info$row]
    col_name <- names(fdf)[info$col + 1]
    new_value <- as.character(info$value)

    df <- rv$plot_df
    match_row <- which(df$id == emp_id)
    if (length(match_row) > 0 && col_name %in% c("title", "level", "ind_level")) {
      old_value <- df[[col_name]][match_row]
      # Only log first edit per id+field (preserves true original)
      already <- rv$edits$id == emp_id & rv$edits$field == col_name
      if (!any(already)) {
        rv$edits <- rbind(rv$edits, data.frame(
          id = emp_id, field = col_name,
          old_value = old_value, new_value = new_value,
          stringsAsFactors = FALSE
        ))
      } else {
        rv$edits$new_value[already] <- new_value
      }
      df[[col_name]][match_row] <- new_value
      rv$plot_df <- df
    }
  })

  # ---- Filter UI (regular Shiny selectize inputs) ----
  output$filter_ui <- renderUI({
    dd <- display_data()
    req(dd)
    df <- dd$plot_df
    tagList(
      div(class = "section-title", "Filters"),
      div(class = "filter-row",
      fluidRow(
        column(2, selectizeInput("filter_title", "Job title",
                                 choices = c("All" = "", sort(unique(df$title))),
                                 multiple = TRUE)),
        column(2, selectizeInput("filter_id", "Employee ID",
                                 choices = c("All" = "", sort(unique(df$id))),
                                 multiple = TRUE)),
        column(2, selectizeInput("filter_level", "Level",
                                 choices = c("All" = "", sort(unique(df$level))),
                                 multiple = TRUE)),
        column(2, selectizeInput("filter_stream", "Career stream",
                                 choices = c("All" = "", sort(unique(df$stream))),
                                 multiple = TRUE)),
        column(2, selectizeInput("filter_ind_level", "Indicated level",
                                 choices = c("All" = "", sort(unique(df$ind_level[df$ind_level != ""]))),
                                 multiple = TRUE)),
        column(2, selectizeInput("filter_review", "Review",
                                 choices = c("All" = "", sort(unique(df$review[df$review != ""]))),
                                 multiple = TRUE))
      )
    ))
  })

  # ---- Filtered data ----
  filtered_df <- reactive({
    dd <- display_data()
    req(dd)
    df <- dd$plot_df

    if (!is.null(input$filter_title) && length(input$filter_title) > 0)
      df <- df[df$title %in% input$filter_title, ]
    if (!is.null(input$filter_id) && length(input$filter_id) > 0)
      df <- df[df$id %in% input$filter_id, ]
    if (!is.null(input$filter_level) && length(input$filter_level) > 0)
      df <- df[df$level %in% input$filter_level, ]
    if (!is.null(input$filter_stream) && length(input$filter_stream) > 0)
      df <- df[df$stream %in% input$filter_stream, ]
    if (!is.null(input$filter_ind_level) && length(input$filter_ind_level) > 0)
      df <- df[df$ind_level %in% input$filter_ind_level, ]
    if (!is.null(input$filter_review) && length(input$filter_review) > 0)
      df <- df[df$review %in% input$filter_review, ]

    df
  })

  # ---- SharedData for plot-table crosstalk (lasso select) ----
  shared <- reactive({
    df <- filtered_df()
    req(nrow(df) > 0)
    SharedData$new(df, group = "mapper")
  })

  # ---- Plotly band chart ----
  output$band_plot <- renderPlotly({
    sd <- shared()
    dd <- display_data()
    req(dd)

    p <- plot_ly(sd, x = ~adj_pay, y = ~y_pos, type = "scatter", mode = "markers",
      color = ~stream,
      text = ~paste0(title, "<br>", stream, "<br>Pay: ",
                     formatC(round(adj_pay), format = "d", big.mark = ",")),
      hoverinfo = "text",
      marker = list(size = 8, opacity = 0.85)
    )
    p <- plotly::layout(p,
      shapes = dd$shapes,
      xaxis = list(title = "FTE Adjusted Pay", tickformat = ",", zeroline = FALSE),
      yaxis = list(title = "", tickvals = seq_along(dd$lvls), ticktext = dd$lvl_labels,
                   zeroline = FALSE, autorange = "reversed"),
      legend = list(orientation = "h", x = 1, xanchor = "right", y = -0.15, yanchor = "top"),
      margin = list(l = 70, r = 20, t = 20, b = 80),
      dragmode = "select"
    )
    highlight(p, on = "plotly_selected", off = "plotly_deselect",
              opacityDim = 0.3, selected = attrs_selected(opacity = 1))
  })

  # ---- DT table (client-side for crosstalk lasso select) ----
  output$band_table <- DT::renderDataTable({
    sd <- shared()
    col_names <- names(filtered_df())
    hide_cols <- which(col_names %in% c("range_min", "range_mid", "range_max", "y_pos")) - 1
    edit_cols <- which(col_names %in% c("title", "level", "ind_level")) - 1
    datatable(sd, selection = "none",
      editable = list(target = "cell", disable = list(columns = setdiff(seq_along(col_names) - 1, edit_cols))),
      options = list(
        pageLength = 15, scrollX = TRUE,
        dom = "t",
        columnDefs = list(list(visible = FALSE, targets = hide_cols))
      ),
      rownames = FALSE
    )
  }, server = FALSE)

  # ---- Export to Excel ----
  output$btn_export <- downloadHandler(
    filename = function() {
      paste0("pay_band_explorer_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
    },
    content = function(file) {
      df <- rv$plot_df
      # Sheet 1: full current data
      main_df <- df[, c("id", "title", "adj_pay", "ind_level", "stream",
                         "family", "level", "review")]
      names(main_df) <- c("Employee ID", "Job Title", "FTE Adjusted Pay",
                           "Indicated Level", "Career Stream", "Job Family",
                           "Level", "Review")

      # Sheet 2: change log (edited rows only, before/after)
      edits <- rv$edits
      changes_df <- NULL
      if (nrow(edits) > 0) {
        edited_ids <- unique(edits$id)
        rows <- lapply(edited_ids, function(eid) {
          row_edits <- edits[edits$id == eid, , drop = FALSE]
          current <- df[df$id == eid, , drop = FALSE][1, ]
          data.frame(
            "Employee ID" = eid,
            "Job Title" = current$title,
            "Field" = paste(row_edits$field, collapse = ", "),
            "Old Value" = paste(row_edits$old_value, collapse = ", "),
            "New Value" = paste(row_edits$new_value, collapse = ", "),
            stringsAsFactors = FALSE, check.names = FALSE
          )
        })
        changes_df <- do.call(rbind, rows)
      }
      if (is.null(changes_df)) {
        changes_df <- data.frame(
          "Employee ID" = character(), "Job Title" = character(),
          "Field" = character(), "Old Value" = character(),
          "New Value" = character(),
          stringsAsFactors = FALSE, check.names = FALSE
        )
      }

      writexl::write_xlsx(list("Data" = main_df, "Changes" = changes_df), file)
    }
  )
}

shinyApp(ui, server)
