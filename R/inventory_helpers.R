
# =====================================================
# INVENTORY PLANNING - SHARED HELPER FUNCTIONS
# =====================================================
# Uses read_forecast_data() from R/forecast_helpers.R

time_units <- c("Day" = "day", "Week" = "week",
                "Month" = "month", "Year" = "year")


# Number of periods of a time unit in one year
# (a week has 5 working days, a month is 1/12 of a year)

periods_per_year <- function(unit, work_days) {
  switch(unit,
         day = work_days,
         week = work_days / 5,
         month = 12,
         year = 1)
}


# Show a duration (given in years) in the chosen time unit

format_duration <- function(t_years, unit, work_days) {
  value <- t_years * periods_per_year(unit, work_days)
  paste(format(round(value, 2), nsmall = 2), paste0(unit, "s"))
}


# Format a number for tables and sentences

inv_fmt <- function(x, digits = 2) {
  if (length(x) == 0 || is.na(x)) return("-")
  if (is.infinite(x)) return("Inf")
  format(round(x, digits), big.mark = ",", scientific = FALSE,
         trim = TRUE)
}


# Time unit inputs

inventory_time_ui <- function(ns, lead_time = TRUE) {
  tagList(
    selectInput(ns("demand_unit"), "Time Unit of Demand",
                choices = time_units, selected = "year"),
    if (lead_time)
      selectInput(ns("lead_unit"), "Time Unit of Lead Time",
                  choices = time_units, selected = "week"),
    numericInput(ns("work_days"), "Working Days per Year", 250,
                 min = 1),
    helpText("All values are converted to years before the calculation. A week has 5 working days; a month is 1/12 of a year.")
  )
}


# Holding cost inputs: h directly or I x c

inventory_holding_ui <- function(ns, h = 2, I = 0.2, c = 10) {
  tagList(
    radioButtons(ns("h_mode"), "Holding Cost Input",
                 choices = c("Enter h directly" = "direct",
                             "Enter I x c" = "rate"),
                 inline = TRUE),
    conditionalPanel(
      condition = "input.h_mode == 'direct'", ns = ns,
      numericInput(ns("h"), "Holding Cost h (per unit per year)", h,
                   min = 0)
    ),
    conditionalPanel(
      condition = "input.h_mode == 'rate'", ns = ns,
      numericInput(ns("I"), "Annual Interest Rate I (e.g. 0.20)", I,
                   min = 0),
      numericInput(ns("c"), "Unit Cost c", c, min = 0)
    )
  )
}


get_holding_cost <- function(input) {
  if (identical(input$h_mode, "rate")) input$I * input$c else input$h
}


# Check that values exist and are not negative.
# Returns a message (used inside validate) or NULL.

inventory_check <- function(values, allow_zero = character(0)) {
  for (name in names(values)) {
    v <- values[[name]]

    if (is.null(v) || length(v) == 0 || is.na(v)) {
      return(paste0("Missing value: ", name, "."))
    }
    if (v < 0) {
      return(paste0(name, " cannot be negative."))
    }
    if (v == 0 && !(name %in% allow_zero)) {
      return(paste0(name, " must be greater than zero."))
    }
  }
  NULL
}


# Read a table from a text box (CSV with a header row)

read_text_table <- function(text) {
  data <- tryCatch(
    read.csv(text = text, strip.white = TRUE, check.names = FALSE,
             stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  validate(need(!is.null(data) && nrow(data) > 0,
                "The table is empty or could not be read."))
  data
}


# ---------- Loading one item from an uploaded file ----------
# fields: named list, input id = c(label, regex to guess the column)

inventory_item_ui <- function(ns) {
  tagList(
    radioButtons(ns("source"), "Item Data",
                 choices = c("Manual input" = "manual",
                             "Upload Excel/CSV" = "upload"),
                 inline = TRUE),
    conditionalPanel(
      condition = "input.source == 'upload'", ns = ns,
      fileInput(ns("item_file"), "Item File",
                accept = c(".xlsx", ".xls", ".csv")),
      uiOutput(ns("item_loader"))
    )
  )
}


inventory_item_server <- function(input, output, session, fields) {
  ns <- session$ns

  item_data <- reactive({
    req(input$item_file)
    read_forecast_data(input$item_file$datapath, input$item_file$name)
  })

  output$item_loader <- renderUI({
    d <- item_data()
    cols <- names(d)

    guess <- function(pattern) {
      hit <- cols[grepl(pattern, tolower(cols))]
      if (length(hit) > 0) hit[1] else ""
    }

    tagList(
      selectInput(ns("item_col"), "Item Code Column", choices = cols,
                  selected = cols[1]),
      uiOutput(ns("item_choice")),
      lapply(names(fields), function(f) {
        selectInput(ns(paste0("map_", f)),
                    paste("Column for", fields[[f]][1]),
                    choices = c("(not used)" = "", cols),
                    selected = guess(fields[[f]][2]))
      }),
      actionButton(ns("load_item"), "Load Selected Item",
                   class = "btn-primary"),
      tags$hr()
    )
  })

  output$item_choice <- renderUI({
    d <- item_data()
    req(input$item_col)
    selectInput(ns("item_row"), "Item",
                choices = unique(as.character(d[[input$item_col]])))
  })

  observeEvent(input$load_item, {
    d <- item_data()
    req(input$item_col, input$item_row)
    row <- d[as.character(d[[input$item_col]]) == input$item_row, ,
             drop = FALSE]
    req(nrow(row) > 0)

    loaded <- character(0)
    for (f in names(fields)) {
      col <- input[[paste0("map_", f)]]
      if (!is.null(col) && nzchar(col)) {
        value <- suppressWarnings(as.numeric(row[[col]][1]))
        if (is.finite(value)) {
          updateNumericInput(session, f, value = value)
          loaded <- c(loaded, fields[[f]][1])
        }
      }
    }

    showNotification(
      if (length(loaded) > 0)
        paste("Loaded:", paste(loaded, collapse = ", "))
      else "No numeric values were found for this item.",
      type = if (length(loaded) > 0) "message" else "warning"
    )
  })
}


# ---------- Download as CSV (opens directly in Excel) ----------

inventory_download_ui <- function(ns, id, label = "Download Table (CSV)") {
  downloadButton(ns(id), label)
}


inventory_download <- function(data_fun, base_name) {
  downloadHandler(
    filename = function() {
      paste0(base_name, "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(data_fun(), file, row.names = FALSE)
    }
  )
}


# A one-sentence summary box

policy_summary_box <- function(text) {
  tags$div(
    style = paste("background:#EAF2FB; border-left:5px solid #2F6FB0;",
                  "padding:12px; font-size:17px; margin-bottom:15px;"),
    tags$b("Policy: "), text
  )
}
