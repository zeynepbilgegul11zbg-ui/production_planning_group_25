
# =====================================================
# FACILITY LAYOUT & LOCATION - SHARED HELPER FUNCTIONS
# =====================================================
# Uses read_forecast_data() from R/forecast_helpers.R


# Input method selector (manual entry or file upload)

facility_method_ui <- function(ns) {
  radioButtons(
    ns("method"),
    "Input Method",
    choices = c("Manual entry" = "manual",
                "Upload Excel/CSV" = "upload"),
    inline = TRUE
  )
}


# A text box (manual) or a file input (upload) for one data block

facility_block_ui <- function(ns, id, label, default_text,
                              rows = 6, help = NULL) {
  tagList(
    tags$label(label),
    if (!is.null(help)) helpText(help),
    conditionalPanel(
      condition = "input.method == 'manual'",
      ns = ns,
      textAreaInput(
        ns(paste0(id, "_text")),
        NULL,
        value = default_text,
        rows = rows
      )
    ),
    conditionalPanel(
      condition = "input.method == 'upload'",
      ns = ns,
      fileInput(
        ns(paste0(id, "_file")),
        NULL,
        accept = c(".xlsx", ".xls", ".csv")
      )
    )
  )
}


# Stop with a clear message inside a reactive

facility_try <- function(expr) {
  tryCatch(
    expr,
    error = function(e) {
      # keep Shiny's own req()/validate() signals unchanged
      if (inherits(e, "shiny.silent.error") || inherits(e, "validation")) {
        stop(e)
      }
      validate(need(FALSE, conditionMessage(e)))
    }
  )
}


# Convert values to numbers; "M" becomes Inf when allowed

facility_to_number <- function(values, allow_m = FALSE) {
  values <- trimws(as.character(values))
  is_m <- toupper(values) == "M"

  if (any(is_m) && !allow_m) {
    stop("'M' is not allowed in this matrix.")
  }

  numbers <- suppressWarnings(as.numeric(values))
  numbers[is_m] <- Inf

  if (any(is.na(numbers))) {
    stop("The data contains missing or non-numeric values.")
  }

  numbers
}


# Parse a matrix typed as text: one row per line,
# values separated by spaces, commas, semicolons or tabs

parse_matrix_text <- function(text, allow_m = FALSE) {
  lines <- trimws(strsplit(text, "\n")[[1]])
  lines <- lines[nzchar(lines)]

  if (length(lines) == 0) {
    stop("The matrix is empty.")
  }

  rows <- lapply(lines, function(line) {
    strsplit(line, "[,;[:space:]]+")[[1]]
  })

  lengths_found <- lengths(rows)

  if (length(unique(lengths_found)) != 1) {
    stop("All rows of the matrix must have the same number of values.")
  }

  values <- facility_to_number(unlist(rows), allow_m)

  matrix(values, nrow = length(lines), byrow = TRUE)
}


# Read a matrix from Excel/CSV.
# If the first column is text (names), it is used as row names.

read_matrix_file <- function(path, filename, allow_m = FALSE) {
  data <- read_forecast_data(path, filename)

  row_names <- NULL
  first_col <- trimws(as.character(data[[1]]))
  first_num <- suppressWarnings(as.numeric(first_col))

  if (any(is.na(first_num) & toupper(first_col) != "M")) {
    row_names <- first_col
    data <- data[, -1, drop = FALSE]
  }

  values <- facility_to_number(unlist(data), allow_m)

  mat <- matrix(values, nrow = nrow(data))
  colnames(mat) <- names(data)
  rownames(mat) <- row_names
  mat
}


# Get a matrix from the chosen input method

get_matrix_input <- function(input, id, allow_m = FALSE) {
  if (identical(input$method, "upload")) {
    file <- input[[paste0(id, "_file")]]
    req(file)
    read_matrix_file(file$datapath, file$name, allow_m)
  } else {
    req(input[[paste0(id, "_text")]])
    parse_matrix_text(input[[paste0(id, "_text")]], allow_m)
  }
}


# Get a table (with a header row) from the chosen input method

get_table_input <- function(input, id) {
  if (identical(input$method, "upload")) {
    file <- input[[paste0(id, "_file")]]
    req(file)
    data <- read_forecast_data(file$datapath, file$name)
  } else {
    req(input[[paste0(id, "_text")]])
    data <- read.csv(
      text = input[[paste0(id, "_text")]],
      strip.white = TRUE,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }

  data <- as.data.frame(data)

  if (nrow(data) == 0) {
    stop("The table is empty.")
  }

  data
}


# Split a comma separated list of names

parse_names <- function(text, n, prefix) {
  if (is.null(text) || is.na(text)) text <- ""
  names_found <- trimws(strsplit(text, ",")[[1]])
  names_found <- names_found[nzchar(names_found)]

  if (length(names_found) != n) {
    names_found <- paste0(prefix, seq_len(n))
  }

  names_found
}


# Give row and column names to a matrix if it has none

name_matrix <- function(mat, row_text = "", col_text = "",
                        row_prefix = "R", col_prefix = "C") {
  if (is.null(rownames(mat))) {
    rownames(mat) <- parse_names(row_text, nrow(mat), row_prefix)
  }
  if (is.null(colnames(mat))) {
    colnames(mat) <- parse_names(col_text, ncol(mat), col_prefix)
  }
  mat
}


# Format one number for display

format_cell <- function(x, digits = 2) {
  if (is.infinite(x)) return("M")
  if (is.na(x)) return("")
  format(round(x, digits), big.mark = ",", nsmall = 0,
         scientific = FALSE, trim = TRUE)
}


# HTML table of a matrix with optional highlighted cells
# and optional row / column totals

matrix_html <- function(mat, highlight = NULL, digits = 2,
                        totals = FALSE,
                        highlight_color = "#FDD49E") {
  if (is.null(highlight)) {
    highlight <- matrix(FALSE, nrow(mat), ncol(mat))
  }

  header <- tags$tr(
    tags$th(""),
    lapply(colnames(mat), tags$th),
    if (totals) tags$th("Row Total")
  )

  body_rows <- lapply(seq_len(nrow(mat)), function(i) {
    tags$tr(
      tags$th(rownames(mat)[i]),
      lapply(seq_len(ncol(mat)), function(j) {
        style <- if (isTRUE(highlight[i, j]))
          paste0("background-color:", highlight_color,
                 "; font-weight:bold;") else ""
        tags$td(format_cell(mat[i, j], digits), style = style)
      }),
      if (totals) tags$td(
        format_cell(sum(mat[i, is.finite(mat[i, ])]), digits),
        style = "font-weight:bold;"
      )
    )
  })

  total_row <- NULL
  if (totals) {
    col_sums <- apply(mat, 2, function(x) sum(x[is.finite(x)]))
    total_row <- tags$tr(
      tags$th("Column Total"),
      lapply(col_sums, function(x)
        tags$td(format_cell(x, digits), style = "font-weight:bold;")),
      tags$td(format_cell(sum(col_sums), digits),
              style = "font-weight:bold; background-color:#DDEBF7;")
    )
  }

  tags$table(
    class = "table table-bordered table-condensed",
    style = "width:auto; text-align:right;",
    tags$thead(header),
    tags$tbody(body_rows, total_row)
  )
}


# Distance between points (rectilinear or Euclidean)

facility_distance <- function(x1, y1, x2, y2, type = "rectilinear") {
  if (type == "euclidean") {
    sqrt((x1 - x2)^2 + (y1 - y2)^2)
  } else {
    abs(x1 - x2) + abs(y1 - y2)
  }
}


# Read a points table: Name, X, Y and (optionally) a weight column

read_points_table <- function(data, need_weight = TRUE,
                              weight_label = "Load") {
  min_cols <- if (need_weight) 4 else 3

  if (ncol(data) < min_cols) {
    stop(paste0("The table needs ", min_cols, " columns: Name, X, Y",
                if (need_weight) paste0(", ", weight_label) else "", "."))
  }

  points <- data.frame(
    Name = as.character(data[[1]]),
    X = suppressWarnings(as.numeric(data[[2]])),
    Y = suppressWarnings(as.numeric(data[[3]])),
    stringsAsFactors = FALSE
  )

  if (need_weight) {
    points$Weight <- suppressWarnings(as.numeric(data[[4]]))
  }

  if (any(!is.finite(as.matrix(points[, -1])))) {
    stop("Coordinates and weights must be numbers (no empty cells).")
  }

  if (need_weight && any(points$Weight < 0)) {
    stop(paste(weight_label, "values cannot be negative."))
  }

  if (need_weight && sum(points$Weight) <= 0) {
    stop(paste("The total", tolower(weight_label), "must be positive."))
  }

  points
}


# HTML table of a data frame (for tables created inside renderUI)

df_html <- function(df, highlight_rows = NULL,
                    highlight_color = "#FDD49E") {
  tags$table(
    class = "table table-bordered table-condensed",
    style = "width:auto;",
    tags$thead(tags$tr(lapply(names(df), tags$th))),
    tags$tbody(
      lapply(seq_len(nrow(df)), function(i) {
        style <- if (i %in% highlight_rows)
          paste0("background-color:", highlight_color,
                 "; font-weight:bold;") else ""
        tags$tr(
          style = style,
          lapply(df[i, , drop = TRUE], function(v) {
            tags$td(if (is.numeric(v)) format_cell(v) else as.character(v))
          })
        )
      })
    )
  )
}
