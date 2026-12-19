
# =====================================================
# FACILITY LOCATION - SINGLE NEW FACILITY
# (Rectilinear weighted median & Euclidean Weiszfeld)
# =====================================================

# Weighted median of one coordinate, with the sorted table

weighted_median_table <- function(coord, weights, names_p) {
  ord <- order(coord)
  total <- sum(weights)
  cum_w <- cumsum(weights[ord])

  table <- data.frame(
    Point = names_p[ord],
    Coordinate = coord[ord],
    Weight = weights[ord],
    Cumulative_Weight = cum_w,
    stringsAsFactors = FALSE
  )

  k <- which(cum_w >= total / 2 - 1e-9)[1]

  # if the cumulative weight is exactly half, every value between
  # this coordinate and the next one is optimal
  if (abs(cum_w[k] - total / 2) < 1e-9 && k < length(ord)) {
    lower <- coord[ord][k]
    upper <- coord[ord][k + 1]
  } else {
    lower <- coord[ord][k]
    upper <- coord[ord][k]
  }

  table$Median <- ""
  table$Median[k] <- "<- median"

  list(table = table, lower = lower, upper = upper,
       total = total, half = total / 2)
}


single_facility_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("Single New Facility Location"),

    sidebarLayout(
      sidebarPanel(
        facility_method_ui(ns),

        facility_block_ui(
          ns, "points",
          "Existing Facilities with Weights",
          paste(
            "Point, X, Y, Weight",
            "P1, 3, 2, 10",
            "P2, 10, 4, 15",
            "P3, 6, 9, 20",
            "P4, 2, 7, 5",
            "P5, 8, 12, 30",
            sep = "\n"
          ),
          rows = 7,
          help = "Columns: Point, X, Y, Weight (e.g. trips or load per period)."
        ),

        numericInput(ns("tol"), "Weiszfeld Stopping Tolerance", 0.001,
                     min = 0),

        numericInput(ns("max_iter"), "Weiszfeld Maximum Iterations", 100,
                     min = 1, step = 1)
      ),

      mainPanel(
        tabsetPanel(
          tabPanel(
            "Rectilinear (Weighted Median)",
            uiOutput(ns("rect_summary")),
            fluidRow(
              column(6, h4("X Coordinates (sorted)"),
                     tableOutput(ns("x_table"))),
              column(6, h4("Y Coordinates (sorted)"),
                     tableOutput(ns("y_table")))
            ),
            plotOutput(ns("rect_plot"), height = "450px")
          ),

          tabPanel(
            "Euclidean (Weiszfeld)",
            uiOutput(ns("euc_summary")),
            h4("Iterations"),
            tableOutput(ns("iterations")),
            plotOutput(ns("euc_plot"), height = "450px")
          )
        )
      )
    )
  )
}


single_facility_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    pts <- reactive({
      data <- facility_try(get_table_input(input, "points"))
      facility_try(read_points_table(data, TRUE, "Weight"))
    })

    rect_sol <- reactive({
      p <- pts()
      mx <- weighted_median_table(p$X, p$Weight, p$Name)
      my <- weighted_median_table(p$Y, p$Weight, p$Name)

      x_opt <- mx$lower
      y_opt <- my$lower
      cost <- sum(p$Weight * (abs(p$X - x_opt) + abs(p$Y - y_opt)))

      list(mx = mx, my = my, x = x_opt, y = y_opt, cost = cost)
    })

    euc <- reactive({
      p <- pts()

      validate(
        need(is.finite(input$tol) && input$tol >= 0,
             "Tolerance must be a nonnegative number."),
        need(is.finite(input$max_iter) && input$max_iter >= 1,
             "Maximum iterations must be at least 1.")
      )

      euc_cost <- function(x, y) {
        sum(p$Weight * sqrt((p$X - x)^2 + (p$Y - y)^2))
      }

      # start from the gravity solution
      x <- sum(p$Weight * p$X) / sum(p$Weight)
      y <- sum(p$Weight * p$Y) / sum(p$Weight)

      rows <- list(data.frame(Iteration = 0, X = x, Y = y,
                              Total_Weighted_Distance = euc_cost(x, y),
                              Step_Size = NA))
      note <- ""

      for (k in seq_len(round(input$max_iter))) {
        d <- sqrt((p$X - x)^2 + (p$Y - y)^2)

        if (any(d < 1e-12)) {
          note <- "The iterate reached an existing point; the method stops there (distance zero)."
          break
        }

        g <- p$Weight / d
        x_new <- sum(g * p$X) / sum(g)
        y_new <- sum(g * p$Y) / sum(g)
        step <- sqrt((x_new - x)^2 + (y_new - y)^2)

        x <- x_new
        y <- y_new

        rows[[length(rows) + 1]] <- data.frame(
          Iteration = k, X = x, Y = y,
          Total_Weighted_Distance = euc_cost(x, y),
          Step_Size = step)

        if (step < input$tol) {
          note <- sprintf("Converged: the step size is below the tolerance (%g).",
                          input$tol)
          break
        }
      }

      if (note == "") {
        note <- "Stopped at the maximum number of iterations."
      }

      list(table = do.call(rbind, rows), x = x, y = y,
           cost = euc_cost(x, y), note = note,
           gx = rows[[1]]$X, gy = rows[[1]]$Y)
    })

    output$rect_summary <- renderUI({
      r <- rect_sol()
      range_text <- function(m, axis) {
        if (m$lower == m$upper) {
          sprintf("%s* = %s", axis, format_cell(m$lower, 3))
        } else {
          sprintf("any %s* between %s and %s is optimal (cumulative weight equals exactly half); %s is used",
                  axis, format_cell(m$lower, 3), format_cell(m$upper, 3),
                  format_cell(m$lower, 3))
        }
      }
      tagList(
        tags$p(sprintf("Total weight = %s, half of the total weight = %s. The median is the first coordinate whose cumulative weight reaches half of the total.",
                       format_cell(r$mx$total), format_cell(r$mx$half))),
        tags$p(style = "font-size:16px;",
               tags$b(range_text(r$mx, "X")), tags$br(),
               tags$b(range_text(r$my, "Y")), tags$br(),
               sprintf("Optimal location (%s, %s); minimum total weighted rectilinear distance = %s.",
                       format_cell(r$x, 3), format_cell(r$y, 3),
                       format_cell(r$cost, 3)))
      )
    })

    output$x_table <- renderTable({ rect_sol()$mx$table }, digits = 2)
    output$y_table <- renderTable({ rect_sol()$my$table }, digits = 2)

    draw_points <- function(p, title) {
      sizes <- 1 + 3 * p$Weight / max(p$Weight)
      plot(p$X, p$Y, pch = 21, bg = "#9ECAE1", col = "#2F6FB0",
           cex = sizes, xlab = "X", ylab = "Y", main = title,
           xlim = range(p$X) + c(-1, 1), ylim = range(p$Y) + c(-1, 1))
      grid()
      text(p$X, p$Y, p$Name, pos = 3, cex = 0.8)
    }

    output$rect_plot <- renderPlot({
      p <- pts()
      r <- rect_sol()
      draw_points(p, "Rectilinear Minisum Solution")
      if (r$mx$lower != r$mx$upper || r$my$lower != r$my$upper) {
        graphics::rect(r$mx$lower, r$my$lower, r$mx$upper, r$my$upper,
             border = "red", lty = 2)
      }
      points(r$x, r$y, pch = 8, col = "red", cex = 2.5, lwd = 2)
      legend("topright", c("Existing facility", "New facility"),
             pch = c(21, 8), col = c("#2F6FB0", "red"),
             pt.bg = c("#9ECAE1", NA), bty = "n")
    })

    output$euc_summary <- renderUI({
      e <- euc()
      tagList(
        tags$p(sprintf("Starting point (gravity solution): (%.4f, %.4f).",
                       e$gx, e$gy)),
        tags$p(style = "font-size:16px;",
               tags$b(sprintf("Euclidean solution: (%.4f, %.4f)", e$x, e$y)),
               sprintf("; total weighted Euclidean distance = %.4f.", e$cost)),
        tags$p(e$note),
        helpText("Weiszfeld update: x(k+1) = sum(w_i x_i / d_i) / sum(w_i / d_i), y(k+1) = sum(w_i y_i / d_i) / sum(w_i / d_i), where d_i is the Euclidean distance from the current point.")
      )
    })

    output$iterations <- renderTable({
      euc()$table
    }, digits = 4, na = "")

    output$euc_plot <- renderPlot({
      p <- pts()
      e <- euc()
      draw_points(p, "Euclidean Solution (Weiszfeld Iterations)")
      lines(e$table$X, e$table$Y, type = "o", col = "grey40", pch = 20)
      points(e$gx, e$gy, pch = 4, col = "#238B45", cex = 2, lwd = 2)
      points(e$x, e$y, pch = 8, col = "red", cex = 2.5, lwd = 2)
      legend("topright",
             c("Existing facility", "Gravity start", "Weiszfeld solution"),
             pch = c(21, 4, 8), col = c("#2F6FB0", "#238B45", "red"),
             pt.bg = c("#9ECAE1", NA, NA), bty = "n")
    })
  })
}
