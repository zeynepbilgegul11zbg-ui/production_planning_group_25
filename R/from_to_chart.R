
# =====================================================
# FACILITY LAYOUT - FROM-TO CHART
# =====================================================

from_to_chart_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("From-To Chart"),

    sidebarLayout(
      sidebarPanel(
        facility_method_ui(ns),

        textInput(
          ns("dept_names"),
          "Department Names (comma separated)",
          "A, B, C, D"
        ),

        facility_block_ui(
          ns, "trips",
          "Number of Trips (From rows, To columns)",
          "0 20 10 5\n15 0 30 10\n5 25 0 20\n10 5 15 0",
          help = "One row per line. In a file, the first column may hold the department names."
        ),

        facility_block_ui(
          ns, "dist",
          "Distances Between Departments",
          "0 10 15 20\n10 0 10 15\n15 10 0 10\n20 15 10 0"
        ),

        numericInput(ns("unit_cost"),
                     "Cost per Unit Distance", 1, min = 0),

        numericInput(ns("top_n"),
                     "Number of Largest Cells to Highlight", 3,
                     min = 1, step = 1)
      ),

      mainPanel(
        h3("Total Material Handling Cost"),
        uiOutput(ns("summary")),

        h3("Cost Matrix (Trips x Distance x Cost per Unit Distance)"),
        uiOutput(ns("cost_table")),

        h3("Largest Cells"),
        tableOutput(ns("largest")),

        h3("Trips"),
        uiOutput(ns("trip_table")),

        h3("Distances"),
        uiOutput(ns("dist_table"))
      )
    )
  )
}


from_to_chart_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    results <- reactive({
      trips <- facility_try(get_matrix_input(input, "trips"))
      dist <- facility_try(get_matrix_input(input, "dist"))

      validate(
        need(nrow(trips) == ncol(trips),
             "The trip matrix must be square (same number of rows and columns)."),
        need(all(dim(trips) == dim(dist)),
             "The trip and distance matrices must have the same size."),
        need(all(trips >= 0) && all(dist >= 0),
             "Trips and distances cannot be negative."),
        need(is.finite(input$unit_cost) && input$unit_cost >= 0,
             "Cost per unit distance must be a nonnegative number.")
      )

      trips <- name_matrix(trips, input$dept_names, input$dept_names,
                           "D", "D")
      if (is.null(rownames(dist)) || is.null(colnames(dist))) {
        dimnames(dist) <- dimnames(trips)
      }
      colnames(trips) <- rownames(trips)
      dimnames(dist) <- dimnames(trips)

      cost <- trips * dist * input$unit_cost

      list(trips = trips, dist = dist, cost = cost)
    })

    top_cells <- reactive({
      cost <- results()$cost
      n <- max(1, min(round(input$top_n), length(cost)))
      order_idx <- order(cost, decreasing = TRUE)[seq_len(n)]
      order_idx <- order_idx[cost[order_idx] > 0]
      order_idx
    })

    output$summary <- renderUI({
      cost <- results()$cost
      tags$p(
        style = "font-size:18px;",
        "Total cost = ",
        tags$b(format_cell(sum(cost))),
        sprintf(" (cost per unit distance = %s)",
                format_cell(input$unit_cost))
      )
    })

    output$cost_table <- renderUI({
      cost <- results()$cost
      highlight <- matrix(FALSE, nrow(cost), ncol(cost))
      highlight[top_cells()] <- TRUE
      matrix_html(cost, highlight = highlight, totals = TRUE)
    })

    output$largest <- renderTable({
      r <- results()
      idx <- top_cells()
      req(length(idx) > 0)
      pos <- arrayInd(idx, dim(r$cost))

      data.frame(
        Rank = seq_along(idx),
        From = rownames(r$cost)[pos[, 1]],
        To = colnames(r$cost)[pos[, 2]],
        Trips = r$trips[idx],
        Distance = r$dist[idx],
        Cost = r$cost[idx],
        Share_Percent = 100 * r$cost[idx] / sum(r$cost)
      )
    }, digits = 2)

    output$trip_table <- renderUI({
      matrix_html(results()$trips, totals = TRUE)
    })

    output$dist_table <- renderUI({
      matrix_html(results()$dist)
    })
  })
}
