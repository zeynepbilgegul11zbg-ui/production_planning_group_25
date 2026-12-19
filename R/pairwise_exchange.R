
# =====================================================
# FACILITY LAYOUT - PAIRWISE EXCHANGE (CRAFT IDEA)
# =====================================================

# Total flow x rectilinear distance for given centroids

craft_cost <- function(flow, x, y) {
  dist <- abs(outer(x, x, "-")) + abs(outer(y, y, "-"))
  sum(flow * dist)
}


pairwise_exchange_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("Pairwise Exchange (CRAFT Idea)"),

    sidebarLayout(
      sidebarPanel(
        facility_method_ui(ns),

        facility_block_ui(
          ns, "dept",
          "Department Centroids",
          "Department, X, Y\nA, 10, 30\nB, 30, 10\nC, 30, 30\nD, 10, 10\nE, 50, 30\nF, 50, 10",
          rows = 6,
          help = "Columns: Department, X, Y (first row is the header)."
        ),

        facility_block_ui(
          ns, "flow",
          "Flow Matrix (same department order)",
          "0 10 30 5 0 20\n10 0 5 25 15 0\n30 5 0 10 5 0\n5 25 10 0 0 10\n0 15 5 0 0 30\n20 0 0 10 30 0",
          help = "One row per line. The cost counts every cell: sum of flow(i,j) x distance(i,j)."
        ),

        numericInput(ns("max_iter"), "Maximum Iterations", 20,
                     min = 1, step = 1)
      ),

      mainPanel(
        h3("Summary"),
        uiOutput(ns("summary")),

        h3("Initial and Final Layout"),
        tableOutput(ns("layouts")),
        plotOutput(ns("plot"), height = "420px"),

        h3("Iterations (cost of every candidate exchange)"),
        uiOutput(ns("iterations"))
      )
    )
  )
}


pairwise_exchange_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    results <- reactive({
      dept <- facility_try(get_table_input(input, "dept"))
      dept <- facility_try(read_points_table(dept, need_weight = FALSE))
      flow <- facility_try(get_matrix_input(input, "flow"))

      n <- nrow(dept)

      validate(
        need(n >= 2, "At least two departments are needed."),
        need(nrow(flow) == n && ncol(flow) == n,
             sprintf("The flow matrix must be %d x %d (one row and column per department).", n, n)),
        need(all(flow >= 0), "Flows cannot be negative."),
        need(is.finite(input$max_iter) && input$max_iter >= 1,
             "Maximum iterations must be at least 1.")
      )

      names_d <- dept$Name
      x <- dept$X
      y <- dept$Y
      current <- craft_cost(flow, x, y)
      start_cost <- current

      pairs <- t(combn(n, 2))
      iterations <- list()

      for (it in seq_len(round(input$max_iter))) {
        candidate_cost <- numeric(nrow(pairs))

        for (k in seq_len(nrow(pairs))) {
          i <- pairs[k, 1]
          j <- pairs[k, 2]
          xs <- x
          ys <- y
          xs[c(i, j)] <- x[c(j, i)]
          ys[c(i, j)] <- y[c(j, i)]
          candidate_cost[k] <- craft_cost(flow, xs, ys)
        }

        best <- which.min(candidate_cost)
        improves <- candidate_cost[best] < current - 1e-9

        table <- data.frame(
          Exchange = paste(names_d[pairs[, 1]], "<->", names_d[pairs[, 2]]),
          Total_Cost = candidate_cost,
          Change = candidate_cost - current,
          Best = ifelse(seq_len(nrow(pairs)) == best & improves,
                        "Applied", ""),
          stringsAsFactors = FALSE
        )

        iterations[[it]] <- list(
          start_cost = current,
          table = table,
          applied = if (improves) table$Exchange[best] else NA
        )

        if (!improves) break

        i <- pairs[best, 1]
        j <- pairs[best, 2]
        x[c(i, j)] <- x[c(j, i)]
        y[c(i, j)] <- y[c(j, i)]
        current <- candidate_cost[best]
      }

      list(
        dept = dept,
        final_x = x,
        final_y = y,
        start_cost = start_cost,
        final_cost = current,
        iterations = iterations
      )
    })

    output$summary <- renderUI({
      r <- results()
      n_applied <- sum(!is.na(sapply(r$iterations, `[[`, "applied")))
      tags$p(
        style = "font-size:16px;",
        "Initial cost = ", tags$b(format_cell(r$start_cost)),
        "; final cost = ", tags$b(format_cell(r$final_cost)),
        sprintf("; %d exchange(s) applied. Saving = %s (%.1f%%).",
                n_applied,
                format_cell(r$start_cost - r$final_cost),
                if (r$start_cost > 0)
                  100 * (r$start_cost - r$final_cost) / r$start_cost
                else 0)
      )
    })

    output$layouts <- renderTable({
      r <- results()
      data.frame(
        Department = r$dept$Name,
        Initial_X = r$dept$X,
        Initial_Y = r$dept$Y,
        Final_X = r$final_x,
        Final_Y = r$final_y
      )
    }, digits = 2)

    output$plot <- renderPlot({
      r <- results()
      all_x <- c(r$dept$X, r$final_x)
      all_y <- c(r$dept$Y, r$final_y)
      pad_x <- max(1, diff(range(all_x)) * 0.15)
      pad_y <- max(1, diff(range(all_y)) * 0.15)

      old_par <- par(mfrow = c(1, 2))
      on.exit(par(old_par))

      draw <- function(xv, yv, title) {
        plot(xv, yv, pch = 15, cex = 4, col = "#9ECAE1",
             xlim = range(all_x) + c(-pad_x, pad_x),
             ylim = range(all_y) + c(-pad_y, pad_y),
             xlab = "X", ylab = "Y", main = title, asp = 1)
        text(xv, yv, r$dept$Name, font = 2)
        grid()
      }

      draw(r$dept$X, r$dept$Y,
           paste("Initial layout, cost =", format_cell(r$start_cost)))
      draw(r$final_x, r$final_y,
           paste("Final layout, cost =", format_cell(r$final_cost)))
    })

    output$iterations <- renderUI({
      r <- results()

      blocks <- lapply(seq_along(r$iterations), function(k) {
        itr <- r$iterations[[k]]
        tbl <- itr$table
        best_row <- which(tbl$Best == "Applied")

        tagList(
          h4(sprintf("Iteration %d (current cost = %s)",
                     k, format_cell(itr$start_cost))),
          df_html(tbl, highlight_rows = best_row),
          tags$p(
            if (is.na(itr$applied))
              tags$b("No exchange reduces the cost. Stop: the layout is a local optimum.")
            else
              tags$b(paste("Best exchange applied:", itr$applied))
          )
        )
      })

      do.call(tagList, blocks)
    })
  })
}
