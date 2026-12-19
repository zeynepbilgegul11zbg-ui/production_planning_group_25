
# =====================================================
# FACILITY LAYOUT - ASSIGNMENT MODEL (HUNGARIAN METHOD)
# =====================================================

# Hungarian method for a square cost matrix (minimization).
# Returns the column assigned to each row and the final reduced matrix.

hungarian_solve <- function(cost) {
  n <- nrow(cost)

  # index k + 1 in these vectors stands for k (0 = helper index)
  u <- numeric(n + 1)
  v <- numeric(n + 1)
  p <- integer(n + 1)
  way <- integer(n + 1)

  for (i in seq_len(n)) {
    p[1] <- i
    j0 <- 0
    minv <- rep(Inf, n + 1)
    used <- rep(FALSE, n + 1)

    repeat {
      used[j0 + 1] <- TRUE
      i0 <- p[j0 + 1]
      delta <- Inf
      j1 <- 0

      for (j in seq_len(n)) {
        if (!used[j + 1]) {
          cur <- cost[i0, j] - u[i0 + 1] - v[j + 1]
          if (cur < minv[j + 1]) {
            minv[j + 1] <- cur
            way[j + 1] <- j0
          }
          if (minv[j + 1] < delta) {
            delta <- minv[j + 1]
            j1 <- j
          }
        }
      }

      for (j in 0:n) {
        if (used[j + 1]) {
          u[p[j + 1] + 1] <- u[p[j + 1] + 1] + delta
          v[j + 1] <- v[j + 1] - delta
        } else {
          minv[j + 1] <- minv[j + 1] - delta
        }
      }

      j0 <- j1
      if (p[j0 + 1] == 0) break
    }

    repeat {
      j1 <- way[j0 + 1]
      p[j0 + 1] <- p[j1 + 1]
      j0 <- j1
      if (j0 == 0) break
    }
  }

  row_to_col <- integer(n)
  for (j in seq_len(n)) {
    row_to_col[p[j + 1]] <- j
  }

  # final reduced matrix: cost - row potential - column potential
  reduced <- cost - outer(u[-1], v[-1], "+")

  list(assigned = row_to_col, reduced = reduced)
}


assignment_model_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("Assignment Model (Hungarian Method)"),

    sidebarLayout(
      sidebarPanel(
        facility_method_ui(ns),

        textInput(ns("machine_names"),
                  "Machine Names (comma separated)",
                  "M1, M2, M3"),

        textInput(ns("location_names"),
                  "Location Names (comma separated)",
                  "L1, L2, L3, L4"),

        facility_block_ui(
          ns, "cost",
          "Cost Matrix (Machines in rows, Locations in columns)",
          "10 12 M 14\n8 M 11 9\n13 10 9 12",
          help = "Write M for a machine-location pair that is not allowed."
        )
      ),

      mainPanel(
        uiOutput(ns("messages")),

        h3("Optimal Assignment"),
        tableOutput(ns("assignment")),
        uiOutput(ns("total")),

        h3("Cost Matrix Used (with dummy rows if needed)"),
        uiOutput(ns("cost_table")),

        h3("Step 1: Row Reduction"),
        uiOutput(ns("row_reduced")),

        h3("Step 2: Column Reduction"),
        uiOutput(ns("col_reduced")),

        h3("Final Reduced Matrix (optimal zeros)"),
        uiOutput(ns("final_reduced"))
      )
    )
  )
}


assignment_model_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    results <- reactive({
      cost <- facility_try(
        get_matrix_input(input, "cost", allow_m = TRUE)
      )

      finite_values <- cost[is.finite(cost)]

      validate(
        need(length(finite_values) > 0,
             "The matrix must contain at least one allowed cell."),
        need(all(finite_values >= 0),
             "Costs cannot be negative.")
      )

      cost <- name_matrix(cost, input$machine_names,
                          input$location_names, "M", "L")

      n_machines <- nrow(cost)
      n_locations <- ncol(cost)
      messages <- character(0)

      # dummy machines when there are more locations than machines
      if (n_locations > n_machines) {
        n_dummy <- n_locations - n_machines
        dummy <- matrix(0, n_dummy, n_locations,
                        dimnames = list(paste0("Dummy", seq_len(n_dummy)),
                                        colnames(cost)))
        cost <- rbind(cost, dummy)
        messages <- c(messages, sprintf(
          "%d dummy machine(s) with zero cost were added because there are more locations than machines.",
          n_dummy))
      }

      # dummy locations when there are more machines than locations
      if (n_machines > n_locations) {
        n_dummy <- n_machines - n_locations
        dummy <- matrix(0, nrow(cost), n_dummy,
                        dimnames = list(rownames(cost),
                                        paste0("DummyLoc", seq_len(n_dummy))))
        cost <- cbind(cost, dummy)
        messages <- c(messages, sprintf(
          "%d dummy location(s) were added because there are more machines than locations. Machines assigned to a dummy location are not placed.",
          n_dummy))
      }

      # big M replaces the not-allowed cells
      big_m <- 100 * (sum(finite_values) + 1)
      work <- cost
      work[is.infinite(work)] <- big_m

      solution <- hungarian_solve(work)
      assigned <- solution$assigned
      final_red <- round(solution$reduced, 8)
      final_red[is.infinite(cost)] <- Inf
      dimnames(final_red) <- dimnames(cost)

      # classical reduction steps for display
      row_red <- cost - apply(work, 1, min)
      row_red[is.infinite(cost)] <- Inf
      row_work <- work - apply(work, 1, min)
      col_red <- sweep(row_work, 2, apply(row_work, 2, min))
      col_red[is.infinite(cost)] <- Inf

      chosen <- cost[cbind(seq_len(nrow(cost)), assigned)]

      if (any(is.infinite(chosen))) {
        messages <- c(messages,
          "No feasible assignment exists: at least one machine had to use a not-allowed (M) cell.")
      }

      table <- data.frame(
        Machine = rownames(cost),
        Location = colnames(cost)[assigned],
        Cost = chosen,
        stringsAsFactors = FALSE
      )

      list(cost = cost, assigned = assigned, table = table,
           row_red = row_red, col_red = col_red, final_red = final_red,
           messages = messages, feasible = all(is.finite(chosen)))
    })

    output$messages <- renderUI({
      msgs <- results()$messages
      if (length(msgs) == 0) return(NULL)
      tags$div(
        class = "alert alert-info",
        lapply(msgs, tags$p)
      )
    })

    output$assignment <- renderTable({
      t <- results()$table
      t$Cost <- sapply(t$Cost, format_cell)
      t
    })

    output$total <- renderUI({
      r <- results()
      if (!r$feasible) return(tags$p(tags$b("Total cost: infeasible")))
      tags$p(style = "font-size:18px;",
             "Minimum total cost = ",
             tags$b(format_cell(sum(r$table$Cost))))
    })

    highlight_assigned <- function(mat) {
      r <- results()
      h <- matrix(FALSE, nrow(mat), ncol(mat))
      h[cbind(seq_len(nrow(mat)), r$assigned)] <- TRUE
      h
    }

    output$cost_table <- renderUI({
      cost <- results()$cost
      matrix_html(cost, highlight = highlight_assigned(cost))
    })

    output$row_reduced <- renderUI({
      matrix_html(results()$row_red)
    })

    output$col_reduced <- renderUI({
      matrix_html(results()$col_red)
    })

    output$final_reduced <- renderUI({
      m <- results()$final_red
      tagList(
        matrix_html(m, highlight = highlight_assigned(m)),
        helpText("After the Hungarian iterations every assigned (highlighted) cell is zero and no cell is negative, so the assignment is optimal.")
      )
    })
  })
}
