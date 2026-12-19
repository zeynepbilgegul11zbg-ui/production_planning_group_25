
# =====================================================
# FACILITY LOCATION - WEIGHTED FACTOR RATING & BREAK-EVEN
# =====================================================

factor_rating_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("Weighted Factor Rating and Break-Even Analysis"),

    sidebarLayout(
      sidebarPanel(
        facility_method_ui(ns),

        facility_block_ui(
          ns, "factors",
          "(i) Factors, Weights and Site Scores",
          paste(
            "Factor, Weight, Site A, Site B, Site C",
            "Labor cost, 0.30, 70, 60, 85",
            "Market proximity, 0.25, 80, 90, 60",
            "Transportation, 0.20, 60, 75, 80",
            "Community, 0.15, 90, 70, 75",
            "Utilities, 0.10, 75, 80, 70",
            sep = "\n"
          ),
          rows = 7,
          help = "Columns: Factor, Weight, then one score column per site."
        ),

        tags$hr(),

        facility_block_ui(
          ns, "costs",
          "(ii) Fixed and Variable Cost of Each Site",
          paste(
            "Site, Fixed Cost, Variable Cost",
            "Site A, 150000, 62",
            "Site B, 300000, 38",
            "Site C, 500000, 24",
            sep = "\n"
          ),
          rows = 5,
          help = "Columns: Site, Fixed Cost, Variable Cost per Unit."
        ),

        numericInput(ns("volume"), "Planned Annual Volume", 10000,
                     min = 0),

        numericInput(ns("max_volume"),
                     "Maximum Volume on the Plot (0 = automatic)", 0,
                     min = 0)
      ),

      mainPanel(
        tabsetPanel(
          tabPanel(
            "Factor Rating",
            uiOutput(ns("weight_note")),
            h3("Weighted Scores"),
            tableOutput(ns("weighted")),
            h3("Ranking"),
            tableOutput(ns("ranking")),
            uiOutput(ns("rating_summary")),
            plotOutput(ns("rating_plot"))
          ),

          tabPanel(
            "Break-Even",
            h3("Crossover Volumes"),
            tableOutput(ns("crossovers")),
            h3("Cheapest Site by Volume Range"),
            tableOutput(ns("ranges")),
            h3("Total Cost at the Planned Volume"),
            tableOutput(ns("at_volume")),
            uiOutput(ns("be_summary")),
            plotOutput(ns("be_plot"), height = "450px")
          )
        )
      )
    )
  )
}


factor_rating_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # ---------- (i) factor rating ----------

    rating <- reactive({
      data <- facility_try(get_table_input(input, "factors"))

      validate(
        need(ncol(data) >= 3,
             "The factor table needs at least 3 columns: Factor, Weight and one site.")
      )

      factor_names <- as.character(data[[1]])
      weights <- suppressWarnings(as.numeric(data[[2]]))
      scores <- as.data.frame(lapply(data[, -(1:2), drop = FALSE],
                                     function(x) suppressWarnings(as.numeric(x))),
                              check.names = FALSE)
      site_names <- names(data)[-(1:2)]

      validate(
        need(all(is.finite(weights)) && all(weights >= 0),
             "Weights must be nonnegative numbers."),
        need(sum(weights) > 0, "The sum of the weights must be positive."),
        need(all(is.finite(as.matrix(scores))),
             "All scores must be numbers (no empty cells).")
      )

      weighted <- as.matrix(scores) * weights
      totals <- colSums(weighted)

      list(factor_names = factor_names, weights = weights,
           scores = scores, site_names = site_names,
           weighted = weighted, totals = totals)
    })

    output$weight_note <- renderUI({
      w <- sum(rating()$weights)
      if (abs(w - 1) < 1e-6 || abs(w - 100) < 1e-6) return(NULL)
      tags$div(class = "alert alert-warning",
               sprintf("The weights sum to %.3f (not 1 or 100). Scores are computed with the weights as entered.", w))
    })

    output$weighted <- renderTable({
      r <- rating()
      out <- data.frame(Factor = r$factor_names, Weight = r$weights,
                        stringsAsFactors = FALSE)
      for (k in seq_along(r$site_names)) {
        out[[paste(r$site_names[k], "Score")]] <- r$scores[[k]]
        out[[paste(r$site_names[k], "Weighted")]] <- r$weighted[, k]
      }
      total_row <- out[1, ]
      total_row[1, ] <- NA
      total_row$Factor <- "Total"
      total_row$Weight <- sum(r$weights)
      for (k in seq_along(r$site_names)) {
        total_row[[paste(r$site_names[k], "Weighted")]] <- r$totals[k]
      }
      rbind(out, total_row)
    }, digits = 2, na = "")

    output$ranking <- renderTable({
      r <- rating()
      ord <- order(r$totals, decreasing = TRUE)
      data.frame(
        Rank = seq_along(ord),
        Site = r$site_names[ord],
        Weighted_Score = r$totals[ord]
      )
    }, digits = 2)

    output$rating_summary <- renderUI({
      r <- rating()
      best <- which.max(r$totals)
      tags$p(style = "font-size:16px;",
             tags$b(r$site_names[best]),
             sprintf(" has the highest weighted score (%.2f) and is the preferred site.",
                     r$totals[best]))
    })

    output$rating_plot <- renderPlot({
      r <- rating()
      cols <- ifelse(r$totals == max(r$totals), "#2F6FB0", "#9ECAE1")
      bp <- barplot(r$totals, names.arg = r$site_names, col = cols,
                    ylab = "Weighted Score", main = "Weighted Score by Site",
                    ylim = c(0, max(r$totals) * 1.15))
      text(bp, r$totals, sprintf("%.2f", r$totals), pos = 3)
    })

    # ---------- (ii) break-even ----------

    breakeven <- reactive({
      data <- facility_try(get_table_input(input, "costs"))

      validate(
        need(ncol(data) >= 3,
             "The cost table needs 3 columns: Site, Fixed Cost, Variable Cost."),
        need(nrow(data) >= 2, "At least two sites are needed.")
      )

      sites <- as.character(data[[1]])
      fixed <- suppressWarnings(as.numeric(data[[2]]))
      variable <- suppressWarnings(as.numeric(data[[3]]))

      validate(
        need(all(is.finite(fixed)) && all(is.finite(variable)),
             "Fixed and variable costs must be numbers."),
        need(all(fixed >= 0) && all(variable >= 0),
             "Costs cannot be negative."),
        need(is.finite(input$volume) && input$volume >= 0,
             "The planned volume must be a nonnegative number.")
      )

      n <- length(sites)

      # crossover volume of every pair of sites
      pairs <- t(combn(n, 2))
      cross <- apply(pairs, 1, function(p) {
        i <- p[1]
        j <- p[2]
        if (variable[i] == variable[j]) return(NA)
        (fixed[j] - fixed[i]) / (variable[i] - variable[j])
      })

      cross_table <- data.frame(
        Site_1 = sites[pairs[, 1]],
        Site_2 = sites[pairs[, 2]],
        Crossover_Volume = cross,
        Total_Cost_at_Crossover = ifelse(
          is.finite(cross),
          fixed[pairs[, 1]] + variable[pairs[, 1]] * cross, NA),
        stringsAsFactors = FALSE
      )
      cross_table$Note <- ifelse(
        is.na(cross), "Parallel lines (no crossover)",
        ifelse(cross < 0, "Outside the feasible range (negative volume)", ""))

      positive <- sort(unique(cross[is.finite(cross) & cross > 0]))

      max_v <- input$max_volume
      if (!is.finite(max_v) || max_v <= 0) {
        max_v <- max(c(positive * 1.5, input$volume * 1.5, 100))
      }

      # cheapest site in each volume range
      breaks <- unique(c(0, positive[positive < max_v], max_v))
      cheapest <- sapply(seq_len(length(breaks) - 1), function(k) {
        mid <- (breaks[k] + breaks[k + 1]) / 2
        which.min(fixed + variable * mid)
      })

      range_table <- data.frame(From = numeric(0), To = numeric(0),
                                Cheapest_Site = character(0),
                                stringsAsFactors = FALSE)
      for (k in seq_along(cheapest)) {
        if (nrow(range_table) > 0 &&
            range_table$Cheapest_Site[nrow(range_table)] == sites[cheapest[k]]) {
          range_table$To[nrow(range_table)] <- breaks[k + 1]
        } else {
          range_table <- rbind(range_table, data.frame(
            From = breaks[k], To = breaks[k + 1],
            Cheapest_Site = sites[cheapest[k]],
            stringsAsFactors = FALSE))
        }
      }
      range_table$To[nrow(range_table)] <- Inf

      costs_v <- fixed + variable * input$volume

      list(sites = sites, fixed = fixed, variable = variable,
           cross_table = cross_table, range_table = range_table,
           max_v = max_v, costs_v = costs_v, positive = positive)
    })

    output$crossovers <- renderTable({
      breakeven()$cross_table
    }, digits = 2, na = "")

    output$ranges <- renderTable({
      t <- breakeven()$range_table
      t$To <- ifelse(is.infinite(t$To), "and above",
                     format(round(t$To, 2), big.mark = ","))
      t$From <- format(round(t$From, 2), big.mark = ",")
      t
    })

    output$at_volume <- renderTable({
      b <- breakeven()
      ord <- order(b$costs_v)
      data.frame(
        Rank = seq_along(ord),
        Site = b$sites[ord],
        Fixed_Cost = b$fixed[ord],
        Variable_Cost = b$variable[ord],
        Total_Cost = b$costs_v[ord]
      )
    }, digits = 2)

    output$be_summary <- renderUI({
      b <- breakeven()
      best <- which.min(b$costs_v)
      tags$p(style = "font-size:16px;",
             sprintf("At a volume of %s units, ",
                     format(input$volume, big.mark = ",")),
             tags$b(b$sites[best]),
             sprintf(" is the cheapest site with a total cost of %s.",
                     format_cell(b$costs_v[best])))
    })

    output$be_plot <- renderPlot({
      b <- breakeven()
      v <- seq(0, b$max_v, length.out = 200)
      palette_cols <- c("#2F6FB0", "#D95F02", "#238B45", "#7570B3",
                        "#E7298A", "#A6761D", "#666666", "#1B9E77")
      cols <- rep(palette_cols, length.out = length(b$sites))

      y_max <- max(b$fixed + b$variable * b$max_v)

      plot(NA, xlim = c(0, b$max_v), ylim = c(0, y_max),
           xlab = "Volume", ylab = "Total Cost",
           main = "Total Cost Lines (Break-Even Analysis)")
      grid()

      for (k in seq_along(b$sites)) {
        lines(v, b$fixed[k] + b$variable[k] * v, col = cols[k], lwd = 2)
      }

      for (p in b$positive[b$positive <= b$max_v]) {
        abline(v = p, lty = 3, col = "grey40")
      }

      abline(v = input$volume, lty = 2, col = "red")
      best <- which.min(b$costs_v)
      points(input$volume, b$costs_v[best], pch = 19, col = "red", cex = 1.4)

      legend("topleft", legend = b$sites, col = cols, lwd = 2, bty = "n")
    })
  })
}
