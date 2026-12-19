
# =====================================================
# INVENTORY PLANNING - ALL-UNITS QUANTITY DISCOUNT
# =====================================================

quantity_discount_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("All-Units Quantity Discount"),

    sidebarLayout(
      sidebarPanel(
        inventory_item_ui(ns),

        numericInput(ns("lambda"), "Demand Rate (units per demand time unit)",
                     600, min = 0),
        numericInput(ns("K"), "Ordering Cost K per Order", 8, min = 0),

        radioButtons(ns("h_mode"), "Holding Cost Input",
                     choices = c("I x unit price" = "rate",
                                 "Constant h" = "direct"),
                     inline = TRUE),
        conditionalPanel(
          condition = "input.h_mode == 'rate'", ns = ns,
          numericInput(ns("I"), "Annual Interest Rate I (e.g. 0.20)", 0.20,
                       min = 0)
        ),
        conditionalPanel(
          condition = "input.h_mode == 'direct'", ns = ns,
          numericInput(ns("h"), "Holding Cost h (per unit per year)", 0.06,
                       min = 0)
        ),

        tags$hr(),
        h4("Price Breaks"),
        numericInput(ns("n_breaks"), "Number of Price Ranges", 3,
                     min = 1, max = 20, step = 1),
        helpText("Range k starts at 'From Quantity' and ends just before the next range. The first range should start at 0."),
        uiOutput(ns("break_inputs")),
        fileInput(ns("breaks_file"),
                  "Or Load Price Breaks from Excel/CSV (From, Price)",
                  accept = c(".xlsx", ".xls", ".csv")),

        tags$hr(),
        inventory_time_ui(ns, lead_time = FALSE),

        tags$hr(),
        inventory_download_ui(ns, "download", "Download Policy Table (CSV)")
      ),

      mainPanel(
        uiOutput(ns("summary")),
        h3("Candidate Order Quantities"),
        tableOutput(ns("candidates")),
        uiOutput(ns("rounding_note")),
        h3("Annual Cost Curves"),
        plotOutput(ns("plot"), height = "450px")
      )
    )
  )
}


quantity_discount_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    inventory_item_server(input, output, session, fields = list(
      lambda = c("Demand", "demand"),
      K = c("Ordering Cost K", "order|setup|^k$"),
      I = c("Interest Rate I", "interest|rate|^i$"),
      h = c("Holding Cost h", "holding|^h$")
    ))

    # ---------- editable price-break table ----------

    state <- reactiveValues(
      base = data.frame(From = c(0, 500, 1000),
                        Price = c(0.30, 0.29, 0.28)),
      version = 0
    )
    rendered_version <- -1

    observeEvent(input$breaks_file, {
      d <- read_forecast_data(input$breaks_file$datapath,
                              input$breaks_file$name)
      if (ncol(d) < 2) {
        showNotification("The price-break file needs 2 columns: From, Price.",
                         type = "error")
        return()
      }
      new_base <- data.frame(
        From = suppressWarnings(as.numeric(d[[1]])),
        Price = suppressWarnings(as.numeric(d[[2]]))
      )
      state$base <- new_base
      state$version <- state$version + 1
      updateNumericInput(session, "n_breaks", value = nrow(new_base))
    })

    output$break_inputs <- renderUI({
      req(input$n_breaks)
      base <- state$base
      use_base <- state$version != rendered_version
      rendered_version <<- state$version

      n <- if (use_base) nrow(base) else
        max(1, min(20, round(input$n_breaks)))

      value_for <- function(prefix, k, column) {
        current <- isolate(input[[paste0(prefix, k)]])
        if (!use_base && !is.null(current)) return(current)
        if (k <= nrow(base)) base[[column]][k] else NA
      }

      rows <- lapply(seq_len(n), function(k) {
        fluidRow(
          column(6, numericInput(
            ns(paste0("from_", k)),
            if (k == 1) "From Quantity" else NULL,
            value_for("from_", k, "From"), min = 0)),
          column(6, numericInput(
            ns(paste0("price_", k)),
            if (k == 1) "Unit Price" else NULL,
            value_for("price_", k, "Price"), min = 0))
        )
      })

      do.call(tagList, rows)
    })

    breaks <- reactive({
      req(input$n_breaks)
      n <- max(1, min(20, round(input$n_breaks)))
      from <- sapply(seq_len(n), function(k) {
        v <- input[[paste0("from_", k)]]
        if (is.null(v)) NA else v
      })
      price <- sapply(seq_len(n), function(k) {
        v <- input[[paste0("price_", k)]]
        if (is.null(v)) NA else v
      })

      validate(
        need(all(!is.na(from)) && all(!is.na(price)),
             "Missing value in the price-break table."),
        need(all(from >= 0) && all(price > 0),
             "Quantities cannot be negative and prices must be positive."),
        need(n == 1 || all(diff(from) > 0),
             "Price breaks are not in increasing order: each 'From Quantity' must be larger than the one above it.")
      )

      data.frame(From = from, To = c(from[-1], Inf), Price = price)
    })

    # ---------- calculation ----------

    results <- reactive({
      b <- breaks()

      validate(
        inventory_check(list(
          "Demand rate" = input$lambda,
          "Ordering cost K" = input$K,
          "Working days per year" = input$work_days
        )),
        if (identical(input$h_mode, "rate"))
          inventory_check(list("Interest rate I" = input$I))
        else
          inventory_check(list("Holding cost h" = input$h))
      )

      lam <- input$lambda *
        periods_per_year(input$demand_unit, input$work_days)
      K <- input$K

      holding_of <- function(price) {
        if (identical(input$h_mode, "rate")) input$I * price
        else rep(input$h, length(price))
      }

      price_of <- function(Q) {
        idx <- findInterval(Q, b$From)
        idx[!is.na(idx) & idx < 1] <- 1
        b$Price[idx]
      }

      total_cost <- function(Q) {
        p <- price_of(Q)
        lam * p + K * lam / Q + holding_of(p) * Q / 2
      }

      h_k <- holding_of(b$Price)
      eoq <- sqrt(2 * K * lam / h_k)
      realizable <- eoq >= b$From & eoq < b$To

      candidate <- ifelse(realizable, eoq,
                          ifelse(eoq < b$From, b$From, NA))
      candidate[!is.na(candidate) & candidate <= 0] <- NA
      candidate_round <- ceiling(candidate - 1e-9)

      cand_price <- ifelse(is.na(candidate_round), NA,
                           price_of(pmax(candidate_round, 1e-9)))

      purchase <- lam * cand_price
      ordering <- K * lam / candidate_round
      holding <- holding_of(cand_price) * candidate_round / 2
      total <- purchase + ordering + holding

      best <- which.min(total)

      note <- ifelse(realizable, "EOQ is in its range",
                     ifelse(eoq < b$From,
                            "EOQ below the range: order the break quantity",
                            "EOQ above the range: not a candidate"))

      table <- data.frame(
        Range = seq_len(nrow(b)),
        From = b$From,
        To = ifelse(is.infinite(b$To), "and above",
                    format(b$To - 1, big.mark = ",", trim = TRUE)),
        Unit_Price = b$Price,
        Holding_h = h_k,
        EOQ = eoq,
        Realizable = ifelse(realizable, "Yes", "No"),
        Candidate_Q = candidate_round,
        Purchase_Cost = purchase,
        Ordering_Cost = ordering,
        Holding_Cost = holding,
        Total_Annual_Cost = total,
        Note = note,
        Best = ifelse(seq_len(nrow(b)) == best, "<- BEST", ""),
        stringsAsFactors = FALSE
      )

      list(b = b, lam = lam, K = K, eoq = eoq, h_k = h_k,
           candidate = candidate, candidate_round = candidate_round,
           total = total, best = best, table = table,
           total_cost = total_cost,
           best_q = candidate_round[best],
           best_price = cand_price[best],
           best_cost = total[best])
    })

    output$summary <- renderUI({
      r <- results()
      validate(need(length(r$best) == 1,
                    "No feasible candidate order quantity was found."))
      policy_summary_box(sprintf(
        "Order %s units at a time at the unit price of %s; this costs %s per year (purchase cost included) and an order is placed about every %s.",
        inv_fmt(r$best_q, 0), inv_fmt(r$best_price, 4),
        inv_fmt(r$best_cost),
        format_duration(r$best_q / r$lam, input$demand_unit,
                        input$work_days)))
    })

    output$candidates <- renderTable({
      results()$table
    }, digits = 2, na = "-")

    output$rounding_note <- renderUI({
      helpText("Candidate quantities are rounded up to whole units and the costs are computed for the rounded quantities, using the price that applies to that quantity.")
    })

    output$plot <- renderPlot({
      r <- results()
      b <- r$b
      lam <- r$lam
      K <- r$K

      q_max <- max(c(r$eoq, b$From) * 1.6, 10, na.rm = TRUE)
      q <- seq(max(1, q_max / 400), q_max, length.out = 400)

      cols <- rep(c("#2F6FB0", "#D95F02", "#238B45", "#7570B3",
                    "#E7298A", "#A6761D", "#666666", "#1B9E77"),
                  length.out = nrow(b))

      curves <- sapply(seq_len(nrow(b)), function(k) {
        lam * b$Price[k] + K * lam / q + r$h_k[k] * q / 2
      })

      y_min <- min(curves)
      y_top <- max(lam * b$Price) + 3 * max(sqrt(2 * K * lam * r$h_k))
      y_top <- min(max(curves), max(y_top, y_min * 1.02))

      plot(NA, xlim = c(0, q_max), ylim = c(y_min * 0.995, y_top),
           xlab = "Order Quantity Q", ylab = "Total Annual Cost",
           main = "Annual Cost Curves for Each Price (solid = valid range)")
      grid()

      for (k in seq_len(nrow(b))) {
        lines(q, curves[, k], col = cols[k], lty = 3)
        in_range <- q >= b$From[k] & q < b$To[k]
        if (any(in_range)) {
          lines(q[in_range], curves[in_range, k], col = cols[k], lwd = 3)
        }
      }

      abline(v = b$From[b$From > 0], lty = 2, col = "grey60")

      ok <- !is.na(r$candidate_round)
      points(r$candidate_round[ok], r$total[ok], pch = 19, cex = 1.3)
      points(r$best_q, r$best_cost, pch = 8, col = "red", cex = 2.5,
             lwd = 2)

      legend("topright",
             legend = c(paste("Price", b$Price), "Candidate",
                        "Best order quantity"),
             col = c(cols, "black", "red"),
             lty = c(rep(1, nrow(b)), NA, NA),
             lwd = c(rep(3, nrow(b)), NA, NA),
             pch = c(rep(NA, nrow(b)), 19, 8), bty = "n")
    })

    output$download <- inventory_download(
      function() results()$table, "quantity_discount_policy")
  })
}
