
# =====================================================
# INVENTORY PLANNING - SINGLE PERIOD (NEWSVENDOR) MODEL
# =====================================================

newsvendor_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("Single Period Model (Newsvendor)"),

    sidebarLayout(
      sidebarPanel(
        inventory_item_ui(ns),

        numericInput(ns("c"), "Unit Cost c", 0.25, min = 0),
        numericInput(ns("p"), "Selling Price p", 0.75, min = 0),
        numericInput(ns("s"), "Salvage Value s (per unsold unit)", 0.10,
                     min = 0),
        numericInput(ns("penalty"),
                     "Penalty Cost per Lost Customer (optional)", 0,
                     min = 0),
        numericInput(ns("u"), "Starting Inventory u", 0, min = 0),

        tags$hr(),
        radioButtons(ns("dist"), "Demand Distribution",
                     choices = c("Normal" = "normal",
                                 "Discrete table" = "discrete"),
                     inline = TRUE),

        conditionalPanel(
          condition = "input.dist == 'normal'", ns = ns,
          numericInput(ns("mu"), "Mean Demand", 11.73, min = 0),
          numericInput(ns("sigma"), "Standard Deviation of Demand", 4.74,
                       min = 0)
        ),

        conditionalPanel(
          condition = "input.dist == 'discrete'", ns = ns,
          radioButtons(ns("disc_source"), "Discrete Demand Data",
                       choices = c("Manual entry" = "manual",
                                   "Upload Excel/CSV" = "upload"),
                       inline = TRUE),
          conditionalPanel(
            condition = "input.disc_source == 'manual'", ns = ns,
            textAreaInput(
              ns("disc_text"),
              "Demand, Probability",
              paste("Demand, Probability", "8, 0.10", "9, 0.15",
                    "10, 0.20", "11, 0.25", "12, 0.15", "13, 0.10",
                    "14, 0.05", sep = "\n"),
              rows = 9)
          ),
          conditionalPanel(
            condition = "input.disc_source == 'upload'", ns = ns,
            fileInput(ns("disc_file"),
                      "Upload Demand Table (Demand, Probability or Frequency)",
                      accept = c(".xlsx", ".xls", ".csv"))
          ),
          helpText("If the second column holds frequencies, they are converted to probabilities.")
        ),

        tags$hr(),
        inventory_download_ui(ns, "download", "Download Policy Table (CSV)")
      ),

      mainPanel(
        uiOutput(ns("summary")),
        uiOutput(ns("notes")),
        h3("Policy Table"),
        tableOutput(ns("policy")),
        h3("Demand Distribution and Critical Ratio"),
        plotOutput(ns("plot"), height = "420px"),
        conditionalPanel(
          condition = "input.dist == 'discrete'", ns = ns,
          h3("Discrete Demand Table"),
          tableOutput(ns("disc_table"))
        )
      )
    )
  )
}


newsvendor_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    inventory_item_server(input, output, session, fields = list(
      c = c("Unit Cost c", "unit cost|^c$|^cost"),
      p = c("Selling Price p", "selling|price|^p$"),
      s = c("Salvage Value s", "salvage|^s$"),
      penalty = c("Penalty Cost", "penalty|lost"),
      mu = c("Mean Demand", "mean|^mu$"),
      sigma = c("Standard Deviation", "std|sd|sigma|deviation"),
      u = c("Starting Inventory u", "start|initial|on hand|^u$")
    ))

    discrete <- reactive({
      if (identical(input$disc_source, "upload")) {
        req(input$disc_file)
        d <- read_forecast_data(input$disc_file$datapath,
                                input$disc_file$name)
      } else {
        d <- read_text_table(input$disc_text)
      }

      validate(need(ncol(d) >= 2,
                    "The demand table needs 2 columns: Demand, Probability."))

      demand <- suppressWarnings(as.numeric(d[[1]]))
      prob <- suppressWarnings(as.numeric(d[[2]]))

      validate(
        need(all(!is.na(demand)) && all(!is.na(prob)),
             "Missing or non-numeric values in the demand table."),
        need(all(demand >= 0) && all(prob >= 0),
             "Demand values and probabilities cannot be negative."),
        need(sum(prob) > 0, "The probabilities must sum to a positive value.")
      )

      note <- NULL
      if (abs(sum(prob) - 1) > 1e-6) {
        note <- sprintf("The second column sums to %s, so it was converted to probabilities.",
                        inv_fmt(sum(prob), 4))
        prob <- prob / sum(prob)
      }

      ord <- order(demand)
      data.frame(Demand = demand[ord], Probability = prob[ord],
                 Cumulative = cumsum(prob[ord]),
                 note = if (is.null(note)) "" else note,
                 stringsAsFactors = FALSE)
    })

    results <- reactive({
      validate(
        inventory_check(list(
          "Unit cost c" = input$c,
          "Selling price p" = input$p,
          "Salvage value s" = input$s,
          "Penalty cost" = input$penalty,
          "Starting inventory u" = input$u
        ), allow_zero = c("Salvage value s", "Penalty cost",
                          "Starting inventory u")),
        need(input$p > input$c,
             "The selling price p must be greater than the unit cost c."),
        need(input$s < input$c,
             "The salvage value s must be smaller than the unit cost c.")
      )

      co <- input$c - input$s
      cu <- input$p - input$c + input$penalty
      cr <- cu / (cu + co)

      if (identical(input$dist, "normal")) {
        validate(inventory_check(list(
          "Mean demand" = input$mu,
          "Standard deviation" = input$sigma
        )))

        mu <- input$mu
        sigma <- input$sigma
        z <- qnorm(cr)
        q_star <- mu + z * sigma

        expected_short <- function(Q) {
          zz <- (Q - mu) / sigma
          sigma * (dnorm(zz) - zz * (1 - pnorm(zz)))
        }
        mean_d <- mu
      } else {
        d <- discrete()
        idx <- which(d$Cumulative >= cr - 1e-9)[1]
        q_star <- d$Demand[idx]
        z <- NA

        expected_short <- function(Q) {
          sum(d$Probability * pmax(d$Demand - Q, 0))
        }
        mean_d <- sum(d$Probability * d$Demand)
      }

      evaluate <- function(Q) {
        short <- expected_short(Q)
        over <- Q - mean_d + short
        sold <- mean_d - short
        cost <- co * over + cu * short
        profit <- input$p * sold + input$s * over - input$c * Q -
          input$penalty * short
        c(Q = Q, over = over, short = short, cost = cost,
          profit = profit)
      }

      q_round <- ceiling(q_star - 1e-9)
      order_qty <- max(q_round - input$u, 0)

      list(co = co, cu = cu, cr = cr, z = z, q_star = q_star,
           q_round = q_round, order_qty = order_qty,
           exact = evaluate(q_star), rounded = evaluate(q_round),
           mean_d = mean_d)
    })

    policy_table <- reactive({
      r <- results()
      data.frame(
        Measure = c("Overage cost co = c - s",
                    "Underage cost cu = p - c + penalty",
                    "Critical ratio cu / (cu + co)",
                    "z value (normal demand)",
                    "Optimal quantity Q* (order up to)",
                    "Q* rounded up",
                    "Starting inventory u",
                    "Units to order = Q - u",
                    "Expected units left over",
                    "Expected units short",
                    "Expected overage + underage cost",
                    "Expected profit"),
        Exact = c(r$co, r$cu, r$cr, r$z, r$q_star, NA, input$u,
                  max(r$q_star - input$u, 0), r$exact["over"],
                  r$exact["short"], r$exact["cost"], r$exact["profit"]),
        Rounded_Policy = c(r$co, r$cu, r$cr, r$z, r$q_star, r$q_round,
                           input$u, r$order_qty, r$rounded["over"],
                           r$rounded["short"], r$rounded["cost"],
                           r$rounded["profit"]),
        stringsAsFactors = FALSE
      )
    })

    output$summary <- renderUI({
      r <- results()
      text <- if (input$u > 0) {
        sprintf("Stock up to %s units: with %s units on hand, order %s units. The critical ratio is %s and the expected profit is %s.",
                inv_fmt(r$q_round, 0), inv_fmt(input$u, 0),
                inv_fmt(r$order_qty, 0), inv_fmt(r$cr, 3),
                inv_fmt(r$rounded["profit"]))
      } else {
        sprintf("Order %s units for the period. The critical ratio is %s and the expected profit is %s.",
                inv_fmt(r$q_round, 0), inv_fmt(r$cr, 3),
                inv_fmt(r$rounded["profit"]))
      }
      policy_summary_box(text)
    })

    output$notes <- renderUI({
      notes <- character(0)
      if (identical(input$dist, "discrete")) {
        n <- discrete()$note[1]
        if (nzchar(n)) notes <- c(notes, n)
      }
      r <- results()
      if (input$u >= r$q_round) {
        notes <- c(notes, "The starting inventory already covers Q*, so no order is needed.")
      }
      if (length(notes) == 0) return(NULL)
      tags$div(class = "alert alert-info", lapply(notes, tags$p))
    })

    output$policy <- renderTable({
      policy_table()
    }, digits = 3, na = "-")

    output$disc_table <- renderTable({
      d <- discrete()
      d$note <- NULL
      d
    }, digits = 3)

    output$plot <- renderPlot({
      r <- results()

      if (identical(input$dist, "normal")) {
        mu <- input$mu
        sigma <- input$sigma
        x <- seq(mu - 4 * sigma, mu + 4 * sigma, length.out = 400)
        y <- dnorm(x, mu, sigma)

        plot(x, y, type = "l", lwd = 2, col = "#2F6FB0",
             xlab = "Demand", ylab = "Density",
             main = sprintf("Normal Demand: P(D <= Q*) = critical ratio = %.3f",
                            r$cr))
        grid()
        shade <- x <= r$q_star
        polygon(c(x[shade], r$q_star, r$q_star),
                c(y[shade], dnorm(r$q_star, mu, sigma), 0),
                col = adjustcolor("#2F6FB0", 0.25), border = NA)
        abline(v = r$q_star, col = "red", lwd = 2)
        abline(v = r$q_round, col = "red", lty = 2)
        legend("topright",
               legend = c(sprintf("Q* = %.2f", r$q_star),
                          sprintf("Rounded Q = %d", r$q_round)),
               col = "red", lty = c(1, 2), lwd = c(2, 1), bty = "n")
      } else {
        d <- discrete()
        old_par <- par(mfrow = c(1, 2))
        on.exit(par(old_par))

        cols <- ifelse(d$Demand == r$q_star, "#D95F02", "#9ECAE1")
        barplot(d$Probability, names.arg = d$Demand, col = cols,
                xlab = "Demand", ylab = "Probability",
                main = "Demand Probabilities")

        plot(d$Demand, d$Cumulative, type = "s", lwd = 2,
             col = "#2F6FB0", ylim = c(0, 1),
             xlab = "Demand", ylab = "Cumulative Probability F(Q)",
             main = "Cumulative Distribution")
        points(d$Demand, d$Cumulative, pch = 19, col = "#2F6FB0")
        grid()
        abline(h = r$cr, col = "red", lty = 2)
        abline(v = r$q_star, col = "#D95F02", lwd = 2)
        legend("bottomright",
               legend = c(sprintf("Critical ratio = %.3f", r$cr),
                          sprintf("Q* = %s", inv_fmt(r$q_star))),
               col = c("red", "#D95F02"), lty = c(2, 1), bty = "n")
      }
    })

    output$download <- inventory_download(policy_table, "newsvendor_policy")
  })
}
