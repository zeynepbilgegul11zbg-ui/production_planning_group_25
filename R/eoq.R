
# =====================================================
# INVENTORY PLANNING - EOQ AND REORDER POINT
# =====================================================

eoq_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("Economic Order Quantity (EOQ) and Reorder Point"),

    sidebarLayout(
      sidebarPanel(
        inventory_item_ui(ns),

        numericInput(ns("lambda"), "Demand Rate (units per demand time unit)",
                     1000, min = 0),
        numericInput(ns("K"), "Ordering (Setup) Cost K per Order", 50,
                     min = 0),
        inventory_holding_ui(ns, h = 2, I = 0.2, c = 10),
        numericInput(ns("lead"), "Lead Time (in lead time unit)", 2,
                     min = 0),

        tags$hr(),
        inventory_time_ui(ns, lead_time = TRUE),

        numericInput(ns("cycles"), "Cycles to Show on the Plot", 4,
                     min = 1, max = 20, step = 1),

        tags$hr(),
        inventory_download_ui(ns, "download", "Download Policy Table (CSV)")
      ),

      mainPanel(
        uiOutput(ns("summary")),
        h3("Policy Table"),
        tableOutput(ns("policy")),
        h3("Reorder Point"),
        tableOutput(ns("reorder")),
        h3("Inventory Level over Time"),
        plotOutput(ns("plot"), height = "430px")
      )
    )
  )
}


eoq_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    inventory_item_server(input, output, session, fields = list(
      lambda = c("Demand", "demand"),
      K = c("Ordering Cost K", "order|setup|^k$"),
      h = c("Holding Cost h", "holding|^h$"),
      I = c("Interest Rate I", "interest|rate|^i$"),
      c = c("Unit Cost c", "unit cost|^c$|cost per unit|price"),
      lead = c("Lead Time", "lead")
    ))

    results <- reactive({
      h <- get_holding_cost(input)

      validate(
        inventory_check(list(
          "Demand rate" = input$lambda,
          "Ordering cost K" = input$K,
          "Holding cost h" = h,
          "Lead time" = input$lead,
          "Working days per year" = input$work_days
        ), allow_zero = c("Lead time"))
      )

      ppy_d <- periods_per_year(input$demand_unit, input$work_days)
      ppy_l <- periods_per_year(input$lead_unit, input$work_days)

      lam <- input$lambda * ppy_d          # units per year
      tau <- input$lead / ppy_l            # years
      K <- input$K

      q_star <- sqrt(2 * K * lam / h)
      q_round <- ceiling(q_star - 1e-9)

      policy_row <- function(Q) {
        c(Q = Q,
          orders = lam / Q,
          cycle = Q / lam,
          ordering = K * lam / Q,
          holding = h * Q / 2,
          total = K * lam / Q + h * Q / 2)
      }

      exact <- policy_row(q_star)
      rounded <- policy_row(q_round)

      # reorder point with the rounded policy
      T_cycle <- q_round / lam
      on_the_way <- floor(tau / T_cycle + 1e-9)
      tau_eff <- tau - on_the_way * T_cycle
      if (tau_eff < 0) tau_eff <- 0
      r_exact <- lam * tau_eff
      r_round <- ceiling(r_exact - 1e-9)

      list(lam = lam, tau = tau, h = h, K = K,
           q_star = q_star, q_round = q_round,
           exact = exact, rounded = rounded,
           T_cycle = T_cycle, on_the_way = on_the_way,
           tau_eff = tau_eff, r_exact = r_exact, r_round = r_round,
           ppy_d = ppy_d)
    })

    policy_table <- reactive({
      r <- results()
      u <- input$demand_unit
      wd <- input$work_days
      data.frame(
        Measure = c(
          "Annual demand (units/year)",
          "Holding cost h (per unit per year)",
          "Order quantity Q",
          "Orders per year",
          paste0("Time between orders (", u, "s)"),
          "Annual ordering cost",
          "Annual holding cost",
          "Annual total cost",
          "Lead time demand (units)",
          "Orders already on the way",
          "Reorder point R (units)"
        ),
        EOQ_Exact = c(
          r$lam, r$h, r$exact["Q"], r$exact["orders"],
          r$exact["cycle"] * r$ppy_d, r$exact["ordering"],
          r$exact["holding"], r$exact["total"],
          r$lam * r$tau, r$on_the_way, r$r_exact
        ),
        Rounded_Policy = c(
          r$lam, r$h, r$rounded["Q"], r$rounded["orders"],
          r$rounded["cycle"] * r$ppy_d, r$rounded["ordering"],
          r$rounded["holding"], r$rounded["total"],
          r$lam * r$tau, r$on_the_way, r$r_round
        ),
        stringsAsFactors = FALSE
      )
    })

    output$summary <- renderUI({
      r <- results()
      text <- sprintf(
        "Order %s units when the stock falls to %s units; this happens about every %s. The annual cost of this policy is %s.",
        inv_fmt(r$q_round, 0), inv_fmt(r$r_round, 0),
        format_duration(r$T_cycle, input$demand_unit, input$work_days),
        inv_fmt(r$rounded["total"]))
      if (r$on_the_way > 0) {
        text <- paste(text, sprintf(
          "Because the lead time is longer than the cycle time, %d order(s) are already on the way when a new order is placed.",
          r$on_the_way))
      }
      policy_summary_box(text)
    })

    output$policy <- renderTable({
      policy_table()
    }, digits = 2)

    output$reorder <- renderTable({
      r <- results()
      data.frame(
        Measure = c("Lead time (years)", "Cycle time T (years)",
                    "Lead time / cycle time",
                    "Orders on the way = floor(tau / T)",
                    "Effective lead time tau' = tau - n T (years)",
                    "R = lambda x tau' (exact)", "R (rounded up)"),
        Value = c(r$tau, r$T_cycle, r$tau / r$T_cycle, r$on_the_way,
                  r$tau_eff, r$r_exact, r$r_round)
      )
    }, digits = 4)

    output$plot <- renderPlot({
      r <- results()
      Q <- r$q_round
      R <- r$r_round
      lam_u <- r$lam / r$ppy_d          # demand per demand time unit
      Tu <- Q / lam_u                   # cycle in demand time unit
      lead_u <- r$tau * r$ppy_d         # lead time in demand time unit
      n <- max(1, round(input$cycles))

      x <- as.vector(rbind((0:(n - 1)) * Tu, (1:n) * Tu))
      y <- rep(c(Q, 0), n)
      x_full <- as.vector(rbind(x[c(TRUE, FALSE)], x[c(FALSE, TRUE)],
                                x[c(FALSE, TRUE)]))
      y_full <- as.vector(rbind(rep(Q, n), rep(0, n), rep(Q, n)))

      plot(x_full, y_full, type = "l", lwd = 2, col = "#2F6FB0",
           xlim = c(0, n * Tu), ylim = c(0, Q * 1.15),
           xlab = paste0("Time (", input$demand_unit, "s)"),
           ylab = "Inventory Level (units)",
           main = sprintf("Inventory Level: Q = %s, R = %s",
                          inv_fmt(Q, 0), inv_fmt(R, 0)))
      grid()
      abline(h = R, lty = 2, col = "#D95F02", lwd = 2)

      # order placement times: when the stock reaches R
      order_times <- (0:(n - 1)) * Tu + (Q - R) / lam_u
      order_times <- order_times[order_times <= n * Tu]
      points(order_times, rep(R, length(order_times)), pch = 25,
             bg = "#D95F02", col = "#D95F02", cex = 1.5)

      arrival <- order_times + lead_u
      keep <- arrival <= n * Tu + 1e-9
      if (any(keep)) {
        arrows(order_times[keep], R * 0.5 + Q * 0.05,
               arrival[keep], R * 0.5 + Q * 0.05,
               length = 0.08, col = "grey40")
      }

      legend("topright",
             legend = c("Inventory level", "Reorder point R",
                        "Order placed", "Lead time"),
             col = c("#2F6FB0", "#D95F02", "#D95F02", "grey40"),
             lty = c(1, 2, NA, 1), pch = c(NA, NA, 25, NA),
             pt.bg = c(NA, NA, "#D95F02", NA), bty = "n")
    })

    output$download <- inventory_download(policy_table, "eoq_policy")
  })
}
