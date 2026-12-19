
# =====================================================
# INVENTORY PLANNING - PRODUCTION LOT SIZE (EPQ)
# =====================================================

epq_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("Production Lot Size (EPQ)"),

    sidebarLayout(
      sidebarPanel(
        inventory_item_ui(ns),

        numericInput(ns("lambda"), "Demand Rate (units per demand time unit)",
                     1000, min = 0),
        numericInput(ns("P"), "Production Rate P (units per demand time unit)",
                     4000, min = 0),
        numericInput(ns("K"), "Setup Cost K per Production Run", 100,
                     min = 0),
        inventory_holding_ui(ns, h = 2, I = 0.2, c = 10),

        tags$hr(),
        inventory_time_ui(ns, lead_time = FALSE),

        numericInput(ns("cycles"), "Cycles to Show on the Plot", 3,
                     min = 1, max = 20, step = 1),

        tags$hr(),
        inventory_download_ui(ns, "download", "Download Policy Table (CSV)")
      ),

      mainPanel(
        uiOutput(ns("summary")),
        h3("Policy Table"),
        tableOutput(ns("policy")),
        h3("Inventory Level over Time"),
        plotOutput(ns("plot"), height = "430px")
      )
    )
  )
}


epq_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    inventory_item_server(input, output, session, fields = list(
      lambda = c("Demand", "demand"),
      P = c("Production Rate P", "production|^p$"),
      K = c("Setup Cost K", "setup|order|^k$"),
      h = c("Holding Cost h", "holding|^h$"),
      I = c("Interest Rate I", "interest|rate|^i$"),
      c = c("Unit Cost c", "unit cost|^c$|cost per unit")
    ))

    results <- reactive({
      h <- get_holding_cost(input)

      validate(
        inventory_check(list(
          "Demand rate" = input$lambda,
          "Production rate P" = input$P,
          "Setup cost K" = input$K,
          "Holding cost h" = h,
          "Working days per year" = input$work_days
        )),
        need(input$P > input$lambda,
             "The production rate P must be greater than the demand rate (P > lambda); otherwise the plant cannot build up inventory.")
      )

      ppy <- periods_per_year(input$demand_unit, input$work_days)
      lam <- input$lambda * ppy
      P <- input$P * ppy
      K <- input$K
      h_prime <- h * (1 - lam / P)

      q_star <- sqrt(2 * K * lam / h_prime)
      q_round <- ceiling(q_star - 1e-9)

      measures <- function(Q) {
        uptime <- Q / P
        cycle <- Q / lam
        h_max <- Q * (1 - lam / P)
        c(Q = Q,
          runs = lam / Q,
          cycle = cycle,
          uptime = uptime,
          downtime = cycle - uptime,
          h_max = h_max,
          setup = K * lam / Q,
          holding = h * h_max / 2,
          total = K * lam / Q + h * h_max / 2)
      }

      list(lam = lam, P = P, h = h, h_prime = h_prime, ppy = ppy,
           q_star = q_star, q_round = q_round,
           exact = measures(q_star), rounded = measures(q_round))
    })

    policy_table <- reactive({
      r <- results()
      u <- input$demand_unit
      rows <- c("Q", "runs", "cycle", "uptime", "downtime", "h_max",
                "setup", "holding", "total")
      to_unit <- c(1, 1, r$ppy, r$ppy, r$ppy, 1, 1, 1, 1)
      data.frame(
        Measure = c("Lot size Q", "Production runs per year",
                    paste0("Cycle time T (", u, "s)"),
                    paste0("Uptime T1 = Q / P (", u, "s)"),
                    paste0("Downtime T2 = T - T1 (", u, "s)"),
                    "Maximum inventory H = Q (1 - lambda / P)",
                    "Annual setup cost", "Annual holding cost",
                    "Annual total cost"),
        EPQ_Exact = r$exact[rows] * to_unit,
        Rounded_Policy = r$rounded[rows] * to_unit,
        stringsAsFactors = FALSE
      )
    })

    output$summary <- renderUI({
      r <- results()
      u <- input$demand_unit
      wd <- input$work_days
      policy_summary_box(sprintf(
        "Produce %s units per run; production takes %s and the line is free for %s, so a new run starts about every %s. The maximum stock is %s units and the annual cost is %s.",
        inv_fmt(r$q_round, 0),
        format_duration(r$rounded["uptime"], u, wd),
        format_duration(r$rounded["downtime"], u, wd),
        format_duration(r$rounded["cycle"], u, wd),
        inv_fmt(r$rounded["h_max"], 0),
        inv_fmt(r$rounded["total"])))
    })

    output$policy <- renderTable({
      policy_table()
    }, digits = 2)

    output$plot <- renderPlot({
      r <- results()
      m <- r$rounded
      T1 <- m["uptime"] * r$ppy
      Tc <- m["cycle"] * r$ppy
      H <- m["h_max"]
      n <- max(1, round(input$cycles))

      starts <- (0:(n - 1)) * Tc
      x <- as.vector(rbind(starts, starts + T1, starts + Tc))
      y <- rep(c(0, H, 0), n)

      plot(x, y, type = "l", lwd = 2, col = "#2F6FB0",
           ylim = c(0, H * 1.15),
           xlab = paste0("Time (", input$demand_unit, "s)"),
           ylab = "Inventory Level (units)",
           main = sprintf("EPQ Inventory Level: Q = %s, maximum inventory = %s",
                          inv_fmt(r$q_round, 0), inv_fmt(H, 0)))
      grid()

      for (s in starts) {
        rect(s, 0, s + T1, H * 1.1, col = adjustcolor("#238B45", 0.12),
             border = NA)
      }
      abline(h = H, lty = 2, col = "grey40")

      legend("topright",
             legend = c("Inventory level", "Uptime (producing)",
                        "Maximum inventory"),
             col = c("#2F6FB0", adjustcolor("#238B45", 0.4), "grey40"),
             lty = c(1, NA, 2), pch = c(NA, 15, NA), pt.cex = 2,
             bty = "n")
    })

    output$download <- inventory_download(policy_table, "epq_policy")
  })
}
