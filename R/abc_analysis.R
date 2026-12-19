
# =====================================================
# INVENTORY PLANNING - ABC ANALYSIS
# =====================================================

abc_analysis_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("ABC Analysis"),

    sidebarLayout(
      sidebarPanel(
        radioButtons(ns("source"), "Item List",
                     choices = c("Upload Excel/CSV" = "upload",
                                 "Manual entry" = "manual"),
                     inline = TRUE),

        conditionalPanel(
          condition = "input.source == 'upload'", ns = ns,
          fileInput(ns("file"), "Upload Item List (Excel/CSV)",
                    accept = c(".xlsx", ".xls", ".csv")),
          uiOutput(ns("columns"))
        ),

        conditionalPanel(
          condition = "input.source == 'manual'", ns = ns,
          textAreaInput(
            ns("manual"),
            "Item Code, Annual Demand, Unit Cost",
            paste(
              "Item, Demand, Unit Cost",
              "I-101, 3200, 12.50",
              "I-102, 150, 410.00",
              "I-103, 9000, 0.90",
              "I-104, 640, 55.00",
              "I-105, 24000, 2.10",
              "I-106, 85, 1200.00",
              "I-107, 1300, 6.40",
              "I-108, 500, 18.00",
              "I-109, 70, 35.00",
              "I-110, 2200, 3.75",
              sep = "\n"
            ),
            rows = 12
          )
        ),

        numericInput(ns("a_limit"), "Class A Limit (% of $ volume)", 80,
                     min = 1, max = 100),
        numericInput(ns("b_limit"), "Class B Limit (% of $ volume)", 95,
                     min = 1, max = 100),

        tags$hr(),
        inventory_download_ui(ns, "download", "Download ABC Table (CSV)")
      ),

      mainPanel(
        uiOutput(ns("summary")),
        h3("Class Summary"),
        tableOutput(ns("class_table")),
        h3("Pareto Chart"),
        plotOutput(ns("pareto"), height = "450px"),
        h3("ABC Table"),
        tableOutput(ns("abc_table"))
      )
    )
  )
}


abc_analysis_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    uploaded <- reactive({
      req(input$file)
      read_forecast_data(input$file$datapath, input$file$name)
    })

    output$columns <- renderUI({
      d <- uploaded()
      ns <- session$ns
      cols <- names(d)
      pick <- function(pattern, default) {
        hit <- cols[grepl(pattern, tolower(cols))]
        if (length(hit) > 0) hit[1] else cols[min(default, length(cols))]
      }
      tagList(
        selectInput(ns("item_col"), "Item Code Column", cols,
                    selected = pick("item|code|sku|part", 1)),
        selectInput(ns("demand_col"), "Annual Demand Column", cols,
                    selected = pick("demand|usage|quantity", 2)),
        selectInput(ns("cost_col"), "Unit Cost Column", cols,
                    selected = pick("cost|price", 3))
      )
    })

    items <- reactive({
      if (identical(input$source, "upload")) {
        d <- uploaded()
        req(input$item_col, input$demand_col, input$cost_col)
        validate(need(
          length(unique(c(input$item_col, input$demand_col,
                          input$cost_col))) == 3,
          "Item code, demand and unit cost must be different columns."))
        item <- d[[input$item_col]]
        demand <- d[[input$demand_col]]
        cost <- d[[input$cost_col]]
      } else {
        d <- read_text_table(input$manual)
        validate(need(ncol(d) >= 3,
                      "The table needs 3 columns: Item Code, Annual Demand, Unit Cost."))
        item <- d[[1]]
        demand <- d[[2]]
        cost <- d[[3]]
      }

      demand <- suppressWarnings(as.numeric(demand))
      cost <- suppressWarnings(as.numeric(cost))

      validate(
        need(length(demand) > 0, "The item list is empty."),
        need(all(!is.na(demand)) && all(!is.na(cost)),
             "Missing or non-numeric demand or unit cost values were found."),
        need(all(demand >= 0) && all(cost >= 0),
             "Demand and unit cost cannot be negative."),
        need(sum(demand * cost) > 0,
             "The total $ volume must be greater than zero.")
      )

      data.frame(Item = as.character(item), Demand = demand, Cost = cost,
                 stringsAsFactors = FALSE)
    })

    abc <- reactive({
      it <- items()
      a <- input$a_limit
      b <- input$b_limit

      validate(
        need(is.finite(a) && is.finite(b), "Enter both class limits."),
        need(a > 0 && a < b && b <= 100,
             "Class limits must satisfy 0 < A limit < B limit <= 100.")
      )

      volume <- it$Demand * it$Cost
      ord <- order(volume, decreasing = TRUE)
      volume_sorted <- volume[ord]
      pct <- 100 * volume_sorted / sum(volume)
      cum_pct <- cumsum(pct)

      cls <- ifelse(cum_pct <= a + 1e-9, "A",
                      ifelse(cum_pct <= b + 1e-9, "B", "C"))
      # the largest item is always in class A
      cls[1] <- "A"

      data.frame(
        Rank = seq_along(ord),
        Item = it$Item[ord],
        Annual_Demand = it$Demand[ord],
        Unit_Cost = it$Cost[ord],
        Dollar_Volume = volume_sorted,
        Percent_of_Volume = pct,
        Cumulative_Percent = cum_pct,
        Percent_of_Items = 100 * seq_along(ord) / length(ord),
        Class = cls,
        stringsAsFactors = FALSE
      )
    })

    class_summary <- reactive({
      t <- abc()
      classes <- c("A", "B", "C")
      data.frame(
        Class = classes,
        Number_of_Items = sapply(classes, function(k) sum(t$Class == k)),
        Percent_of_Items = sapply(classes, function(k)
          100 * mean(t$Class == k)),
        Dollar_Volume = sapply(classes, function(k)
          sum(t$Dollar_Volume[t$Class == k])),
        Percent_of_Volume = sapply(classes, function(k)
          sum(t$Percent_of_Volume[t$Class == k])),
        row.names = NULL
      )
    })

    output$summary <- renderUI({
      s <- class_summary()
      policy_summary_box(sprintf(
        "%d A items (%.0f%% of the items) make up %.1f%% of the $ volume; control them most closely. %d B items and %d C items make up the rest.",
        s$Number_of_Items[1], s$Percent_of_Items[1],
        s$Percent_of_Volume[1], s$Number_of_Items[2],
        s$Number_of_Items[3]))
    })

    output$class_table <- renderTable({
      class_summary()
    }, digits = 2)

    output$abc_table <- renderTable({
      abc()
    }, digits = 2)

    output$pareto <- renderPlot({
      t <- abc()
      class_cols <- c(A = "#2F6FB0", B = "#F28E2B", C = "#9DA3A8")

      old_par <- par(mar = c(7, 4.5, 3, 4.5))
      on.exit(par(old_par))

      bp <- barplot(t$Percent_of_Volume, names.arg = t$Item,
                    col = class_cols[t$Class], las = 2,
                    ylim = c(0, 100), ylab = "% of Annual $ Volume",
                    main = "Pareto Chart of Annual $ Volume",
                    cex.names = 0.8)
      lines(bp, t$Cumulative_Percent, type = "o", pch = 19, lwd = 2)
      abline(h = c(input$a_limit, input$b_limit), lty = 2,
             col = "grey40")
      axis(4, at = seq(0, 100, 20), labels = paste0(seq(0, 100, 20), "%"))
      mtext("Cumulative %", side = 4, line = 3)
      legend("right", legend = c("Class A", "Class B", "Class C",
                                 "Cumulative %"),
             fill = c(class_cols, NA), border = c("black", "black",
                                                  "black", NA),
             lty = c(NA, NA, NA, 1), pch = c(NA, NA, NA, 19),
             bty = "n")
    })

    output$download <- inventory_download(abc, "abc_analysis")
  })
}
