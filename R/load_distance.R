
# =====================================================
# FACILITY LOCATION - LOAD-DISTANCE & CENTER OF GRAVITY
# =====================================================

load_distance_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    titlePanel("Load-Distance Method and Center of Gravity"),

    sidebarLayout(
      sidebarPanel(
        facility_method_ui(ns),

        facility_block_ui(
          ns, "points",
          "Existing Points with Loads",
          paste(
            "Point, X, Y, Load",
            "Customer 1, 2, 10, 50",
            "Customer 2, 10, 8, 20",
            "Customer 3, 4, 2, 30",
            "Customer 4, 9, 4, 40",
            "Customer 5, 6, 6, 60",
            sep = "\n"
          ),
          rows = 7,
          help = "Columns: Point, X, Y, Load."
        ),

        facility_block_ui(
          ns, "sites",
          "Candidate Sites",
          paste(
            "Site, X, Y",
            "Site A, 5, 6",
            "Site B, 7, 4",
            "Site C, 4, 8",
            sep = "\n"
          ),
          rows = 5,
          help = "Columns: Site, X, Y."
        ),

        radioButtons(
          ns("distance"),
          "Distance Measure",
          choices = c("Rectilinear" = "rectilinear",
                      "Euclidean" = "euclidean"),
          inline = TRUE
        )
      ),

      mainPanel(
        h3("Load-Distance Score of Each Candidate"),
        tableOutput(ns("scores")),
        uiOutput(ns("summary")),

        h3("Center of Gravity"),
        tableOutput(ns("cog_table")),
        uiOutput(ns("cog_text")),

        h3("Detail: Load x Distance per Point"),
        tableOutput(ns("detail")),

        plotOutput(ns("plot"), height = "480px")
      )
    )
  )
}


load_distance_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    results <- reactive({
      pts <- facility_try(get_table_input(input, "points"))
      pts <- facility_try(read_points_table(pts, TRUE, "Load"))
      sites <- facility_try(get_table_input(input, "sites"))
      sites <- facility_try(read_points_table(sites, FALSE))

      type <- input$distance

      ld <- sapply(seq_len(nrow(sites)), function(k) {
        sum(pts$Weight *
              facility_distance(pts$X, pts$Y, sites$X[k], sites$Y[k], type))
      })

      cog_x <- sum(pts$Weight * pts$X) / sum(pts$Weight)
      cog_y <- sum(pts$Weight * pts$Y) / sum(pts$Weight)
      cog_ld <- sum(pts$Weight *
                      facility_distance(pts$X, pts$Y, cog_x, cog_y, type))

      detail <- data.frame(Point = pts$Name, X = pts$X, Y = pts$Y,
                           Load = pts$Weight, stringsAsFactors = FALSE)
      for (k in seq_len(nrow(sites))) {
        d <- facility_distance(pts$X, pts$Y, sites$X[k], sites$Y[k], type)
        detail[[paste("Dist to", sites$Name[k])]] <- d
        detail[[paste("LD", sites$Name[k])]] <- pts$Weight * d
      }

      list(pts = pts, sites = sites, ld = ld,
           cog_x = cog_x, cog_y = cog_y, cog_ld = cog_ld,
           detail = detail)
    })

    output$scores <- renderTable({
      r <- results()
      ord <- order(r$ld)
      data.frame(
        Rank = seq_along(ord),
        Site = r$sites$Name[ord],
        X = r$sites$X[ord],
        Y = r$sites$Y[ord],
        Load_Distance_Score = r$ld[ord]
      )
    }, digits = 2)

    output$summary <- renderUI({
      r <- results()
      best <- which.min(r$ld)
      tags$p(style = "font-size:16px;",
             tags$b(r$sites$Name[best]),
             sprintf(" has the lowest load-distance score (%s, %s distance).",
                     format_cell(r$ld[best]), input$distance))
    })

    output$cog_table <- renderTable({
      r <- results()
      data.frame(
        Item = c("Sum of loads", "Sum of load x X", "Sum of load x Y",
                 "X* = sum(lX) / sum(l)", "Y* = sum(lY) / sum(l)",
                 "Load-distance score at (X*, Y*)"),
        Value = c(sum(r$pts$Weight), sum(r$pts$Weight * r$pts$X),
                  sum(r$pts$Weight * r$pts$Y), r$cog_x, r$cog_y, r$cog_ld)
      )
    }, digits = 3)

    output$cog_text <- renderUI({
      r <- results()
      tags$p(sprintf("The center of gravity is at (%.3f, %.3f). It is a good starting point; the final site should be a feasible location close to it.",
                     r$cog_x, r$cog_y))
    })

    output$detail <- renderTable({
      results()$detail
    }, digits = 2)

    output$plot <- renderPlot({
      r <- results()
      all_x <- c(r$pts$X, r$sites$X, r$cog_x)
      all_y <- c(r$pts$Y, r$sites$Y, r$cog_y)

      sizes <- 1 + 3 * r$pts$Weight / max(r$pts$Weight)

      plot(r$pts$X, r$pts$Y, pch = 21, bg = "#9ECAE1", col = "#2F6FB0",
           cex = sizes,
           xlim = range(all_x) + c(-1, 1),
           ylim = range(all_y) + c(-1, 1),
           xlab = "X", ylab = "Y",
           main = "Existing Points (size = load), Candidates and Center of Gravity")
      grid()
      text(r$pts$X, r$pts$Y, r$pts$Name, pos = 3, cex = 0.8)

      best <- which.min(r$ld)
      points(r$sites$X, r$sites$Y, pch = 15, col = "#D95F02", cex = 1.6)
      points(r$sites$X[best], r$sites$Y[best], pch = 0, col = "black",
             cex = 3, lwd = 2)
      text(r$sites$X, r$sites$Y, r$sites$Name, pos = 1, cex = 0.8,
           col = "#D95F02")

      points(r$cog_x, r$cog_y, pch = 4, col = "red", cex = 2, lwd = 3)

      legend("topright",
             legend = c("Existing point", "Candidate site",
                        "Best candidate", "Center of gravity"),
             pch = c(21, 15, 0, 4),
             col = c("#2F6FB0", "#D95F02", "black", "red"),
             pt.bg = c("#9ECAE1", NA, NA, NA), bty = "n")
    })
  })
}
