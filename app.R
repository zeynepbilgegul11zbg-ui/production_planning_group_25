
library(shiny)

source("R/forecast_helpers.R", local = TRUE)
source("R/learning_curve.R", local = TRUE)
source("R/moving_average.R", local = TRUE)
source("R/weighted_ma.R", local = TRUE)
source("R/ses.R", local = TRUE)
source("R/seasonal_factors.R", local = TRUE)
source("R/holt.R", local = TRUE)
source("R/decomposition.R", local = TRUE)
source("R/winters.R", local = TRUE)
source("R/box_jenkins.R", local = TRUE)
source("R/chase_strategy.R", local = TRUE)
source("R/level_strategy.R", local = TRUE)
source("R/mixed_strategy.R", local = TRUE)
source("R/linear_programming.R", local = TRUE)
source("R/transportation_model.R", local = TRUE)
source("R/disaggregation.R", local = TRUE)

# Assignment 4 - Facility Layout & Location
source("R/facility_helpers.R", local = TRUE)
source("R/from_to_chart.R", local = TRUE)
source("R/assignment_model.R", local = TRUE)
source("R/pairwise_exchange.R", local = TRUE)
source("R/factor_rating.R", local = TRUE)
source("R/load_distance.R", local = TRUE)
source("R/single_facility.R", local = TRUE)

# Assignment 5 - Inventory Planning
source("R/inventory_helpers.R", local = TRUE)
source("R/abc_analysis.R", local = TRUE)
source("R/eoq.R", local = TRUE)
source("R/epq.R", local = TRUE)
source("R/quantity_discount.R", local = TRUE)
source("R/newsvendor.R", local = TRUE)

ui <- navbarPage(
  "Production Planning",
  
  tabPanel(
    "Learning Curve",
    learning_curve_ui("learning_curve")
  ),
  
  navbarMenu(
    "Forecasting",
    
    tabPanel(
      "Moving Average",
      moving_average_ui("moving_average")
    ),
    
    tabPanel(
      "Weighted Moving Average",
      weighted_ma_ui("weighted_ma")
    ),
    
    tabPanel(
      "Simple Exponential Smoothing",
      ses_ui("ses")
    ),
    
    tabPanel(
      "Seasonal Factors",
      seasonal_factors_ui("seasonal_factors")
    ),
    
    tabPanel(
      "Holt's Method",
      holt_ui("holt")
    ),
    
    tabPanel(
      "Seasonal Decomposition",
      decomposition_ui("decomposition")
    ),
    
    tabPanel(
      "Winters' Method",
      winters_ui("winters")
    ),
    
    tabPanel(
      "Box-Jenkins",
      box_jenkins_ui("box_jenkins")
    )
  ),
  navbarMenu(
    "Aggregate Planning",
    
    tabPanel(
      "Chase Strategy",
      chase_strategy_ui("chase_strategy")
    ),
    
    tabPanel(
      "Level Strategy",
      level_strategy_ui("level_strategy")
    ),
    
    tabPanel(
      "Mixed Strategy",
      mixed_strategy_ui("mixed_strategy")
    ),
    
    tabPanel(
      "Linear Programming",
      linear_programming_ui("linear_programming")
    ),
    
    tabPanel(
      "Transportation Model",
      transportation_model_ui("transportation_model")
    ),
    tabPanel(
      "Disaggregation",
      disaggregation_ui("disaggregation")
    )
  ),

  navbarMenu(
    "Facility Layout",

    tabPanel(
      "From-To Chart",
      from_to_chart_ui("from_to_chart")
    ),

    tabPanel(
      "Assignment Model",
      assignment_model_ui("assignment_model")
    ),

    tabPanel(
      "Pairwise Exchange (CRAFT)",
      pairwise_exchange_ui("pairwise_exchange")
    )
  ),

  navbarMenu(
    "Facility Location",

    tabPanel(
      "Factor Rating & Break-Even",
      factor_rating_ui("factor_rating")
    ),

    tabPanel(
      "Load-Distance & Center of Gravity",
      load_distance_ui("load_distance")
    ),

    tabPanel(
      "Single New Facility",
      single_facility_ui("single_facility")
    )
  ),

  navbarMenu(
    "Inventory Planning",

    tabPanel(
      "ABC Analysis",
      abc_analysis_ui("abc_analysis")
    ),

    tabPanel(
      "EOQ & Reorder Point",
      eoq_ui("eoq")
    ),

    tabPanel(
      "Production Lot Size (EPQ)",
      epq_ui("epq")
    ),

    tabPanel(
      "Quantity Discount",
      quantity_discount_ui("quantity_discount")
    ),

    tabPanel(
      "Newsvendor",
      newsvendor_ui("newsvendor")
    )
  )
)

server <- function(input, output, session) {
  
  learning_curve_server("learning_curve")
  moving_average_server("moving_average")
  weighted_ma_server("weighted_ma")
  ses_server("ses")
  seasonal_factors_server("seasonal_factors")
  holt_server("holt")
  decomposition_server("decomposition")
  winters_server("winters")
  box_jenkins_server("box_jenkins")
  chase_strategy_server("chase_strategy")
  level_strategy_server("level_strategy")
  mixed_strategy_server("mixed_strategy")
  linear_programming_server("linear_programming")
  transportation_model_server("transportation_model")
  disaggregation_server("disaggregation")

  # Assignment 4
  from_to_chart_server("from_to_chart")
  assignment_model_server("assignment_model")
  pairwise_exchange_server("pairwise_exchange")
  factor_rating_server("factor_rating")
  load_distance_server("load_distance")
  single_facility_server("single_facility")

  # Assignment 5
  abc_analysis_server("abc_analysis")
  eoq_server("eoq")
  epq_server("epq")
  quantity_discount_server("quantity_discount")
  newsvendor_server("newsvendor")
  
}

shinyApp(ui, server)
