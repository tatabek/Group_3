library(shiny)

ui <- navbarPage("Production Planning",
                 header = tagList(app_theme(),            # colours, cards and explanations (R/app_helpers.R)
                                  table_columns_ui()),    # "Show / hide columns" menu above every result table
                 tabPanel("Start", home_ui()),
                 tabPanel("Forecasting", forecasting_ui("forecasting")),
                 tabPanel("Aggregate Planning", aggregate_planning_ui("aggregate_planning")),
                 navbarMenu("Facility",
                            tabPanel("Facility Layout", facility_layout_ui("facility_layout")),
                            tabPanel("Facility Location", facility_location_ui("facility_location"))),
                 tabPanel("Inventory Planning", inventory_planning_ui("inventory_planning"))
)

server <- function(input, output, session) {
  forecasting_server("forecasting")
  aggregate_planning_server("aggregate_planning")
  facility_layout_server("facility_layout")
  facility_location_server("facility_location")
  inventory_planning_server("inventory_planning")
}

shinyApp(ui, server)
