library(shiny)

ui <- navbarPage("Production Planning",
                 tabPanel("Forecasting", forecasting_ui("forecasting")),
                 tabPanel("Aggregate Planning", aggregate_planning_ui("aggregate_planning")),
                 navbarMenu("Facility",
                            tabPanel("Facility Layout", facility_layout_ui("facility_layout")),
                            tabPanel("Facility Location", facility_location_ui("facility_location")))
)

server <- function(input, output, session) {
  forecasting_server("forecasting")
  aggregate_planning_server("aggregate_planning")
  facility_layout_server("facility_layout")
  facility_location_server("facility_location")
}

shinyApp(ui, server)