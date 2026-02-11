library(shiny)
library(ggplot2)
library(dplyr)
library(scales)

Solar_Vadodara <- read.csv("/Users/wt4/Solar In Vadodara/posts/Vadodara_Solar_Assignment.csv")

rooftop_df <- data.frame(
  Category = c("Residential", "Industrial", "Institutional", "Commercial"),
  Area_sqm = c(
    Solar_Vadodara$residential_sqm,
    Solar_Vadodara$industrial_sqm,
    Solar_Vadodara$institutional_sqm,
    Solar_Vadodara$commercial_sqm
  )
)

solar_gwh <- Solar_Vadodara$solar_kwh_per_year / 1e6

ui <- fluidPage(
  titlePanel("Vadodara Rooftop Solar Potential Dashboard"),
  
  fluidRow(
    column(4, h3("Population"), h4(comma(Solar_Vadodara$population))),
    column(4, h3("Total Rooftop Area (sq.m)"), h4(comma(Solar_Vadodara$rooftop_sqm))),
    column(4, h3("Solar Potential (GWh/year)"), h4(round(solar_gwh,2)))
  ),
  
  hr(),
  
  fluidRow(
    column(6, plotOutput("barPlot")),
    column(6, plotOutput("piePlot"))
  )
)

server <- function(input, output) {
  
  output$barPlot <- renderPlot({
    ggplot(rooftop_df,
           aes(x = reorder(Category, Area_sqm),
               y = Area_sqm,
               fill = Category)) +
      geom_bar(stat = "identity") +
      scale_y_continuous(labels = comma) +
      labs(title = "Rooftop Area Distribution",
           x = "Category",
           y = "Area (sq.m)") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "none")
  })
  
  output$piePlot <- renderPlot({
    ggplot(rooftop_df,
           aes(x = "", y = Area_sqm, fill = Category)) +
      geom_bar(stat = "identity", width = 1) +
      coord_polar("y") +
      theme_void() +
      labs(title = "Rooftop Area Share")
  })
}

shinyApp(ui = ui, server = server)

