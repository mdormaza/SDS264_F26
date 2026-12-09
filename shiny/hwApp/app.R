library(shiny)
library(tidyverse)
data("faithful")

ui <- fluidPage(
  titlePanel("Guyser Eruption Duration - Standard R vs. ggplot"),
  sidebarLayout(position = "left",
                sidebarPanel(
                  selectInput("n_breaks", label = "Number of bins:",
                              choices = c(10, 20, 35, 50), selected = 20),
                  
                  sliderInput("bw_adjust", label = "Bandwidth adjustment:",
                              min = 0.2, max = 2, value = 1, step = 0.2)
                ),
                mainPanel(
                  plotOutput(outputId = "histogram")
                )
  ),
  sidebarLayout(position = "left",
                sidebarPanel(
                  selectInput("n_breaks2", label = "Number of bins:",
                              choices = c(10, 20, 35, 50), selected = 20),
                  
                  sliderInput("bw_adjust2", label = "Bandwidth adjustment:",
                              min = 0.2, max = 2, value = 1, step = 0.2)
                ),
                mainPanel(
                  plotOutput(outputId = "histogram2")
                )
  )
)

server <- function(input, output) {
  
  output$histogram <- renderPlot({
    hist(faithful$eruptions, probability = TRUE, breaks = as.numeric(input$n_breaks),
         xlab = "Duration (minutes)", main = "Geyser eruption duration")
    
    dens <- density(faithful$eruptions, adjust = input$bw_adjust)
    lines(dens, col = "blue")
  })
  
  output$histogram2 <- renderPlot({
    ggplot(faithful, aes(x = eruptions)) +
      geom_histogram(aes(y = after_stat(density)),
                     bins = as.numeric(input$n_breaks2)) +
      geom_density(adjust = input$bw_adjust2) +
      labs(
        x = "Duration (minutes)", 
        y = "Density",
        title = "Geyser eruption duration"
      )
  })
}  

shinyApp(ui = ui, server = server)