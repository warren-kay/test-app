library(shiny)
library(ggplot2)

ui <- fluidPage(
  titlePanel("Test App — Normal Distribution Explorer"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("mean", "Mean (μ):", min = -10, max = 10, value = 0, step = 0.5),
      sliderInput("sd", "Standard Deviation (σ):", min = 0.5, max = 5, value = 1, step = 0.5),
      hr(),
      p("Adjust the sliders and watch the curve change.")
    ),
    mainPanel(
      plotOutput("distPlot"),
      hr(),
      verbatimTextOutput("stats")
    )
  )
)

server <- function(input, output) {
  output$distPlot <- renderPlot({
    x <- seq(input$mean - 4*input$sd, input$mean + 4*input$sd, length.out = 300)
    y <- dnorm(x, mean = input$mean, sd = input$sd)
    df <- data.frame(x = x, y = y)
    
    ggplot(df, aes(x, y)) +
      geom_line(color = "#185FA5", linewidth = 1.2) +
      geom_area(fill = "#185FA5", alpha = 0.15) +
      labs(x = "Value", y = "Density",
           title = paste0("Normal Distribution  (μ = ", input$mean, ", σ = ", input$sd, ")")) +
      theme_minimal(base_size = 14)
  })
  
  output$stats <- renderPrint({
    cat("Mean:", input$mean, "\n")
    cat("Std Dev:", input$sd, "\n")
    cat("68% of data falls between:", input$mean - input$sd, "and", input$mean + input$sd, "\n")
    cat("95% of data falls between:", input$mean - 2*input$sd, "and", input$mean + 2*input$sd, "\n")
  })
}

shinyApp(ui, server)