library(shiny)
library(shinytangle)

ui <- fluidPage(
  style = "padding: 20px 100px",
  tangle(
    "From {low} to {high}, and again from {low}, is {width}. {plain} {broken}",
    low = tangleNumericInput("low", 2, min = 0, max = 5, color = "#B74B21"),
    high = tangleNumericInput("high", 8, min = 5, max = 10, color = "#0072B2"),
    width = tangleOutput("width", color = "#5F055B"),
    broken = tangleOutput("broken", color = "#5F055B")
  ),
  plotOutput("plot", width = "400px", height = "300px") |>
    tanglePoint(x = "low") |>
    tanglePoint(x = "low", y = "high") |>
    tanglePoint(x = "high", color = "#5F055B")
)

server <- function(input, output, session) {
  output$width <- renderTangle(input$high - input$low)
  output$plain <- renderTangle("plain")
  output$broken <- renderTangle(stop("broken"))
  output$plot <- renderPlot({
    par(mar = c(0, 0, 0, 0))
    plot(1, 1, type = "n", xlim = c(0, 10), ylim = c(0, 10))
  })
}

shinyApp(ui, server)
