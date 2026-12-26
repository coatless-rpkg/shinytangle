library(shiny)
library(shinytangle)

number <- function(id, value, max = 10, ...) tangleNumericInput(id, value, min = 0, max = max, ...)
square <- function(id, size = "400px") plotOutput(id, width = size, height = size)

ui <- fluidPage(
  style = "padding: 20px 100px",
  p(
    number("a", 3), "and", number("b", 6), "add up to no more than 10, and", uiOutput("c_ui", inline = TRUE),
    actionLink("remove", "Remove")
  ),
  # The box decides on the size
  div(style = "display: flex; width: 400px; height: 400px", square("sum", "100%") |> tanglePoint(x = "a", y = "b")),
  square("line") |> tanglePoint(x = "c"),
  div(
    style = "transform: scale(0.5); transform-origin: 0 0; width: 400px",
    square("small") |> tanglePoint(x = number("d", 5), y = number("e", 5))
  ),
  square("back") |> tanglePoint(y = number("f", 2, max = 50000, step = 1000))
)

server <- function(input, output, session) {
  empty <- function(xlim = c(0, 10), ylim = c(0, 10)) {
    par(mar = c(0, 0, 0, 0))
    plot(1, 1, type = "n", xlim = xlim, ylim = ylim, xaxs = "i", yaxs = "i")
  }
  observe(updateTangleNumericInput(inputId = "b", max = 10 - input$a))
  output$c_ui <- renderUI(if (input$remove == 0) number("c", 5, step = 0.1) else "nothing")
  output$sum <- output$line <- output$small <- renderPlot(empty())
  output$back <- renderPlot(empty(ylim = c(50000, 0)))
}

shinyApp(ui, server)
