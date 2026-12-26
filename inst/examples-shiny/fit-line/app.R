# Numbers inside an equation, and a plot that remembers where the line was.
#
# Every inline input has a second value in `input`, with `_before` at the end of
# its name. It is the value from when the latest change began.

library(shiny)
library(shinytangle)

x <- 1:8
y <- c(1.9, 2.1, 3.2, 3.1, 4.4, 4.3, 5.6, 5.7)
squared_error <- function(b, m) sum((y - b - m * x)^2)

ui <- fluidPage(
  div(
    style = "max-width: 34em; margin: 2em auto; font-size: 20px; line-height: 1.7",
    tangle(
      r"(Move the line onto the points. The squared error is **{error}**
         (before: {was}).

         $$\hat{y} = {b} + {m} \, x$$)",
      b = tangleNumericInput("b", 3, min = 0, max = 6, step = 0.1, label = "Intercept"),
      m = tangleNumericInput("m", 0.2, min = -0.5, max = 1.5, step = 0.05, label = "Slope")
    ),
    plotOutput("plot", height = "340px")
  )
)

server <- function(input, output, session) {
  output$error <- renderTangle(squared_error(input$b, input$m), digits = 1)
  output$was <- renderTangle(squared_error(input$b_before, input$m_before), digits = 1)

  output$plot <- renderPlot(res = 96, {
    par(mar = c(4, 4, 0.5, 0.5))
    plot(x, y, pch = 19, xlim = c(0, 9), ylim = c(0, 10), bty = "n", las = 1)
    abline(input$b_before, input$m_before, lty = 2, lwd = 2, col = "#8a97a8")
    abline(input$b, input$m, lwd = 2.5, col = "#1d5fc4")
  })
}

shinyApp(ui, server)
