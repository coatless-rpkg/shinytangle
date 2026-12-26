# A point on a plot, an equation, and a sentence that always agree. Drag any of
# them.

library(shiny)
library(shinytangle)

ui <- fluidPage(
  div(
    style = "max-width: 34em; margin: 2em auto; font-size: 20px; line-height: 1.7",
    tangle(
      r"(Drag the lowest point of the curve, or any number in its equation.

         $$y = {a} \, (x - {h})^2 + {k}$$

         {plot}

         At \(x = 0\) the curve is at {start}. It was at {was} before.)",
      a = tangleNumericInput("a", 1, min = 0.1, max = 3, step = 0.1, label = "Steepness"),
      h = tangleNumericInput("h", 3, min = 0, max = 6, step = 0.1, label = "Lowest point, across"),
      k = tangleNumericInput("k", 1, min = 0, max = 8, step = 0.1, label = "Lowest point, up"),
      plot = plotOutput("plot", height = "360px") |> tanglePoint(x = "h", y = "k")
    )
  )
)

server <- function(input, output, session) {
  curve_at <- function(x, a, h, k) a * (x - h)^2 + k

  output$start <- renderTangle(curve_at(0, input$a, input$h, input$k), digits = 1)
  output$was <- renderTangle(curve_at(0, input$a_before, input$h_before, input$k_before), digits = 1)

  output$plot <- renderPlot(res = 96, {
    x <- seq(0, 6, length.out = 200)
    par(mar = c(4, 4, 0.5, 0.5))
    plot(
      x, curve_at(x, input$a_before, input$h_before, input$k_before),
      type = "l", lty = 2, lwd = 2, col = "#8a97a8",
      ylim = c(0, 10), bty = "n", las = 1, ylab = "y"
    )
    lines(x, curve_at(x, input$a, input$h, input$k), lwd = 2.5, col = "#1d5fc4")
  })
}

shinyApp(ui, server)
