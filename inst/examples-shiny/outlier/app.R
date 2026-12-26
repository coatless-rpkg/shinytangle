# How much can one point do? Its position is not in the text, so the two numbers
# go straight to the plot.

library(shiny)
library(shinytangle)

x <- c(1, 1.8, 2.5, 3.1, 4, 4.6, 5.2, 6)
y <- c(2.1, 2.4, 3.4, 3.2, 4.4, 4.3, 5.4, 5.6)

ui <- fluidPage(
  div(
    style = "max-width: 34em; margin: 2em auto; font-size: 20px; line-height: 1.7",
    tangle(
      "Drag the blue point. With it, the line rises by {slope} for every step to
       the right. Without it, the line would rise by {without}.

       {plot}

       The line explains {r2} of the variation in the points.",
      plot = plotOutput("plot", height = "380px") |>
        tanglePoint(
          x = tangleNumericInput("px", 7, min = 0, max = 10, step = 0.1),
          y = tangleNumericInput("py", 6.5, min = 0, max = 10, step = 0.1),
          label = "Movable point"
        )
    )
  )
)

server <- function(input, output, session) {
  without <- lm(y ~ x)
  with <- reactive(lm(y ~ x, data.frame(x = c(x, input$px), y = c(y, input$py))))

  output$slope <- renderTangle(coef(with())[["x"]], digits = 2)
  output$without <- renderTangle(coef(without)[["x"]], digits = 2)
  output$r2 <- renderTangle(summary(with())$r.squared, digits = 0, format = "percent")

  output$plot <- renderPlot(res = 96, {
    par(mar = c(4, 4, 0.5, 0.5))
    plot(x, y, pch = 19, xlim = c(0, 10), ylim = c(0, 10), bty = "n", las = 1)
    abline(without, lty = 2, lwd = 2, col = "#8a97a8")
    abline(with(), lwd = 2.5, col = "#1d5fc4")
  })
}

shinyApp(ui, server)
