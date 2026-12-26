# A formula to take apart: every number in the fraction can be dragged, the one
# under the root as well, and the result is part of the equation.

library(shiny)
library(shinytangle)

ui <- fluidPage(
  div(
    style = "max-width: 34em; margin: 2em auto; font-size: 20px; line-height: 1.7",
    tangle(
      r"(If nothing were going on, an average this high would turn up {p} of the
         time (before: {was}).

         $$z = \frac{{average} - {expected}}{{sd} / \sqrt{n}} = {z}$$)",
      average = tangleNumericInput("average", 103, min = 95, max = 110, label = "Average of the sample"),
      expected = tangleNumericInput("expected", 100, min = 95, max = 105, label = "Expected average"),
      sd = tangleNumericInput("sd", 15, min = 10, max = 25, label = "Standard deviation"),
      n = tangleNumericInput("n", 25, min = 4, max = 64, label = "Size of the sample"),
      z = tangleOutput("z")
    ),
    plotOutput("plot", height = "300px")
  )
)

server <- function(input, output, session) {
  score <- function(average, expected, sd, n) (average - expected) / (sd / sqrt(n))
  now <- reactive(score(input$average, input$expected, input$sd, input$n))
  before <- reactive({
    score(input$average_before, input$expected_before, input$sd_before, input$n_before)
  })

  chance <- function(z) {
    p <- pnorm(z, lower.tail = FALSE)
    if (p < 0.001) "less than 0.1%" else sprintf("%.1f%%", 100 * p)
  }
  output$z <- renderTangle(now(), digits = 2)
  output$p <- renderTangle(chance(now()))
  output$was <- renderTangle(chance(before()))

  output$plot <- renderPlot(res = 96, {
    # Make room for a score that is off to one side
    edge <- max(4, abs(now()) + 1, abs(before()) + 1)
    par(mar = c(4, 0.5, 0.5, 0.5))
    curve(dnorm(x), -edge, edge, n = 401, bty = "n", yaxt = "n", xlab = "z", ylab = "", ylim = c(0, 0.45))
    tail <- seq(now(), edge, length.out = 200)
    polygon(c(now(), tail, edge), c(0, dnorm(tail), 0), col = "#d3e1f7", border = NA)
    curve(dnorm(x), n = 401, add = TRUE, lwd = 2, col = "#5d6978")
    segments(before(), 0, before(), 0.42, lty = 2, lwd = 2, col = "#8a97a8")
    segments(now(), 0, now(), 0.45, lwd = 2.5, col = "#1d5fc4")
  })
}

shinyApp(ui, server)
