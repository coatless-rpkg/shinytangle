# tangle() in a regular Shiny app: a log scale, a link inside the text, and an
# input that is changed from the server.

library(shiny)
library(shinytangle)

ui <- fluidPage(
  div(
    style = "max-width: 34em; margin: 2em auto; font-size: 20px; line-height: 1.7",
    tangle(
      "Test {n}. If scores vary by about {sd} points from person to person, a
       {level} confidence interval for the average score is
       **{width} points** wide.

       {halve}, and see how many more people it takes.",
      n = tangleNumericInput(
        "n", 100,
        min = 10, max = 10000, log = TRUE,
        suffix = " people", format = "comma", label = "People tested"
      ),
      sd = tangleNumericInput("sd", 15, min = 1, max = 30, label = "Standard deviation"),
      level = c("95%" = 0.95, "99%" = 0.99, "90%" = 0.90),
      halve = actionLink("halve", "Halve that width")
    ),
    plotOutput("plot", height = "300px")
  )
)

server <- function(input, output, session) {
  interval_width <- function(n) {
    2 * qnorm(1 - (1 - input$level) / 2) * input$sd / sqrt(n)
  }

  output$width <- renderTangle(interval_width(input$n), digits = 1)

  # Half the width takes four times the people
  observeEvent(input$halve, {
    updateTangleNumericInput(inputId = "n", value = 4 * input$n)
  })

  output$plot <- renderPlot(res = 96, {
    n <- 10^seq(1, 4, length.out = 200)
    par(mar = c(4, 4, 0.5, 0.5))
    plot(
      n, interval_width(n),
      type = "l", log = "x", lwd = 2, col = "#8a97a8", bty = "n",
      xlab = "People tested", ylab = "Width of the interval"
    )
    points(input$n, interval_width(input$n), pch = 19, cex = 1.6, col = "#1d5fc4")
  })
}

shinyApp(ui, server)
