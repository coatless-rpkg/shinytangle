# Words that carry numbers, results that are phrases, and a plot.

library(shiny)
library(shinytangle)

ui <- fluidPage(
  div(
    style = "max-width: 34em; margin: 2em auto; font-size: 20px; line-height: 1.7",
    tangle(
      "Toss a {coin} coin {n} and count the heads. You should see about
       {expected}, give or take {spread}.

       Seeing {k} or more would {verdict}. It happens {chance} of the time.",
      coin = c("fair" = 0.5, "slightly bent" = 0.6, "badly bent" = 0.8),
      n = tangleNumericInput(
        "n", 20,
        min = 1, max = 100,
        suffix = c(" time", " times"), label = "Number of tosses"
      ),
      k = tangleNumericInput("k", 14, min = 0, max = 100, label = "Heads to look for")
    ),
    plotOutput("plot", height = "340px")
  )
)

server <- function(input, output, session) {
  output$expected <- renderTangle(input$n * input$coin, digits = 0)
  output$spread <- renderTangle(sqrt(input$n * input$coin * (1 - input$coin)), digits = 1)

  # The chance of k heads or more
  p <- reactive(pbinom(input$k - 1, input$n, input$coin, lower.tail = FALSE))

  output$chance <- renderTangle({
    if (p() > 0 && p() < 0.001) "less than 0.1%" else sprintf("%.1f%%", 100 * p())
  })
  output$verdict <- renderTangle({
    if (p() == 0) {
      "be impossible"
    } else if (p() < 0.05) {
      "be a surprise"
    } else {
      "be nothing unusual"
    }
  })

  output$plot <- renderPlot(res = 96, {
    heads <- 0:input$n
    par(mar = c(4, 0.5, 0.5, 0.5))
    plot(
      heads, dbinom(heads, input$n, input$coin),
      type = "h", lwd = max(3, 400 / (input$n + 1)), lend = "butt",
      col = ifelse(heads >= input$k, "#1d5fc4", "#c9d3e0"),
      xlim = c(-0.5, input$n + 0.5), yaxt = "n", bty = "n", xlab = "Heads", ylab = ""
    )
  })
}

shinyApp(ui, server)
