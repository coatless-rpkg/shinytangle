library(shiny)
library(shinytangle)

part_ui <- function(id) {
  ns <- NS(id)
  tangle("In a module: \\({k}^2\\)", tangleNumericInput(ns("k"), 4, min = 0, max = 80), ns = ns)
}

# Steps are 8 pixels wide, or 2 for `n`
number <- function(id, value, max = 40) tangleNumericInput(id, value, min = 0, max = max)
m <- number("m", 1)

ui <- fluidPage(
  style = "padding: 40px 200px",
  tangle(
    r"(A line: $$y = {b} + {m} x$$

    With {m} and {level}, or {level}, a score of {z} is
    $$z = \frac{{top}}{{sigma} / \sqrt{n}} = {z}$$

    An error: \(\frac{{kept}\)

    {follower}, {reset})",
    b = number("b", 3, 40),
    level = c("low", "high"),
    top = number("top", 4),
    sigma = number("sigma", 15),
    n = tangleNumericInput("n", 14, min = 1, max = 201),
    kept = number("kept", 2),
    follower = number("follower", 30, 400),
    actionLink("reset", "Reset")
  ),
  part_ui("part"),
  textOutput("first")
)

server <- function(input, output, session) {
  output$z <- renderTangle(input$top / (input$sigma / sqrt(input$n)), digits = 2)

  # What the very first run of an output sees
  first <- NULL
  output$first <- renderText({
    seen <- paste(input$b_before, input$m_before)
    if (is.null(first)) first <<- seen
    first
  })

  observeEvent(input$b, updateTangleNumericInput(inputId = "follower", value = 10 * input$b), ignoreInit = TRUE)
  observeEvent(input$reset, updateTangleNumericInput(inputId = "b", value = 3))
}

shinyApp(ui, server)
