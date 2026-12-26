# The smallest explorable: one sentence, one number to drag, and two results.

library(shiny)
library(shinytangle)

ui <- fluidPage(
  div(
    style = "max-width: 34em; margin: 2em auto; font-size: 20px; line-height: 1.7",
    tangle(
      "When you eat {cookies}, you consume **{calories} calories**.
       That is {share} of what an adult needs in a day.",
      cookies = tangleNumericInput(
        "cookies", 3,
        min = 0, max = 42,
        suffix = c(" cookie", " cookies"), label = "Cookies eaten"
      )
    )
  )
)

server <- function(input, output, session) {
  calories <- reactive(input$cookies * 50)
  output$calories <- renderTangle(calories())
  output$share <- renderTangle(calories() / 2100, digits = 0, format = "percent")
}

shinyApp(ui, server)
