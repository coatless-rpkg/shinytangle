library(shiny)
library(shinytangle)

ui <- fluidPage(
  style = "padding: 40px 200px",
  tangle(
    "Ten {ten}, fine {fine}, five {five}, price {price}, log {people}.

     A {level} level, {sides}, giving {total}.",
    ten = tangleNumericInput("ten", 5, min = 0, max = 10),
    fine = tangleNumericInput("fine", 0.5, step = 0.01),
    five = tangleNumericInput("five", 5, min = 0, max = 13, step = 5),
    price = tangleNumericInput("price", 1500, min = 0, step = 0.25, prefix = "$"),
    people = tangleNumericInput("people", 100, min = 10, max = 10000, log = TRUE),
    level = c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99),
    sides = tangleToggleInput("sides", "two-sided", "one-sided")
  ),
  uiOutput("later"),
  actionButton("update", "Update"),
  actionButton("equation", "Equation"),
  uiOutput("math"),
  div(style = "height: 3000px")
)

server <- function(input, output, session) {
  output$total <- renderTangle(input$ten * 9.99, digits = 2, prefix = "$")
  output$later <- renderUI(p("Later", tangleNumericInput("dynamic", 5)))
  # Brings KaTeX along to a page that did not have it
  output$math <- renderUI({
    req(input$equation)
    tangle("$$y = {slope} x$$", slope = tangleNumericInput("slope", 1 + input$equation, min = 0, max = 40))
  })
  observeEvent(input$update, {
    updateTangleNumericInput(inputId = "ten", value = 99, max = NA)
    updateTangleChoiceInput(inputId = "level", selected = 0.99)
    updateTangleToggleInput(inputId = "sides", value = TRUE)
  })
}

shinyApp(ui, server)
