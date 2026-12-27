library(shiny)
library(shinytangle)

# Texts that the server writes again or takes away. Steps are 8 pixels wide.
number <- function(id, value) tangleNumericInput(id, value, min = 0, max = 40)

ui <- fluidPage(
  style = "padding: 40px 200px",
  actionButton("go", "Go"), actionButton("again", "Again"), actionButton("ask", "Ask"),
  # Two texts with the same number, one of which goes away
  uiOutput("first"),
  uiOutput("second"),
  # The second text is written again on every step of a drag
  div(id = "drag", tangle("Drag {n}.", n = number("n", 5))),
  uiOutput("written"),
  # The server makes the place for this result again
  div(id = "stays", tangle("Before {total}.")),
  uiOutput("made")
)

server <- function(input, output, session) {
  output$first <- renderUI(if (input$go %% 2 == 0) tangle("First {k}.", k = number("k", 5)))
  output$second <- renderUI(tangle("Second {k}.", k = number("k", 5)))
  observeEvent(input$go, updateTangleNumericInput(inputId = "k", value = 20 + input$go))

  output$written <- renderUI(tangle(paste("Now", input$n, "is {n}, and twice that is {double}.")))
  output$double <- renderTangle(2 * input$n)

  output$made <- renderUI({
    input$again
    tangle("Made {total}.")
  })
  output$total <- renderTangle(input$again)

  observeEvent(input$ask, {
    showModal(modalDialog(div(id = "question", tangle("Is it {n} and {double}?"))))
  })
}

shinyApp(ui, server)
