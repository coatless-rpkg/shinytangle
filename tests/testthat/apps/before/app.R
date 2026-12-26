library(shiny)
library(shinytangle)

# Steps are 8 pixels wide
number <- function(id, value) tangleNumericInput(id, value, min = 0, max = 40)

ui <- fluidPage(
  style = "padding: 40px 200px",
  tangle(
    "Up to {n} from {n_before}.

     Slow: {s} gives {fol}. {word}, {same}, {swap}.

     $$\\text{{who}} = {k}$$",
    n = number("n", 5), s = number("s", 3), fol = number("fol", 3), k = number("k", 4),
    who = "Ada", word = c("low", "high"),
    actionLink("same", "Same"), actionLink("swap", "Swap")
  ),
  p(id = "blank", "Plain text"),
  div(id = "shelf")
)

server <- function(input, output, session) {
  output$n_before <- renderTangle(input$n_before)
  observeEvent(input$s, ignoreInit = TRUE, {
    Sys.sleep(1)
    updateTangleNumericInput(inputId = "fol", value = input$s)
  })
  # Changes nothing
  observeEvent(input$same, updateTangleChoiceInput(inputId = "word", selected = input$word))
  observeEvent(input$swap, {
    removeUI("#n", immediate = TRUE)
    insertUI("#shelf", "beforeEnd", number("n", 9), immediate = TRUE)
  })
}

shinyApp(ui, server)
