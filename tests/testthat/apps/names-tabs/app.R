library(shiny)
library(shinytangle)

# The same names in tabs, panels, and cards. Steps are 8 pixels wide.
number <- function(id, value) tangleNumericInput(id, value, min = 0, max = 40)

ui <- bslib::page_fluid(
  style = "padding: 40px 200px",
  actionButton("ask", "Ask"),
  tabsetPanel(
    id = "tabs",
    tabPanel("One", div(id = "one", tangle(
      "One has {n}, {opened}, and {next_one}.",
      n = number("n", 5), opened = 0
    ))),
    tabPanel("Two", div(id = "two", tangle("Two has {n}, {opened}, and {next_one}."))),
    tabPanel("Three", actionButton("again", "Again"), uiOutput("three")),
    tabPanel("Four", "Four has none.")
  ),
  div(id = "page", tangle("A {coin} coin.", coin = c("fair", "biased"))),
  # One folds up as the other one opens
  bslib::accordion(
    open = "A", multiple = FALSE,
    bslib::accordion_panel("A", div(id = "in_a", tangle("A has **{s}**.", s = number("s", 1)))),
    bslib::accordion_panel("B", div(id = "in_b", tangle("B has **{s}**.")))
  ),
  bslib::layout_columns(
    bslib::card(full_screen = TRUE, div(id = "left", tangle("Left has {z}.", z = number("z", 1)))),
    bslib::card(full_screen = TRUE, div(id = "right", tangle("Right has {z}.")))
  ),
  conditionalPanel("input.small < 8", div(id = "only", tangle("Only {small}.", small = number("small", 5)))),
  div(id = "any", tangle("There are {small}."))
)

server <- function(input, output, session) {
  output$next_one <- renderTangle(input$n + 1)
  output$three <- renderUI({
    input$again
    tangle("Three has {n}, {opened}, and {next_one}.")
  })

  # An update that is on its way while the input moves to the tab that opens
  opened <- 0
  observeEvent(input$tabs, {
    opened <<- opened + 1
    updateTangleNumericInput(inputId = "opened", value = opened)
  })

  observeEvent(input$ask, {
    showModal(modalDialog(div(id = "question", tangle("Is it {n} and {coin}?"))))
  })
}

shinyApp(ui, server)
