library(shiny)
library(shinytangle)

# Names that come up in several texts. Steps are 8 pixels wide.
number <- function(id, value) tangleNumericInput(id, value, min = 0, max = 40)

# An input in a variable, so that every text finds it
n <- number("n", 5)

part_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(id = "part", tangle("Part {size}.", size = number(ns("size"), 4), ns = ns)),
    div(id = "rest", tangle("Half of {size} is {half}.", ns = ns))
  )
}

ui <- fluidPage(
  style = "padding: 40px 200px",
  actionButton("show_a", "A"), actionButton("show_b", "B"),
  div(id = "first", tangle(
    "First {n} and {coin} give {total}.",
    coin = c("fair", "biased"),
    total = tangleOutput("total", color = "#ff0000")
  )),
  # `coin` is only given above
  div(id = "second", tangle("Second {n} and {coin} give {total}.")),
  # Another input by the same name
  div(id = "third", tangle("Third {n}.", n = number("n", 9))),
  # And without tangle()
  div(id = "plain", "Plain", number("n", 1), "and", tangleOutput("n"), "give", tangleOutput("total")),
  plotOutput("plot", width = "400px", height = "100px") |> tanglePoint(x = n),
  part_ui("part"),
  div(id = "row", style = "display: flex; gap: 50px", tags$b("Row"), number("r", 1)),
  div(tangle("Below is {r}.")),
  # The input for this one comes later
  div(id = "early", tangle("Early {k} gives {twice}.")),
  uiOutput("a"),
  uiOutput("b")
)

server <- function(input, output, session) {
  output$total <- renderTangle(paste(3 * input$n, input$coin))
  output$`part-half` <- renderTangle(input$`part-size` / 2)
  output$twice <- renderTangle(2 * req(input$k))
  # One step of `n` is 10 pixels wide
  output$plot <- renderPlot({
    par(mar = c(0, 0, 0, 0))
    plot(1, 1, type = "n", xlim = c(0, 40), xaxs = "i")
  })
  output$a <- renderUI({
    req(input$show_a %% 2 == 1)
    tangle("A has {k}.", k = number("k", 2))
  })
  output$b <- renderUI({
    req(input$show_b %% 2 == 1)
    tangle("B has {k}.", k = number("k", 10))
  })
}

shinyApp(ui, server)
