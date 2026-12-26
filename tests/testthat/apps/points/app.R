library(shiny)
library(shinytangle)

number <- function(id, value, max = 10, ...) tangleNumericInput(id, value, min = 0, max = max, ...)
square <- function(id) plotOutput(id, width = "400px", height = "400px")

ui <- fluidPage(
  style = "padding: 20px 100px",
  div(id = "spacer"),
  p(
    "At", number("x", 2, max = 9, label = "Across"), "and", number("y", 3, label = "Up"),
    "the sum is", tangleOutput("sum"),
    actionLink("nudge", "Nudge"), actionLink("fail", "Fail"), actionLink("more", "More")
  ),
  square("plot") |>
    tanglePoint(x = "x", y = "y") |>
    tanglePoint(x = number("cut", 6)),
  square("log") |> tanglePoint(x = tangleNumericInput("big", 100, min = 1, max = 10000, log = TRUE)),
  square("chase") |> tanglePoint(x = number("far", 10, max = 100)),
  uiOutput("more_ui"),
  square("pair") |> tanglePoint(x = number("px", 1, step = 0.1), y = number("py", 1, step = 0.1)),
  textOutput("apart")
)

server <- function(input, output, session) {
  empty <- function(xlim = c(0, 10), log = "") {
    par(mar = c(0, 0, 0, 0))
    plot(1, 1, type = "n", xlim = xlim, ylim = c(0, 10), xaxs = "i", yaxs = "i", log = log)
  }
  output$sum <- renderTangle(input$x + input$y)
  # The largest difference the server has seen between two numbers that move alike
  apart <- 0
  output$apart <- renderText({
    apart <<- max(apart, abs(input$px - input$py))
    round(apart, 6)
  })
  output$pair <- renderPlot(empty())
  output$plot <- renderPlot({
    validate(need(input$fail %% 2 == 0, "Nothing to draw"))
    empty()
    points(input$x, input$y)
    abline(v = input$cut)
  })
  output$log <- renderPlot(empty(c(1, 10000), "x"))
  output$chase <- renderPlot(empty(c(0, 2 * input$far)))
  observeEvent(input$nudge, updateTangleNumericInput(inputId = "x", value = 7))

  output$late <- renderPlot(empty())
  output$more_ui <- renderUI({
    req(input$more)
    tagList(p(number("u", input$more)), square("late") |> tanglePoint(x = "u"))
  })
}

shinyApp(ui, server)
