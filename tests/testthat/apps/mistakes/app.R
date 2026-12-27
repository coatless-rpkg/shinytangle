library(shiny)
library(shinytangle)

# Mistakes that only the browser can see. In older versions, Shiny itself stops a page
# with repeated ids in this mode.
options(shiny.client_devmode = packageVersion("shiny") >= "1.10.0")

ui <- fluidPage(
  tangle(
    "Toss {n} coins, get {haeds}, and see {chart}.",
    n = tangleNumericInput("n", 3, min = 0, max = 10)
  ),
  tangle("A {coin} coin.", coin = c("fair", "biased")),
  sliderInput("size", "Size", min = 0, max = 10, value = 5),
  tangle("The size is {size}."),
  plotOutput("curve") |> tanglePoint(x = "cut"),
  tangle("The {curve} again."),
  actionButton("update", "Update"),
  uiOutput("written"),
  # It is not a mistake when an input goes away
  tangle("There was {one}."),
  div(id = "going", tangleNumericInput("one", 1)),
  tabsetPanel(
    tabPanel("One", tangle("There are {heads} heads.")),
    tabPanel("Two", tangle("There are {tials} tails."))
  ),
  # The page is never quiet for long
  textOutput("clock")
)

server <- function(input, output, session) {
  # As if it had to read a large file first
  Sys.sleep(2.5)

  output$clock <- renderText({
    invalidateLater(500)
    format(Sys.time())
  })
  output$heads <- renderTangle(input$n / 2)
  output$chart <- output$curve <- renderPlot(plot(1, 1))
  output$written <- renderUI({
    input$update
    tangle("There is a {picture} and a {table}, too.")
  })
  output$picture <- renderUI(tags$em("picture"))
  output$table <- renderTable(head(cars))
  observeEvent(input$update, {
    removeUI("#going")
    updateTangleChoiceInput(inputId = "coin", selected = "odd")
    updateTangleNumericInput(inputId = "n", min = 30)
  })
}

shinyApp(ui, server)
