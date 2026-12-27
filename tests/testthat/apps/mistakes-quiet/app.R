library(shiny)
library(shinytangle)

# A mistake on a page that gets nothing else from the server
ui <- fluidPage(tangle("Toss {n} coins, get {haeds}.", n = 3))

server <- function(input, output, session) {
  output$heads <- renderTangle(input$n / 2)
}

shinyApp(ui, server)
