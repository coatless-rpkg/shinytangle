library(shiny)
library(shinytangle)

# One of each kind of number. `data-from-r` keeps the text that R wrote.
number <- function(id, value, ...) {
  x <- tangleNumericInput(id, value, ...)
  htmltools::tagAppendAttributes(x, `data-from-r` = x$children[[1]])
}

ui <- fluidPage(
  style = "padding: 40px 200px",
  p(number("share", 0.35, min = 0, max = 1, format = "percent")),
  p(number("rate", 0.0725, step = 0.0025, format = "percent", suffix = " a year")),
  p(number("people", 1120, min = 0, max = 5000, step = 10, format = "comma", suffix = " people")),
  p(number("debt", -1234567.25, format = "comma", prefix = "$")),
  p(number("pitch", 1500, min = 0, max = 20000, step = 100, format = "si", suffix = " Hz")),
  p(number("sales", 2500000, step = 100000, format = "si", prefix = "$")),
  p(number("delay", 0.02, min = 0, max = 2, step = 0.01, format = "si", suffix = c(" second", " s"))),
  p(number("month", 3, min = 1, max = 12, format = function(m) month.name[m])),
  p(number("fee", 0, min = 0, max = 2, step = 0.5, format = function(x) if (x == 0) "free" else paste0("$", x))),
  p(number("wide", 1000, min = 10, max = 1e6, log = TRUE, format = "comma")),
  p(number("price", 1, min = 1, max = 1000, step = 10, log = TRUE, format = function(x) paste("about", x))),
  p(number("when", 3, min = 1, max = 12, format = function(m) month.name[m], suffix = " 2024")),
  actionButton("update", "Update"), actionButton("halves", "Halves")
)

server <- function(input, output, session) {
  observeEvent(input$update, {
    updateTangleNumericInput(inputId = "share", value = 0.5, digits = 1)
    updateTangleNumericInput(inputId = "month", value = 13, max = 20)
  })
  observeEvent(input$halves, updateTangleNumericInput(inputId = "month", step = 0.5))
}

shinyApp(ui, server)
