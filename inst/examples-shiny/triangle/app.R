# Text that changes its mind: the words depend on whether the sides can meet.
# Each side has the color of its number.

library(shiny)
library(shinytangle)

colors <- c(a = "#0072B2", b = "#A46313", c = "#900562")

side <- function(id, value) {
  tangleNumericInput(id, value,
    min = 0.5, max = 10, step = 0.5,
    label = paste("Side", id), color = colors[id]
  )
}

ui <- fluidPage(
  div(
    style = "max-width: 34em; margin: 2em auto; font-size: 20px; line-height: 1.7",
    tangle(
      "Three sides of length {a}, {b}, and {c} make {shape} with an area of {area}.",
      side("a", 5), side("b", 4), side("c", 3)
    ),
    plotOutput("plot", height = "340px")
  )
)

server <- function(input, output, session) {
  sides <- reactive(sort(c(input$a, input$b, input$c)))
  closes <- reactive(sides()[1] + sides()[2] > sides()[3])

  output$shape <- renderTangle({
    if (!closes()) {
      "no triangle"
    } else {
      # Compare the longest side with what Pythagoras would ask for
      gap <- sides()[1]^2 + sides()[2]^2 - sides()[3]^2
      if (gap == 0) "a right triangle" else if (gap > 0) "an acute triangle" else "an obtuse triangle"
    }
  })

  output$area <- renderTangle(digits = 1, {
    half <- sum(sides()) / 2
    if (closes()) sqrt(half * prod(half - sides())) else 0
  })

  output$plot <- renderPlot(res = 96, {
    req(closes())
    # Side a lies flat, b starts at its left end, and c at its right end
    top_x <- (input$a^2 + input$b^2 - input$c^2) / (2 * input$a)
    x <- c(0, input$a, top_x)
    y <- c(0, 0, sqrt(input$b^2 - top_x^2))

    par(mar = rep(1.5, 4), xpd = NA)
    plot(x, y, type = "n", asp = 1, axes = FALSE, ann = FALSE)
    polygon(x, y, col = "#f3f6fb", border = NA)

    from <- c(1, 3, 2)
    to <- c(2, 1, 3)
    segments(x[from], y[from], x[to], y[to], col = colors, lwd = 4)

    # Push each label away from the side it names, straight out of the triangle
    out_x <- y[to] - y[from]
    out_y <- x[from] - x[to]
    away <- 0.06 * max(input$a, y[3]) / sqrt(out_x^2 + out_y^2)
    text(
      (x[from] + x[to]) / 2 + away * out_x, (y[from] + y[to]) / 2 + away * out_y,
      names(colors),
      col = colors, font = 2
    )
  })
}

shinyApp(ui, server)
