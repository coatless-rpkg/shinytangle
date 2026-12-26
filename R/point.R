#' Put a point on a plot that the reader can drag
#'
#' Adds a handle to a plot. Dragging it changes one or two inline numbers, and
#' changing the numbers moves it, so a sentence, an equation, and a picture always
#' show the same thing. The plot itself stays an ordinary [shiny::renderPlot()].
#'
#' The handle knows where the axes are, in base graphics and in ggplot2, on linear
#' and on log scales. It stays within the limits of the numbers and stops at
#' their steps. It draws itself, so the plot does not need to. On a plot with
#' several panels, it works in one of them: the first in ggplot2, and the last in
#' base graphics. Other transformations of an axis, such as a square root, are not
#' supported.
#'
#' @section One number or two:
#' With `x` and `y`, there is a point that moves freely. With only one of them,
#' there is a line across the plot instead, which suits a cutoff or an average.
#'
#' @section Where the numbers are:
#' If the number is in the text, give its id. Inside a Shiny module, that is
#' `ns("id")`. If the reader does not need to see the number, put the input itself
#' here: `x = tangleNumericInput("x", 3, min = 0, max = 10)`. Either way, the
#' server reads `input$x`, and `input$x_before` for a comparison. Two numbers that
#' are dragged together also reach the server together.
#'
#' @section Keyboard:
#' The handle can be focused. Left and right move it along the x axis, and up and
#' down along the y axis, one step at a time.
#'
#' @param plot A [shiny::plotOutput()], or the result of `tanglePoint()`, to add
#'   another handle.
#' @param x,y What the handle changes along each axis: the id of a
#'   [tangleNumericInput()], or the input itself.
#' @param label Description for screen readers. By default, it is made from the
#'   labels of the numbers.
#' @param color Color of the handle, as in [tangleNumericInput()]. By default, it
#'   has the color of its number, or of both if they share one.
#'
#' @return The plot with its handle, to place in the page or in [tangle()].
#' @seealso [tangleNumericInput()]
#' @export
#' @examples
#' library(shiny)
#'
#' # The numbers in the equation follow the point, and the other way around
#' ui <- fluidPage(
#'   tangle(
#'     r"(Drag the point: $$y = (x - {h})^2 + {k}$$)",
#'     h = tangleNumericInput("h", 3, min = 0, max = 6, step = 0.1),
#'     k = tangleNumericInput("k", 1, min = 0, max = 6, step = 0.1)
#'   ),
#'   plotOutput("plot") |> tanglePoint(x = "h", y = "k")
#' )
#'
#' server <- function(input, output, session) {
#'   output$plot <- renderPlot({
#'     curve((x - input$h)^2 + input$k, 0, 6, ylim = c(0, 10), ylab = "y")
#'   })
#' }
#'
#' if (interactive()) {
#'   shinyApp(ui, server)
#' }
tanglePoint <- function(plot, x = NULL, y = NULL, label = NULL, color = NULL) {
  if (!is_html(plot) || !grepl("shiny-plot-output", as.character(plot), fixed = TRUE)) {
    stop("`plot` must be a `plotOutput()`.", call. = FALSE)
  }
  if (is.null(x) && is.null(y)) {
    stop("Give `x`, `y`, or both, to say what the point changes.", call. = FALSE)
  }
  handle <- htmltools::tag("shinytangle-point", list(
    `data-x` = number_id(x, "x"),
    `data-y` = number_id(y, "y"),
    `data-label` = if (!is.null(label)) check_string(label, "label"),
    style = color_style(color),
    role = "slider",
    `aria-orientation` = if (is.null(x)) "vertical",
    tabindex = "0",
    title = "Drag, or use the arrow keys",
    hidden = NA # until there is a plot
  ))
  # Numbers that are not in the text come along, out of sight
  numbers <- Filter(is_html, list(x, y))
  if (length(numbers)) {
    numbers <- htmltools::tags$span(hidden = NA, numbers)
  }
  htmltools::tagAppendChildren(plot_frame(plot), handle, numbers)
}

# A box around the plot, for handles to be placed in
plot_frame <- function(plot) {
  if (inherits(plot, "shiny.tag") && "shinytangle-plot" %in% classes_of(plot)) {
    return(plot)
  }
  inline <- inherits(plot, "shiny.tag") && plot$name == "span"
  # The frame takes the size of the plot, which then fills it
  style <- paste(htmltools::tagGetAttribute(plot, "style"), collapse = ";")
  size <- regmatches(style, gregexpr("(?<![\\w-])(width|height)\\s*:[^;]+", style, perl = TRUE))[[1]]
  frame <- htmltools::tag(if (inline) "span" else "div", list(
    class = "shinytangle-plot",
    style = if (length(size)) paste(size, collapse = "; "),
    plot,
    tangle_dependency()
  ))
  # In a card that fills the page, the plot still fills the card
  if (inline) frame else htmltools::bindFillRole(frame, item = TRUE, container = TRUE)
}

number_id <- function(x, name) {
  if (is.null(x)) {
    return(NULL)
  }
  if (identical(inline_kind(x), "number")) {
    return(htmltools::tagGetAttribute(x, "id"))
  }
  if (is.character(x) && !is_html(x) && length(x) == 1 && !is.na(x)) {
    return(x)
  }
  stop("`", name, "` must be the id of a `tangleNumericInput()`, or the input itself.", call. = FALSE)
}
