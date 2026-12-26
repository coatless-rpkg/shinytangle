#' Show a result inside a sentence
#'
#' `tangleOutput()` marks the spot in the text and `renderTangle()` fills it with a
#' single number or phrase. To make a whole [tangle()] text on the server, use
#' [shiny::renderUI()] instead.
#'
#' The previous result stays in place while a new one is worked out, so the
#' sentence does not flicker as a reader drags.
#'
#' @param outputId Name of the output. Fill it with `output$<outputId>`.
#' @inheritParams tangleNumericInput
#' @param expr Code that returns a single number or piece of text. `NULL` or a
#'   failed [shiny::req()] shows a faint ellipsis until there is a result.
#' @param digits Decimal places to show. By default, decimals are shown up to four
#'   significant digits, and whole parts in full: `0.03125`, `14.29`, `123457`.
#'   Set this for money, or to stop the length of a result from changing during
#'   a drag.
#' @param prefix,suffix Text to add directly before and after the result, such
#'   as `"$"` or `"%"`. Give two suffixes to have the unit agree with the
#'   number: `c(" head", " heads")`.
#' @param format How to write a number: `"percent"`, `"comma"`, `"si"`, or a
#'   function, as in [tangleNumericInput()].
#' @param env,quoted,outputArgs Passed on to Shiny. Rarely needed.
#'
#' @return `tangleOutput()` returns an HTML tag to place inside text.
#'   `renderTangle()` returns a render function to assign to `output`.
#' @export
#' @examples
#' library(shiny)
#'
#' ui <- fluidPage(
#'   p(
#'     "A circle of radius", tangleNumericInput("r", 2, min = 0, max = 10, step = 0.1),
#'     "has an area of", tangleOutput("area")
#'   )
#' )
#'
#' server <- function(input, output, session) {
#'   output$area <- renderTangle(pi * input$r^2, digits = 1)
#' }
#'
#' if (interactive()) {
#'   shinyApp(ui, server)
#' }
tangleOutput <- function(outputId, color = NULL) {
  htmltools::attachDependencies(
    htmltools::tagAppendAttributes(
      shiny::textOutput(outputId, inline = TRUE),
      class = "shinytangle-output",
      style = color_style(color, "--shinytangle-output-color")
    ),
    tangle_dependency()
  )
}

#' @rdname tangleOutput
#' @export
renderTangle <- function(expr, digits = NULL, prefix = "", suffix = "", format = NULL,
                         env = parent.frame(), quoted = FALSE, outputArgs = list()) {
  func <- shiny::installExprFunction(expr, "func", env, quoted, label = "renderTangle")
  if (!is.null(digits)) {
    digits <- check_digits(digits)
  }
  check_string(prefix, "prefix")
  check_suffix(suffix)
  check_format(format)

  shiny::createRenderFunction(
    func,
    transform = function(value, session, name, ...) {
      format_result(value, digits, prefix, suffix, format)
    },
    outputFunc = tangleOutput,
    outputArgs = outputArgs
  )
}
