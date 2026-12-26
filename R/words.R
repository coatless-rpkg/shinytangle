#' Words the reader can change
#'
#' Places a word or phrase inside a sentence that changes when it is clicked.
#' `tangleChoiceInput()` steps through any number of options.
#' `tangleToggleInput()` switches between two phrases and reports `TRUE` or
#' `FALSE`.
#'
#' Clicking moves to the next option and wraps around at the end. Shift-click
#' moves back. On the keyboard, Enter, Space, and the down and right arrows
#' move forward, and the up and left arrows move back.
#'
#' Like numbers, words come with a `_before` value. See *Before and after* in
#' [tangleNumericInput()].
#'
#' @inheritParams tangleNumericInput
#' @param choices The options, in order. If they are named, the reader sees the
#'   names and the server gets the values.
#' @param selected The value to start with. By default, the first one.
#' @param label Description for screen readers, such as `"Kind of coin"`. It is
#'   not shown on the page.
#'
#' @return An HTML tag to place inside text, such as [shiny::p()].
#'
#'   Unlike [shiny::selectInput()], the value in `input` keeps the type of
#'   `choices`: numbers arrive as numbers, ready for arithmetic.
#' @seealso [updateTangleChoiceInput()] and [updateTangleToggleInput()] to
#'   change them from the server.
#' @export
#' @examples
#' library(shiny)
#'
#' ui <- fluidPage(
#'   p(
#'     "A", tangleChoiceInput("level", c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99)),
#'     tangleToggleInput("two_sided", on = "two-sided", off = "one-sided", value = TRUE),
#'     "interval uses a critical value of", tangleOutput("z")
#'   )
#' )
#'
#' server <- function(input, output, session) {
#'   output$z <- renderTangle(digits = 3, {
#'     tail <- (1 - input$level) / (if (input$two_sided) 2 else 1)
#'     qnorm(1 - tail)
#'   })
#' }
#'
#' if (interactive()) {
#'   shinyApp(ui, server)
#' }
tangleChoiceInput <- function(inputId, choices, selected = NULL, label = NULL, color = NULL) {
  options <- as_options(choices)
  selected <- if (is.null(selected)) options$keys[[1]] else find_option(selected, options)
  word_input(inputId, options, selected, label, color)
}

#' @rdname tangleChoiceInput
#' @param on,off Phrases to show when the value is `TRUE` and `FALSE`. An empty
#'   phrase, `""`, shows a gap to click: "The claim is ___ true."
#' @param value Whether to start with `on`.
#' @export
tangleToggleInput <- function(inputId, on = "on", off = "off", value = FALSE, label = NULL,
                              color = NULL) {
  check_flag(value, "value")
  options <- list(
    keys = c("FALSE", "TRUE"),
    texts = tidy_text(c(check_string(off, "off"), check_string(on, "on"))),
    type = "logical"
  )
  word_input(inputId, options, as.character(value), label, color)
}

#' Change inline words from the server
#'
#' Arguments left as `NULL` keep their current setting. If new `choices` still
#' contain the current value, it stays selected. Otherwise the first new choice
#' is selected.
#'
#' @inheritParams tangleChoiceInput
#' @param session The Shiny session. The default is right for nearly all uses.
#' @param selected The value to select.
#' @param value `TRUE` to show the `on` phrase, `FALSE` to show the `off` phrase.
#'
#' @return Nothing. Called for its effect on the page.
#' @export
#' @examples
#' library(shiny)
#'
#' ui <- fluidPage(
#'   p("Toss a", tangleChoiceInput("coin", c("fair", "biased")), "coin."),
#'   actionButton("cheat", "Cheat")
#' )
#'
#' server <- function(input, output, session) {
#'   observeEvent(input$cheat, {
#'     updateTangleChoiceInput(inputId = "coin", selected = "biased")
#'   })
#' }
#'
#' if (interactive()) {
#'   shinyApp(ui, server)
#' }
updateTangleChoiceInput <- function(session = shiny::getDefaultReactiveDomain(),
                                    inputId, choices = NULL, selected = NULL,
                                    label = NULL) {
  check_session(session)
  options <- if (!is.null(choices)) as_options(choices)
  message <- drop_nulls(list(
    type = options$type,
    choices = if (!is.null(options)) {
      Map(function(value, text) list(value = value, text = text),
        options$keys, options$texts,
        USE.NAMES = FALSE
      )
    },
    selected = if (!is.null(selected)) {
      if (is.null(options)) as_key(selected) else find_option(selected, options)
    },
    label = if (!is.null(label)) check_string(label, "label")
  ))
  session$sendInputMessage(inputId, message)
  invisible()
}

#' @rdname updateTangleChoiceInput
#' @export
updateTangleToggleInput <- function(session = shiny::getDefaultReactiveDomain(),
                                    inputId, value = NULL, label = NULL) {
  check_session(session)
  message <- drop_nulls(list(
    selected = if (!is.null(value)) as.character(check_flag(value, "value")),
    label = if (!is.null(label)) check_string(label, "label")
  ))
  session$sendInputMessage(inputId, message)
  invisible()
}

# Helpers ---------------------------------------------------------------------

# Every option is in the page from the start and all but one are hidden, so the
# sentence reads correctly before any script has run.
word_input <- function(inputId, options, selected, label, color) {
  if (!is.null(label)) check_string(label, "label")

  restored <- shiny::restoreInput(id = inputId, default = selected)
  if (length(restored) == 1 && is.atomic(restored) && as_key(restored) %in% options$keys) {
    selected <- as_key(restored)
  }

  words <- Map(function(value, text) {
    htmltools::tags$span(
      `data-value` = value,
      hidden = if (value != selected) NA,
      text,
      .noWS = "outside"
    )
  }, options$keys, options$texts, USE.NAMES = FALSE)

  htmltools::attachDependencies(
    htmltools::tags$span(
      id = inputId,
      class = "shinytangle-word",
      style = color_style(color),
      role = "button",
      tabindex = "0",
      title = "Click to change",
      `aria-label` = if (!is.null(label)) {
        paste0(label, ": ", options$texts[options$keys == selected])
      },
      `data-label` = label,
      `data-type` = options$type,
      words,
      .noWS = c("after-begin", "before-end")
    ),
    tangle_dependency()
  )
}

# Split choices into the text shown, the key sent, and the type to restore
as_options <- function(choices) {
  if (is.factor(choices)) {
    choices <- as.character(choices)
  }
  if (length(choices) == 0) {
    stop("`choices` must hold at least one value.", call. = FALSE)
  }
  if (is.list(choices)) {
    if (!all(lengths(choices) == 1) || !all(vapply(choices, is.atomic, NA))) {
      stop("When `choices` is a list, its items must each hold a single value.", call. = FALSE)
    }
    choices <- unlist(choices)
  }
  if (anyNA(choices)) {
    stop("`choices` cannot contain missing values.", call. = FALSE)
  }
  if (is.numeric(choices) && any(is.infinite(choices))) {
    stop("`choices` cannot contain infinite numbers. Use text, such as \"Inf\".", call. = FALSE)
  }

  keys <- vapply(unname(choices), as_key, "", USE.NAMES = FALSE)
  if (anyDuplicated(keys)) {
    stop("`choices` cannot repeat a value.", call. = FALSE)
  }
  texts <- names(choices)
  if (is.null(texts)) {
    texts <- keys
  }
  texts <- tidy_text(ifelse(texts == "", keys, texts))

  type <- if (is.logical(choices)) "logical" else if (is.numeric(choices)) "number" else "string"
  list(keys = keys, texts = texts, type = type)
}

# The stylesheet shows a phrase that is empty as a gap that can be clicked
tidy_text <- function(x) {
  ifelse(trimws(x) == "", "", x)
}

as_key <- function(x) {
  if (is.numeric(x) && is_number(x)) as_plain(x) else as.character(x)
}

find_option <- function(x, options) {
  key <- if (length(x) == 1 && is.atomic(x)) as_key(x)
  if (is.null(key) || !key %in% options$keys) {
    stop("`selected` is not one of `choices`.", call. = FALSE)
  }
  key
}
