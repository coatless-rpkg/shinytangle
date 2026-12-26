#' A number the reader can drag
#'
#' Places a number inside a sentence. Readers drag it sideways to change it,
#' click it to type a value, or focus it and use the keyboard. Results that
#' depend on it update while they drag.
#'
#' @section Which values can be reached:
#' Dragging, typing, and the keyboard all land on `min`, `min + step`,
#' `min + 2 * step`, and so on, never going past `max`. Without a `min`, they
#' land on multiples of `step`. The number on the page is always the number in
#' `input`: nothing is rounded for display only.
#'
#' With `log = TRUE`, dragging and the keyboard move by ratios instead, and land
#' on two significant digits: 90, 100, 110, and later 900, 1000, 1100. `step` is
#' then the finest change allowed, and defaults to the precision of `min`.
#'
#' @section Formats:
#' | `format` | Value | On the page |
#' |---|---|---|
#' | `"percent"` | `0.35` | 35% |
#' | `"comma"` | `12500` | 12,500 |
#' | `"si"`, with `suffix = " Hz"` | `1500` | 1.5 kHz |
#' | `"si"`, with `prefix = "$"` | `2500000` | $2.5M |
#' | `function(m) month.name[m]` | `3` | March |
#'
#' The value in `input` is always the plain number. Readers can type what they
#' see: `40` or `40%` for a percentage, `2k` for 2000, or the name of a month.
#'
#' A function gets one number and returns its text, so labels from other packages
#' work too, such as `scales::label_dollar()`. The browser cannot run R while the
#' reader drags, so the function is called for every value between `min` and `max`
#' when the input is created. There can be up to 1,000 steps between them. If an
#' update leads to other values, those show as plain numbers.
#'
#' @section Keyboard:
#' Arrow keys move one step, Page Up and Page Down move ten, and Home and End
#' go to the limits. Enter, or typing a digit, opens the number for typing.
#' Enter then accepts the new value and Escape abandons it. The scroll wheel
#' changes the number only while it is open for typing, so scrolling the page
#' never alters it by accident.
#'
#' @section Before and after:
#' Every inline input comes with a second value, named after it with `_before` at
#' the end. While `input$n` follows the reader, `input$n_before` holds what `n`
#' was when the latest change began, and it stays that way until the next change.
#' Use it to show a comparison: a dashed line where the curve used to be, or
#' "up from 12%".
#'
#' All of these values are set at the same moment, whichever input changes, so
#' together they describe the page as it was. A whole drag is one change. So is a
#' run of arrow keys, and so is anything the server updates in response. Updates
#' that the server makes by itself, for example from a timer, count as part of the
#' reader's latest change. Before the first change, every value equals its input.
#'
#' @section Slow results:
#' While Shiny is busy, intermediate values are skipped and the latest one is
#' sent once it is ready, so a slow plot does not fall behind the reader.
#'
#' @param inputId Name of the input. Read the value with `input$<inputId>`.
#' @param value Starting value.
#' @param min,max Smallest and largest allowed values. `NA` means no limit.
#' @param step Distance between neighboring values. By default, one unit in the
#'   last decimal place of `value`: `5` moves by 1 and `0.5` moves by 0.1.
#' @param digits Decimal places to show. By default, as many as `value`, `min`,
#'   and `step` need. With `format = "percent"`, they are places of the percentage.
#' @param prefix,suffix Text shown directly before and after the number, such
#'   as `"$"` or `" kg"`. It is not part of the value. Give two suffixes to have
#'   the unit agree with the number: `c(" cookie", " cookies")`.
#' @param format How to write the number: `"percent"`, `"comma"`, `"si"`, or a
#'   function. See *Formats*.
#' @param sensitivity Drag speed. `2` changes the number twice as fast as the
#'   default, `0.5` half as fast. The default speed covers a small range in a
#'   short drag and keeps each value reachable in a large one.
#' @param log Whether to move by ratios instead of steps, so that a range such as
#'   10 to 10,000 can be crossed evenly in one drag. Needs a `min` above zero and
#'   a `max`.
#' @param label Description for screen readers, such as `"Number of flips"`.
#'   It is not shown on the page. By default, it is made from `inputId`.
#' @param color A color as in a plot, such as `"steelblue"` or `"#4682B4"`, or one
#'   from CSS, such as `"var(--bs-danger)"`. By default, inputs have the color of
#'   links, and results that of the text around them. The guide
#'   `vignette("numbers-and-words")` helps to choose one.
#'
#' @return An HTML tag to place inside text, such as [shiny::p()].
#' @seealso [updateTangleNumericInput()] to change it from the server,
#'   [tangleChoiceInput()] and [tangleToggleInput()] for words,
#'   [tangleOutput()] for results.
#' @export
#' @examples
#' library(shiny)
#'
#' ui <- fluidPage(
#'   p(
#'     "Eating", tangleNumericInput("cookies", 3, min = 0, max = 50),
#'     "cookies is", tangleOutput("calories"), "calories."
#'   )
#' )
#'
#' server <- function(input, output, session) {
#'   output$calories <- renderTangle(input$cookies * 50)
#' }
#'
#' if (interactive()) {
#'   shinyApp(ui, server)
#' }
tangleNumericInput <- function(inputId, value, min = NA, max = NA, step = NULL,
                               digits = NULL, prefix = "", suffix = "",
                               format = NULL, sensitivity = 1, log = FALSE, label = NULL,
                               color = NULL) {
  value <- check_number(value, "value")
  min <- check_limit(min, "min")
  max <- check_limit(max, "max")
  check_range(value, min, max)
  if (check_flag(log, "log") && (is.na(min) || min <= 0 || is.na(max))) {
    stop("`log = TRUE` needs a `min` above zero and a `max`.", call. = FALSE)
  }
  prefix <- check_string(prefix, "prefix")
  suffix <- check_suffix(suffix)
  format <- check_format(format)
  sensitivity <- check_positive(sensitivity, "sensitivity")

  # Without `digits`, a log scale shows only the decimals each value needs
  trim <- log && is.null(digits)
  precision <- choose_precision(value, min, step, digits, log, identical(format, "percent"))
  step <- precision$step
  digits <- precision$digits

  restored <- shiny::restoreInput(id = inputId, default = value)
  if (is_number(restored)) {
    value <- restored
  }
  value <- fit_within(value, min, max, digits)
  labels <- if (is.function(format)) make_labels(format, value, min, max, step, digits, log)
  text <- format_input(value, digits, prefix, suffix, trim, format, labels)

  htmltools::attachDependencies(
    htmltools::tags$span(
      id = inputId,
      class = "shinytangle-number",
      style = color_style(color),
      role = "spinbutton",
      tabindex = "0",
      title = "Drag sideways, or click to type",
      `aria-label` = if (is.null(label)) readable_id(inputId) else check_string(label, "label"),
      `aria-valuenow` = as_plain(value),
      `aria-valuemin` = if (!is.na(min)) as_plain(min),
      `aria-valuemax` = if (!is.na(max)) as_plain(max),
      `aria-valuetext` = text,
      `data-value` = as_plain(value),
      `data-min` = if (!is.na(min)) as_plain(min),
      `data-max` = if (!is.na(max)) as_plain(max),
      `data-step` = as_plain(step),
      `data-digits` = digits,
      `data-trim` = if (trim) "true",
      `data-prefix` = prefix,
      `data-suffix` = suffix[[length(suffix)]],
      `data-suffix-one` = suffix[[1]],
      `data-format` = if (is.character(format)) format,
      `data-labels` = if (!is.null(labels)) as.character(jsonlite::toJSON(labels, auto_unbox = TRUE)),
      `data-log` = if (log) "true",
      `data-sensitivity` = as_plain(sensitivity),
      text
    ),
    tangle_dependency()
  )
}

# Settle `step` and `digits` together, so that every value that can be reached
# can also be shown. A percentage shows two places fewer than its value has.
choose_precision <- function(value, min, step, digits, log, percent = FALSE) {
  extra <- if (percent) 2 else 0
  for_value <- max(value_decimals(value), extra)
  for_min <- if (is.na(min)) 0 else decimals(min)
  if (!is.null(digits)) digits <- min(check_digits(digits) + extra, 10)

  if (is.null(step)) {
    places <- if (log) max(for_value, for_min) else for_value
    step <- 10^-(if (is.null(digits)) places else min(places, digits))
  } else {
    step <- check_positive(step, "step")
  }
  for_step <- decimals(step)

  if (is.null(digits)) {
    return(list(step = step, digits = max(for_value, for_min, for_step)))
  }
  if (digits < for_step) {
    stop("`digits = ", digits - extra, "` cannot show a `step` of ", as_plain(step), ".", call. = FALSE)
  }
  if (digits < for_min) {
    stop("`digits = ", digits - extra, "` cannot show a `min` of ", as_plain(min), ".", call. = FALSE)
  }
  if (value != 0 && round(value, digits) == 0) {
    stop(
      "`value` (", as_plain(value), ") would be shown as 0. Use more `digits`.",
      call. = FALSE
    )
  }
  list(step = step, digits = digits)
}

# A name for screen readers when the author gives none: "mod-sample_size"
# becomes "sample size"
readable_id <- function(id) {
  gsub("[._]+", " ", sub("^.*-", "", id))
}

check_limits <- function(min, max) {
  if (!is.na(min) && !is.na(max) && min > max) {
    stop("`min` (", as_plain(min), ") is above `max` (", as_plain(max), ").", call. = FALSE)
  }
}

check_range <- function(value, min, max) {
  check_limits(min, max)
  if (!is.na(min) && value < min) {
    stop("`value` (", as_plain(value), ") is below `min` (", as_plain(min), ").", call. = FALSE)
  }
  if (!is.na(max) && value > max) {
    stop("`value` (", as_plain(value), ") is above `max` (", as_plain(max), ").", call. = FALSE)
  }
}

#' Change an inline number from the server
#'
#' Arguments left as `NULL` keep their current setting. A new `value` outside
#' the limits is moved to the nearest one. If a new `step` or `min` needs more
#' decimal places than are shown, they are added.
#'
#' @inheritParams tangleNumericInput
#' @param session The Shiny session. The default is right for nearly all uses.
#' @param min,max New limits. `NA` removes a limit. An input with a log scale
#'   goes back to even steps if it loses one.
#' @param step Distance between neighboring values.
#' @param digits Decimal places to show.
#'
#' @return Nothing. Called for its effect on the page.
#' @export
#' @examples
#' library(shiny)
#'
#' ui <- fluidPage(
#'   p("Roll", tangleNumericInput("dice", 2, min = 1, max = 20), "dice."),
#'   actionButton("reset", "Start over")
#' )
#'
#' server <- function(input, output, session) {
#'   observeEvent(input$reset, {
#'     updateTangleNumericInput(inputId = "dice", value = 2)
#'   })
#' }
#'
#' if (interactive()) {
#'   shinyApp(ui, server)
#' }
updateTangleNumericInput <- function(session = shiny::getDefaultReactiveDomain(),
                                     inputId, value = NULL, min = NULL, max = NULL,
                                     step = NULL, digits = NULL, prefix = NULL,
                                     suffix = NULL, label = NULL) {
  check_session(session)
  if (!is.null(min) && !is.null(max)) {
    check_limits(check_limit(min, "min"), check_limit(max, "max"))
  }
  message <- drop_nulls(list(
    value = if (!is.null(value)) check_number(value, "value"),
    min = if (!is.null(min)) check_limit(min, "min"),
    max = if (!is.null(max)) check_limit(max, "max"),
    step = if (!is.null(step)) check_positive(step, "step"),
    digits = if (!is.null(digits)) check_digits(digits),
    prefix = if (!is.null(prefix)) check_string(prefix, "prefix"),
    suffix = if (!is.null(suffix)) as.list(check_suffix(suffix)),
    label = if (!is.null(label)) check_string(label, "label")
  ))
  session$sendInputMessage(inputId, message)
  invisible()
}
