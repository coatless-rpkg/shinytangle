#' Write a sentence the reader can change
#'
#' Write the text as you want it read, with a name in braces wherever something
#' should be interactive. Say what each input is, and every remaining name
#' becomes a place for a result, filled from the server with [renderTangle()].
#'
#' @section What can go in a placeholder:
#' | You write | The reader gets |
#' |---|---|
#' | `n = 10` | a number to drag, with the defaults of [tangleNumericInput()] |
#' | `coin = c("fair", "biased")` | words to click through, as in [tangleChoiceInput()] |
#' | `coin = c(fair = 0.5, biased = 0.7)` | the same words, with numbers for the server |
#' | `sides = c("two-sided" = TRUE, "one-sided" = FALSE)` | a pair of phrases that gives `TRUE` or `FALSE` |
#' | `name = "Ada"` | fixed text |
#' | `tangleNumericInput("n", 10, max = 50)` | that input, placed at `{n}` |
#' | nothing | the result `output$n`, for `{n}` |
#'
#' Give a value as an argument, or keep an input or output in a variable of the
#' same name, and `tangle()` finds it, much like `glue::glue()`. Any Shiny input
#' or output will do: an [shiny::actionLink()] is as welcome as an inline number,
#' and a [shiny::plotOutput()] can sit between two paragraphs.
#'
#' A number, a phrase, or a result can appear more than once, in one text or in
#' several. All of its places show the same, and a reader can drag or click any of
#' them. Anything else goes in one place.
#'
#' @section Text:
#' The text is Markdown, so `**bold**`, lists, and links work, and a blank line
#' starts a new paragraph. Placeholders also work inside code: `` `rnorm({n})` ``
#' gives a line of code with a number to drag.
#'
#' Only a plain name in braces is a placeholder, so `{ x }` is left alone.
#'
#' @section Math:
#' LaTeX between `$$` and `$$` or `\[` and `\]` gets a line of its own, and
#' between `\(` and `\)` it stays in the sentence. Write the text as a raw
#' string, `r"(...)"`, to avoid doubling every backslash.
#'
#' Placeholders work in math as well, so a reader can drag a number inside a
#' fraction or under a root. Braces have a meaning of their own there, so a name
#' counts only if you say what it is. `x_{i}` stays a subscript unless there is an
#' `i`, and a result needs to be given: `z = tangleOutput("z")`.
#'
#' Right after a command that takes words, such as `\text`, `\mathrm`, or
#' `\operatorname`, braces hold those words. So `\text{sd} = {sd}` is a label and
#' then a number. Double the braces to put the number there: `\mathbf{{sd}}`.
#'
#' @param .text The text, as a single string. Give it first, without a name.
#' @param ... What to put in the placeholders. See the table under *What can go in
#'   a placeholder*. An input or output can be given without a name if its id is
#'   the placeholder.
#' @param ns The namespace function, when used inside a Shiny module.
#' @param .envir Where to look for variables that hold inputs and outputs.
#'
#' @return HTML to place in a Shiny page.
#' @export
#' @examples
#' library(shiny)
#'
#' ui <- fluidPage(
#'   tangle(
#'     "Toss a {coin} coin {n} times. You should see about **{heads}** heads,
#'      give or take {spread}.",
#'     coin = c(fair = 0.5, biased = 0.7),
#'     n = tangleNumericInput("n", 20, min = 1, max = 500)
#'   )
#' )
#'
#' server <- function(input, output, session) {
#'   output$heads <- renderTangle(input$n * input$coin, digits = 0)
#'   output$spread <- renderTangle(
#'     sqrt(input$n * input$coin * (1 - input$coin)),
#'     digits = 1
#'   )
#' }
#'
#' if (interactive()) {
#'   shinyApp(ui, server)
#' }
#'
#' # Numbers inside an equation, and a comparison with where they were
#' x <- 1:8
#' y <- c(1.9, 2.1, 3.2, 3.1, 4.4, 4.3, 5.6, 5.7)
#'
#' ui <- fluidPage(
#'   tangle(
#'     r"(Move the line onto the points: $$\hat{y} = {b} + {m} \, x$$)",
#'     b = tangleNumericInput("b", 3, min = 0, max = 6, step = 0.1),
#'     m = tangleNumericInput("m", 0.2, min = -0.5, max = 1.5, step = 0.05)
#'   ),
#'   plotOutput("plot")
#' )
#'
#' server <- function(input, output, session) {
#'   output$plot <- renderPlot({
#'     plot(x, y, pch = 19, xlim = c(0, 9), ylim = c(0, 10))
#'     abline(input$b_before, input$m_before, lty = 2, col = "grey50")
#'     abline(input$b, input$m, lwd = 2)
#'   })
#' }
#'
#' if (interactive()) {
#'   shinyApp(ui, server)
#' }
tangle <- function(.text, ..., ns = shiny::NS(NULL), .envir = parent.frame()) {
  if (missing(.text)) {
    stop("The first argument must be the text, without a name.", call. = FALSE)
  }
  if (!is.function(ns)) {
    stop(
      "`ns` must be a namespace function, such as `NS(id)`. ",
      "`{ns}` cannot be a placeholder for anything else.",
      call. = FALSE
    )
  }
  if (!is.environment(.envir)) {
    stop("`.envir` must be an environment.", call. = FALSE)
  }
  text <- check_text(.text)

  # Swap placeholders and math for tokens that Markdown passes through untouched
  marks <- gregexpr(placeholder_or_math, text, perl = TRUE)
  found <- regmatches(text, marks)[[1]]
  regmatches(text, marks) <- list(sprintf("shinytangle%dtoken", seq_along(found)))

  is_placeholder <- startsWith(found, "{")
  is_math <- grepl("^(\\\\[[(]|\\$\\$)", found)
  names_in_text <- strip_braces(found[is_placeholder])
  slots <- regmatches(found[is_math], gregexpr(placeholder_in_math, found[is_math], perl = TRUE))
  names_in_math <- strip_braces(as.character(unlist(slots)))
  names_used <- unique(c(names_in_text, names_in_math))

  pieces <- as_pieces(list(...), names_used, ns)
  others <- find_tags(setdiff(names_used, names(pieces)), .envir)
  pieces <- c(pieces, as_pieces(others, names_used, ns))
  check_all_used(names(pieces), names_used, found, is_math)
  for (name in setdiff(names_in_text, names(pieces))) {
    pieces[[name]] <- tangleOutput(ns(name))
  }

  # The first time a name comes up it gets the real thing, and after that a copy
  placed <- character()
  place <- function(name) {
    again <- name %in% placed
    placed <<- c(placed, name)
    if (again) repeat_piece(pieces[[name]], name) else as_html(pieces[[name]])
  }
  replacements <- vapply(found, function(mark) {
    if (startsWith(mark, "{")) {
      place(strip_braces(mark))
    } else if (grepl("^(\\\\[[(]|\\$\\$)", mark)) {
      math_html(mark, names(pieces), place)
    } else {
      htmltools::htmlEscape(mark)
    }
  }, "", USE.NAMES = FALSE)

  html <- as.character(shiny::markdown(text))
  if (grepl("<[^>]*shinytangle[0-9]+token", html)) {
    stop("A placeholder is inside a link address or HTML tag, where it cannot go.", call. = FALSE)
  }
  # A plot or a form field that has a paragraph to itself does without the <p>
  for (i in which(is_block(replacements))) {
    token <- sprintf("shinytangle%dtoken", i)
    html <- sub(paste0("<p>", token, "</p>"), token, html, fixed = TRUE)
  }
  tokens <- gregexpr("shinytangle[0-9]+token", html)
  order <- as.integer(gsub("[^0-9]", "", regmatches(html, tokens)[[1]]))
  regmatches(html, tokens) <- list(replacements[order])

  htmltools::attachDependencies(
    htmltools::HTML(html),
    htmltools::resolveDependencies(c(
      if (any(is_math)) list(katex_dependency()),
      list(tangle_dependency()),
      htmltools::findDependencies(unname(pieces))
    ))
  )
}

placeholder <- "\\{[\\p{L}.][\\p{L}\\p{N}._]*\\}" # {name}

# In math, braces that hold the name of an environment, the columns of an array, or
# words are LaTeX's own
placeholder_in_math <- paste0(
  "\\\\(?:begin\\{(?:d?array|subarray|align(?:ed)?at\\*?)\\}(?:\\[[^]]*\\])?",
  "|begin|end|tag\\*?|operatorname\\*?|(?:text|math)[a-z]*)\\{[^{}]*\\}(*SKIP)(*FAIL)|",
  placeholder
)

placeholder_or_math <- paste(
  "(?ms)^ *(?:```|~~~)[^\n]*(*SKIP)(*FAIL)", # ```{r} opens a block of code
  "\\\\\\(.*?\\\\\\)", # \( ... \)
  "\\\\\\[.*?\\\\\\]", # \[ ... \]
  "\\$\\$.*?\\$\\$", # $$ ... $$
  "\\\\[A-Za-z]+(?:\\{[^{}]*\\})+", # \bar{x} and \frac{a}{b}, wherever they are
  placeholder,
  sep = "|"
)

strip_braces <- function(x) {
  substring(x, 2, nchar(x) - 1)
}

# An equation for the browser to typeset. Its inputs and results wait inside the
# element, in order, and each one takes the place of a marked zero.
math_html <- function(mark, known, place) {
  tex <- substring(mark, 3, nchar(mark) - 2)
  slots <- gregexpr(placeholder_in_math, tex, perl = TRUE)
  names <- strip_braces(regmatches(tex, slots)[[1]])
  is_known <- names %in% known
  contents <- vapply(names[is_known], place, "")
  if (any(is_block(contents))) {
    stop(
      "`{", names[is_known][is_block(contents)][[1]], "}` is a block, which cannot go inside an equation. ",
      "Use an inline input or result, or `inline = TRUE` where Shiny has it.",
      call. = FALSE
    )
  }

  written <- sprintf("{%s}", names)
  written[is_known] <- sprintf("{\\htmlData{shinytangle-slot=%d}{0}}", seq_along(contents) - 1L)
  regmatches(tex, slots) <- list(written)

  sprintf(
    '<shinytangle-math data-tex="%s"%s>%s</shinytangle-math>',
    htmltools::htmlEscape(trimws(tex), attribute = TRUE),
    if (startsWith(mark, "\\(")) "" else ' data-display="true"',
    paste0("<span>", contents, "</span>", recycle0 = TRUE, collapse = "")
  )
}

# Shiny allows an id on a page once, so a repeat shows what the first one shows
repeat_piece <- function(piece, name) {
  if (!has_id(piece)) {
    return(as_html(piece))
  }
  kind <- inline_kind(piece)
  if (is.null(kind)) {
    stop(
      "`{", name, "}` appears more than once. ",
      "Only inline inputs and results can repeat.",
      call. = FALSE
    )
  }
  text <- switch(kind,
    number = piece$children[[1]],
    word = Find(function(option) is.null(htmltools::tagGetAttribute(option, "hidden")), piece$children[[1]])$children[[1]],
    output = ""
  )
  as.character(htmltools::tag("shinytangle-echo", list(
    `data-for` = htmltools::tagGetAttribute(piece, "id"),
    class = paste0("shinytangle-echo-", kind),
    style = htmltools::tagGetAttribute(piece, "style"),
    title = if (kind == "number") htmltools::tagGetAttribute(piece, "title"),
    text
  )))
}

# Variables that hold an input, an output, or other HTML. Anything else is
# ignored, so that a stray `n <- 10` cannot take the place of a result.
find_tags <- function(names, envir) {
  found <- lapply(names, function(name) {
    if (exists(name, envir = envir)) eval(as.name(name), envir)
  })
  names(found) <- names
  found[vapply(found, is_html, NA)]
}

check_text <- function(x) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) {
    stop("The text must be a single string.", call. = FALSE)
  }
  enc2utf8(x)
}

check_all_used <- function(names, names_used, found, is_math) {
  unused <- setdiff(names, names_used)
  if (!length(unused)) {
    return()
  }
  name <- unused[[1]]
  written <- paste0("{", name, "}")
  has_name <- grepl(written, found, fixed = TRUE)
  if (!grepl(paste0("^", placeholder, "$"), written, perl = TRUE)) {
    stop(
      "`", name, "` cannot be a placeholder. Start with a letter, and use only ",
      "letters, digits, dots, and underscores.",
      call. = FALSE
    )
  }
  if (any(has_name & is_math)) {
    stop(
      "`", written, "` holds words for the LaTeX command before it. ",
      "Write `{", written, "}` to put `", name, "` there.",
      call. = FALSE
    )
  }
  if (any(has_name)) {
    stop(
      "`", written, "` is part of a LaTeX command. ",
      "Put the math between `\\(` and `\\)` or between `$$` and `$$`.",
      call. = FALSE
    )
  }
  stop("`", name, "` is not used in the text. Add `", written, "` to it.", call. = FALSE)
}

as_html <- function(piece) {
  if (is_plain_text(piece)) htmltools::htmlEscape(piece) else as.character(piece)
}

# Name every piece, and turn plain values into inputs
as_pieces <- function(values, names_used, ns) {
  labels <- names(values)
  if (is.null(labels)) labels <- rep("", length(values))

  for (i in seq_along(values)) {
    if (labels[[i]] == "") labels[[i]] <- find_label(values[[i]], i, names_used, ns)
    check_id(values[[i]], labels[[i]], ns)
  }
  if (anyDuplicated(labels)) {
    stop("`", labels[[anyDuplicated(labels)]], "` is given more than once.", call. = FALSE)
  }

  names(values) <- labels
  Map(function(value, label) as_piece(value, label, ns), values, labels)
}

# The placeholder that shares its id with a piece. The id can be on an inner tag, and
# the text does not mention the module that it belongs to.
find_label <- function(value, i, names_used, ns) {
  if (is_html(value)) {
    html <- as.character(value)
    ids <- regmatches(html, gregexpr('(?<= id=")[^"]*', html, perl = TRUE))[[1]]
    label <- names_used[ns(names_used) %in% ids | names_used %in% ids]
    if (length(label) == 1) {
      return(label)
    }
  }
  # Not in the text. With an id to go by, the error can say what is missing.
  id <- if (inherits(value, "shiny.tag")) htmltools::tagGetAttribute(value, "id")
  if (!is.null(id)) {
    return(if (startsWith(id, ns(""))) substring(id, nchar(ns("")) + 1) else id)
  }
  stop("Argument ", i + 1, " needs a name that matches a placeholder.", call. = FALSE)
}

# Catch the mix-ups that would leave an input or a result dead
check_id <- function(value, label, ns) {
  kind <- inline_kind(value)
  if (is.null(kind)) {
    return()
  }
  id <- htmltools::tagGetAttribute(value, "id")
  if (id == ns(label)) {
    return()
  }
  if (id == label) {
    fn <- c(number = "tangleNumericInput", word = "tangleChoiceInput", output = "tangleOutput")[[kind]]
    stop(
      "`", label, "` is in a module, so its id needs `ns()`, ",
      "as in `", fn, "(ns(\"", label, "\"), ...)`.",
      call. = FALSE
    )
  }
  if (kind == "output") {
    return()
  }
  stop(
    "The input for `{", label, "}` has the id \"", id, "\". Use the same name for both.",
    call. = FALSE
  )
}

as_piece <- function(value, label, ns) {
  if (is_html(value)) {
    value
  } else if (is.atomic(value) && length(value) > 1) {
    tangleChoiceInput(ns(label), value)
  } else if (is_number(value)) {
    tangleNumericInput(ns(label), value)
  } else if (is.character(value) && length(value) == 1 && !is.na(value)) {
    value
  } else {
    stop(
      "`", label, "` cannot be placed in the text. ",
      "Use a number, some text, a vector of choices, or an HTML tag.",
      call. = FALSE
    )
  }
}

is_html <- function(x) {
  inherits(x, c("shiny.tag", "shiny.tag.list", "html"))
}

# "number", "word", or "output" for the package's own tags, and otherwise NULL
inline_kind <- function(x) {
  if (!inherits(x, "shiny.tag")) {
    return(NULL)
  }
  kinds <- c("number", "word", "output")
  kinds <- kinds[paste0("shinytangle-", kinds) %in% classes_of(x)]
  if (length(kinds)) kinds[[1]]
}

# HTML that starts with a tag that cannot be part of a sentence
is_block <- function(html) {
  grepl("^\\s*<(div|p|pre|h[1-6]|ul|ol|table|form|section|figure|hr)\\b", html)
}

classes_of <- function(tag) {
  strsplit(paste(htmltools::tagGetAttribute(tag, "class"), ""), " ")[[1]]
}

is_plain_text <- function(x) {
  is.character(x) && !inherits(x, "html")
}

has_id <- function(piece) {
  !is_plain_text(piece) && grepl(" id=\"", as.character(piece), fixed = TRUE)
}
