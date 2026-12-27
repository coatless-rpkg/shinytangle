# Checks ----------------------------------------------------------------------

is_number <- function(x) {
  is.numeric(x) && length(x) == 1 && is.finite(x)
}

check_number <- function(x, name) {
  if (!is_number(x)) {
    stop("`", name, "` must be a single number.", call. = FALSE)
  }
  without_noise(as.numeric(x))
}

check_positive <- function(x, name) {
  x <- check_number(x, name)
  if (x <= 0) {
    stop("`", name, "` must be greater than zero.", call. = FALSE)
  }
  x
}

# A limit that is absent (NULL or NA) becomes NA
check_limit <- function(x, name) {
  if (is.null(x) || (length(x) == 1 && is.na(x))) {
    return(NA_real_)
  }
  check_number(x, name)
}

check_digits <- function(x) {
  x <- check_number(x, "digits")
  if (x < 0 || x > 10 || x != round(x)) {
    stop("`digits` must be a whole number from 0 to 10.", call. = FALSE)
  }
  x
}

check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1 || is.na(x)) {
    stop("`", name, "` must be TRUE or FALSE.", call. = FALSE)
  }
  x
}

check_string <- function(x, name) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) {
    stop("`", name, "` must be a single string.", call. = FALSE)
  }
  x
}

# One string, or a singular and a plural
check_suffix <- function(x) {
  if (!is.character(x) || !length(x) %in% 1:2 || anyNA(x)) {
    stop("`suffix` must be one string, or two: singular and plural.", call. = FALSE)
  }
  x
}

# A color as CSS. R comes first, so that one value gives the same color in the text
# and in a plot: CSS has another "green", and no "gray50".
check_color <- function(x) {
  x <- check_string(x, "color")
  rgba <- tryCatch(grDevices::col2rgb(x, alpha = TRUE), error = function(e) NULL)
  if (!is.null(rgba)) {
    hex <- sprintf("#%02X%02X%02X%02X", rgba[1], rgba[2], rgba[3], rgba[4])
    return(sub("^(.{7})FF$", "\\1", hex))
  }
  only_css <- c(
    "aqua", "crimson", "fuchsia", "indigo", "lime", "olive", "rebeccapurple",
    "silver", "teal", "currentcolor"
  )
  if (!tolower(x) %in% only_css && !grepl("^[A-Za-z-]+\\([^;{}]+\\)$", x)) {
    stop(
      "`color` must be a color from R or CSS, such as \"steelblue\", \"#4682B4\", ",
      "or \"var(--bs-danger)\", not \"", x, "\".",
      call. = FALSE
    )
  }
  x
}

# The stylesheet takes colors from properties. Set on one element, they are for that
# one, and the red of an error still wins.
color_style <- function(color, property = "--shinytangle-color") {
  if (!is.null(color)) paste0(property, ": ", check_color(color))
}

check_session <- function(session) {
  if (is.null(session) || is.character(session)) {
    stop(
      "Updating an input needs an active Shiny session. ",
      "Call this from the server function, and name `inputId` if you leave `session` out.",
      call. = FALSE
    )
  }
  session
}

drop_nulls <- function(x) {
  x[!vapply(x, is.null, logical(1))]
}

# Numbers ---------------------------------------------------------------------

# Decimal places needed to write `x` down, ignoring floating point noise
decimals <- function(x, max = 10) {
  for (d in seq(0, max)) {
    if (abs(x - round(x, d)) <= 1e-12 * max(1, abs(x))) {
      return(d)
    }
  }
  max
}

# 0.3 for the 0.30000000000000004 that a calculation can give
without_noise <- function(x) {
  rounded <- round(x, decimals(x))
  if (abs(x - rounded) <= 1e-12 * max(1, abs(x))) rounded else x
}

# Decimal places worth showing for a starting value: all of a short one, and at
# least two significant digits of a long or small one
value_decimals <- function(x) {
  small <- if (x == 0) 0 else ceiling(-log10(abs(x))) + 1
  decimals(x, max = min(max(4, small), 10))
}

# Round to what can be shown, without leaving the limits
fit_within <- function(x, min, max, digits) {
  x <- base::min(base::max(x, min, na.rm = TRUE), max, na.rm = TRUE)
  rounded <- round(x, digits)
  if (!is.na(max) && rounded > max) rounded <- round(rounded - 10^-digits, digits)
  if (!is.na(min) && rounded < min) rounded <- round(rounded + 10^-digits, digits)
  rounded
}

# Written out in full, exactly, and always with a "."
as_plain <- function(x) {
  write <- function(digits) {
    format(x, digits = digits, scientific = FALSE, trim = TRUE, decimal.mark = ".")
  }
  if (as.numeric(write(15)) == x) write(15) else write(17)
}

# Browser side ----------------------------------------------------------------

tangle_dependency <- function() {
  htmltools::htmlDependency(
    name = "shinytangle",
    version = utils::packageVersion("shinytangle"),
    package = "shinytangle",
    src = "www",
    script = "shinytangle.js",
    stylesheet = "shinytangle.css",
    all_files = FALSE
  )
}

katex_dependency <- function() {
  htmltools::htmlDependency(
    name = "katex",
    version = "0.19.2",
    package = "shinytangle",
    src = "www/katex",
    script = "katex.min.js",
    stylesheet = "katex.min.css"
  )
}
