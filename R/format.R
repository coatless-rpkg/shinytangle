# How numbers are written. The browser follows the same rules while the reader
# drags, in numberText() of shinytangle.js.

check_format <- function(format) {
  presets <- c("percent", "comma", "si")
  if (is.null(format) || is.function(format) || (is.character(format) && length(format) == 1 && format %in% presets)) {
    return(format)
  }
  stop('`format` must be "percent", "comma", "si", or a function.', call. = FALSE)
}

# The number in an input, which always shows every digit it has
format_input <- function(x, digits, prefix = "", suffix = "", trim = FALSE, format = NULL, labels = NULL) {
  if (!is.null(labels)) {
    return(add_unit(labels[[as_plain(x)]], prefix, suffix))
  }
  write <- switch(if (is.character(format)) format else "none",
    percent = function(x) fixed(x, max(digits - 2, 0), trim),
    si = function(x) base::format(x, digits = 15, scientific = FALSE, decimal.mark = "."),
    function(x) fixed(x, digits, trim)
  )
  write_number(x, write, prefix, suffix, format)
}

# A result, which is rounded to be easy to read
format_result <- function(value, digits = NULL, prefix = "", suffix = "", format = NULL) {
  if (length(value) == 0) {
    return("")
  }
  if (!is.atomic(value) || length(value) != 1) {
    stop(
      "The text has room for one value, but this result ",
      if (is.atomic(value)) paste("has", length(value)) else paste("is a", class(value)[[1]]), ".",
      call. = FALSE
    )
  }
  if (is.numeric(value) && !is.finite(value)) {
    return(base::format(value))
  }
  if (is.na(value)) {
    return("NA")
  }
  if (is.function(format)) {
    return(add_unit(format_result(format(value)), prefix, suffix))
  }
  if (!is.numeric(value)) {
    # Dates and durations know how to write themselves
    text <- if (is.object(value) && !is.factor(value) && !is.character(value)) {
      base::format(value)
    } else {
      as.character(value)
    }
    return(add_unit(text, prefix, suffix))
  }
  write_number(value, function(x) {
    if (!is.null(digits)) {
      return(fixed(x, digits))
    }
    extreme <- x != 0 && (abs(x) < 1e-5 || abs(x) >= 1e15)
    base::format(x, digits = 4, scientific = extreme, decimal.mark = ".")
  }, prefix, suffix, format)
}

# Apply a preset. `write` turns a number into digits.
write_number <- function(x, write, prefix, suffix, format) {
  if (identical(format, "percent")) {
    return(add_unit(write(100 * x), prefix, paste0("%", suffix)))
  }
  if (identical(format, "si")) {
    # Powers of a thousand, from nano to tera
    power <- if (x == 0) 0 else min(max(floor(log10(abs(x)) / 3 + 1e-9), -3), 4)
    text <- write(x / 1000^power)
    if (abs(as.numeric(text)) >= 1000 && power < 4) { # 999.99 rounds to 1000
      power <- power + 1
      text <- write(x / 1000^power)
    }
    symbol <- c("n", "\u00b5", "m", "", "k", "M", "G", "T")[[power + 4]]
    return(add_unit(text, prefix, sub("^([\\s\u00a0\u202f]*)", paste0("\\1", symbol), suffix, perl = TRUE)))
  }
  text <- write(x)
  if (identical(format, "comma")) {
    whole <- sub("^(-?\\d+).*", "\\1", text)
    text <- paste0(group_thousands(whole), substring(text, nchar(whole) + 1))
  }
  add_unit(text, prefix, suffix)
}

group_thousands <- function(whole) {
  gsub("(?<=\\d)(?=(\\d{3})+$)", ",", whole, perl = TRUE)
}

# Adding zero turns -0 into 0, so a value that rounds to zero loses its sign
fixed <- function(x, digits, trim = FALSE) {
  number <- sprintf("%.*f", as.integer(digits), round(x, digits) + 0)
  if (trim && grepl(".", number, fixed = TRUE)) sub("\\.?0+$", "", number) else number
}

# "1 cookie", but "2 cookies" and "1.0 cookies"; "-$3", but "x = -3"
add_unit <- function(text, prefix, suffix) {
  suffix <- if (text == "1") suffix[[1]] else suffix[[length(suffix)]]
  if (startsWith(text, "-") && grepl("^\\p{Sc}$", enc2utf8(prefix), perl = TRUE)) {
    prefix <- paste0("-", prefix)
    text <- substring(text, 2)
  }
  paste0(prefix, text, suffix)
}

# The browser cannot call an R function, so work out the text for every value that
# the reader can reach, by the same steps as snap() in shinytangle.js
make_labels <- function(format, value, min, max, step, digits, log) {
  if (is.na(min) || is.na(max) || (max - min) / step > 1000) {
    stop(
      "A `format` function needs a `min` and a `max`, with no more than 1,000 steps between them.",
      call. = FALSE
    )
  }
  values <- if (log) {
    c(min, seq(ceiling(min / step), max / step) * step, max)
  } else {
    seq(min, max, by = step)
  }
  values <- unique(vapply(c(values, value), fit_within, 0, min, max, digits)) + 0
  labels <- lapply(values, function(x) {
    label <- format(x)
    if (length(label) != 1) {
      stop("The `format` function must return one piece of text for each number.", call. = FALSE)
    }
    if (is.na(label)) {
      stop("The `format` function has no text for ", as_plain(x), ".", call. = FALSE)
    }
    format_result(label)
  })
  stats::setNames(labels, vapply(values, as_plain, ""))
}
