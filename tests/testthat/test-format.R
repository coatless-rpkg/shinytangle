number <- function(value, ...) tangleNumericInput("x", value, ...)

test_that("percent shows a share as readers write it", {
  x <- number(0.35, min = 0, max = 1, format = "percent")
  expect_equal(text_of(x), "35%")
  expect_equal(attr_of(x, "data-value"), "0.35")
  expect_equal(attr_of(x, "data-step"), "0.01")
  # Whole percents, even for a value that needs one decimal
  expect_equal(attr_of(number(0.5, format = "percent"), "data-step"), "0.01")
  expect_equal(text_of(number(0.5, step = 0.005, format = "percent")), "50.0%")
  # `digits` counts what is on the page
  expect_equal(text_of(number(0.5, digits = 1, format = "percent")), "50.0%")
  expect_equal(text_of(number(0.07, format = "percent", suffix = " of people")), "7% of people")
  expect_error(number(0.5, step = 0.001, digits = 0, format = "percent"), "`digits = 0` cannot show")

  expect_equal(rendered(1 / 3, format = "percent"), "33.33%")
  expect_equal(rendered(1 / 3, digits = 0, format = "percent"), "33%")
  expect_equal(rendered(0.07, format = "percent"), "7%")
})

test_that("comma groups thousands", {
  expect_equal(text_of(number(1120, format = "comma", suffix = " people")), "1,120 people")
  expect_equal(text_of(number(1234567.25, format = "comma", prefix = "$")), "$1,234,567.25")
  expect_equal(text_of(number(-1000, format = "comma", prefix = "$")), "-$1,000")
  expect_equal(text_of(number(999, format = "comma")), "999")
  expect_equal(rendered(1234.56789, digits = 4, format = "comma"), "1,234.5679")
  expect_equal(rendered(1e6, format = "comma"), "1,000,000")
})

test_that("si shortens large and small numbers, next to the unit", {
  si <- function(value, ...) text_of(number(value, format = "si", ...))
  expect_equal(si(1500, suffix = " Hz"), "1.5 kHz")
  expect_equal(si(1000, suffix = " Hz"), "1 kHz")
  expect_equal(si(999, suffix = " Hz"), "999 Hz")
  expect_equal(si(0, suffix = " Hz"), "0 Hz")
  expect_equal(si(2500000, prefix = "$"), "$2.5M")
  expect_equal(si(-2500000, prefix = "$"), "-$2.5M")
  expect_equal(si(0.02, suffix = " s"), "20 ms")
  expect_equal(si(0.000005, suffix = " s"), "5 \u00b5s")
  # An input never hides digits
  expect_equal(si(1234, suffix = " Hz"), "1.234 kHz")

  expect_equal(rendered(1234567, format = "si"), "1.235M")
  expect_equal(rendered(1234567, digits = 1, format = "si", suffix = " W"), "1.2 MW")
  expect_equal(rendered(999999, format = "si"), "1M")
})

test_that("any function can write the number", {
  x <- number(3, min = 1, max = 12, format = function(m) month.name[m])
  expect_equal(text_of(x), "March")
  labels <- jsonlite::fromJSON(attr_of(x, "data-labels"))
  expect_equal(unlist(labels, use.names = FALSE), month.name)
  expect_equal(names(labels), as.character(1:12))

  # Functions of one number at a time are fine
  x <- number(0, min = 0, max = 1, step = 0.5, format = function(x) if (x == 0) "free" else paste0("$", x))
  expect_equal(text_of(x), "free")
  expect_equal(attr_of(x, "data-labels"), '{"0":"free","0.5":"$0.5","1":"$1"}')

  # Every number is written by itself, as in a result
  dollars <- function(x) paste0("$", format(x, big.mark = ","))
  x <- number(500, min = 0, max = 2000, step = 500, format = dollars)
  expect_equal(text_of(x), "$500")
  expect_equal(unlist(jsonlite::fromJSON(attr_of(x, "data-labels")), use.names = FALSE), c("$0", "$500", "$1,000", "$1,500", "$2,000"))
  power <- function(x) 10^x
  expect_equal(text_of(number(5, min = 0, max = 6, format = power)), rendered(5, format = power))
  expect_equal(text_of(number(1, min = 0, max = 3, format = format, suffix = c(" cookie", " cookies"))), "1 cookie")

  # A log scale lands on multiples of the step, and on its limits
  x <- number(1, min = 1, max = 95, step = 10, log = TRUE, format = function(x) paste0("v", x))
  expect_equal(names(jsonlite::fromJSON(attr_of(x, "data-labels"))), as.character(c(1, seq(10, 90, 10), 95)))
  # One decimal place cannot show 7.26, so the number goes no further than 7.2
  x <- number(3, min = 1, max = 7.26, step = 0.5, log = TRUE, format = function(x) paste(x, "km"))
  labels <- unlist(jsonlite::fromJSON(attr_of(x, "data-labels")), use.names = FALSE)
  expect_equal(utils::tail(labels, 2), c("7 km", "7.2 km"))

  expect_equal(rendered(3, format = function(m) month.name[m]), "March")
  expect_equal(rendered(as.Date("2024-05-06"), format = function(d) base::format(d, "%d %B")), "06 May")
})

test_that("mistakes in a format are explained", {
  expect_error(number(1, format = "dollars"), '"percent", "comma", "si", or a function')
  expect_error(number(1, format = function(x) "a"), "needs a `min` and a `max`")
  expect_error(number(1, min = 0, max = 1e6, format = function(x) "a"), "1,000 steps")
  expect_error(number(1, min = 1, max = 13, format = function(m) month.name[m]), "no text for 13")
  expect_error(number(1, min = 0, max = 2, format = function(x) c("a", "b")), "one piece of text")
  expect_error(renderTangle(1, format = "dollars"), '"percent", "comma", "si", or a function')
})

test_that("a bookmarked value is written in the format too", {
  with_bookmark("?_inputs_&x=0.2", expect_equal(text_of(number(0.35, format = "percent")), "20%"))
})

test_that("numbers too large or small to write out keep their exponent", {
  expect_equal(rendered(1e-6, format = "comma"), "1e-06")
  expect_equal(rendered(-1e15, format = "comma"), "-1e+15")
})

test_that("a symbol follows any kind of space", {
  expect_equal(rendered(1500, format = "si", suffix = "\u00a0Hz"), "1.5\u00a0kHz")
})
