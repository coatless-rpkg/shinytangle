test_that("the output sits in the sentence as a span", {
  x <- tangleOutput("cost")
  expect_equal(x$name, "span")
  expect_equal(attr_of(x, "id"), "cost")
  expect_match(attr_of(x, "class"), "shiny-text-output")
  expect_match(attr_of(x, "class"), "shinytangle-output")
})

test_that("numbers read naturally without any settings", {
  expect_equal(rendered(42), "42")
  expect_equal(rendered(49.95), "49.95")
  expect_equal(rendered(100 / 7), "14.29")
  expect_equal(rendered(0.03125), "0.03125")
  expect_equal(rendered(0.1 + 0.2), "0.3")
  expect_equal(rendered(100000), "100000")
  expect_equal(rendered(1234567.8), "1234568")
  expect_equal(rendered(1e-10), "1e-10")
  expect_equal(rendered(0), "0")
})

test_that("digits, prefix, and suffix are applied", {
  expect_equal(rendered(49.95, digits = 2, prefix = "$"), "$49.95")
  expect_equal(rendered(50, digits = 2, prefix = "$"), "$50.00")
  expect_equal(rendered(12.6, digits = 0, suffix = "%"), "13%")
  expect_equal(rendered(-0.04, digits = 1), "0.0")
})

test_that("words pass through", {
  expect_equal(rendered("obtuse"), "obtuse")
  expect_equal(rendered("heads", suffix = "!"), "heads!")
  expect_equal(rendered(factor("b", levels = c("a", "b"))), "b")
  expect_equal(rendered(TRUE), "TRUE")
  expect_equal(rendered(as.Date("2026-01-02")), "2026-01-02")
})

test_that("values that are not there do not break the sentence", {
  expect_equal(rendered(NULL), "")
  expect_equal(rendered(numeric()), "")
  expect_equal(rendered(NA_real_, digits = 2, prefix = "$"), "NA")
  expect_equal(rendered(NaN), "NaN")
  expect_equal(rendered(Inf, digits = 1), "Inf")
  expect_equal(rendered(NA_character_), "NA")
})

test_that("anything but a single value is an error the author can act on", {
  expect_error(rendered(1:3), "room for one value, but this result has 3")
  expect_error(rendered(shiny::tags$b("x")), "room for one value")
  expect_error(renderTangle(1, digits = -1), "`digits` must be a whole number")
})

test_that("it follows the reactive values it reads", {
  shiny::testServer(
    function(input, output, session) {
      output$cost <- renderTangle(input$n * 9.99, digits = 2, prefix = "$")
      quoted <- quote(input$n + 1)
      output$more <- renderTangle(quoted, quoted = TRUE)
    },
    {
      session$setInputs(n = 2)
      expect_equal(output$cost, "$19.98")
      expect_equal(output$more, "3")
      session$setInputs(n = 3)
      expect_equal(output$cost, "$29.97")
    }
  )
})

test_that("a unit can agree with the result", {
  unit <- c(" head", " heads")
  expect_equal(rendered(1, suffix = unit), "1 head")
  expect_equal(rendered(1.04, digits = 0, suffix = unit), "1 head")
  expect_equal(rendered(0, suffix = unit), "0 heads")
  expect_equal(rendered(1.5, suffix = unit), "1.5 heads")
})

test_that("signs and units read correctly", {
  expect_equal(rendered(-3, prefix = "$"), "-$3")
  expect_equal(rendered(-3, digits = 2, prefix = "\u20ac"), "-\u20ac3.00")
  expect_equal(rendered(as.difftime(5, units = "mins")), "5 mins")
})
