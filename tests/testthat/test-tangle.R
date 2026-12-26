html <- function(...) as.character(tangle(...))

test_that("placeholders become inputs, and the rest become results", {
  x <- html(
    "Toss a {coin} coin {n} times to see {heads} heads.",
    coin = c("fair", "biased"),
    n = tangleNumericInput("n", 10, min = 1, max = 500)
  )
  expect_match(x, '<span id="coin" class="shinytangle-word"')
  expect_match(x, '<span id="n" class="shinytangle-number"')
  expect_match(x, 'to see <span [^>]*id="heads"></span> heads\\.</p>')
})

test_that("punctuation stays attached", {
  x <- html("Sides {a}, {b}. A ({word})!", a = 3, b = 4, word = c("x", "y"))
  expect_match(x, "3</span>, <span")
  expect_match(x, "4</span>. A (<span", fixed = TRUE)
  expect_match(x, "y</span></span>)!</p>", fixed = TRUE)
})

test_that("plain values are turned into inputs or text", {
  expect_match(html("{x}", x = 0.5), 'data-value="0.5"')
  expect_match(html("{x}", x = c("90%" = 0.9, "95%" = 0.95)), 'data-type="number"')
  expect_match(html("{x}", x = c(with = TRUE, without = FALSE)), 'data-type="logical"')
  expect_match(html("Hi {who}, {who}", who = "A & B"), "Hi A &amp; B, A &amp; B")
  expect_match(html("{x}", x = shiny::tags$em("so")), "<em>so</em>")
  expect_error(html("{x}", x = TRUE), "`x` cannot be placed in the text")
  expect_error(html("{x}", x = NULL), "`x` cannot be placed in the text")
})

test_that("inputs without a name are placed by their id", {
  expect_match(html("Roll {n} dice", tangleNumericInput("n", 2)), 'Roll <span id="n"')
  expect_error(html("Roll {n} dice", 2), "needs a name")
})

test_that("it works inside modules", {
  ns <- shiny::NS("mod")
  x <- html("{a} {b} {out}", a = 1, tangleNumericInput(ns("b"), 2), ns = ns)
  expect_match(x, 'id="mod-a"')
  expect_match(x, 'id="mod-b"')
  expect_match(x, 'id="mod-out"')
  expect_error(html("{b}", tangleNumericInput("b", 2), ns = ns), 'tangleNumericInput(ns("b"), ...)', fixed = TRUE)
  expect_error(html("{b}", b = tangleNumericInput("b", 2), ns = ns), 'tangleNumericInput(ns("b"), ...)', fixed = TRUE)
})

test_that("text is markdown, and inputs can sit in code", {
  x <- html("One **{n}**.\n\nTwo `rnorm({m})`.", n = 1, m = 2)
  expect_match(x, "<strong><span id=\"n\"")
  expect_match(x, "<code>rnorm(<span id=\"m\"", fixed = TRUE)
  expect_equal(lengths(regmatches(x, gregexpr("<p>", x))), 2)
})

test_that("math is typeset, and its own braces are left alone", {
  x <- html("Let \\(\\bar{x} < \\frac{a}{b}\\) and $$x_{i}$$ be {m} in { x }.")
  expect_match(x, '<shinytangle-math data-tex="\\bar{x} &lt; \\frac{a}{b}"></shinytangle-math>', fixed = TRUE)
  expect_match(x, '<shinytangle-math data-tex="x_{i}" data-display="true"></shinytangle-math>', fixed = TRUE)
  expect_match(x, "in { x }", fixed = TRUE)
  expect_match(x, 'id="m"')
})

test_that("the browser files come along once", {
  deps <- htmltools::findDependencies(tangle("{a} {b}", a = 1))
  expect_equal(vapply(deps, `[[`, "", "name"), "shinytangle")
})

test_that("mistakes are reported where they are made", {
  expect_error(html("Roll {nn} dice", n = 2), "`n` is not used in the text")
  expect_error(html("{go} and {go}", actionLink("go", "Go")), "`{go}` appears more than once", fixed = TRUE)
  expect_error(html("{og}", actionLink("go", "Go")), "Add `{go}` to it", fixed = TRUE)
  expect_error(html("{m}", tangleNumericInput("a-n", 2), ns = shiny::NS("a")), "Add `{n}` to it", fixed = TRUE)
  expect_error(html("{n}", n = tangleNumericInput("m", 2)), 'has the id "m"')
  expect_error(html("[a](http://x.org/{n})"), "inside a link address")
  expect_error(html(1), "The text must be a single string")
  expect_error(html(text = "{n}", n = 1), "first argument")
  expect_error(html("$\\bar{n}$", n = 1), "is part of a LaTeX command")
  expect_error(html("{ns}", ns = 5), "`{ns}` cannot be a placeholder", fixed = TRUE)
  expect_error(html("{n}", .envir = list(n = 1)), "`.envir` must be an environment", fixed = TRUE)
  expect_error(html("{my-name}", `my-name` = 5), "`my-name` cannot be a placeholder", fixed = TRUE)
})

test_that("any name can be a placeholder", {
  expect_match(html("Wait {t} s", t = 5), 'id="t"')
  expect_match(html("{te} {text} {x}", te = 5, text = "a", x = 1), 'id="te"')
  expect_match(html("Die {gr\u00f6\u00dfe}", "gr\u00f6\u00dfe" = 5), 'id="gr\u00f6\u00dfe"')
})

test_that("math commands are left alone even without math marks", {
  x <- html("$\\bar{x}$ and $\\frac{a}{b}$ with {m}")
  expect_match(x, "$\\bar{x}$ and $\\frac{a}{b}$ with <span", fixed = TRUE)
})

test_that("content that is not an input or result can repeat", {
  expect_match(html("{so} {so}", so = shiny::tags$em("so")), "<em>so</em> <em>so</em>")
})

test_that("inputs and results can go inside math", {
  x <- html(
    "$$\\hat{y} = {b} + \\sqrt{m} x_{i} = {out}$$",
    b = 1, tangleNumericInput("m", 0.5), out = tangleOutput("out")
  )
  slot <- function(i) sprintf("{\\htmlData{shinytangle-slot=%d}{0}}", i)
  expect_match(
    x, sprintf('data-tex="\\hat{y} = %s + \\sqrt%s x_{i} = %s"', slot(0), slot(1), slot(2)),
    fixed = TRUE
  )
  expect_match(x, 'data-display="true"><span><span id="b".*</span><span><span id="m".*</span><span><span [^>]*id="out"')
  expect_match(html("Is \\({n} < 5\\)?", n = 1), "= *\"[{].htmlData[^\"]* &lt; 5\"")
})

test_that("math brings the files that typeset it, and only math does", {
  names_of <- function(x) vapply(htmltools::findDependencies(x), `[[`, "", "name")
  expect_equal(names_of(tangle("$$x$$ {a}", a = 1)), c("katex", "shinytangle"))
  katex <- katex_dependency()
  files <- file.path(system.file(package = "shinytangle"), katex$src$file)
  expect_true(all(file.exists(file.path(files, c(katex$script, katex$stylesheet)))))
})

test_that("an input or result that repeats follows the first one", {
  x <- html("From {n} to \\({n}\\), {out} and {out}", n = 2)
  expect_equal(lengths(regmatches(x, gregexpr(' id="n"', x))), 1)
  expect_match(x, '<shinytangle-echo data-for="n" class="shinytangle-echo-number"[^>]*>2</shinytangle-echo>')
  expect_match(x, '<shinytangle-echo data-for="out" class="shinytangle-echo-output"></shinytangle-echo>')
  expect_match(html("{w} {w}", w = c("a", "b")), 'class="shinytangle-echo-word">a</shinytangle-echo>')
  expect_match(html("{n} {n}", n = 2, ns = shiny::NS("mod")), 'data-for="mod-n"')
})

test_that("variables that hold inputs or outputs are found, as in glue", {
  n <- tangleNumericInput("n", 7)
  total <- shiny::textOutput("total", inline = TRUE)
  x <- as.character(tangle("Roll {n} dice for {total}: \\({n}\\)"))
  expect_match(x, 'data-value="7"')
  expect_match(x, '<span id="total" class="shiny-text-output"></span>', fixed = TRUE)

  # Arguments win, and other variables do not get in the way of results
  expect_match(as.character(tangle("{n}", n = 3)), 'data-value="3"')
  heads <- 10
  expect_match(as.character(tangle("{heads} {mean}")), 'id="heads"></span> <span [^>]*id="mean"')
  expect_match(html("{x}", .envir = list2env(list(x = shiny::tags$b("hi")))), "<b>hi</b>")
})

test_that("any Shiny input or output can be placed by its id", {
  x <- html("{go}, then {plot}", shiny::actionLink("go", "Go"), shiny::plotOutput("plot", inline = TRUE))
  expect_match(x, '<a id="go"')
  expect_match(x, 'id="plot"')
  expect_match(html("{go}", go = shiny::actionLink("other", "Go")), 'id="other"')
  expect_error(html("{x}", shiny::tags$em("no id")), "needs a name")

  # Many Shiny inputs keep their id on a tag further in
  expect_match(html("{x}", shiny::numericInput("x", "X", 1)), '<input id="x"')
  expect_match(html("{x}", shiny::textInput("m-x", "X"), ns = shiny::NS("m")), 'id="m-x"')
  expect_error(html("{y}", shiny::numericInput("x", "X", 1)), "needs a name")
})

test_that("blocks get a place of their own", {
  x <- html("One {n}\n\n{plot}\n\nTwo", shiny::plotOutput("plot"))
  expect_no_match(x, "<p><div", fixed = TRUE)
  expect_match(x, 'id="plot"')
  expect_match(html("{n}"), "<p><span", fixed = TRUE)
  expect_error(html("\\({z}\\)", shiny::textOutput("z")), "`{z}` is a block", fixed = TRUE)
})

test_that("every piece of an equation has one slot", {
  x <- html("$$\\text{{who}} = {n} + {two}$$", who = "Ada", n = 5, two = shiny::tagList(shiny::tags$b(1), shiny::tags$b(2)))
  expect_match(x, "><span>Ada</span><span><span id=\"n\"")
  expect_match(x, "<span><b>1</b>\\s*<b>2</b></span></shinytangle-math>")
})

test_that("words that belong to LaTeX are not placeholders", {
  tex <- function(...) sub('.*data-tex="([^"]*)".*', "\\1", html(...))
  expect_equal(tex("$$\\begin{cases} 1 \\end{cases} {cases}$$", cases = 2), "\\begin{cases} 1 \\end{cases} {\\htmlData{shinytangle-slot=0}{0}}")
  expect_match(tex("$$\\begin{array}{c} {c} \\end{array}$$", c = 2), "\\begin{array}{c} {\\html", fixed = TRUE)
  expect_match(tex("$$\\begin{pmatrix}{a}\\end{pmatrix}$$", a = 2), "\\begin{pmatrix}{\\html", fixed = TRUE)
  expect_match(tex("$$\\text{sd} = {sd}$$", sd = 2), "\\text{sd} = {\\html", fixed = TRUE)
  expect_match(tex("$$\\operatorname{sd}({sd})$$", sd = 2), "\\operatorname{sd}({\\html", fixed = TRUE)
  expect_match(tex("$$\\mathbf{{n}}$$", n = 2), "\\mathbf{{\\html", fixed = TRUE)
  expect_error(html("$$\\text{sd}$$", sd = 2), "Write `{{sd}}`", fixed = TRUE)
})

test_that("a block of code keeps its language", {
  expect_match(html("```{r}\nrnorm({n})\n```", n = 5), "<pre><code class=\"language-\\{r\\}\">rnorm\\(<span id=\"n\"")
})

test_that("a mistake in a variable is not hidden", {
  card <- function(n = tangleNumericInput("n", 5, min = 10)) tangle("Roll {n}")
  expect_error(card(), "min")
  card <- function(total) tangle("{total}")
  expect_error(card(), "total")
})

test_that("results in a module need its namespace too", {
  ns <- shiny::NS("m")
  expect_match(html("\\({z}\\)", z = tangleOutput(ns("z")), ns = ns), 'id="m-z"')
  expect_error(html("\\({z}\\)", z = tangleOutput("z"), ns = ns), 'tangleOutput(ns("z")', fixed = TRUE)
})
