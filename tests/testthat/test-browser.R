skip_on_cran()
skip_if_not_installed("shinytest2")
skip_if_not_installed("chromote")
skip_if(is.null(chromote::find_chrome()), "Chrome is not available")

# Leave no browser, or its temporary files, behind
withr::defer(
  if (chromote::has_default_chromote_object()) chromote::default_chromote_object()$close(),
  teardown_env()
)

start_app <- function(name = "inputs", env = parent.frame(), ...) {
  app <- shinytest2::AppDriver$new(test_path("apps", name), width = 1000, height = 800, ...)
  withr::defer(app$stop(), envir = env)
  app$wait_for_idle()
  app
}

# Real mouse, wheel, and key events, at the middle of an input
mouse <- function(app, type, x, y, ...) {
  app$get_chromote_session()$Input$dispatchMouseEvent(type = type, x = x, y = y, ...)
}
middle <- function(app, id) {
  unlist(app$get_js(sprintf(
    "(() => { const el = document.getElementById('%s');
      el.scrollIntoView({ block: 'nearest', behavior: 'instant' });
      const r = el.getBoundingClientRect();
      return [r.x + r.width / 2, r.y + r.height / 2]; })()", id
  )))
}
# `ten` moves one step per 8 pixels and `dynamic` one per 5. The tests stop in the
# middle of a step, because its edge can fall either way by a fraction of a pixel.
drag <- function(app, id, across, down = 0, halfway = NULL) {
  at <- middle(app, id)
  mouse(app, "mousePressed", at[1], at[2], button = "left", clickCount = 1)
  for (i in 1:10 / 10) {
    mouse(app, "mouseMoved", at[1] + across * i, at[2] + down * i, button = "left", buttons = 1)
    if (i == 0.5 && !is.null(halfway)) halfway()
  }
  mouse(app, "mouseReleased", at[1] + across, at[2] + down, button = "left", clickCount = 1)
  app$wait_for_idle()
}
click <- function(app, id) drag(app, id, 0)
press <- function(app, key) {
  session <- app$get_chromote_session()
  text <- if (key == "Enter") "\r"
  session$Input$dispatchKeyEvent(type = "keyDown", key = key, text = text)
  session$Input$dispatchKeyEvent(type = "keyUp", key = key)
  app$wait_for_idle()
}
type_value <- function(app, id, text) {
  click(app, id)
  app$get_chromote_session()$Input$insertText(text = text)
  press(app, "Enter")
}

swipe <- function(app, id, across, down) {
  session <- app$get_chromote_session()
  session$Emulation$setTouchEmulationEnabled(enabled = TRUE)
  at <- middle(app, id)
  touch <- function(type, points) session$Input$dispatchTouchEvent(type = type, touchPoints = points)
  touch("touchStart", list(list(x = at[1], y = at[2])))
  for (i in 1:10 / 10) {
    touch("touchMove", list(list(x = at[1] + across * i, y = at[2] + down * i)))
  }
  touch("touchEnd", list())
  app$wait_for_idle()
}

# What the reader sees and what the server gets
expect_input <- function(app, id, shown, sent) {
  expect_equal(app$get_js(sprintf("document.getElementById('%s').innerText", id)), shown)
  expect_equal(app$get_value(input = id), sent)
}
is_typing <- function(app) app$get_js("document.querySelector('.shinytangle-editor') !== null")

test_that("dragging sideways changes a number and its result", {
  app <- start_app()
  drag(app, "ten", 20)
  expect_input(app, "ten", "7", 7)
  expect_equal(app$get_value(output = "total"), "$69.93")
  drag(app, "ten", -36)
  expect_input(app, "ten", "3", 3)
  drag(app, "ten", 0, down = 60)
  expect_input(app, "ten", "3", 3)
  expect_false(is_typing(app))
})

test_that("a selection on the page does not get in the way of a drag", {
  app <- start_app()
  app$run_js("getSelection().selectAllChildren(document.body)")
  drag(app, "ten", 20)
  expect_input(app, "ten", "7", 7)
  expect_equal(app$get_js("document.activeElement.id"), "ten")
})

test_that("dragging stops at the last step inside the limits", {
  app <- start_app()
  drag(app, "five", 300)
  expect_input(app, "five", "10", 10)
  drag(app, "people", 300)
  expect_input(app, "people", "10000", 10000)
})

test_that("clicking lets the reader type", {
  app <- start_app()
  type_value(app, "fine", "12.5")
  expect_input(app, "fine", "12.50", 12.5)
  type_value(app, "fine", "0,125")
  expect_input(app, "fine", "0.13", 0.13)
  type_value(app, "price", "$2,500")
  expect_input(app, "price", "$2500.00", 2500)
  type_value(app, "ten", "99")
  expect_input(app, "ten", "10", 10)
  type_value(app, "ten", "nonsense")
  expect_input(app, "ten", "10", 10)
})

test_that("Escape abandons what was typed", {
  app <- start_app()
  click(app, "ten")
  app$get_chromote_session()$Input$insertText(text = "9")
  press(app, "Escape")
  expect_input(app, "ten", "5", 5)
})

test_that("the keyboard moves a number", {
  app <- start_app()
  app$run_js("document.getElementById('ten').focus()")
  press(app, "ArrowUp")
  expect_input(app, "ten", "6", 6)
  press(app, "End")
  expect_input(app, "ten", "10", 10)
  press(app, "Home")
  expect_input(app, "ten", "0", 0)
})

test_that("scrolling past a number leaves it alone", {
  app <- start_app()
  at <- middle(app, "ten")
  mouse(app, "mouseWheel", at[1], at[2], deltaX = 0, deltaY = 200)
  app$wait_for_js("window.scrollY > 0")
  expect_equal(app$get_value(input = "ten"), 5)
})

# Where things are around the number `ten`, in pixels below its baseline: its arrows,
# its underline, its focus ring, and the tallest letters that can stand on the next
# line. An element with the style of the arrows shows where they are.
around_number <- function(app) {
  app$get_js("(() => {
    const el = document.getElementById('ten'), arrow = getComputedStyle(el, '::before');
    const twin = document.createElement('i'), base = document.createElement('i');
    for (const name of arrow) twin.style.setProperty(name, arrow.getPropertyValue(name));
    base.style.display = 'inline-block';
    el.prepend(twin, base);
    const box = twin.getBoundingClientRect(), baseline = base.getBoundingClientRect().bottom;
    twin.remove(); base.remove();
    const text = getComputedStyle(el), px = parseFloat, digits = document.createRange();
    const pen = document.createElement('canvas').getContext('2d');
    pen.font = [text.fontWeight, text.fontSize, text.fontFamily].join(' ');
    digits.selectNodeContents(el);
    return {
      top: box.top - baseline, bottom: box.bottom - baseline,
      underline: px(text.textUnderlineOffset) + px(text.textDecorationThickness),
      ring: el.getBoundingClientRect().bottom - baseline + px(text.outlineOffset),
      letters: px(text.lineHeight) - pen.measureText('bdfhkl').actualBoundingBoxAscent,
      added: el.getBoundingClientRect().width - digits.getBoundingClientRect().width
    };
  })()")
}

# Text and headings in Bootstrap 3 and 5, large text, and an airy page, in a common
# font and in one that has its baseline a tenth of its size higher up in the line
in_many_settings <- function(app, check) {
  app$run_js("
    const high = document.createElement('style');
    high.textContent = '@font-face { font-family: high; src: local(\\'Liberation Sans\\'), local(\\'Arial\\');' +
      ' ascent-override: 73%; descent-override: 27%; line-gap-override: 0%; }';
    document.head.append(high);
  ")
  sizes <- list(
    c(14, 1.428), c(24, 1.1), c(16, 1.5), c(16, 1.2), c(28, 1.2), c(28, 1.3), c(44, 1.42), c(16, 1.7)
  )
  for (font in c("sans-serif", "high")) {
    for (size in sizes) {
      app$run_js(sprintf(
        "document.getElementById('ten').closest('p').style.font = '%spx/%s %s'", size[1], size[2], font
      ))
      check(around_number(app), sprintf("in %s px %s text, %s apart", size[1], font, size[2]))
    }
  }
}

arrow_opacity <- function(app) {
  Sys.sleep(0.3) # longer than they take to fade
  as.numeric(unlist(app$get_js(
    "['::before', '::after'].map((x) => getComputedStyle(document.getElementById('ten'), x).opacity)"
  )))
}

test_that("the arrows under a number fit between its underline and the next line", {
  app <- start_app()
  at <- middle(app, "ten")
  mouse(app, "mouseMoved", at[1], at[2])
  expect_equal(arrow_opacity(app), c(0.8, 0.8))

  # With half a pixel to spare, or rounding could still make them touch
  in_many_settings(app, function(at, where) {
    expect_gt(at$top - at$underline, 0.5, label = paste("room above the arrows", where))
    expect_gt(at$letters - at$bottom, 0.5, label = paste("room below the arrows", where))
    expect_gt(at$bottom - at$top, 3, label = paste("height of the arrows", where))
    expect_equal(at$added, 0, label = paste("width the arrows add", where))
  })
})

test_that("the arrows fit inside the focus ring, and show where a limit is", {
  app <- start_app()
  press(app, "Tab")
  app$run_js("document.getElementById('ten').focus()")
  expect_true(app$get_js("document.getElementById('ten').matches(':focus-visible:not(:hover)')"))
  expect_equal(arrow_opacity(app), c(0.8, 0.8))

  in_many_settings(app, function(at, where) {
    expect_gt(at$top, 0.5, label = paste("room below the digits", where))
    expect_gt(at$ring - at$bottom, 0.5, label = paste("room above the ring", where))
  })

  press(app, "End")
  expect_equal(arrow_opacity(app), c(0.8, 0))
})

test_that("a number leaves no gap in a paragraph that starts with an indent", {
  app <- start_app()
  gap <- app$get_js("(() => {
    const el = document.getElementById('ten'), digits = document.createRange();
    el.closest('p').style.textIndent = '2em';
    digits.selectNodeContents(el);
    return digits.getBoundingClientRect().left - el.getBoundingClientRect().left;
  })()")
  expect_equal(gap, 0)
})

test_that("a finger can drag a number sideways and scroll past it", {
  app <- start_app()
  swipe(app, "ten", across = 28, down = 0)
  expect_input(app, "ten", "8", 8)
  swipe(app, "ten", across = 15, down = -40)
  expect_input(app, "ten", "8", 8)
  expect_gt(app$get_js("window.scrollY"), 10)
})

test_that("words step through their choices and keep their type", {
  app <- start_app()
  expect_input(app, "level", "90%", 0.9)
  click(app, "level")
  expect_input(app, "level", "95%", 0.95)
  click(app, "sides")
  expect_input(app, "sides", "two-sided", TRUE)
})

test_that("inputs added later work, and binding twice does not double up", {
  app <- start_app()
  drag(app, "dynamic", 12)
  expect_input(app, "dynamic", "7", 7)
  app$run_js("Shiny.unbindAll(document.body); Shiny.bindAll(document.body);")
  app$wait_for_idle()
  click(app, "sides")
  expect_input(app, "sides", "two-sided", TRUE)
})

test_that("the server can change inputs", {
  app <- start_app()
  app$click("update")
  app$wait_for_idle()
  expect_input(app, "ten", "99", 99)
  expect_input(app, "level", "99%", 0.99)
  expect_input(app, "sides", "two-sided", TRUE)
})

test_that("a slow result has no spinner on top of the words around it", {
  app <- start_app()
  app$run_js("document.getElementById('total').classList.add('recalculating')")
  spinner <- app$get_js("getComputedStyle(document.getElementById('total'), '::after').display")
  expect_equal(spinner, "none")
})

# Equations and before-and-after ----------------------------------------------

befores <- function(app, ids) {
  vapply(paste0(ids, "_before"), function(id) app$get_value(input = id), 0, USE.NAMES = FALSE)
}

test_that("numbers can be dragged inside a fraction and under a root", {
  app <- start_app("equations")
  expect_true(app$get_js("['b', 'top', 'sigma', 'n'].every(id => document.getElementById(id).closest('.katex'))"))
  expect_equal(app$get_value(output = "z"), "1.00")
  # Tab goes through a fraction from the top
  expect_equal(
    unlist(app$get_js("Array.from(document.querySelectorAll('.mfrac [id][tabindex]'), el => el.id)")),
    c("top", "sigma", "n")
  )

  drag(app, "n", 45)
  expect_input(app, "n", "36", 36)
  drag(app, "top", 12)
  expect_input(app, "top", "5", 5)
  expect_equal(app$get_js("document.getElementById('z').innerText"), "2.00")
  type_value(app, "n", "9")
  expect_input(app, "n", "9", 9)
})

test_that("a value from before the latest change is there from the start", {
  app <- start_app("equations")
  expect_equal(app$get_value(output = "first"), "3 1")
  expect_equal(app$get_value(input = "level_before"), "low")
  expect_equal(app$get_value(input = "part-k_before"), 4)

  # Both come from the moment the latest drag began
  drag(app, "m", 20)
  expect_equal(app$get_value(input = "m"), 3)
  expect_equal(befores(app, c("b", "m")), c(3, 1))
  drag(app, "b", -20)
  expect_equal(app$get_value(input = "b"), 1)
  expect_equal(befores(app, c("b", "m")), c(3, 3))
  drag(app, "b", 12)
  expect_equal(befores(app, c("b", "m")), c(1, 3))
})

test_that("a run of keys is one change, and so is a click on a word", {
  app <- start_app("equations")
  app$run_js("document.getElementById('b').focus()")
  for (i in 1:3) press(app, "ArrowUp")
  expect_equal(app$get_value(input = "b"), 6)
  expect_equal(befores(app, "b"), 3)
  click(app, "level")
  expect_input(app, "level", "high", "high")
  expect_equal(app$get_value(input = "level_before"), "low")
  expect_equal(befores(app, "b"), 6)
})

test_that("what the server changes in response belongs to the same change", {
  app <- start_app("equations")
  drag(app, "b", 20)
  expect_equal(app$get_value(input = "follower"), 50)
  expect_equal(befores(app, c("b", "follower")), c(3, 30))
  # A button that changes inputs is a change of its own
  click(app, "reset")
  expect_equal(app$get_value(input = "b"), 3)
  expect_equal(befores(app, c("b", "follower")), c(5, 50))
})

test_that("a repeat follows its input and can be used in its place", {
  app <- start_app("equations")
  app$run_js("document.querySelectorAll('shinytangle-echo:not(:empty)').forEach((e) => { e.id = 'echo-' + e.dataset.for })")
  drag(app, "echo-m", 20)
  expect_input(app, "m", "3", 3)
  expect_equal(app$get_js("document.getElementById('echo-m').innerText"), "3")
  type_value(app, "echo-m", "7")
  expect_input(app, "m", "7", 7)
  expect_equal(app$get_js("document.getElementById('echo-m').innerText"), "7")
  click(app, "echo-level")
  expect_input(app, "level", "high", "high")
  expect_equal(app$get_js("document.getElementById('echo-level').innerText"), "high")
  expect_equal(app$get_js("document.getElementById('echo-z').innerText"), app$get_value(output = "z"))
})

test_that("an equation can arrive later and be replaced", {
  app <- start_app("inputs")
  expect_equal(app$get_js("typeof window.katex"), "undefined")
  app$click("equation")
  app$wait_for_js("document.querySelector('#slope') && document.querySelector('#slope').closest('.katex')")
  drag(app, "slope", 20)
  expect_input(app, "slope", "4", 4)
  expect_equal(app$get_value(input = "slope_before"), 2)

  app$click("equation")
  app$wait_for_idle()
  expect_input(app, "slope", "3", 3)
  expect_equal(app$get_value(input = "slope_before"), 3)
  drag(app, "slope", 20)
  expect_equal(app$get_value(input = "slope_before"), 3)
  expect_equal(app$get_js("document.querySelectorAll('[data-input-id=slope_before]').length"), 1)
})

test_that("a mistake in the LaTeX does not take the input away", {
  app <- start_app("equations")
  expect_true(app$get_js("document.querySelector('#kept').closest('shinytangle-math').innerText.includes('frac')"))
  drag(app, "kept", 20)
  expect_input(app, "kept", "4", 4)
})

test_that("a result can use the name of a value from before", {
  app <- start_app("before")
  drag(app, "n", 20)
  expect_input(app, "n", "7", 7)
  expect_equal(befores(app, "n"), 5)
  expect_equal(app$get_js("document.getElementById('n_before').innerText"), "5")
})

test_that("values from before survive when inputs are taken out and put back", {
  app <- start_app("before")
  app$run_js("
    window.kept = document.getElementById('n').parentElement;
    window.place = kept.nextElementSibling;
    Shiny.unbindAll(kept, true);
    kept.remove();
  ")
  drag(app, "k", 20)
  app$run_js("place.before(kept); Shiny.bindAll(kept.parentElement);")
  app$wait_for_idle()
  drag(app, "n", 20)
  expect_input(app, "n", "7", 7)
  expect_equal(befores(app, c("n", "k")), c(5, 6))

  # A new input under the same name
  click(app, "swap")
  expect_input(app, "n", "9", 9)
  expect_equal(befores(app, "n"), 9)
  drag(app, "n", 20)
  drag(app, "n", 20)
  expect_input(app, "n", "13", 13)
  expect_equal(befores(app, "n"), 11)
})

test_that("nothing but a change ends the last one", {
  app <- start_app("before")
  # The server takes a second to answer. A click on plain text does not matter.
  at <- middle(app, "s")
  mouse(app, "mousePressed", at[1], at[2], button = "left", clickCount = 1)
  mouse(app, "mouseMoved", at[1] + 20, at[2], button = "left", buttons = 1)
  mouse(app, "mouseReleased", at[1] + 20, at[2], button = "left", clickCount = 1)
  Sys.sleep(0.3)
  expect_true(app$get_js("document.documentElement.classList.contains('shiny-busy')"))
  click(app, "blank")
  expect_input(app, "fol", "5", 5)
  expect_equal(befores(app, c("s", "fol")), c(3, 3))

  # Neither does a key in the middle of a drag
  session <- app$get_chromote_session()
  drag(app, "k", 36, halfway = function() {
    session$Input$dispatchKeyEvent(type = "keyDown", key = "Shift")
    session$Input$dispatchKeyEvent(type = "keyUp", key = "Shift")
  })
  expect_equal(app$get_value(input = "k"), 8)
  expect_equal(befores(app, "k"), 4)

  # Nor an update that changes nothing
  click(app, "same")
  expect_equal(befores(app, "k"), 4)
})

test_that("text in an equation keeps its place", {
  app <- start_app("before")
  expect_match(app$get_js("document.querySelector('shinytangle-math').innerText.replace(/\\s/g, '')"), "^Ada=4$")
})

# Formats ----------------------------------------------------------------------

test_that("the browser writes numbers the way R does", {
  app <- start_app("formats")
  texts <- app$get_js("Array.from(document.querySelectorAll('.shinytangle-number'), el => [el.dataset.fromR, el.textContent])")
  expect_length(texts, 12)
  for (text in texts) expect_equal(text[[2]], text[[1]])

  drag(app, "share", 20)
  expect_input(app, "share", "40%", 0.4)
  drag(app, "month", 20)
  expect_input(app, "month", "May", 5)
  drag(app, "wide", 200)
  expect_equal(app$get_js("document.getElementById('wide').innerText"), "320,000")
  drag(app, "price", 200)
  expect_input(app, "price", "about 30", 30)
})

test_that("readers can type what they see", {
  app <- start_app("formats")
  type_value(app, "share", "12")
  expect_input(app, "share", "12%", 0.12)
  type_value(app, "share", "80%")
  expect_input(app, "share", "80%", 0.8)
  type_value(app, "rate", "5.25% a year")
  expect_input(app, "rate", "5.25% a year", 0.0525)
  type_value(app, "people", "2,500 people")
  expect_input(app, "people", "2,500 people", 2500)
  type_value(app, "pitch", "3.2 kHz")
  expect_input(app, "pitch", "3.2 kHz", 3200)
  type_value(app, "pitch", "800")
  expect_input(app, "pitch", "800 Hz", 800)
  type_value(app, "sales", "$3.1M")
  expect_input(app, "sales", "$3.1M", 3100000)
  type_value(app, "delay", "150 ms")
  expect_input(app, "delay", "150 ms", 0.15)
  type_value(app, "delay", "1")
  expect_input(app, "delay", "1 second", 1)
  type_value(app, "month", "october")
  expect_input(app, "month", "October", 10)
  type_value(app, "fee", "1.5")
  expect_input(app, "fee", "$1.5", 1.5)
  type_value(app, "when", "May 2024")
  expect_input(app, "when", "May 2024", 5)
  type_value(app, "when", "june")
  expect_input(app, "when", "June 2024", 6)
  type_value(app, "pitch", "2 khz")
  expect_input(app, "pitch", "2 kHz", 2000)
  # Nobody means thousandths of a dollar here
  type_value(app, "sales", "$4m")
  expect_input(app, "sales", "$4M", 4000000)

  # Phones show letters where letters can be typed
  modes <- app$get_js("['share', 'month', 'pitch'].map(id => {
    const el = document.getElementById(id);
    el.click();
    const mode = el.nextElementSibling.inputMode;
    el.nextElementSibling.blur();
    return mode;
  })")
  expect_equal(unlist(modes), c("decimal", "text", "text"))
})

test_that("a number keeps its format when the server changes it", {
  app <- start_app("formats")
  app$click("update")
  app$wait_for_idle()
  expect_input(app, "share", "50.0%", 0.5)
  expect_input(app, "month", "13", 13)

  # Values that had a label keep it
  type_value(app, "month", "4")
  app$click("halves")
  app$wait_for_idle()
  expect_input(app, "month", "April", 4)
})

# Points on plots --------------------------------------------------------------

# The plots in this app are 400 pixels wide and high, without margins, and their axes go
# from 0 to 10. One unit is 40 pixels.
start_points <- function(name = "points", env = parent.frame()) {
  app <- start_app(name, env)
  app$run_js("document.querySelectorAll('shinytangle-point').forEach((e, i) => { e.id = 'point' + i })")
  app$wait_for_js("!document.getElementById('point0').hidden")
  app
}
# Where a point is, in the units of its plot
where <- function(app, point, plot = "plot") {
  at <- middle(app, point)
  corner <- unlist(app$get_js(sprintf(
    "(() => { const r = document.querySelector('#%s img').getBoundingClientRect(); return [r.left, r.bottom]; })()", plot
  )))
  c(at[1] - corner[1], corner[2] - at[2]) / 40
}

test_that("a point moves two numbers, and the numbers move the point", {
  app <- start_points()
  expect_equal(where(app, "point0"), c(2, 3), tolerance = 0.03)
  drag(app, "point0", 122, -78)
  expect_input(app, "x", "5", 5)
  expect_input(app, "y", "5", 5)
  expect_equal(where(app, "point0"), c(5, 5), tolerance = 0.03)
  expect_equal(app$get_value(output = "sum"), "10")
  expect_equal(befores(app, c("x", "y")), c(2, 3))

  drag(app, "x", 36)
  expect_equal(where(app, "point0"), c(9, 5), tolerance = 0.03)
  # It stops at the limits of the numbers, which here end before the plot does
  drag(app, "point0", 390, 390)
  expect_input(app, "x", "9", 9)
  expect_input(app, "y", "0", 0)
})

test_that("both numbers of a point arrive together", {
  app <- start_points()
  app$run_js("document.querySelector('.shinytangle-plot:has(#pair) shinytangle-point').id = 'both'")
  for (far in c(320, -320, 320)) {
    at <- middle(app, "both")
    mouse(app, "mousePressed", at[1], at[2], button = "left", clickCount = 1)
    for (i in 1:60 / 60) {
      mouse(app, "mouseMoved", at[1] + far * i, at[2] - far * i, button = "left", buttons = 1)
      Sys.sleep(0.01)
    }
    mouse(app, "mouseReleased", at[1] + far, at[2] - far, button = "left", clickCount = 1)
  }
  app$wait_for_idle()
  expect_equal(app$get_value(input = "px"), 9)
  expect_equal(app$get_value(input = "py"), 9)
  expect_equal(as.numeric(app$get_value(output = "apart")), 0)
})

test_that("a point stays under the finger and leaves the page alone", {
  app <- start_points()
  swipe(app, "point0", 40, -82)
  expect_input(app, "x", "3", 3)
  expect_input(app, "y", "5", 5)
  expect_equal(app$get_js("window.scrollY"), 0)
})

test_that("a line moves along one axis, with a number that is not in the text", {
  app <- start_points()
  size <- unlist(app$get_js("(() => { const r = document.getElementById('point1').getBoundingClientRect(); return [r.width, r.height]; })()"))
  expect_equal(size[2], 400, tolerance = 0.01)
  expect_equal(where(app, "point1")[1], 6, tolerance = 0.03)
  drag(app, "point1", -80, 50)
  expect_equal(app$get_value(input = "cut"), 4)
  expect_equal(befores(app, "cut"), 6)
})

test_that("a point can be moved from the keyboard, and says where it is", {
  app <- start_points()
  app$run_js("document.getElementById('point0').focus()")
  press(app, "ArrowRight")
  press(app, "ArrowRight")
  press(app, "ArrowDown")
  expect_input(app, "x", "4", 4)
  expect_input(app, "y", "2", 2)
  expect_equal(befores(app, c("x", "y")), c(2, 3))
  said <- app$get_js("['aria-label', 'aria-valuenow', 'aria-valuetext'].map(a => document.getElementById('point0').getAttribute(a))")
  expect_equal(unlist(said), c("Across and Up", "4", "4, 2"))
})

test_that("a log axis is followed", {
  app <- start_points()
  # From 1 to 10000 in 400 pixels
  expect_equal(where(app, "point2", "log")[1], 5, tolerance = 0.03)
  drag(app, "point2", 100)
  expect_equal(app$get_value(input = "big"), 1000)
  expect_equal(where(app, "point2", "log")[1], 7.5, tolerance = 0.03)
})

test_that("axes that follow the point do not run away", {
  app <- start_points()
  # The axis goes from 0 to twice the number, so the point is always in the middle
  expect_equal(where(app, "point3", "chase")[1], 5, tolerance = 0.03)
  # Wait for the new axis on the way
  at <- middle(app, "point3")
  mouse(app, "mousePressed", at[1], at[2], button = "left", clickCount = 1)
  for (across in c(20, 40, 60, 80)) {
    mouse(app, "mouseMoved", at[1] + across, at[2], button = "left", buttons = 1)
    app$wait_for_idle()
  }
  mouse(app, "mouseReleased", at[1] + 80, at[2], button = "left", clickCount = 1)
  app$wait_for_idle()
  expect_equal(app$get_value(input = "far"), 14)
  expect_equal(where(app, "point3", "chase")[1], 5, tolerance = 0.03)
})

test_that("a point keeps up with the page", {
  app <- start_points()
  # The server moves a number, the text above grows, and the plot fails and comes back
  click(app, "nudge")
  expect_equal(where(app, "point0"), c(7, 3), tolerance = 0.03)
  app$run_js("document.getElementById('spacer').style.height = '60px'")
  expect_equal(where(app, "point0"), c(7, 3), tolerance = 0.03)
  click(app, "fail")
  expect_true(app$get_js("document.getElementById('point0').hidden"))
  click(app, "fail")
  app$wait_for_js("!document.getElementById('point0').hidden")
  expect_equal(where(app, "point0"), c(7, 3), tolerance = 0.03)

  # Everything arrives together later on, and again
  for (i in 1:2) {
    click(app, "more")
    app$wait_for_js("document.querySelector('#late img') && !document.querySelector('#more_ui shinytangle-point').hidden")
    app$run_js("document.querySelector('#more_ui shinytangle-point').id = 'later'")
    drag(app, "later", 40)
    expect_equal(app$get_value(input = "u"), i + 1)
  }
})

test_that("a point keeps to limits that change while it is dragged", {
  app <- start_points("points-odd")
  # The plot fills its box, although the point has put a frame around it
  expect_equal(where(app, "point0", "sum"), c(3, 6), tolerance = 0.03)
  at <- middle(app, "point0")
  mouse(app, "mousePressed", at[1], at[2], button = "left", clickCount = 1)
  # The last move changes nothing, so the server does not repeat the limit
  for (across in c(80, 160, 200, 201)) {
    mouse(app, "mouseMoved", at[1] + across, at[2], button = "left", buttons = 1)
    app$wait_for_idle()
  }
  mouse(app, "mouseReleased", at[1] + 201, at[2], button = "left", clickCount = 1)
  app$wait_for_idle()
  expect_input(app, "a", "8", 8)
  expect_input(app, "b", "2", 2)
})

test_that("a drag starts from a number that was just typed", {
  app <- start_points("points-odd")
  click(app, "b")
  app$run_js("document.querySelector('.shinytangle-editor').value = '4'")
  drag(app, "point0", 40)
  expect_input(app, "a", "4", 4)
  expect_input(app, "b", "4", 4)
})

test_that("a point leaves with its number", {
  app <- start_points("points-odd")
  expect_false(app$get_js("document.getElementById('point1').hidden"))
  click(app, "remove")
  expect_true(app$get_js("document.getElementById('point1').hidden"))
})

test_that("a swipe that scrolls the page puts a line back", {
  app <- start_points("points-odd")
  app$run_js("document.getElementById('point1').scrollIntoView({ block: 'center', behavior: 'instant' })")
  swipe(app, "point1", 30, -200)
  expect_gt(app$get_js("window.scrollY"), 0)
  expect_input(app, "c", "5.0", 5)
})

test_that("a point is in the right place on a page that is scaled", {
  app <- start_points("points-odd")
  # Shiny makes the picture half as large, and then CSS does so again, which leaves
  # 10 pixels for each unit
  expect_equal(where(app, "point2", "small") * 4, c(5, 5), tolerance = 0.03)
  drag(app, "point2", 20, -10)
  expect_equal(app$get_value(input = "d"), 7)
  expect_equal(app$get_value(input = "e"), 6)
  expect_equal(where(app, "point2", "small") * 4, c(7, 6), tolerance = 0.03)
})

test_that("the up arrow goes up on an axis that is upside down", {
  app <- start_points("points-odd")
  app$run_js("document.getElementById('point3').focus()")
  before <- where(app, "point3", "back")[2]
  press(app, "ArrowDown")
  expect_equal(app$get_value(input = "f"), 1000)
  expect_lt(where(app, "point3", "back")[2], before)
  press(app, "ArrowUp")
  expect_equal(app$get_value(input = "f"), 0)
  limits <- app$get_js("['aria-valuemin', 'aria-valuemax', 'aria-orientation'].map(a => document.getElementById('point3').getAttribute(a))")
  expect_equal(unlist(limits), c("0", "50000", "vertical"))
})

# Colors ----------------------------------------------------------------------

color_at <- function(app, css) {
  app$get_js(sprintf("getComputedStyle(document.querySelector('%s')).color", css))
}
rust <- "rgb(183, 75, 33)"
plum <- "rgb(95, 5, 91)"

test_that("a number has its color in a repeat, while typing, and on a plot", {
  app <- start_app("colors")
  expect_equal(color_at(app, "#low"), rust)
  expect_equal(color_at(app, "shinytangle-echo[data-for=low]:not(:empty)"), rust)

  app$run_js("document.querySelector('shinytangle-echo[data-for=low]:not(:empty)').id = 'echo'")
  for (id in c("low", "echo")) {
    click(app, id)
    expect_equal(color_at(app, ".shinytangle-editor"), rust)
    expect_equal(app$get_js("getComputedStyle(document.activeElement).outlineColor"), rust)
    press(app, "Escape")
  }

  # A line has the color of its number. A point between two colors has neither,
  # and one with a color of its own keeps that.
  expect_equal(color_at(app, "shinytangle-point[data-x=low]:not([data-y])"), rust)
  expect_equal(color_at(app, "shinytangle-point[data-x=low][data-y=high]"), "rgb(29, 95, 196)")
  expect_equal(color_at(app, "shinytangle-point[data-x=high]"), plum)
})

test_that("a page can color all of its inputs, and all of its results", {
  app <- start_app("colors")
  expect_equal(color_at(app, "#plain"), color_at(app, "body"))
  expect_equal(color_at(app, "#width"), plum)

  app$run_js("document.body.style.cssText = '--shinytangle-color: rgb(4, 5, 6); --shinytangle-output-color: rgb(1, 2, 3)'")
  expect_equal(color_at(app, "#plain"), "rgb(1, 2, 3)")
  expect_equal(color_at(app, "shinytangle-point[data-x=low][data-y=high]"), "rgb(4, 5, 6)")
  expect_equal(color_at(app, "#width"), plum)
  expect_equal(color_at(app, "#low"), rust)
})

test_that("an error is red in a result with a color", {
  app <- start_app("colors")
  expect_equal(color_at(app, "#broken"), "rgb(255, 0, 0)")
})

# Names -----------------------------------------------------------------------

# Open an app, and give the repeats in a box names such as `second-n`
start_names <- function(name = "names", env = parent.frame(), ...) {
  app <- start_app(name, env, ...)
  name_repeats(app)
  app
}
name_repeats <- function(app) {
  app$run_js("document.querySelectorAll('div[id] shinytangle-echo').forEach((e) => {
    e.id = e.closest('div[id]').id + '-' + e.dataset.for;
  })")
}
text_in <- function(app, id) {
  text <- app$get_js(sprintf("document.getElementById('%s').innerText", id))
  trimws(gsub("\\s+", " ", text))
}
# How many elements have an id
count <- function(app, ids) {
  code <- "document.querySelectorAll(`[id='%s']`).length"
  vapply(ids, function(id) app$get_js(sprintf(code, id)), 0, USE.NAMES = FALSE)
}
# Which of these boxes an element is in
box <- function(app, id, boxes) {
  boxes <- paste0("#", boxes, collapse = ", ")
  app$get_js(sprintf("document.getElementById('%s').closest('%s').id", id, boxes))
}
# What the browser tells the author of an app
advice <- function(app) {
  app$get_js("0") # brings the log up to date
  logs <- as.data.frame(app$get_logs())
  logs$message[logs$location == "chromote" & logs$level %in% c("warning", "error", "throw")]
}

test_that("a name can be in several texts", {
  app <- start_names()
  expect_equal(text_in(app, "first"), "First 5 and fair give 15 fair.")
  expect_equal(text_in(app, "second"), "Second 5 and fair give 15 fair.")
  # Of two inputs by the same name, the first one counts
  expect_equal(text_in(app, "third"), "Third 5.")
  expect_equal(text_in(app, "plain"), "Plain 5 and 5 give 15 fair")

  drag(app, "second-n", 20)
  expect_input(app, "n", "7", 7)
  click(app, "second-coin")
  expect_input(app, "coin", "biased", "biased")
  drag(app, "third-n", 20)
  expect_input(app, "n", "9", 9)
  expect_equal(text_in(app, "first"), "First 9 and biased give 27 biased.")
  expect_equal(text_in(app, "second"), "Second 9 and biased give 27 biased.")
  expect_equal(text_in(app, "third"), "Third 9.")
  expect_equal(text_in(app, "plain"), "Plain 9 and 9 give 27 biased")
  # A result has its color in all of them
  expect_equal(color_at(app, "#total"), "rgb(255, 0, 0)")
  expect_equal(color_at(app, "#second-total"), "rgb(255, 0, 0)")

  # In a module
  drag(app, "rest-part-size", 20)
  expect_input(app, "part-size", "6", 6)
  expect_equal(text_in(app, "rest"), "Half of 6 is 3.")
  expect_equal(count(app, c("n", "coin", "total", "part-size", "part-half")), rep(1, 5))
  expect_equal(advice(app), character())
})

test_that("a point moves a number that is in several texts", {
  app <- start_names()
  app$wait_for_js("!document.querySelector('shinytangle-point').hidden")
  app$run_js("document.querySelector('shinytangle-point').id = 'point'")
  drag(app, "point", 32)
  expect_input(app, "n", "8", 8)
  expect_equal(text_in(app, "second"), "Second 8 and fair give 24 fair.")
  at <- middle(app, "point")[1]
  drag(app, "second-n", 20)
  expect_equal(middle(app, "point")[1] - at, 20, tolerance = 0.03)
  expect_equal(advice(app), character())
})

test_that("a name in several texts leaves no gap in a row", {
  app <- start_names()
  gap <- app$get_js("document.getElementById('r').getBoundingClientRect().left -
    document.querySelector('#row b').getBoundingClientRect().right")
  expect_equal(gap, 50, tolerance = 0.01)
})

test_that("an input that arrives later is the one that counts", {
  app <- start_names()
  expect_equal(text_in(app, "early"), "Early gives .")
  click(app, "show_a")
  expect_equal(text_in(app, "early"), "Early 2 gives 4.")
  click(app, "show_b")
  expect_equal(text_in(app, "b"), "B has 2.")
  drag(app, "k", 20)
  expect_equal(text_in(app, "early"), "Early 4 gives 8.")
  expect_equal(text_in(app, "b"), "B has 4.")

  # When it goes, the next one takes over, with the number that the reader has chosen
  click(app, "show_a")
  expect_input(app, "k", "4", 4)
  expect_equal(text_in(app, "b"), "B has 4.")
  drag(app, "k", 20)
  expect_input(app, "k", "6", 6)
  expect_equal(text_in(app, "early"), "Early 6 gives 12.")
  click(app, "show_b")
  expect_equal(text_in(app, "early"), "Early gives 12.")
  click(app, "show_a")
  expect_equal(text_in(app, "early"), "Early 2 gives 4.")
})

test_that("an update arrives when its text goes away with it", {
  app <- start_names("names-server")
  for (go in 1:4) {
    click(app, "go")
    expect_input(app, "k", as.character(20 + go), 20 + go)
    expect_equal(text_in(app, "second"), sprintf("Second %d.", 20 + go))
  }
  # And the value from before belongs to the number that is left
  click(app, "go")
  drag(app, "k", 20)
  expect_input(app, "k", "27", 27)
  expect_equal(befores(app, "k"), 25)
  expect_equal(advice(app), character())
})

test_that("a text can be written again on every step of a drag", {
  app <- start_names("names-server")
  expect_equal(text_in(app, "written"), "Now 5 is 5, and twice that is 10.")
  # Wait for the new text on the way
  drag(app, "n", 28, halfway = function() app$wait_for_idle())
  expect_input(app, "n", "8", 8)
  expect_equal(text_in(app, "written"), "Now 8 is 8, and twice that is 16.")

  # A result stays when the server makes one of its places again
  for (i in 1:2) {
    click(app, "again")
    expect_equal(text_in(app, "stays"), sprintf("Before %d.", i))
    expect_equal(text_in(app, "made"), sprintf("Made %d.", i))
  }
  expect_equal(count(app, c("n", "double", "total")), rep(1, 3))
  expect_equal(advice(app), character())
})

test_that("what a name shows moves to the tab that is open", {
  app <- start_names("names-tabs")
  open_tab <- function(name) {
    app$run_js(sprintf("document.querySelector('[data-value=%s]').click()", name))
    app$wait_for_idle()
  }
  expect_equal(text_in(app, "one"), "One has 5, 1, and 6.")
  n <- 5
  tabs <- c("Two", "Three", "Four", "One", "Two", "Four", "Three", "One")
  for (i in seq_along(tabs)) {
    open_tab(tabs[i])
    if (tabs[i] == "Four") next
    # The one for the keyboard is here, too
    app$run_js("document.getElementById('n').focus()")
    press(app, "ArrowUp")
    n <- n + 1
    # And so is the update that the server sends when a tab opens
    expect_equal(text_in(app, tolower(tabs[i])), sprintf("%s has %d, %d, and %d.", tabs[i], n, i + 1, n + 1))
    # Nothing is lost when the server writes this text again
    if (tabs[i] == "Three") {
      click(app, "again")
      expect_equal(text_in(app, "three"), sprintf("Three has %d, %d, and %d.", n, i + 1, n + 1))
      expect_equal(app$get_value(input = "n"), n)
    }
  }
  expect_equal(count(app, c("n", "opened", "next_one")), rep(1, 3))
  expect_equal(advice(app), character())
})

test_that("the keyboard reaches what is in the panel that is open", {
  app <- start_names("names-tabs")
  for (panel in c("B", "A")) {
    app$run_js(sprintf("document.querySelector('.accordion-item[data-value=%s] button').click()", panel))
    id <- paste0("in_", tolower(panel))
    app$wait_for_js(sprintf("document.querySelector('#%s #s') !== null", id))
    app$run_js("document.getElementById('s').focus()")
    press(app, "ArrowUp")
    expect_equal(text_in(app, id), sprintf("%s has %d.", panel, if (panel == "B") 2 else 3))
  }
})

test_that("the keyboard reaches what is in a dialog", {
  open_dialog <- function(app) {
    click(app, "ask")
    app$wait_for_js("document.querySelector('#question #n') !== null")
    app$run_js("document.getElementById('n').focus()")
    press(app, "ArrowUp")
  }
  close_dialog <- function(app) {
    app$run_js("document.querySelector('.modal-footer button').click()")
    app$wait_for_js("document.getElementById('question') === null")
    app$wait_for_idle()
  }

  # In Bootstrap 3
  app <- start_names("names-server")
  open_dialog(app)
  expect_equal(text_in(app, "question"), "Is it 6 and 12?")
  close_dialog(app)
  expect_equal(box(app, "n", c("drag", "written")), "drag")
  drag(app, "n", 20)
  expect_input(app, "n", "8", 8)
  expect_equal(advice(app), character())

  # And in Bootstrap 5
  app <- start_names("names-tabs")
  open_dialog(app)
  press(app, "Tab")
  press(app, "Enter")
  expect_equal(text_in(app, "question"), "Is it 6 and biased?")
  close_dialog(app)
  expect_equal(box(app, "n", c("one", "two")), "one")
  expect_equal(box(app, "coin", "page"), "page")
  expect_input(app, "coin", "biased", "biased")
  expect_equal(advice(app), character())
})

test_that("the keyboard reaches what is in a card on full screen", {
  app <- start_names("names-tabs")
  app$run_js("document.querySelector('.card:has(#right) .bslib-full-screen-enter').click()")
  app$wait_for_js("document.querySelector('#right #z') !== null")
  app$run_js("document.getElementById('z').focus()")
  press(app, "ArrowUp")
  expect_equal(text_in(app, "right"), "Right has 2.")
  press(app, "Escape")
  expect_equal(text_in(app, "left"), "Left has 2.")
  drag(app, "z", 20)
  expect_input(app, "z", "4", 4)
})

test_that("a drag goes on when another text with the number goes away", {
  app <- start_names("names-tabs")
  expect_equal(text_in(app, "only"), "Only 5.")
  drag(app, "any-small", 60)
  expect_input(app, "small", "12", 12)
  expect_equal(text_in(app, "any"), "There are 12.")
  # From now on, this is the real one
  app$run_js("document.getElementById('small').focus()")
  press(app, "ArrowUp")
  expect_equal(text_in(app, "any"), "There are 13.")
})

# Messages for authors --------------------------------------------------------

test_that("a mistake is explained even if the server is busy at first, and then has no news", {
  app <- start_app("mistakes-quiet")
  # As Shiny does it. After real work, there would always be news in its test mode.
  app$run_js("document.documentElement.classList.add('shiny-busy')")
  Sys.sleep(2.5)
  app$run_js("document.documentElement.classList.remove('shiny-busy')")
  for (i in 1:50) {
    if (length(advice(app))) break
    Sys.sleep(0.2)
  }
  expect_match(advice(app), 'No output on the server is called "haeds"', fixed = TRUE)
})

test_that("there is no alarm about a name that can still be filled", {
  app <- start_names()
  Sys.sleep(4)
  expect_equal(text_in(app, "early"), "Early gives .")
  expect_equal(advice(app), character())
})

test_that("mistakes that only the browser can see are explained", {
  skip_if_not_installed("shiny", "1.8.1.1") # before, one repeated id stops the page
  app <- start_names("mistakes", check_names = FALSE)
  explained <- function(...) {
    wanted <- c(...)
    for (i in 1:50) {
      found <- advice(app)
      missing <- Filter(function(x) !any(grepl(x, found, fixed = TRUE)), wanted)
      if (!length(missing)) break
      Sys.sleep(0.2)
    }
    # And nothing else is
    others <- Filter(function(x) !any(vapply(wanted, grepl, NA, x, fixed = TRUE)), found)
    expect_equal(c(missing, others), character())
  }
  app$run_js("document.getElementById('update').click()")
  mistakes <- c(
    'No output on the server is called "haeds"',
    '"size" is an input',
    '"curve": 2 outputs', # from Shiny
    'chart = plotOutput("chart")',
    'picture = uiOutput("picture", inline = TRUE)',
    'table = tableOutput("table")',
    'no number on the page is called "cut"',
    '"coin" has no choice "odd"',
    "min (30) is above max (10)"
  )
  explained(mistakes)
  # Also when the server writes a text with a mistake again
  app$run_js("document.getElementById('update').click()")
  expect_no_match(app$get_js("document.body.innerText"), "object Object|<table")

  # What is out of sight has not been worked out, so nothing can be said about it yet
  app$run_js("document.querySelector('[data-value=Two]').click()")
  explained(mistakes, 'No output on the server is called "tials"')

  # With devmode(), they are on the page as well
  skip_if_not_installed("shiny", "1.10.0")
  on_page <- app$get_js("Array.from(document.querySelectorAll('shiny-error-message'), (x) => x.getAttribute('headline'))")
  expect_contains(unlist(on_page), c("Nothing fills {haeds}", "{chart} is not a number or a phrase"))
})
