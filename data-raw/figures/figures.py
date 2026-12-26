"""The figures of the vignettes. A docstring is the figure's description for screen readers."""

import math


def figure(width, height):
    def mark(f):
        f.size = (width, height)
        return f
    return mark


@figure(720, 300)
def one_number(f):
    """The sentence Eating 3 cookies is 150 calories, above one line of server code. A thread runs from
    the 3 down to input$cookies in the code. Another runs from the end of renderTangle() back up to the 150."""
    f.rect(8, 24, 704, 104, "page", "line")
    f.label_(28, 50, "On the page")
    eat, n, mid, res, end = f.run(360, 98, ["Eating ", ("3 cookies", "input"), " is ", ("150", "result"), " calories."], 32, anchor="middle")
    f.rect(8, 200, 704, 88, "panel")
    f.label_(28, 226, "In the server")
    code = f.run(360, 260, [("output$calories", "ink"), (" <- renderTangle(", "soft"), ("input$cookies", "blue"), (" * 50", "ink"), (")", "soft")], 18, "code", "middle")
    f.thread(n.x, n.under + 6, code[2].x, code[2].top - 6)
    f.thread(code[4].x, code[4].top - 6, res.x, res.under + 4, "hot", bend=0.62)
    f.note(316, 172, ["The reader changes it"], anchor="end")
    f.note(556, 156, ["The result goes back"])


@figure(720, 330)
def anatomy(f):
    """The sentence Toss a fair coin 20 times, with notes. The dashed underline marks what a reader can
    change. Click a word for the next one. Drag a number sideways, or click it to type. The small arrows
    under the number show which way it can go. With the keyboard, arrow keys move one step."""
    f.rect(60, 104, 600, 112, "page", "line")
    _, coin, _, n, _ = f.run(360, 172, ["Toss a ", ("fair", "input"), " coin ", ("20", "input"), " times."], 44, anchor="middle")
    f.drag_arrows(n)
    f.note(60, 40, ["Click a word", "for the next one"], (coin.x, coin.top - 8), start=(190, 46), bend=(30, -14))
    f.note(660, 40, ["Drag a number sideways,", "or click it to type"], (n.x, n.top - 8), "end", start=(470, 46), bend=(-34, -14))
    f.note(60, 266, ["A dashed underline marks", "what can be changed"], (coin.left + 14, coin.base + 17), start=(180, 246), bend=(20, 6))
    f.note(660, 266, ["Arrows show which way it can go,", "and arrow keys move it one step"], (n.right + 8, n.base + 32), "end", start=(520, 246), bend=(-22, 4))


@figure(720, 380)
def placeholders(f):
    """How tangle() turns text into a sentence. The text has three names in braces: coin, n and heads.
    A thread leads from each name, through what it stands for, to its place in the finished sentence.
    coin is a pair of words, n is a number input, and heads is a result from the server."""
    f.rect(8, 14, 704, 82, "panel")
    f.label_(28, 40, "The text you write")
    a = f.run(360, 74, ['"Toss a ', ("{coin}", "blue"), " coin ", ("{n}", "blue"), " times for ", ("{heads}", "hot"), ' heads."'], 18.5, "code", "middle")
    chips = [(116, 'c("fair", "biased")', "input", "blue"), (368, 'tangleNumericInput("n", 20)', "input", "blue"), (606, "output$heads", "result", "hot")]
    f.rect(8, 284, 704, 84, "page", "line")
    f.label_(28, 310, "The sentence they read")
    b = f.run(360, 345, ["Toss a ", ("fair", "input"), " coin ", ("20", "input"), " times for ", ("10", "result"), " heads."], 29, anchor="middle")
    for (x, code, kind, color), top, bottom in zip(chips, (a[1], a[3], a[5]), (b[1], b[3], b[5])):
        w = f.measure(code, 15, "code") + 28
        f.thread(top.x, top.under + 4, x, 166, color)
        f.rect(x - w / 2, 168, w, 38, "tint" if kind == "input" else "glow", r=19, layer="body")
        f.text(x, 192, code, 15, "code", "ink", "middle")
        f.thread(x, 208, bottom.x, bottom.top - 6, color)


@figure(720, 320)
def steps_and_ratios(f):
    """Two rulers from 10 to 10,000. On the first, with even steps, 10, 100 and 1,000 crowd together at the
    left end. On the second, with log = TRUE, the distance from 10 to 100 equals the distance from 100 to
    1,000 and from 1,000 to 10,000."""
    left, right = 60, 660
    for y, title, place in ((92, "Even steps", lambda v: (v - 10) / 9990), (232, "log = TRUE", lambda v: math.log10(v / 10) / 3)):
        f.text(left, y - 42, title, 18, "code" if "=" in title else "bold")
        f.line(f"M{left} {y}H{right}", "line", 3)
        for k in range(1, 4):
            for m in range(1, 10):
                x = left + (right - left) * place(m * 10 ** k)
                f.line(f"M{x:.1f} {y - 6}V{y + 6}", "line", 1.5)
        labels = ((10, "10"), (100, "100"), (1000, "1,000"), (10000, "10,000"))
        for v, t in labels:
            x = left + (right - left) * place(v)
            f.dot(x, y, 6, "blue", "page", 2)
            if title == "Even steps" and v == 100:
                continue
            f.text(x, y + 32, t, 16, "text", "blue", "middle")
    f.note(196, 70, ["10 and 100 are almost the same spot"], (76, 80), start=(188, 65), bend=(-26, 0))
    f.line("M264 218C280 196 446 196 456 218", "hot", 2.4)
    f.tip(457, 221, 78, "hot")
    f.line("M64 218C80 196 246 196 256 218", "hot", 2.4)
    f.tip(257, 221, 78, "hot")
    f.note(360, 188, ["Every tenfold is one equal drag"], anchor="start")


@figure(720, 366)
def formats(f):
    """What your code gets and what readers see. 0.35 with format percent shows as 35%. 12500 with format
    comma shows as 12,500. 1500 with format si and the suffix Hz shows as 1.5 kHz. 3 with a function that
    looks up month names shows as March. Readers can also type a number the way they see it."""
    f.label_(150, 34, "Your code gets", "middle")
    f.label_(360, 34, "format", "middle")
    f.label_(584, 34, "Readers see and type", "middle")
    rows = [("0.35", '"percent"', "35%"), ("12500", '"comma"', "12,500"), ("1500", '"si"', "1.5 kHz"), ("3", "\\(m) month.name[m]", "March")]
    for i, (value, how, shown) in enumerate(rows):
        y = 88 + i * 76
        f.rect(60, y - 32, 180, 50, "panel")
        f.text(150, y, value, 22, "code", "ink", "middle")
        f.rect(480, y - 32, 208, 50, "page", "line")
        f.run(584, y + 1, [(shown, "input")], 26, anchor="middle")
        w = f.measure(how, 15, "code") + 26
        f.line(f"M252 {y - 7}H468", "blue", 2.4)
        f.tip(472, y - 7, 0)
        f.tip(248, y - 7, 180)
        f.rect(360 - w / 2, y - 25, w, 36, "tint", r=18, layer="body")
        f.text(360, y - 1.5, how, 15, "code", "ink", "middle")


@figure(720, 300)
def words(f):
    """Two kinds of words to click. A choice goes round: fair, biased, two-headed, and back to fair, and the
    server gets 0.5, 0.7 or 1. A toggle switches between two-sided and one-sided, and the server gets TRUE
    or FALSE."""
    f.label_(36, 34, "A choice goes round")
    boxes = []
    for x, word, value in ((206, "fair", "0.5"), (366, "biased", "0.7"), (566, "two-headed", "1")):
        boxes.append(f.run(x, 92, [(word, "input")], 29, anchor="middle")[0])
        f.text(x, 130, value, 17, "code", "ink", "middle")
    f.text(36, 130, "input$coin", 16, "code", "soft")
    for a, b in zip(boxes, boxes[1:]):
        f.line(f"M{a.right + 14:.1f} 83H{b.left - 22:.1f}", "hot", 2.4)
        f.tip(b.left - 13, 83, 0, "hot")
    end, first = boxes[-1].right, boxes[0].x
    f.line(f"M{end + 14:.1f} 83C{end + 52:.1f} 83 {end + 52:.1f} 34 {end + 6:.1f} 34H{first + 34:.1f}C{first + 12:.1f} 34 {first:.1f} 40 {first:.1f} 54", "hot", 2.4)
    f.tip(first, 62, 90, "hot")
    f.line("M36 162H684", "line", 1.5)
    f.label_(36, 198, "A toggle has two sides")
    a = f.run(286, 248, [("two-sided", "input")], 29, anchor="middle")[0]
    b = f.run(556, 248, [("one-sided", "input")], 29, anchor="middle")[0]
    f.text(36, 286, "input$sides", 16, "code", "soft")
    f.text(a.x, 286, "TRUE", 17, "code", "ink", "middle")
    f.text(b.x, 286, "FALSE", 17, "code", "ink", "middle")
    f.line(f"M{a.right + 22:.1f} 239H{b.left - 22:.1f}", "hot", 2.4)
    f.tip(a.right + 13, 239, 180, "hot")
    f.tip(b.left - 13, 239, 0, "hot")


def equation(f, x, base, size, m, b):
    """y-hat = b + m x_i, typeset. Returns the boxes of b and m."""
    y = f.text(x, base, "y", size, "var")
    f.line(f"M{y.left + size * .2:.1f} {base - size * .56:.1f}L{y.x + size * .07:.1f} {base - size * .67:.1f}L{y.right + size * .02:.1f} {base - size * .56:.1f}", "ink", size / 20)
    eq = f.text(y.right + size * .28, base, "=", size, "math")
    first = f.run(eq.right + size * .28, base, [(b, "input")], size, "math")[0]
    plus = f.text(first.right + size * .22, base, "+", size, "math")
    second = f.run(plus.right + size * .22, base, [(m, "input")], size, "math")[0]
    var = f.text(second.right + size * .2, base, "x", size, "var")
    sub = f.text(var.right + size * .02, base + size * .16, "i", size * .7, "var")
    return first, second, sub


@figure(720, 330)
def equation_braces(f):
    """The LaTeX source of an equation above the typeset result. The braces around b and m are placeholders,
    because b and m were given as inputs, and each leads to a number in the equation. The braces in hat{y}
    and x_{i} belong to LaTeX and are left alone."""
    f.rect(8, 66, 704, 76, "panel")
    src = f.run(360, 113, [("\\hat{y}", "soft"), (" = ", "ink"), ("{b}", "blue"), (" + ", "ink"), ("{m}", "blue"), (" \\, ", "ink"), ("x_{i}", "soft")], 27, "code", "middle")
    f.rect(8, 226, 704, 90, "page", "line")
    first, second, sub = equation(f, 228, 284, 42, "0.55", "1.2")
    f.thread(src[2].x, src[2].under + 6, first.x, first.top - 8)
    f.thread(src[4].x, src[4].under + 6, second.x, second.top - 8)
    f.note(28, 34, ["These braces belong to LaTeX"], (src[0].x, src[0].top - 6), start=(150, 42), bend=(-10, 0))
    f.line(f"M262 30C420 22 560 22 {src[6].x + 10:.1f} {src[6].top - 9:.1f}", "coral", 1.6)
    f.dot(src[6].x + 10, src[6].top - 6, 3.2, "coral")
    f.note(28, 180, ["You said what", "b and m are"], (src[2].left + 3, src[2].under + 5), start=(136, 182), bend=(26, 14))


@figure(720, 430)
def point_and_numbers(f):
    """A parabola with a handle at its lowest point, below the equation y = (x - 3)^2 + 1. A thread leads
    from the handle's place on the x axis to the 3, and from its place on the y axis to the 1. Dragging the
    handle changes both numbers, and changing a number moves the handle."""
    size, base = 38, 58
    y = f.text(196, base, "y", size, "var")
    e = f.text(y.right + 11, base, "= (", size, "math")
    x = f.text(e.right, base, "x", size, "var")
    minus = f.text(x.right + 8, base, "−", size, "math")
    h = f.run(minus.right + 8, base, [("3.0", "input")], size, "math")[0]
    close = f.text(h.right, base, ")", size, "math")
    sq = f.text(close.right + 1, base - 15, "2", size * .68, "math")
    plus = f.text(sq.right + 8, base, "+", size, "math")
    k = f.run(plus.right + 8, base, [("1.0", "input")], size, "math")[0]

    left, right, floor, ceil = 96, 624, 372, 128
    X = lambda v: left + (right - left) * v / 6
    Y = lambda v: floor - (floor - ceil) * v / 10
    f.line(f"M{left} {ceil}V{floor}H{right}", "soft", 1.6)
    for v in range(0, 7):
        f.line(f"M{X(v):.1f} {floor}v6", "soft", 1.4)
        f.text(X(v), floor + 25, str(v), 15, "text", "soft", "middle")
    for v in (0, 5, 10):
        f.line(f"M{left} {Y(v):.1f}h-6", "soft", 1.4)
        f.text(left - 13, Y(v) + 5, str(v), 15, "text", "soft", "end")
    pts = [(X(t / 20), Y((t / 20 - 3) ** 2 + 1)) for t in range(0, 121)]
    f.line("M" + "L".join(f"{a:.1f} {b:.1f}" for a, b in pts), "blue", 3)
    hx, hy = X(3), Y(1)
    f.thread(hx, hy - 22, h.x, h.under + 8, "hot", 2.4)
    f.line(f"M{hx + 22:.1f} {hy:.1f}H{right + 6}C{right + 62} {hy:.1f} {right + 62} 106 {right - 4} 106H{k.x + 26:.1f}"
           f"C{k.x + 6:.1f} 106 {k.x:.1f} 100 {k.x:.1f} {k.under + 16:.1f}", "hot", 2.4)
    f.tip(k.x, k.under + 8, -90, "hot")
    f.handle(hx, hy)
    f.text(hx + 14, 236, 'x = "h"', 17, "code", "coral")
    f.text(right - 6, hy - 11, 'y = "k"', 17, "code", "coral", "end")
    f.text(360, 424, 'plotOutput("plot") |> tanglePoint(x = "h", y = "k")', 16.5, "code", "ink", "middle")


@figure(720, 350)
def before_and_after(f):
    """The value of n over time, as a line that follows the reader, and n_before as a dashed line. The first
    drag takes n from 20 to 40 while n_before stays at 20, also during the pause that follows. When the next
    change begins, n_before jumps to 40 and stays there while n goes down to 30."""
    left, right, floor, ceil = 78, 690, 290, 60
    Y = lambda v: floor - (floor - ceil) * (v - 10) / 35
    f.line(f"M{left} {ceil - 14}V{floor}H{right}", "soft", 1.6)
    for v in (10, 20, 30, 40):
        f.text(left - 12, Y(v) + 5, str(v), 15, "text", "soft", "end")
        f.line(f"M{left} {Y(v):.1f}h-6", "soft", 1.4)
    f.text(right, floor + 26, "time", 15, "text", "soft", "end")
    for x0, x1, t in ((160, 300, "one drag"), (450, 580, "the next one")):
        f.rect(x0, ceil - 14, x1 - x0, floor - ceil + 14, "panel", r=0)
        f.text((x0 + x1) / 2, floor + 26, t, 16, "text", "ink", "middle")

    def stairs(x, x1, v0, v1, n):
        d = ""
        for i in range(1, n + 1):
            d += f"H{x + (x1 - x) * (i - .5) / n:.1f}V{Y(v0 + (v1 - v0) * i / n):.1f}"
        return d + f"H{x1}"

    f.line(f"M{left} {Y(20) + 5:.1f}H450V{Y(40) + 5:.1f}H{right}", "soft", 2.8, "9 6", cap="butt")
    f.line(f"M{left} {Y(20):.1f}H160{stairs(160, 300, 20, 40, 10)}H450{stairs(450, 580, 40, 30, 8)}H{right}", "blue", 3.4)
    f.text(312, Y(40) - 13, "input$n", 17, "code", "blue")
    f.text(312, Y(20) + 29, "input$n_before", 17, "code", "soft")
    f.note(474, 32, ["A new change begins, so before is now 40"], (450, Y(40) - 4), "middle", 16, start=(456, 38), bend=(0, 0))


@figure(720, 400)
def colors(f):
    """The sentence Sides of 5, 4, and 3 make a right triangle, above that triangle. The 5 and the bottom side
    are blue, the 4 and the left side are brown, and the 3 and the right side are plum. A thread of the same
    color leads from each number to its side. The letters a, b and c name the sides as well. Beside it is the
    code for the brown side, with one color in both places: color in the text, and col in the plot."""
    f.rect(8, 14, 704, 84, "page", "line")
    parts = f.run(360, 66, ["Sides of ", ("5", "a"), ", ", ("4", "b"), ", and ", ("3", "c"), " make ", ("a right triangle", "result"), "."], 31, anchor="middle")
    a, b, c = parts[1], parts[3], parts[5]
    for n, side in ((a, "a"), (b, "b"), (c, "c")):
        f.underline(n.left, n.right, n.base + 8, 1.8, side)

    unit, left, floor = 66, 112, 346
    right, top = left + 5 * unit, (left + 3.2 * unit, floor - 2.4 * unit)
    f.add(f'<path d="M{left} {floor}H{right:.1f}L{top[0]:.1f} {top[1]:.1f}z" fill="{f.c["panel"]}"/>')
    f.line(f"M{left} {floor}H{right:.1f}", "a", 6)
    f.line(f"M{left} {floor}L{top[0]:.1f} {top[1]:.1f}", "b", 6)
    f.line(f"M{right:.1f} {floor}L{top[0]:.1f} {top[1]:.1f}", "c", 6)

    ax, bx, cx, cy = (left + right) / 2, (left + top[0]) / 2, (right + top[0]) / 2, (floor + top[1]) / 2
    f.thread(b.x, b.under + 8, bx, cy - 8, "b", 2.2)
    f.thread(c.x, c.under + 8, cx, cy - 8, "c", 2.2)
    f.line(f"M{a.x:.1f} {a.under + 8:.1f}C{a.x:.1f} 158 60 132 60 214V340C60 380 84 386 116 386H{ax - 22:.1f}C{ax - 6:.1f} 386 {ax:.1f} 380 {ax:.1f} 364", "a", 2.2)
    f.tip(ax, floor + 9, -90, "a")
    for x, y, side in ((ax, floor - 16, "a"), (bx + 27, cy + 24, "b"), (cx - 24, cy + 20, "c")):
        f.text(x, y, side, 21, "bold", side, "middle")

    for y, where, code in ((228, "In the text", "color"), (300, "In the plot", "col")):
        f.label_(484, y, where)
        f.run(484, y + 27, [(f"{code} = ", "ink"), (f'"{f.c["b"]}"', "b")], 19, "code")
