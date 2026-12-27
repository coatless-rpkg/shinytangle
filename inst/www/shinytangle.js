(function () {
  "use strict";

  const $ = window.jQuery;
  const Shiny = window.Shiny;

  // Fired on an input after its value changes. `detail.settled` is false while
  // the reader is still dragging, scrolling, or holding down a key.
  const CHANGE = "shinytangle:change";

  // Sending values ------------------------------------------------------------
  //
  // A drag produces values faster than a plot can be redrawn. Shiny would queue
  // every one of them, so while it is busy hold values back and, when it is
  // ready, send whatever is current. A settled value never waits, so a button
  // pressed right after a drag always sees the final number.
  //
  // All inputs share one pace, and not one each as is usual in Shiny. A point on a
  // plot changes two numbers, and the server should never see just one of them.

  const waiting = new Map(); // input -> how to send it
  const PACE = 50; // milliseconds
  let lastSent = -PACE;
  let timer = null;

  function sendWaiting() {
    if (isBusy() || timer) return;
    const early = lastSent + PACE - performance.now();
    if (early > 0) {
      timer = setTimeout(function () {
        timer = null;
        sendWaiting();
      }, early);
      return;
    }
    if (waiting.size) lastSent = performance.now();
    waiting.forEach(function (callback) { callback(false); });
    waiting.clear();
  }

  function isBusy() {
    return document.documentElement.classList.contains("shiny-busy");
  }

  function listenForChanges(el, callback, signal) {
    el.addEventListener(CHANGE, function (event) {
      if (event.detail.settled) {
        waiting.delete(el);
        callback(false);
      } else {
        waiting.set(el, callback);
        queueMicrotask(sendWaiting); // once everything that changes now is in
      }
    }, { signal });
    signal.addEventListener("abort", function () { waiting.delete(el); });
  }

  $(document).on("shiny:idle", sendWaiting);

  function announceChange(el, settled) {
    el.dispatchEvent(new CustomEvent(CHANGE, { bubbles: true, detail: { settled: settled } }));
  }

  // Shiny may bind the same element more than once, for example when it moves
  // between tabs. Listeners live from subscribe() to unsubscribe() so that they
  // never stack up.
  const controllers = new WeakMap();

  // Before --------------------------------------------------------------------
  //
  // Next to every input sits a hidden one, `<id>_before`. It holds the value from
  // when the latest change began, so that a plot can show both. All of them are
  // set together, whichever input is changing, because a picture of how things
  // were needs every value from the same moment.
  //
  // Everything between one press and the next is a single change: a whole drag, a
  // run of arrow keys, and also what the server does in response.
  //
  // The hidden inputs have no id of their own, so that a result can use the name:
  // output$n_before can show input$n_before.

  const befores = new WeakMap(); // hidden element -> { source, binding, value, send }
  const hiddenOnes = new WeakMap(); // input -> its hidden element
  let gesture = 0;
  let captured = 0; // the gesture that the values were kept for
  let lastKey = { target: null, time: 0 };

  function keepBefore(el, binding) {
    if (!el.id) return;
    const id = el.id + "_before";
    const other = document.getElementById(id);
    if (other && !other.matches(".shiny-bound-output")) return; // the author has an input by this name
    let hidden = document.querySelector(".shinytangle-before[data-input-id='" + CSS.escape(id) + "']") ||
      hiddenOnes.get(el); // an input that has been away
    if (!hidden) {
      hidden = document.createElement("span");
      hidden.dataset.inputId = id;
      hidden.className = "shinytangle-before";
      hidden.hidden = true;
    }
    const known = befores.get(hidden);
    if (!known) {
      befores.set(hidden, { source: el, binding: binding, value: binding.getValue(el), send: null });
    } else if (known.source !== el) { // a new input under the same name
      known.source = el;
      known.binding = binding;
      capture(known);
    }
    if (el.nextSibling !== hidden) el.after(hidden);
    hiddenOnes.set(el, hidden);
  }

  function capture(before) {
    const value = before.binding.getValue(before.source);
    if (value === before.value) return;
    before.value = value;
    if (before.send) before.send();
  }

  // Call this just before a value changes
  function beginChange() {
    if (captured === gesture) return;
    captured = gesture;
    knownBefores(document).each(function () { capture(befores.get(this)); });
  }

  function knownBefores(scope) {
    return $(scope).find(".shinytangle-before").filter(function () { return befores.has(this); });
  }

  // Not even a key ends a drag
  function beginGesture() {
    if (!document.querySelector(".shinytangle-dragging")) gesture++;
  }

  document.addEventListener("pointerdown", function (event) {
    // While the server is still answering, a press on plain text means nothing
    const controls = "a, button, .shiny-input-container, .shiny-bound-input, shinytangle-echo, shinytangle-point";
    if (!isBusy() || event.target.closest(controls)) beginGesture();
  }, true);
  document.addEventListener("keydown", function (event) {
    const sameRun = event.target === lastKey.target && event.timeStamp - lastKey.time < 1000;
    lastKey = { target: event.target, time: event.timeStamp };
    if (!sameRun) beginGesture();
  }, true);
  // A click without a press, which is what screen readers and scripts send
  document.addEventListener("click", function (event) {
    if (event.detail === 0) beginGesture();
  }, true);

  const beforeBinding = Object.assign(new Shiny.InputBinding(), {
    find: knownBefores,
    getValue: function (hidden) { return befores.get(hidden).value; },
    subscribe: function (hidden, callback) {
      befores.get(hidden).send = function () { callback(false); };
    },
    unsubscribe: function (hidden) { befores.get(hidden).send = null; }
  });

  function makeBinding(selector, methods) {
    return Object.assign(new Shiny.InputBinding(), {
      find: function (scope) { return $(scope).find(selector); },
      subscribe: function (el, callback) {
        const controller = new AbortController();
        controllers.set(el, controller);
        keepBefore(el, this);
        listenForChanges(el, callback, controller.signal);
        methods.listen(el, controller.signal);
        // Dragging and clicking should not select text, but selecting the
        // whole sentence to copy it should still include the input
        el.addEventListener("selectstart", function (event) {
          event.preventDefault();
        }, { signal: controller.signal });
      },
      unsubscribe: function (el) {
        const controller = controllers.get(el);
        if (controller) controller.abort();
        controllers.delete(el);
      }
    }, methods);
  }

  // Numbers -------------------------------------------------------------------

  const states = new WeakMap();

  function numberState(el) {
    if (!states.has(el)) {
      const data = el.dataset;
      states.set(el, {
        value: Number(data.value),
        min: "min" in data ? Number(data.min) : -Infinity,
        max: "max" in data ? Number(data.max) : Infinity,
        step: Number(data.step),
        digits: Number(data.digits),
        trim: data.trim === "true",
        prefix: data.prefix || "",
        suffixes: [data.suffixOne || "", data.suffix || ""], // singular, plural
        format: data.format,
        labels: readLabels(data.labels),
        log: data.log === "true",
        sensitivity: Number(data.sensitivity)
      });
    }
    return states.get(el);
  }

  function readLabels(json) { // value -> text
    return new Map(Object.entries(JSON.parse(json || "{}")).map(function ([value, text]) {
      return [Number(value), text];
    }));
  }

  // Adding zero turns -0 into 0
  function roundTo(value, digits) {
    return Number(value.toFixed(digits)) + 0;
  }

  function decimals(value) {
    for (let d = 0; d < 10; d++) {
      if (Math.abs(value - roundTo(value, d)) <= 1e-12 * Math.max(1, Math.abs(value))) return d;
    }
    return 10;
  }

  function clamp(value, min, max) {
    return Math.min(Math.max(value, min), max);
  }

  // Round to what can be shown, without leaving the limits
  function fit(state, value) {
    const unit = Math.pow(10, -state.digits);
    const rounded = roundTo(clamp(value, state.min, state.max), state.digits);
    if (rounded > state.max) return roundTo(rounded - unit, state.digits);
    if (rounded < state.min) return roundTo(rounded + unit, state.digits);
    return rounded;
  }

  // Nearest value that can be reached in whole steps without leaving the limits
  function snap(state, value) {
    if (state.log) return fit(state, Math.round(value / state.step) * state.step);
    const base = Number.isFinite(state.min) ? state.min : 0;
    const last = Math.floor((state.max - base) / state.step + 1e-9);
    const steps = Math.min(Math.round((clamp(value, state.min, state.max) - base) / state.step), last);
    return fit(state, base + steps * state.step);
  }

  // Snapping must never carry a value against the direction of travel. That can
  // happen next to a limit when the author's own value is between two steps.
  function travel(state, from, to) {
    from = fit(state, from); // the limits may have moved since a drag began
    if (to === from) return from;
    const reached = snap(state, to);
    return to > from ? Math.max(from, reached) : Math.min(from, reached);
  }

  // On a log scale, a step is one unit in the second significant digit:
  // 90, 100, 110, ... 900, 1000, 1100
  function moveSteps(state, from, steps) {
    if (!state.log) return travel(state, from, from + steps * state.step);
    const direction = Math.sign(steps);
    for (let i = 0; i < Math.abs(steps); i++) {
      // Going down from 100, the next stop is 99 and not 90
      const near = direction > 0 ? from : from * (1 - 1e-6);
      const unit = Math.pow(10, Math.floor(Math.log10(near) + 1e-9) - 1);
      const to = from + direction * Math.max(unit, state.step);
      from = travel(state, from, Number(to.toPrecision(2)));
    }
    return from;
  }

  function dragTo(state, from, pixels) {
    pixels *= state.sensitivity;
    if (!state.log) return moveSteps(state, from, Math.trunc(pixels / pixelsPerStep(state)));
    return moveTo(state, from, from * Math.pow(state.max / state.min, pixels / 400));
  }

  function moveTo(state, from, to) {
    const round = state.log && to > state.min && to < state.max;
    return travel(state, from, round ? Number(to.toPrecision(2)) : to);
  }

  // Follows the same rules as R/format.R
  function numberText(state) {
    let number = plainNumber(state);
    let symbol = "";
    if (state.labels.has(state.value)) {
      number = state.labels.get(state.value);
    } else if (state.format === "comma") {
      number = number.replace(/^-?\d+/, function (whole) {
        return whole.replace(/\B(?=(\d{3})+$)/g, ",");
      });
    } else if (state.format === "percent") {
      symbol = "%";
    } else if (state.format === "si") {
      const size = Math.log10(Math.abs(state.value)) / 3;
      const power = state.value === 0 ? 0 : clamp(Math.floor(size + 1e-9), -3, 4);
      number = String(Number((state.value / Math.pow(1000, power)).toPrecision(15)));
      symbol = SI[power + 3];
    }
    // The space in " Hz" goes before the "k", as in "1.5 kHz"
    const suffix = state.suffixes[number === "1" ? 0 : 1].replace(/^\s*/, function (space) {
      return state.format === "si" ? space + symbol : symbol + space;
    });
    // "-$3", but "x = -3"
    if (number.startsWith("-") && /^\p{Sc}$/u.test(state.prefix)) {
      return "-" + state.prefix + number.slice(1) + suffix;
    }
    return state.prefix + number + suffix;
  }

  const SI = ["n", "\u00b5", "m", "", "k", "M", "G", "T"]; // powers of 1000, from -3

  // The digits alone, as a reader would type them
  function plainNumber(state) {
    const number = state.format === "percent"
      ? (state.value * 100).toFixed(Math.max(state.digits - 2, 0))
      : state.value.toFixed(state.digits);
    return state.trim && number.includes(".") ? number.replace(/\.?0+$/, "") : number;
  }

  function renderNumber(el) {
    const state = numberState(el);
    const text = numberText(state);
    el.textContent = text;
    el.setAttribute("aria-valuenow", state.value);
    el.setAttribute("aria-valuetext", text);
    ["min", "max"].forEach(function (limit) {
      el.classList.toggle("shinytangle-at-" + limit, state.value === state[limit]);
      if (Number.isFinite(state[limit])) {
        el.setAttribute("aria-value" + limit, state[limit]);
      } else {
        el.removeAttribute("aria-value" + limit);
      }
    });
  }

  function setNumber(el, value, settled) {
    const state = numberState(el);
    const changed = value !== state.value;
    if (changed) beginChange();
    state.value = value;
    if (changed) renderNumber(el);
    if (changed || settled) announceChange(el, settled);
  }

  // A small range should not race past, and a large one should still let the
  // reader stop on every value.
  function pixelsPerStep(state) {
    const steps = (state.max - state.min) / state.step;
    return Number.isFinite(steps) ? clamp(400 / steps, 1, 8) : 5;
  }

  // The handle is the number itself, or a repeat of it elsewhere in the text
  function listenForDrag(handle, el, signal) {
    const state = numberState(el);
    let dragged = false;

    handle.addEventListener("pointerdown", function (event) {
      if (event.button !== 0 || !event.isPrimary) return;
      acceptTyping(state);
      dragged = false;
      state.drag = { handle: handle, x: event.clientX, y: event.clientY, lastX: event.clientX, from: state.value };
      handle.setPointerCapture(event.pointerId);
    }, { signal });

    handle.addEventListener("pointermove", function (event) {
      const drag = state.drag;
      if (!drag) return;
      drag.lastX = event.clientX;
      if (!dragged) {
        const across = Math.abs(event.clientX - drag.x);
        const along = Math.abs(event.clientY - drag.y);
        if (Math.hypot(across, along) < 4) return;
        if (event.pointerType === "touch" && along > across) {
          state.drag = null; // this swipe is meant for the page
          return;
        }
        dragged = true;
        handle.classList.add("shinytangle-dragging");
      }
      setNumber(el, dragTo(state, drag.from, event.clientX - drag.x), false);
    }, { signal });

    function endDrag() {
      handle.classList.remove("shinytangle-dragging");
      const drag = state.drag;
      if (!drag || drag.handle !== handle) return null; // the reader is dragging another repeat
      state.drag = null;
      return drag;
    }

    handle.addEventListener("pointerup", function () {
      if (endDrag() && dragged) announceChange(el, true);
      // The click that follows a drag must not open the editor, but a later one should
      setTimeout(function () { dragged = false; });
    }, { signal });

    // The browser has taken the touch over to scroll the page
    handle.addEventListener("pointercancel", function () {
      const drag = endDrag();
      if (drag && dragged) setNumber(el, drag.from, true);
      dragged = false;
    }, { signal });

    // Something has hidden the number in the middle of a drag
    handle.addEventListener("lostpointercapture", function () {
      if (endDrag() && dragged) announceChange(el, true);
    }, { signal });

    handle.addEventListener("click", function () {
      if (!dragged) openEditor(el, undefined, handle);
    }, { signal });

    signal.addEventListener("abort", endDrag);
  }

  // When text or a picture under the pointer is selected, the browser would pick up
  // the selection instead
  document.addEventListener("dragstart", function (event) {
    if (document.querySelector(":is(.shinytangle-number, shinytangle-echo, shinytangle-point):active")) {
      event.preventDefault();
    }
  }, true);

  // Where a key leads, or undefined if it is not a key that moves
  function keyTarget(state, key, from) {
    switch (key) {
      case "ArrowUp": case "ArrowRight": return moveSteps(state, from, 1);
      case "ArrowDown": case "ArrowLeft": return moveSteps(state, from, -1);
      case "PageUp": return moveSteps(state, from, 10);
      case "PageDown": return moveSteps(state, from, -10);
      case "Home": return Number.isFinite(state.min) ? travel(state, from, state.min) : undefined;
      case "End": return Number.isFinite(state.max) ? travel(state, from, state.max) : undefined;
      default: return undefined;
    }
  }

  function listenForKeys(el, signal) {
    const state = numberState(el);

    el.addEventListener("keydown", function (event) {
      if (event.ctrlKey || event.metaKey || event.altKey) return;
      const target = keyTarget(state, event.key, state.value);
      if (target !== undefined) {
        event.preventDefault();
        setNumber(el, target, false);
      } else if (event.key === "Enter") {
        event.preventDefault();
        openEditor(el);
      } else if (/^[-.,\d]$/.test(event.key)) {
        event.preventDefault();
        openEditor(el, event.key);
      }
    }, { signal });

    el.addEventListener("keyup", function (event) {
      if (keyTarget(state, event.key, state.value) !== undefined) announceChange(el, true);
    }, { signal });
  }

  // Accepts what is shown on the page ("-$1.50"), grouped thousands ("1,500"),
  // and a decimal comma ("1,5"), which is the only mark some phone keypads have
  function parseNumber(state, text) {
    text = text.trim();
    const whole = text;
    const prefix = state.prefix.trim();
    const suffix = state.suffixes.map(function (s) { return s.trim(); })
      .find(function (s) { return s && text.toLowerCase().endsWith(s.toLowerCase()); });
    if (suffix) text = text.slice(0, -suffix.length).trim();
    const sign = /^[-+]?/.exec(text)[0];
    if (prefix && text.startsWith(sign + prefix)) text = sign + text.slice((sign + prefix).length).trim();
    for (const [value, label] of state.labels) {
      if ([whole, text].some(function (t) { return t.toLowerCase() === label.toLowerCase(); })) return value;
    }
    let unit = 1;
    if (state.format === "percent") {
      text = text.replace(/\s*%$/, "");
      unit = 0.01;
    } else if (state.format === "si") {
      text = text.replace(/\s*([nu\u00b5\u03bcmkKMGT])$/, function (all, symbol) {
        const usual = { K: "k", u: "\u00b5", "\u03bc": "\u00b5" }[symbol] ||
          (symbol === "m" && state.digits === 0 ? "M" : symbol); // "$3m" is not 0.003
        unit = Math.pow(1000, SI.indexOf(usual) - 3);
        return "";
      });
    }
    if (/^[-+]?[1-9]\d{0,2}(,\d{3})+(\.\d*)?$/.test(text)) text = text.replace(/,/g, "");
    else if (/^[-+]?\d*,\d+$/.test(text)) text = text.replace(",", ".");
    return text === "" ? NaN : Number(text) * unit;
  }

  function acceptTyping(state) {
    if (state.closeEditor) state.closeEditor(true, false);
  }

  function openEditor(el, typed, handle = el) {
    const state = numberState(el);
    if (state.closeEditor) return;

    state.before = state.value; // what Escape goes back to
    const editor = document.createElement("input");
    editor.type = "text";
    editor.className = "shinytangle-editor";
    editor.autocomplete = "off";
    // A decimal keypad has no letters, and on iPhones no minus sign
    const digitsOnly = state.min >= 0 && !state.labels.size && state.format !== "si";
    editor.inputMode = digitsOnly ? "decimal" : "text";
    editor.setAttribute("aria-label", el.getAttribute("aria-label") || el.title);
    editor.style.color = getComputedStyle(el).color;

    function show(text) {
      editor.value = text;
      resize();
    }
    function resize() {
      editor.style.width = Math.max(editor.value.length, 2) + 1 + "ch";
    }

    let opened = plainNumber(state);
    show(typed === undefined ? opened : typed);
    handle.hidden = true;
    handle.after(editor);
    editor.focus();
    if (typed === undefined) editor.select();

    state.closeEditor = function (accept, refocus) {
      state.closeEditor = null; // removing the editor also fires "blur"
      const typedValue = editor.value === opened ? NaN : parseNumber(state, editor.value);
      const kept = Number.isFinite(typedValue) ? snap(state, typedValue) : state.value;
      setNumber(el, accept ? kept : state.before, true);
      editor.remove();
      handle.hidden = false;
      if (refocus) el.focus({ preventScroll: handle !== el });
    };

    function nudge(steps) {
      const typedValue = editor.value === opened ? NaN : parseNumber(state, editor.value);
      const from = Number.isFinite(typedValue) ? snap(state, typedValue) : state.value;
      setNumber(el, moveSteps(state, from, steps), false);
      opened = plainNumber(state);
      show(opened);
    }

    editor.addEventListener("input", resize);
    editor.addEventListener("blur", function () { acceptTyping(state); });
    editor.addEventListener("keydown", function (event) {
      if (event.key === "Enter" || event.key === "Escape") {
        event.preventDefault();
        event.stopPropagation(); // do not also close a surrounding dialog
        state.closeEditor(event.key === "Enter", true);
      } else if (event.key === "ArrowUp" || event.key === "ArrowDown") {
        event.preventDefault();
        nudge(event.key === "ArrowUp" ? 1 : -1);
      }
    });

    // One step per notch of a wheel, or per 40 pixels on a trackpad
    let scrolled = 0;
    editor.addEventListener("wheel", function (event) {
      event.preventDefault();
      scrolled += event.deltaMode === 0 ? event.deltaY : 40 * Math.sign(event.deltaY);
      if (Math.abs(scrolled) < 40) return;
      nudge(scrolled < 0 ? 1 : -1);
      scrolled = 0;
    }, { passive: false });
  }

  const numberBinding = makeBinding(".shinytangle-number", {
    initialize: renderNumber,
    getValue: function (el) { return numberState(el).value; },
    setValue: function (el, value) {
      setNumber(el, fit(numberState(el), value), true);
    },
    listen: function (el, signal) {
      listenForDrag(el, el, signal);
      listenForKeys(el, signal);
      signal.addEventListener("abort", function () {
        const state = numberState(el);
        if (state.closeEditor) state.closeEditor(false, false);
      });
    },
    receiveMessage: function (el, message) {
      const state = numberState(el);
      const previous = state.value;
      if ("min" in message) state.min = message.min === null ? -Infinity : message.min;
      if ("max" in message) state.max = message.max === null ? Infinity : message.max;
      if (!(state.min > 0 && Number.isFinite(state.max))) state.log = false;
      if ("step" in message) state.step = message.step;
      if ("digits" in message) {
        state.digits = Math.min(message.digits + (state.format === "percent" ? 2 : 0), 10);
        state.trim = false;
      }
      if ("prefix" in message) state.prefix = message.prefix;
      if ("suffix" in message) state.suffixes = [message.suffix[0], message.suffix[message.suffix.length - 1]];
      if ("label" in message) el.setAttribute("aria-label", message.label);
      state.digits = Math.max(
        state.digits,
        decimals(state.step),
        Number.isFinite(state.min) ? decimals(state.min) : 0
      );
      this.setValue(el, "value" in message ? message.value : state.value);
      renderNumber(el);
      // Carry on from the new value if the reader is typing or dragging
      if (state.value !== previous) state.before = state.value;
      if (state.drag) {
        state.drag.x = state.drag.lastX;
        state.drag.from = state.value;
      }
    }
  });

  // Words ---------------------------------------------------------------------
  //
  // The options are in the page, and the one that is not hidden is the value.

  function options(el) {
    return Array.from(el.children);
  }

  function currentOption(el) {
    return options(el).find(function (option) { return !option.hidden; });
  }

  function selectOption(el, selected) {
    options(el).forEach(function (option) { option.hidden = option !== selected; });
    if (el.dataset.label) {
      el.setAttribute("aria-label", el.dataset.label + ": " + selected.textContent);
    }
  }

  function moveOption(el, by) {
    const all = options(el);
    beginChange();
    const next = (all.indexOf(currentOption(el)) + by + all.length) % all.length;
    selectOption(el, all[next]);
    announceChange(el, true);
  }

  function findOption(all, value) {
    return all.find(function (option) { return option.dataset.value === value; });
  }

  const wordBinding = makeBinding(".shinytangle-word", {
    getValue: function (el) {
      const value = currentOption(el).dataset.value;
      switch (el.dataset.type) {
        case "number": return Number(value);
        case "logical": return value === "TRUE";
        default: return value;
      }
    },
    setValue: function (el, value) {
      const option = findOption(options(el), typeof value === "boolean" ? String(value).toUpperCase() : String(value));
      if (!option) return;
      if (option !== currentOption(el)) beginChange();
      selectOption(el, option);
      announceChange(el, true);
    },
    listen: function (el, signal) {
      el.addEventListener("click", function (event) {
        moveOption(el, event.shiftKey ? -1 : 1);
      }, { signal });
      el.addEventListener("keydown", function (event) {
        if (event.ctrlKey || event.metaKey || event.altKey) return;
        const forward = ["Enter", " ", "ArrowDown", "ArrowRight"].includes(event.key);
        if (!forward && !["ArrowUp", "ArrowLeft"].includes(event.key)) return;
        event.preventDefault();
        if (!event.repeat) moveOption(el, forward ? 1 : -1);
      }, { signal });
    },
    receiveMessage: function (el, message) {
      if ("label" in message) el.dataset.label = message.label;
      const current = currentOption(el);
      let selected = current;
      let all = options(el);
      if ("choices" in message) {
        all = message.choices.map(function (choice) {
          const option = document.createElement("span");
          option.dataset.value = choice.value;
          option.textContent = choice.text;
          return option;
        });
        selected = findOption(all, current.dataset.value) || all[0];
      }
      if ("selected" in message) {
        const wanted = findOption(all, message.selected);
        if (wanted) selected = wanted;
        else tellAuthor("A choice that is not on offer", '"' + el.id + '" has no choice "' + message.selected + '".');
      }
      if (selected.dataset.value !== current.dataset.value) beginChange();
      if ("choices" in message) {
        el.dataset.type = message.type;
        el.replaceChildren(...all);
      }
      selectOption(el, selected);
      announceChange(el, true);
    }
  });

  Shiny.inputBindings.register(numberBinding, "shinytangle.number");
  Shiny.inputBindings.register(wordBinding, "shinytangle.word");
  // After the others, which create the elements that this one looks for
  Shiny.inputBindings.register(beforeBinding, "shinytangle.before", -1);

  // Names ---------------------------------------------------------------------
  //
  // Shiny allows each id on a page once, but a name can come up in several texts. So an
  // element marks every spot where a name comes up, and of all that the server has sent
  // for these spots, one is real: an input rather than a result. The others stand by,
  // outside of the page.
  //
  // Shiny does not work out a result that is out of sight, for example in another tab, and
  // a keyboard cannot reach an input there. So the real one moves to a spot where it can
  // be seen. It stays bound on the way, or an update from the server could get lost.
  //
  // The other spots echo its text, and pass a drag or a click on.

  const INPUTS = ".shinytangle-number, .shinytangle-word";
  const PLACES = ".shinytangle-output";
  const EITHER = INPUTS + ", " + PLACES;

  function findAll(selector) {
    return Array.from(document.querySelectorAll(selector));
  }

  function withId(id) {
    return findAll("#" + CSS.escape(id));
  }

  // Elements inside the page as it first loads are created before their children
  // and before what follows them
  function whenParsed(run) {
    if (document.readyState === "loading") {
      document.addEventListener("DOMContentLoaded", run, { once: true });
    } else {
      queueMicrotask(run);
    }
  }

  // A spot knows its `original`, which is what the server has sent for it, and it `holds`
  // the real one if that is here. A repeat within one text has no original.
  class Echo extends HTMLElement {
    connectedCallback() {
      watcher.observe(blockAround(this));
      if (this.source) this.follow(this.source); // an equation has moved it
    }

    disconnectedCallback() {
      this.stop();
      if (!gone.size) queueMicrotask(settleGone);
      gone.add(this.dataset.for);
    }

    stop() {
      if (this.controller) this.controller.abort();
      this.controller = null;
    }

    // Echo this element from now on, or nothing
    follow(el) {
      const echo = this;
      if (el === echo.source && Boolean(el) === Boolean(echo.controller)) return;
      echo.stop();
      echo.source = el;
      if (!el) {
        echo.className = echo.title = echo.textContent = "";
        return;
      }
      const signal = (echo.controller = new AbortController()).signal;
      const isNumber = el.matches(".shinytangle-number");
      const isWord = el.matches(".shinytangle-word");
      echo.className = "shinytangle-echo-" + (isNumber ? "number" : isWord ? "word" : "output");
      echo.title = isNumber ? el.title : "";

      function copy() {
        echo.textContent = isWord ? currentOption(el).textContent : el.textContent;
      }
      const observer = new MutationObserver(copy);
      observer.observe(el, { childList: true, characterData: true, subtree: true, attributeFilter: ["hidden"] });
      signal.addEventListener("abort", function () { observer.disconnect(); });
      copy();

      if (isNumber) {
        listenForDrag(echo, el, signal);
      } else if (isWord) {
        echo.addEventListener("click", function (event) {
          moveOption(el, event.shiftKey ? -1 : 1);
        }, { signal });
      }
      if (isNumber || isWord) {
        echo.addEventListener("selectstart", function (event) { event.preventDefault(); }, { signal });
      }
    }
  }

  function spotsOf(name) {
    return findAll('shinytangle-echo[data-for="' + CSS.escape(name) + '"]');
  }

  // Bootstrap 3 does not say that a dialog is modal. A card on full screen covers the
  // page as well.
  function openDialog() {
    return findAll("[aria-modal=true], .modal.in, .bslib-card[data-full-screen=true]").pop();
  }

  // 0 is out of sight, 1 is behind a dialog where nobody can reach it, and 2 is in sight
  function sightOf(el, dialog) {
    if (!el.getClientRects().length) return 0;
    return !dialog || dialog.contains(el) ? 2 : 1;
  }

  function isInSight(el) {
    return sightOf(el, openDialog()) === 2;
  }

  let isReady = false;
  let isSettling = false;

  // `scope` is new content that Shiny is about to bind
  function settleNames(names, scope) {
    if (isSettling) return; // Shiny asks again for whatever is bound on the way
    isSettling = true;
    try {
      new Set(names).forEach(function (name) { settle(name, scope); });
    } finally {
      isSettling = false;
    }
  }

  // Before Shiny binds new content, it asks every binding for its inputs, this one first
  Shiny.inputBindings.register(Object.assign(new Shiny.InputBinding(), {
    find: function (scope) {
      const content = $(scope)[0];
      if (content && content.isConnected) {
        isReady = true;
        const all = findAll(EITHER + ", shinytangle-echo");
        settleNames(all.map(function (el) { return el.dataset.for || el.id; }), content);
      }
      return $();
    }
  }), "shinytangle.names", 1000);

  // The names of spots that the server has taken away
  const gone = new Set();

  function settleGone() {
    const names = Array.from(gone);
    gone.clear();
    settleNames(names);
  }

  $(document).on("shiny:bound", function (event) {
    if (event.target.id) settleNames([event.target.id]);
  });

  document.addEventListener(CHANGE, function (event) {
    if (event.detail.settled) settleNames([event.target.id]);
  });

  // Tells when a tab, a panel, or a dialog opens or closes, as this gives everything in it
  // a size or takes it away
  const watcher = new ResizeObserver(function (entries) {
    const names = new Set();
    entries.forEach(function ({ target }) {
      if (!target.isConnected) watcher.unobserve(target);
      target.querySelectorAll("shinytangle-echo").forEach(function (spot) { names.add(spot.dataset.for); });
    });
    // Later, because the browser complains when this changes a size once more
    setTimeout(function () { if (isReady) settleNames(names); });
  });

  // What is within a line has no size that the browser would tell
  function blockAround(el) {
    const around = el.parentElement;
    return /^(inline|contents)$/.test(getComputedStyle(around).display) ? blockAround(around) : around;
  }

  let clock = 0;

  function settle(name, scope) {
    const known = spotsOf(name);
    const news = findNews(name, known);
    // Shiny has not come to it yet, and asks in a moment
    if (!scope && news.some(function (el) { return !isBound(el); })) return;
    if (!known.length && news.length < 2) return;

    // The server has taken the text of the real one away, or has written it again
    const last = known.map(function (spot) { return spot.holds || spot.source; }).find(Boolean);
    if (last && !known.some(function (spot) { return spot.original === last; })) takeOut(last, known);

    news.forEach(mark);
    const spots = news.length ? spotsOf(name) : known;
    const originals = spots.filter(function (spot) { return spot.original; });
    if (!originals.length) return;

    // An input comes before a result, and then the last one before others
    const scores = originals.map(function (spot) {
      const isLast = spot.original === last || isBound(spot.original);
      return (spot.original.matches(INPUTS) ? 4 : 0) + (isLast ? 2 : 0) + (known.includes(spot) ? 1 : 0);
    });
    const best = originals[scores.indexOf(Math.max(...scores))];
    const real = best.original;
    originals.forEach(function ({ original }) {
      if (original !== real) takeOut(original, spots);
    });
    if (last && last !== real && known.includes(best)) keepValue(real, last);

    // It stays where it is for as long as it can be seen, and then goes to the spot that has
    // come into sight last, for example in a tab that has just been opened
    clock++;
    const dialog = openDialog();
    spots.forEach(function (spot) {
      const sight = sightOf(spot, dialog);
      if (sight !== spot.sight) Object.assign(spot, { sight: sight, since: clock });
    });
    const next = spots.slice().sort(function (a, b) { return b.sight - a.sight || b.since - a.since; })[0];
    const here = spots.find(function (spot) { return spot.holds === real; });
    // Not in the middle of a drag, and not while Shiny is busy binding it
    const isHeld = [real, ...spots].some(function (el) { return el.matches(".shinytangle-dragging"); });
    const isOnItsWay = real.isConnected && !isBound(real) && !(scope && scope.contains(real));
    const target = here && (here.sight === next.sight || isHeld || isOnItsWay) ? here : next;
    if (target !== here) put(real, target, scope);

    // A color belongs to the spot, or else to the original
    spots.forEach(function (spot) {
      if (spot.look === undefined) spot.look = spot.style.cssText;
      const isEcho = spot !== target;
      spot.holds = isEcho ? null : real;
      spot.follow(isEcho ? real : null);
      setStyle(spot, isEcho ? spot.look || best.look : "");
      // In a row or a grid, an empty spot would get a gap of its own
      const isItem = !isEcho && /flex|grid/.test(getComputedStyle(spot.parentElement).display);
      spot.classList.toggle("shinytangle-apart", isItem);
    });
    setStyle(real, target.look || best.look);
  }

  function setStyle(el, style) {
    if (el.style.cssText !== style) el.style.cssText = style;
  }

  // What is on the page by this name, and has no spot yet
  function findNews(name, known) {
    return withId(name).filter(function (el) {
      return el.matches(EITHER) && !known.some(function (spot) { return spot.original === el || spot.holds === el; });
    });
  }

  function mark(el) {
    const spot = document.createElement("shinytangle-echo");
    spot.dataset.for = el.id;
    spot.look = el.style.cssText;
    el.before(spot);
    spot.original = spot.holds = el;
  }

  function isBound(el) {
    return el.matches(".shiny-bound-input, .shiny-bound-output");
  }

  function takeOut(el, spots) {
    if (isBound(el)) Shiny.unbindAll(el, true);
    if (!el.isConnected) return;
    el.remove();
    spots.forEach(function (spot) { if (spot.holds === el) spot.holds = null; });
  }

  // The next input takes over with what the reader has chosen
  function keepValue(el, last) {
    if (el.matches(".shinytangle-number") && last.matches(".shinytangle-number")) {
      const state = numberState(el);
      state.value = fit(state, numberState(last).value);
      renderNumber(el);
    } else if (el.matches(".shinytangle-word") && last.matches(".shinytangle-word")) {
      selectOption(el, findOption(options(el), currentOption(last).dataset.value) || currentOption(el));
    }
  }

  function put(el, spot, scope) {
    spot.after(el);
    if (hiddenOnes.has(el)) el.after(hiddenOnes.get(el));
    if (scope && scope.contains(spot)) return;
    if (isBound(el)) lookAgain();
    else if (el.matches(INPUTS)) bindNow(el);
    else bindSoon(spot);
  }

  // The next thing in line can be an update for this input, so it does not wait. In a box
  // of its own, there is nothing else that Shiny could find.
  async function bindNow(input) {
    const box = document.createElement("span");
    input.before(box);
    box.append(input);
    Shiny.initializeInputs(box);
    await Shiny.bindAll(box);
    box.replaceWith(...box.childNodes);
  }

  // An output can take a while, and Shiny would bind it twice if it came across it in the
  // meantime. So this waits until Shiny is done with what the server has sent before.
  function bindSoon(spot) {
    async function bind() {
      if (!spot.isConnected) return;
      Shiny.initializeInputs(spot.parentElement);
      await Shiny.bindAll(spot.parentElement);
    }
    const queue = Shiny.shinyapp.taskQueue; // not documented, so it may be gone one day
    if (queue) queue.enqueue(bind);
    else bind();
  }

  // Whenever it has bound something, Shiny finds out which outputs are in sight. It does
  // not always notice that by itself once one has moved.
  let isLooking = false;
  async function lookAgain() {
    if (isLooking) return;
    isLooking = true;
    await Shiny.initializedPromise;
    isLooking = false;
    Shiny.bindAll(document.createElement("span"));
  }

  customElements.define("shinytangle-echo", Echo);

  // Messages for authors ------------------------------------------------------
  //
  // They are in the console of the browser, and with devmode() on the page as well.

  const told = new Set();

  function tellAuthor(headline, message) {
    if (told.has(message)) return;
    told.add(message);
    window.dispatchEvent(new CustomEvent("shiny:client-message", {
      detail: { headline: headline, message: message, status: "warning" }
    }));
    // Shiny listens since version 1.10
    const [major, minor] = Shiny.version.split(".").map(Number);
    if (major === 1 && minor < 10) console.warn("[shinytangle] " + headline + " - " + message);
  }

  // Without the modules that it belongs to
  function shortName(id) {
    return id.slice(id.lastIndexOf("-") + 1);
  }

  const outputs = new Set(); // the ones that the server has code for
  const inputs = new Set(); // with the ones that have gone again
  let hasNews = false;
  let nextCheck = null;
  let suspects = new Map(); // message -> headline

  $(document).on("shiny:message", function (event) {
    const { recalculating, values } = event.message;
    if (recalculating) outputs.add(recalculating.name);
    if (values) hasNews = true;
  });

  // Comes when everything in a message is on the page
  $(document).on("shiny:conditional", function () {
    if (!hasNews) return;
    hasNews = false;
    checkSoon();
  });

  function checkSoon() {
    if (!nextCheck) nextCheck = setTimeout(check, 1000);
  }

  // A page can take a while, so only what is still wrong the next time is a mistake
  function check() {
    nextCheck = null;
    if (!Shiny.shinyapp.isConnected()) return;
    if (isBusy()) return checkSoon(); // there may be no news after this
    const found = findMistakes();
    const isNew = Array.from(found.keys()).some(function (message) { return !suspects.has(message); });
    found.forEach(function (headline, message) {
      if (suspects.has(message)) tellAuthor(headline, message);
    });
    suspects = found;
    if (isNew) checkSoon();
  }

  function findMistakes() {
    const found = new Map();

    // Behind a `req()` or an `if`, there can still be more to come
    const isEmpty = findAll(".shiny-html-output").some(function (el) { return !el.firstChild; });

    findAll(PLACES).filter(isInSight).forEach(function ({ id, textContent }) {
      const name = shortName(id);
      if (!outputs.has(id)) {
        const headline = "Nothing fills {" + name + "}";
        if (withId(id).some(function (el) { return el.matches(".shiny-bound-input"); })) {
          found.set('"' + id + '" is an input. To show its value here, write {' + name + "_now} in the text, and " +
            "output$" + name + "_now <- renderTangle(input$" + name + ") on the server.", headline);
        } else if (!isEmpty && !inputs.has(id)) {
          found.set('No output on the server is called "' + id + '" yet. Check the spelling, or write ' +
            "output$" + name + " <- renderTangle(...).", headline);
        }
      } else if (!textContent) {
        // A plot waits to hear how large it is, and a place in a sentence has no size
        ["width", "height"].forEach(function (side) {
          Shiny.setInputValue(".clientdata_output_" + id + "_" + side, 400);
        });
      }
    });

    findAll("shinytangle-point").forEach(function (point) {
      const missing = (point.names || []).find(function (name) { return !point.number(name); });
      if (!missing || !isInSight(point.plot)) return;
      found.set('The point on the plot "' + point.plot.id + '" follows a number, but no number on the page is ' +
        'called "' + point.dataset[missing] + '".', "A point is missing its number");
    });

    findAll(".shinytangle-number").forEach(function (el) {
      const { min, max } = numberState(el);
      if (min <= max) return;
      found.set('In "' + el.id + '", min (' + min + ") is above max (" + max + ").", "A number without room to move");
    });

    return found;
  }

  $(document).on("shiny:bound", function ({ target: el, bindingType }) {
    if (bindingType === "input") inputs.add(el.id);
    // What a place gets as it is bound comes without the event below
    if (el.matches(PLACES) && /^(\[object Object\]$|<table\b)/.test(el.textContent)) el.textContent = "";
  });

  // A plot or a table, where there is only room for a number or a phrase
  $(document).on("shiny:value", function (event) {
    const { target: el, value } = event;
    const isTable = typeof value === "string" && value.startsWith("<table"); // from renderTable()
    if (!isTable && (value === null || typeof value !== "object")) return;
    if (!(el instanceof Element) || !el.matches(PLACES)) return;
    event.preventDefault();
    if (withId(el.id).length > 1) return; // Shiny has a message about that
    const name = shortName(el.id);
    const id = el.id === name ? '"' + name + '"' : 'ns("' + name + '")';
    const output = isTable ? "tableOutput(" + id + ")" :
      "html" in value ? "uiOutput(" + id + ", inline = TRUE)" :
      "src" in value ? "plotOutput(" + id + ")" : null;
    tellAuthor("{" + name + "} is not a number or a phrase",
      "Give tangle() the output that goes there" + (output ? ": " + name + " = " + output : "") + ".");
  });

  // Points --------------------------------------------------------------------
  //
  // With each plot, Shiny sends where its axes are. A point sits on the plot at
  // the values of one or two numbers, and dragging it changes them. It keeps no
  // value of its own, so the text and the plot can never disagree.

  const AXES = "shinytangle:axes";
  const COLOR = "--shinytangle-color";
  // Where the axes are, as Shiny describes it, by the id of the plot. When
  // renderUI() replaces a plot, Shiny can show the last picture again without
  // another event.
  const axesOf = new Map();

  $(document).on("shiny:value shiny:error", function (event) {
    const plot = event.target;
    if (!(plot instanceof Element) || !plot.matches(".shiny-plot-output")) return;
    const map = event.type === "shiny:value" && event.value && event.value.coordmap;
    axesOf.set(plot.id, map && map.panels.length && map.dims.width > 0 ? map : null);
    plot.dispatchEvent(new CustomEvent(AXES));
  });

  // The two ends of an axis, in the units of the data and in pixels of the image.
  // On a log scale, the data are in powers of `base`.
  function axis(map, name) {
    const panel = map.panels[0];
    const ends = name === "x" ? ["left", "right"] : ["bottom", "top"];
    return {
      data: ends.map(function (end) { return panel.domain[end]; }),
      pixels: ends.map(function (end) { return panel.range[end]; }),
      base: panel.log && panel.log[name]
    };
  }

  function convert(value, from, to) {
    return to[0] + (value - from[0]) / (from[1] - from[0]) * (to[1] - to[0]);
  }

  // Never off the plot, where nobody could get hold of the point
  function toPixels(axis, value) {
    const at = axis.base ? Math.log(value) / Math.log(axis.base) : value;
    return clamp(convert(at, axis.data, axis.pixels), Math.min(...axis.pixels), Math.max(...axis.pixels));
  }

  function isReversed(axis) {
    return axis.data[1] < axis.data[0];
  }

  function toData(axis, pixels) {
    const inside = clamp(pixels, Math.min(...axis.pixels), Math.max(...axis.pixels));
    const value = convert(inside, axis.pixels, axis.data);
    return axis.base ? Math.pow(axis.base, value) : value;
  }

  class Point extends HTMLElement {
    connectedCallback() {
      const point = this;
      whenParsed(function () {
        if (point.isConnected && !point.controller) point.start();
      });
    }

    disconnectedCallback() {
      if (this.controller) this.controller.abort();
      this.controller = null;
    }

    start() {
      const point = this;
      const signal = (point.controller = new AbortController()).signal;
      point.names = ["x", "y"].filter(function (name) { return name in point.dataset; });
      point.plot = point.parentElement.querySelector(".shiny-plot-output");
      if (point.color === undefined) point.color = point.style.getPropertyValue(COLOR);

      function place() { point.place(); }
      point.plot.addEventListener(AXES, place, { signal });
      point.plot.addEventListener("load", place, { signal, capture: true }); // the image is in place
      const observer = new ResizeObserver(place);
      observer.observe(point.plot);
      signal.addEventListener("abort", function () { observer.disconnect(); });

      point.listenForDrag(signal);
      point.listenForKeys(signal);
      place();
    }

    // Looked up every time, because renderUI() can replace them
    number(name) {
      const el = document.getElementById(this.dataset[name]);
      return el && el.matches(".shinytangle-number.shiny-bound-input") ? el : null;
    }

    place() {
      const point = this;
      const map = axesOf.get(point.plot.id);
      const image = point.plot.querySelector("img");
      const numbers = point.names.map(point.number, point);
      if (!map || !image || numbers.includes(null)) {
        // A plot that fails in the middle of a drag can be dragged back to life
        if (!point.drag) point.hidden = true;
        return;
      }

      const frame = point.parentElement;
      const box = image.getBoundingClientRect();
      const home = frame.getBoundingClientRect();
      if (!box.width) return;
      point.hidden = false;
      point.scale = box.width / map.dims.width; // from the image to the screen
      const zoom = home.width / frame.offsetWidth; // not 1 when CSS scales the page
      function toStyle(pixels) { return pixels / zoom + "px"; }

      ["x", "y"].forEach(function (name) {
        const along = axis(map, name);
        const start = name === "x" ? box.left - home.left : box.top - home.top;
        const [side, size] = name === "x" ? ["left", "width"] : ["top", "height"];
        if (name in point.dataset) {
          const value = numberState(point.number(name)).value;
          point.style[side] = toStyle(start + toPixels(along, value) * point.scale);
        } else { // a line from one side of the plot to the other
          point.style[side] = toStyle(start + Math.min(...along.pixels) * point.scale);
          point.style[size] = toStyle(Math.abs(along.pixels[1] - along.pixels[0]) * point.scale);
        }
      });

      // The color of its numbers, unless they differ or it has one of its own
      const colors = numbers.map(function (el) { return el.style.getPropertyValue(COLOR); });
      const shared = colors.every(function (color) { return color === colors[0]; }) ? colors[0] : "";
      point.style.setProperty(COLOR, point.color || shared);

      const texts = numbers.map(function (el) { return el.textContent; });
      const labels = numbers.map(function (el) { return el.getAttribute("aria-label"); });
      point.setAttribute("aria-label", point.dataset.label || labels.join(" and "));
      // Without limits, the ends of the axis have to do
      const { value, min, max } = numberState(numbers[0]);
      const first = axis(map, point.names[0]);
      const ends = first.pixels.map(function (end) { return toData(first, end); });
      point.setAttribute("aria-valuenow", value);
      point.setAttribute("aria-valuemin", Number.isFinite(min) ? min : Math.min(...ends, value));
      point.setAttribute("aria-valuemax", Number.isFinite(max) ? max : Math.max(...ends, value));
      point.setAttribute("aria-valuetext", texts.join(", "));
    }

    listenForDrag(signal) {
      const point = this;

      point.addEventListener("pointerdown", function (event) {
        if (event.button !== 0 || !event.isPrimary) return;
        // Keep to these axes until the end, so that a plot whose axes follow the
        // point does not run away from the reader
        const map = axesOf.get(point.plot.id);
        point.drag = point.names.map(function (name) {
          const along = axis(map, name);
          const state = numberState(point.number(name));
          acceptTyping(state);
          const from = state.value;
          const page = name === "x" ? "pageX" : "pageY";
          return { name, along, from, page, pressed: event[page], start: toPixels(along, from) };
        });
        point.setPointerCapture(event.pointerId);
        point.classList.add("shinytangle-dragging");
      }, { signal });

      point.addEventListener("pointermove", function (event) {
        (point.drag || []).forEach(function (part) {
          const el = point.number(part.name);
          const moved = (event[part.page] - part.pressed) / point.scale;
          const to = moved ? toData(part.along, part.start + moved) : part.from;
          if (el) setNumber(el, moveTo(numberState(el), part.from, to), false);
        });
      }, { signal });

      function endDrag() {
        const drag = point.drag || [];
        point.drag = null;
        point.classList.remove("shinytangle-dragging");
        drag.map(function (part) { return point.number(part.name); }).filter(Boolean)
          .forEach(function (el) { announceChange(el, true); });
        if (point.isConnected) point.place(); // or hide, if the plot or a number has gone
      }

      // The browser has taken the touch over to scroll the page
      point.addEventListener("pointercancel", function () {
        (point.drag || []).forEach(function (part) {
          const el = point.number(part.name);
          if (el) setNumber(el, fit(numberState(el), part.from), false);
        });
      }, { signal });
      // Comes after every end: a release, a cancelled touch, or a point that is gone
      point.addEventListener("lostpointercapture", endDrag, { signal });
      signal.addEventListener("abort", endDrag);
    }

    listenForKeys(signal) {
      const point = this;

      // Left and right move along x, and up and down along y, if there are both
      function target(event) {
        if (event.ctrlKey || event.metaKey || event.altKey) return undefined;
        const upright = /Up|Down/.test(event.key) && point.names.length === 2;
        const name = point.names[upright ? 1 : 0];
        const el = point.number(name);
        const map = axesOf.get(point.plot.id);
        if (!el || !map) return undefined;
        const key = isReversed(axis(map, name)) && OPPOSITE[event.key] || event.key;
        const to = keyTarget(numberState(el), key, numberState(el).value);
        return to === undefined ? undefined : { el, to };
      }
      point.addEventListener("keydown", function (event) {
        const move = target(event);
        if (!move) return;
        event.preventDefault();
        setNumber(move.el, move.to, false);
      }, { signal });
      point.addEventListener("keyup", function (event) {
        const move = target(event);
        if (move) announceChange(move.el, true);
      }, { signal });
    }
  }

  const OPPOSITE = { ArrowLeft: "ArrowRight", ArrowRight: "ArrowLeft", ArrowUp: "ArrowDown", ArrowDown: "ArrowUp" };

  customElements.define("shinytangle-point", Point);

  // A number has changed, arrived, or left
  function placePoints(event) {
    document.querySelectorAll("shinytangle-point").forEach(function (point) {
      if (point.controller && Object.values(point.dataset).includes(event.target.id)) point.place();
    });
  }
  document.addEventListener(CHANGE, placePoints);
  $(document).on("shiny:bound shiny:unbound", placePoints);

  // Math ----------------------------------------------------------------------
  //
  // KaTeX typesets the equation around marked zeros, and the inputs and results
  // waiting inside the element move into their places. They are moved and never
  // copied, so it does not matter whether Shiny has seen them yet.

  class MathText extends HTMLElement {
    connectedCallback() {
      const math = this;
      whenParsed(function () {
        if (!math.typeset) math.render();
      });
    }

    render() {
      this.typeset = true;
      const pieces = Array.from(this.children);
      const page = document.createElement("span");
      window.katex.render(this.dataset.tex, page, {
        displayMode: "display" in this.dataset,
        throwOnError: false,
        strict: false,
        // Screen readers get MathML, which has no room for an input, or else the
        // typeset equation itself
        output: pieces.length ? "html" : "htmlAndMathml",
        trust: function (context) { return context.command === "\\htmlData"; }
      });
      if (pieces.length) {
        this.classList.add("shinytangle-live");
        this.setAttribute("role", "group");
        this.setAttribute("aria-label", "Equation");
        page.querySelectorAll("[aria-hidden]").forEach(function (part) {
          part.removeAttribute("aria-hidden");
        });
      }
      // KaTeX lists a fraction from the bottom up. Each part is placed on its own,
      // so turning them around changes only what Tab and screen readers find first.
      page.querySelectorAll(".mfrac > .vlist-t > .vlist-r:first-child > .vlist").forEach(function (parts) {
        parts.append(...Array.from(parts.children).reverse());
      });
      this.append(page);
      pieces.forEach(function (piece, i) {
        const slot = page.querySelector("[data-shinytangle-slot='" + i + "']");
        // Without a slot there is an error in the LaTeX, which KaTeX shows in red.
        // The input stays next to it.
        if (slot) slot.replaceChildren(piece);
      });
    }
  }

  customElements.define("shinytangle-math", MathText);
})();
