# Place a figure from this folder, in its light and dark versions. The
# description for screen readers is the one inside the SVG file.
figure <- function(name, caption, folder = "figures") {
  svg <- readChar(file.path(folder, paste0(name, ".svg")), 5000, useBytes = TRUE)
  alt <- sub('.*?aria-label="([^"]*)".*', "\\1", svg)
  image <- function(class, suffix) {
    sprintf(
      '<img class="%s" src="%s/%s%s.svg" alt="%s" style="width: 100%%;" />',
      class, folder, name, suffix, alt
    )
  }
  paste0(
    "<figure>", image("only-light", ""), image("only-dark", "-dark"),
    "<figcaption>", caption, "</figcaption></figure>"
  )
}

# A color as a chip, with its code
swatch <- function(color) {
  sprintf(
    '<span style="display: inline-block; width: 1em; height: 1em; margin-right: 0.4em; border-radius: 3px; vertical-align: -0.15em; background: %s;"></span><code>%s</code>',
    color, color
  )
}
