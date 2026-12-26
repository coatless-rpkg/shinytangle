# Attribute of an input or output tag
attr_of <- function(tag, name) htmltools::tagGetAttribute(tag, name)

# Text a reader sees in a tag that holds a single string
text_of <- function(tag) tag$children[[1]]

# A session that records the messages sent to an input
recording_session <- function() {
  session <- shiny::MockShinySession$new()
  sent <- new.env()
  list(
    session = list(
      sendInputMessage = function(inputId, message) {
        sent$id <- inputId
        sent$message <- message
      }
    ),
    sent = sent
  )
}

# Build UI as Shiny would when a bookmarked URL is opened
with_bookmark <- function(query, code) {
  context <- shiny:::RestoreContext$new(query)
  shiny:::withRestoreContext(context, code)
}

# What renderTangle() sends to the page
rendered <- function(...) {
  render <- renderTangle(...)
  render(shiny::MockShinySession$new(), "x")
}
