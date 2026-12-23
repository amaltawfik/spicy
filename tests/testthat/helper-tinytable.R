# What the HTML of a tinytable shows, read the same way with every version
# of tinytable: 0.20.0 writes the merged cells and the classes of the
# cells in the markup, earlier versions set both with a script
# (`spanCell(row, col, rowspan, colspan)`, `cellsToStyle`).

# The body cells merged over several columns, as "row column width".
tt_html_spans <- function(html) {
  js <- regmatches(
    html,
    gregexpr("spanCell\\([0-9]+, [0-9]+, 1, [0-9]+\\)", html)
  )[[1L]]
  js <- sub("spanCell\\(([0-9]+), ([0-9]+), 1, ([0-9]+)\\)", "\\1 \\2 \\3", js)
  td <- regmatches(html, gregexpr("<td data-row=[^>]*colspan=[^>]*>", html))[[
    1L
  ]]
  td <- sub(
    ".*data-row=\"([0-9]+)\" data-col=\"([0-9]+)\".* colspan=\"([0-9]+)\".*",
    "\\1 \\2 \\3",
    td
  )
  c(js, td)
}

# The class of the style of each cell, named "row column".
tt_html_classes <- function(html) {
  out <- character(0)
  blocks <- regmatches(
    html,
    gregexpr("positions: \\[.*?\\], css_id: '[^']+'", html, perl = TRUE)
  )[[1L]]
  for (b in blocks) {
    at <- regmatches(b, gregexpr("i: '-?[0-9]+', j: [0-9]+", b))[[1L]]
    id <- sub(".*css_id: '([^']+)'$", "\\1", b)
    out[sub("i: '(-?[0-9]+)', j: ([0-9]+)", "\\1 \\2", at)] <- id
  }
  cell <- "<t[dh][^>]* data-row=\"(-?[0-9]+)\" data-col=\"([0-9]+)\"[^>]*class=\"([^\"]+)\""
  td <- regmatches(html, gregexpr(cell, html))[[1L]]
  out[sub(paste0(cell, ".*"), "\\1 \\2", td)] <- sub(cell, "\\3", td)
  out
}
