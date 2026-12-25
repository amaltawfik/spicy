# Links to the sections and the arguments of the help pages.
#
# Rd has no link to a section, and tools::Rd2HTML() gives a section title
# no id. An anchor of ours opens each section that is the target of a
# link, so that the same link works on the pkgdown site and in the HTML
# help of R. The functions are called in inline R code of the roxygen
# comments; `title` is the title of the section as roxygen has it,
# backticks included.
#
# An argument has an id, but not the same in the two: `ci` in R, `arg-ci`
# on the site, none for the arguments a family page lists in a section.
# Its anchor is ours too, `par-ci`, which neither of them writes.
#
# The link is raw HTML and not \href: R collects the targets of \href as
# URLs of the package, and the check of CRAN reports a relative one as a
# missing file. In the text and PDF help the title is in italics.

.sec_slug <- function(title) {
  gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(title)))
}

# The anchor, on the first line of the body of the section or of the
# description of the argument. The margin keeps the title above it in view
# when the browser scrolls to it.
.help_anchor <- function(id) {
  paste0(
    "\\if{html}{\\out{<a id=\"",
    id,
    "\" style=\"scroll-margin-top: 5em\"></a>}}"
  )
}

.sec_anchor <- function(title) .help_anchor(paste0("sec-", .sec_slug(title)))

.arg_anchor <- function(name) .help_anchor(paste0("par-", name))

# The link. `page` is the name of the Rd file of the target, without its
# extension; NULL is the page that holds the link.
.help_link <- function(id, page, html, text) {
  paste0(
    "\\ifelse{html}{\\out{<a href=\"",
    if (!is.null(page)) paste0(page, ".html"),
    "#",
    id,
    "\">",
    html,
    "</a>}}{",
    text,
    "}"
  )
}

.sec_link <- function(title, page = NULL) {
  code <- function(open, close) {
    gsub("`([^`]*)`", paste0(open, "\\1", close), title)
  }
  .help_link(
    paste0("sec-", .sec_slug(title)),
    page,
    code("<code>", "</code>"),
    paste0("\\emph{", code("\\\\code{", "}"), "}")
  )
}

.arg_link <- function(name, page = NULL) {
  .help_link(
    paste0("par-", name),
    page,
    paste0("<code>", name, "</code>"),
    paste0("\\code{", name, "}")
  )
}
