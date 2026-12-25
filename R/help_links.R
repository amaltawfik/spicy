# Links between the sections of the help pages.
#
# Rd has no link to a section, and tools::Rd2HTML() gives a section title
# no id. An anchor of ours opens each section that is the target of a
# link, so that the same link works on the pkgdown site and in the HTML
# help of R. Both functions are called in inline R code of the roxygen
# comments; `title` is the title of the section as roxygen has it,
# backticks included.
#
# The link is raw HTML and not \href: R collects the targets of \href as
# URLs of the package, and the check of CRAN reports a relative one as a
# missing file. In the text and PDF help the title is in italics.

.sec_slug <- function(title) {
  gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(title)))
}

# The anchor, on the first line of the body of the section. The margin
# keeps the title above it in view when the browser scrolls to it.
.sec_anchor <- function(title) {
  paste0(
    "\\if{html}{\\out{<a id=\"sec-",
    .sec_slug(title),
    "\" style=\"scroll-margin-top: 5em\"></a>}}"
  )
}

# The link. `page` is the name of the Rd file of the section, without its
# extension; NULL is the page that holds the link.
.sec_link <- function(title, page = NULL) {
  code <- function(open, close) {
    gsub("`([^`]*)`", paste0(open, "\\1", close), title)
  }
  paste0(
    "\\ifelse{html}{\\out{<a href=\"",
    if (!is.null(page)) paste0(page, ".html"),
    "#sec-",
    .sec_slug(title),
    "\">",
    code("<code>", "</code>"),
    "</a>}}{\\emph{",
    code("\\\\code{", "}"),
    "}}"
  )
}
