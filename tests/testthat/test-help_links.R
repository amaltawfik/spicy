# The links between the sections of the help pages (R/help_links.R): what
# the two functions write, and that every link of the pages has its target.

# The Rd files of the source tree, or those of the installed package when
# the tests run on a copy without man/ (R CMD check, covr).
help_db <- function() {
  root <- test_path("..", "..")
  if (file.exists(file.path(root, "man", "table_regression.Rd"))) {
    tools::Rd_db(dir = root)
  } else {
    tools::Rd_db("spicy")
  }
}

# One row per anchor and per link of the pages: the page, the section or
# subsection that holds it, its id or its target.
help_marks <- function(db) {
  out <- list()
  add <- function(page, title, kind, value) {
    if (length(value) > 0L) {
      out[[length(out) + 1L]] <<- data.frame(
        page = page,
        title = title,
        kind = kind,
        value = value
      )
    }
  }
  std <- c("\\description", "\\details", "\\value")
  walk <- function(x, page, title) {
    for (e in x) {
      tag <- attr(e, "Rd_tag")
      if (identical(tag, "\\out")) {
        txt <- paste(unlist(e), collapse = "")
        found <- function(re) {
          sub(re, "\\1", regmatches(txt, gregexpr(re, txt))[[1L]])
        }
        add(page, title, "anchor", found("<a id=\"(sec-[^\"]*)\""))
        add(page, title, "link", found("<a href=\"([^\"]*#sec-[^\"]*)\""))
      } else if (identical(tag, "\\href")) {
        add(page, title, "href", paste(unlist(e[[1L]]), collapse = ""))
      } else if (isTRUE(tag %in% c("\\section", "\\subsection"))) {
        walk(e[[2L]], page, paste(unlist(e[[1L]]), collapse = ""))
      } else if (is.list(e)) {
        walk(
          e,
          page,
          if (isTRUE(tag %in% std)) sub("\\", "", tag, fixed = TRUE) else title
        )
      }
    }
  }
  for (f in names(db)) {
    walk(db[[f]], sub("\\.Rd$", "", f), "")
  }
  do.call(rbind, out)
}

test_that("a section link is HTML in the HTML help and italics elsewhere", {
  skip_on_cran()
  expect_identical(
    .sec_anchor("Fit statistics"),
    paste0(
      "\\if{html}{\\out{<a id=\"sec-fit-statistics\" ",
      "style=\"scroll-margin-top: 5em\"></a>}}"
    )
  )
  expect_identical(
    .sec_link("Fit statistics"),
    paste0(
      "\\ifelse{html}{\\out{<a href=\"#sec-fit-statistics\">",
      "Fit statistics</a>}}{\\emph{Fit statistics}}"
    )
  )
  # Another page, and a title with code.
  expect_identical(
    .sec_link("How to specify `cluster`", "table_regression"),
    paste0(
      "\\ifelse{html}{\\out{<a href=\"table_regression.html",
      "#sec-how-to-specify-cluster\">How to specify ",
      "<code>cluster</code></a>}}{\\emph{How to specify \\code{cluster}}}"
    )
  )
  # What is not a letter or a digit is one hyphen, none at the ends.
  expect_identical(
    .sec_slug("`show_columns`: Hierarchical (nested)"),
    "show-columns-hierarchical-nested"
  )
})

test_that("every section link of the help pages has its anchor", {
  skip_on_cran()
  marks <- help_marks(help_db())
  anchors <- marks[marks$kind == "anchor", ]
  links <- marks[marks$kind == "link", ]
  expect_gt(nrow(links), 200L)
  expect_gt(nrow(anchors), 100L)

  page <- sub("#.*$", "", links$value)
  target <- paste0(
    ifelse(nzchar(page), sub("\\.html$", "", page), links$page),
    sub("^[^#]*", "", links$value)
  )
  ids <- paste0(anchors$page, "#", anchors$value)
  expect_identical(
    paste(links$page, "->", links$value)[!target %in% ids],
    character()
  )
  # One anchor per section, whose id is the slug of its title.
  expect_identical(ids[duplicated(ids)], character())
  expect_identical(
    ids[anchors$value != paste0("sec-", .sec_slug(anchors$title))],
    character()
  )
})

test_that("no link of the help pages is a relative URL for R", {
  skip_on_cran()
  # R collects the targets of \href, and the check of CRAN reports a
  # relative one as a missing file.
  marks <- help_marks(help_db())
  href <- marks$value[marks$kind == "href"]
  expect_gt(length(href), 0L)
  expect_identical(
    grep("^[a-z]+:", href, value = TRUE, invert = TRUE),
    character()
  )
})

test_that("the sources send to a section by a link, not by its title", {
  skip_on_cran()
  src <- test_path("..", "..", "R")
  skip_if_not(file.exists(file.path(src, "help_links.R")))
  files <- list.files(src, "\\.R$", full.names = TRUE)
  found <- unlist(lapply(files, function(f) {
    l <- readLines(f, encoding = "UTF-8")
    l <- sub("^\\s*#' ?", "", grep("^\\s*#'", l, value = TRUE))
    txt <- gsub("\\s+", " ", paste(l, collapse = " "))
    re <- "\\b[Ss]ee (the )?(section )?\\*[^* ][^*]*\\*"
    hit <- regmatches(txt, gregexpr(re, txt, perl = TRUE))[[1L]]
    if (length(hit) > 0L) paste0(basename(f), ": ", hit)
  }))
  expect_null(found)
})

test_that("the articles send to sections that the help pages have", {
  skip_on_cran()
  dir <- test_path("..", "..", "vignettes", "articles")
  skip_if_not(file.exists(file.path(dir, "table-regression.Rmd")))
  marks <- help_marks(help_db())
  marks <- marks[marks$kind == "anchor", ]
  txt <- unlist(lapply(
    list.files(dir, "\\.Rmd$", full.names = TRUE),
    readLines,
    encoding = "UTF-8"
  ))
  re <- "\\.\\./reference/([^)#]*)\\.html(#sec-[^)]*)"
  hit <- unlist(regmatches(txt, gregexpr(re, txt)))
  expect_gt(length(hit), 0L)
  expect_identical(
    setdiff(sub(re, "\\1\\2", hit), paste0(marks$page, "#", marks$value)),
    character()
  )
})
