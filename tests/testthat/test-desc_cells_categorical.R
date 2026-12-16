# table_categorical() in the rich engines: the padding of the numbers set
# as phantoms, the same cells as the panel of a stacked table, the labels
# of one line at the bottom of the header, Word on its tab stops.

.dcc_data <- function() as.data.frame(sochealth)

.dcc_readers <- list(
  tinytable = function(o) as.data.frame(o@data, stringsAsFactors = FALSE),
  gt = function(o) as.data.frame(o[["_data"]], stringsAsFactors = FALSE),
  flextable = function(o) {
    as.data.frame(attr(o, "spicy_cells")$marked, stringsAsFactors = FALSE)
  }
)

# The number cells of a frame (the label column set aside: the stack
# indents it otherwise), NA as empty.
.dcc_cells <- function(df) {
  m <- as.matrix(df[, -1L, drop = FALSE])
  m[is.na(m)] <- ""
  unname(m)
}

test_that("a table alone and its panel in a stack have the same cells", {
  skip_on_cran()
  d <- .dcc_data()
  builds <- list(
    function(o) {
      table_categorical(
        d,
        c(smoking, education),
        by = sex,
        smd = TRUE,
        output = o
      )
    },
    function(o) table_categorical(d, c(smoking, education), output = o)
  )
  for (eng in names(.dcc_readers)) {
    skip_if_not_installed(eng)
    for (b in builds) {
      alone <- .dcc_readers[[eng]](b(eng))
      st <- .dcc_readers[[eng]](table_stack(b("default"), output = eng))
      st <- st[-1L, seq_len(ncol(alone)), drop = FALSE]
      expect_identical(.dcc_cells(st), .dcc_cells(alone), info = eng)
      # The padding is made of phantoms.
      expect_true(any(spicy:::.cell_marks_has(.dcc_cells(alone))), info = eng)
    }
  }
})

test_that("the labels of one line sit on the bottom row of the header", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable")
  d <- .dcc_data()
  tt <- table_categorical(d, smoking, by = sex, output = "tinytable")
  expect_identical(tt@names[[1L]], "Variable")
  expect_true("p" %in% tt@names)
  g <- table_categorical(d, smoking, by = sex, output = "gt")
  labs <- vapply(g[["_boxhead"]]$column_label, as.character, "")
  expect_identical(labs[[1L]], "Variable")
  expect_true("p" %in% labs)
  sp <- unlist(g[["_spanners"]]$spanner_label)
  expect_false(any(c("Variable", "p") %in% sp))
  ft <- table_categorical(d, smoking, by = sex, output = "flextable")
  hdr <- ft$header$dataset
  expect_identical(hdr[2L, 1L], "Variable")
  expect_identical(hdr[1L, 1L], "")
  expect_true("p" %in% unlist(hdr[2L, ]))
})

test_that("Word sets the cells on tab stops, with no mark left", {
  skip_on_cran()
  skip_if_not_installed("flextable")
  d <- .dcc_data()
  ft <- table_categorical(d, smoking, by = sex, output = "flextable")
  word <- spicy:::.spicy_ft_word_tabs(ft)
  tabs <- word$body$styles$pars$tabs$data
  expect_true(any(nzchar(tabs[!is.na(tabs)])))
  txt <- unlist(lapply(word$body$content$content$data, function(p) p$txt))
  expect_false(any(spicy:::.cell_marks_has(txt)))
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path), add = TRUE)
  table_categorical(d, smoking, by = sex, output = "word", word_path = path)
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  xml <- paste(
    readLines(
      file.path(dir, "word", "document.xml"),
      warn = FALSE,
      encoding = "UTF-8"
    ),
    collapse = ""
  )
  expect_false(grepl("[-]", xml, perl = TRUE))
  expect_match(xml, "w:tab w:val=\"decimal\"", fixed = TRUE)
})

test_that("the console, the data frame and Excel keep their padding", {
  skip_on_cran()
  d <- .dcc_data()
  df <- table_categorical(d, smoking, by = sex, output = "data.frame")
  expect_false(any(spicy:::.cell_marks_has(as.matrix(df))))
  out <- capture.output(print(table_categorical(d, smoking, by = sex)))
  expect_false(any(spicy:::.cell_marks_has(out)))
})
