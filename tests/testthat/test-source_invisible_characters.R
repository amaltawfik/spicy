# A no-break or zero-width space typed in a test source looks like an
# ordinary space: it is written as its \u escape.

test_that("no test source holds a literal invisible character", {
  skip_on_cran()
  invisible_chars <- paste0(
    "[\u00A0\u00AD\u1680\u2000-\u200F\u2028-\u202F",
    "\u205F-\u2064\u3000\uFEFF]"
  )
  files <- list.files(test_path("."), pattern = "\\.R$", full.names = TRUE)
  expect_gt(length(files), 0L)
  hits <- unlist(lapply(files, function(f) {
    lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
    found <- grep(invisible_chars, lines, perl = TRUE)
    if (length(found) > 0L) paste0(basename(f), ":", found)
  }))
  expect_identical(hits, NULL)
})
