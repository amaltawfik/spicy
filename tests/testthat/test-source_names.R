# Of two functions with the same name in R/, the last file loaded wins and the
# other is lost without a word.
test_that("a name is defined once in R/", {
  skip_on_cran()
  files <- list.files(
    testthat::test_path("..", "..", "R"),
    pattern = "[.]R$",
    full.names = TRUE
  )
  skip_if(length(files) == 0L, "R/ not in this tree")
  defined <- unlist(lapply(files, function(file) {
    calls <- as.list(parse(file, keep.source = FALSE, encoding = "UTF-8"))
    calls <- Filter(
      function(e) is.call(e) && identical(e[[1L]], as.name("<-")),
      calls
    )
    vapply(calls, function(e) deparse1(e[[2L]]), "")
  }))
  expect_gt(length(defined), 1000L)
  expect_identical(defined[duplicated(defined)], character())
})
