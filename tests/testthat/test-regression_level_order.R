# Several models: the levels of a factor, and the rows of an interaction
# with it, follow the first model's order, and a level it lacks takes the
# place its own model gives it (a model that lost a level by droplevels(),
# a model whose levels are ordered differently).

test_that("the merge of the models' orders: the first holds, the others fill in", {
  skip_on_cran()
  m <- .reg_merge_level_orders
  expect_identical(m(list(c("m", "n"), c("l", "m", "n"))), c("l", "m", "n"))
  expect_identical(m(list(c("l", "m", "n"), c("m", "n"))), c("l", "m", "n"))
  expect_identical(
    m(list(c("l", "m", "n"), c("n", "m", "l"))),
    c("l", "m", "n")
  )
  expect_identical(m(list(c("a", "c"), c("b", "c"))), c("a", "b", "c"))
  expect_identical(
    m(list(c("a", "b", "c", "d"), c("b", "d"))),
    c("a", "b", "c", "d")
  )
  expect_identical(
    m(list(c("b", "d"), c("a", "b"), c("b", "c", "d"))),
    c("a", "b", "c", "d")
  )
  expect_identical(m(list(character(0), c("x", "y"))), c("x", "y"))
})

# A table of models fit on the levels `lv` of f (in that order, after the
# reference k): the rows of f and of x:f, as displayed.
.lo_rows <- function(lvs) {
  set.seed(7)
  n <- 400
  d <- data.frame(
    x = stats::rnorm(n),
    f = sample(c("k", "a", "b", "c", "d"), n, TRUE)
  )
  d$y <- d$x + stats::rnorm(n)
  models <- lapply(lvs, function(lv) {
    dd <- d[d$f %in% c("k", lv), ]
    dd$f <- factor(dd$f, levels = c("k", lv))
    stats::lm(y ~ x * f, data = dd)
  })
  names(models) <- paste0("M", seq_along(models))
  out <- trimws(table_regression(models)$Variable)
  at <- match("f:", out)
  ix <- match("x \u00D7 f:", out)
  k <- ix - at - 2L
  list(
    main = out[at + 1L + seq_len(k)],
    inter = sub("^x \u00D7 ", "", out[ix + seq_len(k)])
  )
}

test_that("factor levels and interaction rows follow the merged order", {
  skip_on_cran()
  cases <- list(
    list(list(c("b", "c"), c("a", "b", "c")), c("a", "b", "c")),
    list(list(c("a", "b", "c"), c("b", "c")), c("a", "b", "c")),
    list(list(c("a", "b", "c"), c("c", "b", "a")), c("a", "b", "c")),
    list(list(c("a", "c"), c("b", "c")), c("a", "b", "c")),
    list(list(c("a", "b", "c", "d"), c("b", "d")), c("a", "b", "c", "d")),
    list(
      list(c("b", "d"), c("a", "b"), c("b", "c", "d")),
      c("a", "b", "c", "d")
    )
  )
  for (cs in cases) {
    r <- .lo_rows(cs[[1L]])
    lab <- paste(vapply(cs[[1L]], paste, "", collapse = ""), collapse = " / ")
    expect_length(r$main, length(cs[[2L]]))
    expect_identical(r$main, cs[[2L]], label = lab)
    expect_identical(r$inter, cs[[2L]], label = lab)
  }
})
