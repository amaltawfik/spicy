# Coverage of the interaction rows and of the AME of a term of several
# columns, cycle 0.15: R/regression_interactions.R,
# R/regression_validate.R (.reg_interaction_rows()) and
# R/regression_align.R (.reg_key_rows()).

# ---- variables the fit keeps no levels of --------------------------------

test_that("a logical variable of an interaction is read off the model frame", {
  skip_on_cran()
  d <- mtcars
  d$vsl <- d$vs == 1
  fit <- lm(mpg ~ hp * vsl, data = d)
  parts <- spicy:::.reg_interaction_parts(fit)
  expect_identical(names(parts), "hp:vslTRUE")
  expect_identical(parts[[1L]]$parts[[2L]]$level, "TRUE")
  expect_identical(parts[[1L]]$parts[[2L]]$key, "vslTRUE")
  out <- table_regression(fit, output = "data.frame")
  expect_identical(
    out$level[out$variable == "hp:vsl" & out$.row_role == "level"],
    "hp:vslTRUE"
  )
  expect_true("hp \u00d7 vsl" %in% out$label)
})

test_that("the variables of a zero part are read off its model frame", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  set.seed(1)
  n <- 200
  dz <- data.frame(
    x = rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    o = factor(
      sample(c("lo", "mid", "hi"), n, TRUE),
      levels = c("lo", "mid", "hi"),
      ordered = TRUE
    ),
    ch = sample(c("p", "q"), n, TRUE),
    lg = sample(c(TRUE, FALSE), n, TRUE),
    z = rnorm(n),
    stringsAsFactors = FALSE
  )
  dz$y <- rpois(n, exp(0.5 + 0.3 * dz$x)) * rbinom(n, 1, 0.7)
  zero <- function(fit) spicy:::.reg_interaction_component_parts(fit)$zero

  # A factor of the zero part only: its levels and its coding from the
  # model frame.
  fg <- pscl::zeroinfl(y ~ x | g * z, data = dz)
  pg <- zero(fg)
  expect_identical(names(pg), c("gb:z", "gc:z"))
  expect_identical(pg[["gc:z"]]$parts[[1L]]$level, "c")
  out <- capture.output(print(table_regression(fg)))
  expect_true(any(grepl("g: c \u00d7 z", out, fixed = TRUE)))

  # An ordered factor takes the polynomial coding of the option.
  fo <- pscl::zeroinfl(y ~ x | o * z, data = dz)
  po <- zero(fo)
  expect_identical(names(po), c("o.L:z", "o.Q:z"))
  expect_identical(po[["o.Q:z"]]$parts[[1L]]$suffix, ".Q")

  # A character variable: its sorted values are the levels.
  fc <- pscl::zeroinfl(y ~ x | ch * z, data = dz)
  pc <- zero(fc)
  expect_identical(names(pc), "chq:z")
  expect_identical(pc[[1L]]$parts[[1L]]$level, "q")

  # A logical variable: FALSE, then TRUE.
  fl <- pscl::zeroinfl(y ~ x | lg * z, data = dz)
  pl <- zero(fl)
  expect_identical(names(pl), "lgTRUE:z")
  expect_identical(pl[[1L]]$parts[[1L]]$level, "TRUE")
})

test_that("a coding spicy cannot rebuild leaves the interaction undecomposed", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  fit <- lm(mpg ~ hp * cyl, data = d, contrasts = list(cyl = "contr.sum"))
  expect_identical(
    names(spicy:::.reg_interaction_parts(fit)),
    c("hp:cyl1", "hp:cyl2")
  )
  # The fit read back in a session where its contrast function is gone.
  fit$contrasts$cyl <- "contr.spicy.gone"
  expect_identical(spicy:::.reg_interaction_parts(fit), list())
})

test_that("a brms fit keeps the names of its interaction rows", {
  skip_on_cran()
  expect_identical(
    spicy:::.reg_interaction_parts(structure(list(), class = "brmsfit")),
    list()
  )
})

# ---- labels keyed by an interaction term ---------------------------------

test_that("an interaction the terms cannot decompose is matched by its pieces", {
  skip_on_cran()
  # A fit kept without its model frame, whose data are gone: the logical
  # variable has no levels left to read, and the term label "hp:vsl"
  # finds its row "hp:vslTRUE" by the pieces of the name.
  make_fit <- function() {
    dl <- mtcars
    dl$vsl <- dl$vs == 1
    fit <- lm(mpg ~ hp * vsl, data = dl, model = FALSE)
    rm(dl)
    fit
  }
  fit <- make_fit()
  expect_identical(spicy:::.reg_interaction_parts(fit), list())
  expect_identical(
    spicy:::.reg_interaction_rows(list(fit), c("hp:vsl", "hp")),
    list(`hp:vsl` = "hp:vslTRUE")
  )
})

test_that("an interaction label whose rows are not found warns as unmatched", {
  skip_on_cran()
  skip_if_not_installed("rms")
  # rcs() found where model.frame() evaluates the formula.
  fo <- mpg ~ rcs(hp, 3) * am
  environment(fo) <- list2env(list(rcs = rms::rcs), parent = environment())
  fit <- rms::ols(fo, data = mtcars)
  key <- attr(stats::terms(fit), "term.labels")[[3L]]
  # The rows ("hp:am", "hp':am") do not open with "rcs(hp, 3)".
  expect_identical(
    spicy:::.reg_interaction_rows(list(fit), key)[[key]],
    character(0)
  )
  expect_warning(
    table_regression(fit, labels = stats::setNames("HP x AM", key)),
    sprintf("matches nothing in the table: \"%s\"", key),
    fixed = TRUE,
    class = "spicy_unknown_name"
  )
})

test_that("a fixest i() interaction label warns as unmatched", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  fit <- fixest::feols(mpg ~ i(cyl):wt + hp | gear, data = mtcars)
  expect_warning(
    table_regression(fit, labels = c("i(cyl):wt" = "Cyl x wt")),
    "matches nothing in the table: \"i(cyl):wt\"",
    fixed = TRUE,
    class = "spicy_unknown_name"
  )
})

# ---- the AME of a spline term heads its block ----------------------------

test_that("an AME named after its bs() term heads the block of the term", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ splines::bs(hp) + wt, data = mtcars)
  out <- table_regression(
    fit,
    show_columns = c("b", "ame"),
    output = "data.frame"
  )
  ame <- marginaleffects::avg_slopes(fit, variables = "hp")$estimate
  # The AME sits on the header of the block, and on no row of its own.
  shown <- out[!is.na(out$AME), c("variable", ".row_role", "AME")]
  expect_identical(shown$variable, c("splines::bs(hp)", "wt"))
  expect_identical(shown$.row_role, c("factor_header", "coef"))
  expect_equal(shown$AME[[1L]], ame, tolerance = 1e-6)
})
