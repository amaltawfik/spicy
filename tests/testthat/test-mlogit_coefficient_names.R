# ---------------------------------------------------------------------------
# The coefficients of an mlogit fit under their full names. mlogit names an
# interaction after one of its variables (`| x * z` gives "x:boat" twice),
# so a value read by name was that of the main effect.
# ---------------------------------------------------------------------------

.mlogit_fishing_data <- function(shape = c("long", "wide")) {
  skip_if_not_installed("mlogit")
  data("Fishing", package = "mlogit", envir = environment())
  Fishing$inc <- Fishing$income / 1000
  Fishing$g <- factor(ifelse(Fishing$income > 4000, "hi", "lo"))
  Fishing$h <- factor(rep_len(c("p", "q", "r", "r", "q"), nrow(Fishing)))
  Fishing$z <- as.numeric(scale(Fishing$price.pier * Fishing$catch.boat))
  Fishing$wt <- rep_len(1:3, nrow(Fishing))
  if (match.arg(shape) == "wide") {
    return(Fishing)
  }
  mlogit::dfidx(Fishing, varying = 2:9, choice = "mode", shape = "wide")
}

.mlogit_long <- function(fit, ...) {
  as.data.frame(table_regression(fit, output = "long", ...))
}

# The table of `fit` against estimates and standard errors named
# "<term>:<alternative>".
.expect_mlogit_rows <- function(fit, estimate, std_error) {
  lg <- .mlogit_long(fit)
  expect_identical(anyDuplicated(lg$term), 0L)
  expect_setequal(lg$term, names(estimate))
  expect_equal(lg$estimate, unname(estimate[lg$term]), tolerance = 1e-4)
  expect_equal(lg$std.error, unname(std_error[lg$term]), tolerance = 1e-3)
  expect_equal(lg$statistic, lg$estimate / lg$std.error, tolerance = 1e-6)
}

# The estimates and standard errors of a multinom fit, named alike.
.multinom_values <- function(fit) {
  s <- summary(fit)
  nm <- outer(
    rownames(s$coefficients),
    colnames(s$coefficients),
    function(a, b) paste0(b, ":", a)
  )
  list(
    estimate = stats::setNames(c(s$coefficients), nm),
    std_error = stats::setNames(c(s$standard.errors), nm)
  )
}


test_that("interactions of chooser variables match the multinom twin", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  long <- .mlogit_fishing_data()
  wide <- .mlogit_fishing_data("wide")
  multinom <- function(f, data = wide) {
    .multinom_values(
      eval(bquote(nnet::multinom(
        .(f),
        data = .(data),
        trace = FALSE,
        reltol = 1e-14,
        maxit = 1000
      )))
    )
  }

  m <- mlogit::mlogit(mode ~ 0 | inc * z, data = long)
  twin <- multinom(mode ~ inc * z)
  .expect_mlogit_rows(m, twin$estimate, twin$std_error)

  # Two factors: the two rows of the interaction shared one name.
  m <- mlogit::mlogit(mode ~ 0 | g * h, data = long)
  twin <- multinom(mode ~ g * h)
  .expect_mlogit_rows(m, twin$estimate, twin$std_error)

  # An interaction without its main effects, one column per level.
  m <- mlogit::mlogit(mode ~ 0 | inc:g, data = long)
  twin <- multinom(mode ~ inc:g)
  .expect_mlogit_rows(m, twin$estimate, twin$std_error)

  m <- mlogit::mlogit(mode ~ 0 | inc * g, data = long, reflevel = "pier")
  twin <- multinom(
    mode ~ inc * g,
    transform(wide, mode = relevel(factor(mode), "pier"))
  )
  .expect_mlogit_rows(m, twin$estimate, twin$std_error)

  m <- mlogit::mlogit(mode ~ 0 | inc * z, data = long, subset = z > -0.5)
  twin <- multinom(mode ~ inc * z, wide[wide$z > -0.5, ])
  .expect_mlogit_rows(m, twin$estimate, twin$std_error)
})


test_that("interactions in the three parts match a conditional logit", {
  skip_on_cran()
  skip_if_not_installed("survival")
  long <- .mlogit_fishing_data()
  ix <- long[["idx"]]
  d <- data.frame(
    id = ix[[1L]],
    y = as.integer(long[["mode"]]),
    price = long[["price"]],
    catch = long[["catch"]],
    inc = long[["inc"]]
  )
  lo <- as.integer(long[["g"]] == "lo")
  alts <- levels(ix[[2L]])
  # One column per coefficient, named as the table names it.
  by_alt <- function(name, x, a = alts[-1L]) {
    out <- lapply(a, function(k) x * (ix[[2L]] == k))
    stats::setNames(as.data.frame(out), paste0(name, ":", a))
  }
  clogit <- function(cols) {
    dat <- cbind(d["id"], d["y"], cols)
    # clogit() calls coxph() and strata() by their bare names.
    coxph <- survival::coxph
    strata <- survival::strata
    f <- paste("y ~", paste0("`", names(cols), "`", collapse = " + "))
    fit <- survival::clogit(
      stats::as.formula(paste(f, "+ strata(id)")),
      data = cbind(d["id"], d["y"], cols)
    )
    nm <- gsub("`", "", names(stats::coef(fit)), fixed = TRUE)
    list(
      estimate = stats::setNames(stats::coef(fit), nm),
      std_error = stats::setNames(sqrt(diag(stats::vcov(fit))), nm)
    )
  }
  asc <- by_alt("(Intercept)", 1)

  # An alternative variable by a chooser variable: no "inc:" section.
  m <- mlogit::mlogit(mode ~ price + price:inc, data = long)
  twin <- clogit(cbind(
    asc,
    d["price"],
    data.frame("price:inc" = d$price * d$inc, check.names = FALSE)
  ))
  .expect_mlogit_rows(m, twin$estimate, twin$std_error)
  v <- trimws(table_regression(m)$Variable)
  expect_true("price \u00D7 inc" %in% v)
  expect_false("inc:" %in% v)

  # One interaction in each part.
  m <- mlogit::mlogit(
    mode ~ price * catch | inc * g | catch:inc,
    data = long
  )
  twin <- clogit(cbind(
    asc,
    d[c("price", "catch")],
    data.frame("price:catch" = d$price * d$catch, check.names = FALSE),
    by_alt("inc", d$inc),
    by_alt("glo", lo),
    by_alt("inc:glo", d$inc * lo),
    by_alt("catch:inc", d$catch * d$inc, alts)
  ))
  .expect_mlogit_rows(m, twin$estimate, twin$std_error)
})


test_that("the printed table has one row per coefficient", {
  skip_on_cran()
  long <- .mlogit_fishing_data()
  m <- mlogit::mlogit(mode ~ price | inc * g, data = long)
  section <- function(...) {
    v <- trimws(table_regression(m, ...)$Variable)
    v[seq(match("boat:", v) + 1L, match("charter:", v) - 1L)]
  }
  expect_identical(section(), c("(Intercept)", "inc", "glo", "inc \u00D7 glo"))
  expect_identical(
    section(labels = c(inc = "Income", g = "Group")),
    c("(Intercept)", "Income", "Group: lo", "Income \u00D7 Group: lo")
  )
  # A label given to the row, in every section or in one.
  expect_no_warning(both <- section(labels = c("inc:glo" = "Both")))
  expect_identical(both[4L], "Both")
  expect_no_warning(one <- section(labels = c("inc:glo:boat" = "Boat only")))
  expect_identical(one[4L], "Boat only")
  expect_identical(section(keep = "^inc:glo"), "inc \u00D7 glo")
  expect_identical(section(drop = "^inc:glo"), c("(Intercept)", "inc", "glo"))
})


test_that("weighted and cluster-robust standard errors are those of the row", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  long <- .mlogit_fishing_data()
  m <- mlogit::mlogit(mode ~ price | inc * g, data = long, weights = wt)
  # The coefficients of mlogit, in its order: by position.
  terms <- c(
    paste0("(Intercept):", c("boat", "charter", "pier")),
    "price",
    paste0(
      rep(c("inc:", "glo:", "inc:glo:"), each = 3L),
      c("boat", "charter", "pier")
    )
  )
  by_position <- function(V) stats::setNames(sqrt(diag(V)), terms)
  estimate <- stats::setNames(stats::coef(m), terms)
  .expect_mlogit_rows(m, estimate, by_position(stats::vcov(m)))

  cl <- rep_len(1:200, nrow(m$probabilities))
  lg <- as.data.frame(as_regression_frame(m, vcov = "CR1", cluster = cl)$coefs)
  se <- by_position(sandwich::vcovCL(m, cluster = cl))
  expect_setequal(lg$term, terms)
  expect_equal(lg$std_error, unname(se[lg$term]), tolerance = 1e-8)
})


test_that("the parameters after the covariates belong to no alternative", {
  skip_on_cran()
  long <- .mlogit_fishing_data()
  # A nest named as an alternative.
  m <- mlogit::mlogit(
    mode ~ price + catch | 1,
    data = long,
    nests = list(boat = c("boat", "charter"), shore = c("beach", "pier"))
  )
  fr <- as_regression_frame(m)
  expect_false(any(grepl("iv:", fr$coefs$term, fixed = TRUE)))
  iv <- fr$info$extras$error_terms
  expect_identical(iv$label, c("iv:boat", "iv:shore"))
  expect_identical(iv$parent_var, rep("Error terms", 2L))
  expect_identical(iv$outcome_level, rep(NA_character_, 2L))

  # The standard deviation of the coefficient of an alternative keeps the
  # name mlogit gives it. A fit by simulation has no Hessian.
  m <- mlogit::mlogit(
    mode ~ price | inc,
    data = long,
    rpar = c("inc:boat" = "n"),
    R = 5
  )
  expect_null(m$hessian)
  fr <- as_regression_frame(m)
  spread <- fr$info$extras$error_terms
  expect_identical(spread$label, "sd.inc:boat")
  expect_identical(spread$parent_var, "Random coefficients")
  expect_identical(spread$outcome_level, NA_character_)
  expect_equal(
    c(fr$coefs$std_error, spread$std_error),
    unname(sqrt(diag(stats::vcov(m)))[c(fr$coefs$term, spread$label)]),
    tolerance = 1e-10
  )
})


test_that("a fit under other contrasts keeps its names or is refused", {
  skip_on_cran()
  long <- .mlogit_fishing_data()
  withr::with_options(list(contrasts = c("contr.sum", "contr.poly")), {
    main <- mlogit::mlogit(mode ~ price | inc + g, data = long)
    crossed <- mlogit::mlogit(mode ~ price | inc * g, data = long)
    expect_no_error(.mlogit_long(crossed))
  })
  lg <- .mlogit_long(main)
  expect_setequal(lg$term, names(stats::coef(main)))
  expect_identical(lg$outcome_level[lg$term == "g1:pier"], "pier")
  expect_error(
    table_regression(crossed),
    "Several coefficients of this `mlogit` fit have the same name",
    class = "spicy_unsupported"
  )
})
