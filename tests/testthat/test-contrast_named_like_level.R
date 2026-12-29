# A coefficient row takes the identity of a level only when the coding of the
# factor says that it compares this level with one reference. The columns of a
# sum or Helmert coding, named 1, 2, ... as the levels of a factor coded 0, 1,
# 2, are contrasts on rows of their own.

cn_data <- function(n = 150) {
  withr::local_seed(23)
  d <- data.frame(
    k = rep(0:2, length.out = n),
    age = stats::runif(n, 20, 80),
    id = factor(rep(1:10, each = n / 10))
  )
  eta <- c(0, 0.8, 1.5)[d$k + 1] + d$age / 60
  d$g <- factor(d$k)
  d$y <- eta + stats::rnorm(n) + seq(-1, 1, length.out = 10)[d$id]
  d$b <- stats::rbinom(n, 1, stats::plogis(eta - 1.5))
  d$cnt <- stats::rpois(n, exp(eta / 2)) * stats::rbinom(n, 1, 0.7)
  d$o <- factor(findInterval(d$y, c(1, 2.5)), ordered = TRUE)
  d$time <- stats::rexp(n, exp(eta - 1))
  d$ev <- stats::rbinom(n, 1, 0.8)
  d
}

# The rows of `g`.
cn_rows <- function(fit, columns = "b", ...) {
  x <- as.data.frame(table_regression(
    fit,
    show_columns = columns,
    output = "long",
    ...
  ))
  x <- x[x$factor_term %in% c("g", "`my g`"), ]
  x$role <- ifelse(x$is_reference, "reference", "estimate")
  x
}

# The labels of the rows of the body under the header of `g`.
cn_labels <- function(fit, columns = c("b", "ame"), ...) {
  b <- as_structured(table_regression(fit, show_columns = columns, ...))$body
  b$.level[b$.variable %in% "g" & !is.na(b$.level)]
}

test_that("a sum-coded factor 0, 1, 2 has its contrasts and its levels apart", {
  skip_on_cran()
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  d <- cn_data()
  fits <- list(
    stats::lm(y ~ g + age, d),
    stats::glm(b ~ g + age, stats::binomial, d),
    survival::coxph(survival::Surv(time, ev) ~ g + age, d)
  )
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits <- c(fits, lme4::lmer(y ~ g + age + (1 | id), d))
  }
  for (fit in fits) {
    expect_no_warning(got <- cn_rows(fit), class = "spicy_caveat")
    b <- if (isS4(fit)) lme4::fixef(fit) else stats::coef(fit)
    expect_equal(got$estimate, unname(b[c("g1", "g2")]))
    expect_equal(got$factor_level, c("g1", "g2"))
    expect_equal(got$role, c("estimate", "estimate"))
  }
  skip_if_not_installed("marginaleffects")
  level <- stats::coef(stats::lm(y ~ 0 + g + age, d))[1:3]
  got <- cn_rows(fits[[1]], c("b", "ame"))
  ame <- got[got$estimate_type == "ame", ]
  expect_equal(ame$factor_level, c("0", "1", "2"))
  expect_equal(ame$role, c("reference", "estimate", "estimate"))
  expect_equal(ame$estimate, unname(c(NA, level[2:3] - level[1])))
  labels <- c("0", "g1", "g2", "1", "2")
  expect_equal(cn_labels(fits[[1]]), labels)
  expect_equal(
    cn_labels(fits[[3]], c("b", "rmst"), tau = 1, boot_n = 2),
    labels
  )
  # `keep` and the user's labels go by the name of the coefficient.
  kept <- cn_rows(fits[[1]], keep = "^g1$")
  expect_equal(kept$estimate, unname(stats::coef(fits[[1]])["g1"]))
  body <- as_structured(table_regression(
    fits[[1]],
    show_columns = c("b", "ame"),
    labels = c(g1 = "First contrast")
  ))$body
  expect_equal(
    trimws(body$Variable[body$.variable %in% "g"])[-1L],
    c("0 (ref.)", "First contrast", "g2", "1", "2")
  )
})

test_that("a coding is read off what its coefficients measure", {
  skip_on_cran()
  d <- cn_data()
  d[["my g"]] <- d$g
  coded <- function(m, names = colnames(m)) {
    dimnames(m) <- list(levels(d$g), names)
    m
  }
  # The levels against the first one, whatever the intercept.
  simple <- coded(stats::contr.treatment(3) - 1 / 3, c("1", "2"))
  got <- cn_rows(stats::lm(y ~ g + age, d, contrasts = list(g = simple)))
  expect_equal(got$role, c("reference", "estimate", "estimate"))
  expect_equal(got$factor_level, c("0", "1", "2"))
  # Contrasts: Helmert, a matrix of the user, a spaced name.
  own <- coded(cbind(c(-1, 0.5, 0.5), c(0, -1, 1)), c("1", "2"))
  for (m in list(stats::contr.helmert(3), own, "contr.sum")) {
    got <- cn_rows(stats::lm(y ~ `my g` + age, d, contrasts = list(`my g` = m)))
    expect_equal(got$factor_level, c("`my g`1", "`my g`2"))
    expect_equal(got$role, c("estimate", "estimate"))
  }
  # Without an intercept each level has its own mean.
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  got <- cn_rows(stats::lm(y ~ 0 + g + age, d))
  expect_equal(got$factor_level, c("0", "1", "2"))
  # A matrix without an inverse codes no level.
  expect_null(.coding_levels(matrix(1, 3, 2)))
})

test_that("the AME take the reference of the coding, in every class", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  fits <- list(
    stats = function(d) stats::lm(y ~ g * age, d),
    stats = function(d) stats::glm(b ~ g + age, stats::binomial, d),
    MASS = function(d) MASS::polr(o ~ g + age, d, Hess = TRUE),
    ordinal = function(d) ordinal::clm(o ~ g + age, data = d),
    nnet = function(d) nnet::multinom(o ~ g + age, d, trace = FALSE),
    lme4 = function(d) lme4::lmer(y ~ g + age + (1 | id), d),
    glmmTMB = function(d) glmmTMB::glmmTMB(cnt ~ g + age, d, stats::poisson),
    nlme = function(d) nlme::gls(y ~ g + age, d),
    nlme = function(d) nlme::lme(y ~ g + age, random = ~ 1 | id, data = d),
    pscl = function(d) pscl::zeroinfl(cnt ~ g + age | g, d),
    # gam() does not keep the environment of its formula.
    mgcv = function(d) {
      marginaleffects::set_modeldata(mgcv::gam(y ~ g + s(age), data = d), d)
    },
    VGAM = function(d) VGAM::vglm(cnt ~ g + age, VGAM::poissonff, d),
    survival = function(d) {
      survival::survreg(survival::Surv(time, ev) ~ g + age, d)
    },
    survey = function(d) {
      survey::svyglm(y ~ g + age, survey::svydesign(~1, weights = ~1, data = d))
    }
  )
  ame <- function(fit) {
    x <- cn_rows(fit, c("b", "ame"))
    x <- x[x$estimate_type == "ame" & !is.na(x$estimate), ]
    level <- sub("^.*: ", "", x$factor_level)
    x[order(paste(x$outcome_level, level)), ]
  }
  seen <- 0L
  for (coding in list(
    list(stats::contr.treatment(3, base = 2), "1"),
    list(stats::contr.SAS(levels(d$g)), "2"),
    list(stats::contr.sum(3), "0")
  )) {
    coded <- twin <- d
    stats::contrasts(coded$g) <- coding[[1]]
    twin$g <- stats::relevel(twin$g, coding[[2]])
    for (i in seq_along(fits)) {
      if (!requireNamespace(names(fits)[i], quietly = TRUE)) {
        next
      }
      info <- paste(names(fits)[i], i, coding[[2]])
      expect_no_warning(
        fit <- fits[[i]](coded),
        message = "contrasts dropped"
      )
      expect_no_warning(got <- ame(fit), message = "contrasts dropped")
      want <- ame(fits[[i]](twin))
      expect_gte(nrow(want), 2L)
      expect_equal(got$factor_level, want$factor_level, info = info)
      expect_equal(got$estimate, want$estimate, tolerance = 1e-3, info = info)
      expect_equal(got$std.error, want$std.error, tolerance = 1e-3, info = info)
      seen <- seen + 1L
    }
  }
  expect_gte(seen, 6L)
  # The cluster-robust route of lm.
  skip_if_not_installed("clubSandwich")
  coded <- twin <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  twin$g <- stats::relevel(twin$g, "1")
  cr <- function(d, f = y ~ g + age) {
    x <- cn_rows(stats::lm(f, d), c("b", "ame"), vcov = "CR2", cluster = ~id)
    x[x$estimate_type == "ame" & !is.na(x$estimate), ]
  }
  expect_equal(cr(coded)$factor_level, c("0", "2"))
  expect_equal(cr(coded)$estimate, cr(twin)$estimate)
  expect_equal(cr(coded)$std.error, cr(twin)$std.error)
})

test_that("the AME of contrasts have a reference row in every class", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$g <- factor(c("low", "mid", "high")[d$k + 1], c("low", "mid", "high"))
  d$t <- factor(rep(1:15, 10))
  fits <- list(
    stats = function(d) stats::lm(y ~ g + age, d),
    stats = function(d) stats::glm(b ~ g + age, stats::binomial, d),
    lme4 = function(d) lme4::lmer(y ~ g + age + (1 | id), d),
    glmmTMB = function(d) glmmTMB::glmmTMB(cnt ~ g + age, d, stats::poisson),
    mmrm = function(d) mmrm::mmrm(y ~ g + age + ar1(t | id), d),
    mgcv = function(d) {
      marginaleffects::set_modeldata(mgcv::gam(y ~ g + age, data = d), d)
    }
  )
  summed <- ordered <- d
  stats::contrasts(summed$g) <- stats::contr.sum(3)
  ordered$g <- factor(d$g, ordered = TRUE)
  for (i in seq_along(fits)) {
    if (!requireNamespace(names(fits)[i], quietly = TRUE)) {
      next
    }
    for (coded in list(summed, ordered)) {
      s <- as_structured(table_regression(
        fits[[i]](coded),
        show_columns = c("b", "ame")
      ))
      level <- s$body$.level
      token <- vapply(s$col_meta, function(m) m$token %||% "", "")
      status <- function(token_of) {
        .struct_cell_status(s, names(token)[token %in% token_of])
      }
      info <- names(fits)[i]
      expect_equal(
        level[which(
          s$body$.variable %in% "g" & status("ame") %in% "reference"
        )],
        "low",
        info = info
      )
      expect_false("reference" %in% status("b"), info = info)
      expect_equal(sum(level %in% c("low", "mid", "high")), 3L, info = info)
    }
  }
})

test_that("data found with their levels in another order keep the reference", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  other <- d
  other$g <- stats::relevel(d$g, "1")
  fit <- stats::glm(b ~ g + age, stats::binomial, other)
  # Where the AME read the data, the levels are those before relevel().
  expect_length(.terms_on_own_levels(fit, other), 0L)
  own <- .terms_on_own_levels(fit, d)
  expect_equal(names(own), "g")
  expect_equal(levels(own$g$values), c("1", "0", "2"))
  # Levels under other names are not those of the fit.
  levels(d$g) <- c("x", "y", "z")
  expect_length(.terms_on_own_levels(fit, d), 0L)
})

test_that("the AME of a recoded factor have a block and a reference", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$g <- factor(c("a", "b", "c")[d$k + 1])
  d$h <- factor(rep_len(c("u", "v"), nrow(d)))
  two <- function(g) factor(ifelse(g == "a", "a", "bc"))
  blocks <- function(fit, columns = c("b", "ame"), ...) {
    s <- as_structured(table_regression(fit, show_columns = columns, ...))
    token <- vapply(s$col_meta, function(m) m$token %||% "", "")
    marked <- function(token_of) {
      col <- names(token)[token %in% token_of][1L]
      .struct_cell_status(s, col) %in% "reference"
    }
    b <- s$body
    rows <- function(on) paste(b$.variable, b$.level)[on]
    list(
      g = b$.level[b$.variable %in% "g" & !is.na(b$.level)],
      b = rows(marked("b")),
      other = rows(marked(columns[2L]))
    )
  }
  fits <- list(
    list(lm(y ~ age + two(g), d)),
    list(glm(b ~ age + two(g), binomial, d))
  )
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    fits <- c(
      fits,
      list(list(lm(y ~ age + two(g), d), vcov = "CR2", cluster = ~id))
    )
  }
  if (requireNamespace("MASS", quietly = TRUE)) {
    fits <- c(fits, list(list(MASS::polr(o ~ age + two(g), d, Hess = TRUE))))
  }
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits <- c(fits, list(list(lme4::lmer(y ~ age + two(g) + (1 | id), d))))
  }
  estimand <- list(
    survival::coxph(survival::Surv(time, ev) ~ age + two(g), d),
    columns = c("b", "rmst"),
    tau = 1,
    boot_n = 4
  )
  for (args in c(fits, list(estimand))) {
    got <- do.call(blocks, args)
    info <- class(args[[1L]])[1L]
    expect_equal(got$g, c("a", "b", "c"), info = info)
    expect_equal(got$b, "two(g) a", info = info)
    expect_equal(got$other, "g a", info = info)
  }
  got <- blocks(lm(y ~ interaction(g, h), d))
  expect_equal(got$other, c("g a", "h u"))
  # The first level without rows is not the reference.
  d$g <- factor(d$g, c("none", "a", "b", "c"))
  expect_equal(blocks(lm(y ~ two(g), d))$other, "g a")
})

test_that("the survival differences take the reference of the coding", {
  skip_on_cran()
  Surv <- survival::Surv
  d <- cn_data()
  coded <- twin <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  twin$g <- stats::relevel(twin$g, "1")
  fits <- list(
    survival = function(d) survival::coxph(Surv(time, ev) ~ g + age, d),
    survival = function(d) survival::survreg(Surv(time, ev) ~ g + age, d),
    flexsurv = function(d) {
      flexsurv::flexsurvreg(Surv(time, ev) ~ g + age, data = d, dist = "exp")
    }
  )
  for (i in seq_along(fits)) {
    if (!requireNamespace(names(fits)[i], quietly = TRUE)) {
      next
    }
    rows <- function(d) {
      withr::local_seed(4)
      x <- cn_rows(
        fits[[i]](d),
        c("b", "rmst", "risk_diff"),
        tau = 1,
        at_time = 1,
        boot_n = 4
      )
      expect_equal(unique(x$factor_level[x$is_reference]), "1")
      x[x$estimate_type != "B" & !is.na(x$estimate), ]
    }
    got <- rows(coded)
    want <- rows(twin)
    expect_equal(nrow(want), 4L)
    expect_equal(got$factor_level, want$factor_level)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-5)
    expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
  }
})

test_that("a prediction that codes a factor as the data do keeps the fit", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  d$t <- rep(1:15, 10)
  d$time <- NULL
  first <- d$g
  coded <- first
  stats::contrasts(coded) <- stats::contr.sum(3)
  fits <- list(
    plm = function(f, d) {
      plm::plm(f("y"), d, model = "pooling", index = c("id", "t"))
    },
    logistf = function(f, d) logistf::logistf(f("b"), d)
  )
  bare <- function(y) stats::reformulate(c("g", "age"), y, env = parent.frame())
  said <- function(y) {
    stats::reformulate(c("C(g, contr.sum)", "age"), y, env = parent.frame())
  }
  ame <- function(fit) {
    x <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    ))
    x$estimate[x$estimate_type == "ame" & !is.na(x$estimate)]
  }
  for (pkg in names(fits)) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      next
    }
    d$g <- first
    want <- ame(fits[[pkg]](bare, d))
    expect_length(want, 3L)
    d$g <- coded
    fit <- fits[[pkg]](bare, d)
    environment(fit$formula) <- environment()
    expect_equal(ame(fit), want, tolerance = 1e-5)
    # The contrasts taken off the data since: a plm predicts with those of
    # its model frame, a logistf no longer finds its fitted values.
    d$g <- first
    if (pkg == "plm") {
      expect_equal(ame(fit), want, tolerance = 1e-5)
    } else {
      expect_warning(
        none <- ame(fit),
        "no longer match",
        class = "spicy_fallback"
      )
      expect_length(none, 0L)
    }
    expect_equal(ame(fits[[pkg]](said, d)), want, tolerance = 1e-5)
  }
})

test_that("the rows of an interaction and of a component follow the coding", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  level_rows <- function(fit, ...) {
    b <- as_structured(table_regression(
      fit,
      show_columns = c("b", "ame"),
      ...
    ))$body
    b$Variable
  }
  base2 <- list(g = stats::contr.treatment(3, base = 2))
  got <- level_rows(stats::lm(y ~ g * age, d, contrasts = base2))
  expect_equal(sum(grepl("0", got, fixed = TRUE)), 2L)
  expect_equal(anyDuplicated(grep("^ *[012]", got, value = TRUE)), 0L)
  sum_fit <- stats::lm(y ~ g * age, d, contrasts = list(g = "contr.sum"))
  got <- trimws(level_rows(sum_fit))
  expect_true(all(c("g1", "g2", "1", "2") %in% got))
  # Two codings side by side: one row per level, one per contrast.
  got <- cn_labels(list(
    sum_fit,
    stats::lm(y ~ g * age, d, contrasts = base2),
    stats::lm(y ~ g * age, d)
  ))
  expect_setequal(got, c("0", "g1", "g2", "1", "2"))
  expect_equal(anyDuplicated(got), 0L)
  # Flat, a level is told from the contrast of its name.
  got <- trimws(level_rows(
    stats::lm(y ~ g, d, contrasts = list(g = "contr.sum")),
    factor_layout = "flat"
  ))
  expect_equal(anyDuplicated(got), 0L)
  skip_if_not_installed("pscl")
  zero <- function(m) {
    stats::contrasts(d$g) <- m
    fit <- pscl::zeroinfl(cnt ~ g + age | g, d)
    x <- as.data.frame(table_regression(fit, output = "long"))
    x <- x[grepl("^Zero-inflation::g", x$term), ]
    list(x = x, coef = stats::coef(fit, "zero"))
  }
  got <- zero(stats::contr.treatment(3, base = 2))
  expect_equal(got$x$factor_level[!got$x$is_reference], c("g: 0", "g: 2"))
  expect_equal(got$x$factor_level[got$x$is_reference], "g: 1")
  expect_equal(
    got$x$estimate[!got$x$is_reference],
    unname(got$coef[c("g1", "g3")])
  )
  got <- zero(stats::contr.sum(3))
  expect_false(any(got$x$is_reference))
  expect_equal(got$x$factor_level, c("g: g1", "g: g2"))
  # An interaction of the component, by the levels its rows measure.
  stats::contrasts(d$g) <- stats::contr.treatment(3, base = 2)
  fit <- pscl::zeroinfl(cnt ~ g + age | g * age, d)
  x <- as.data.frame(table_regression(fit, output = "long"))
  x <- x[grepl("^Zero-inflation::.*:", x$term), ]
  expect_equal(x$factor_level, c("g0:age", "g2:age"))
})

test_that("the rows of a sum-coded rms fit are those of its lm or glm", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  ols <- rms::ols(y ~ g + age, d, x = TRUE, y = TRUE)
  lrm <- rms::lrm(b ~ g + age, d, x = TRUE, y = TRUE)
  Glm <- rms::Glm(b ~ g + offset(age / 90), family = stats::binomial, data = d)
  catg <- rms::catg
  ols_k <- rms::ols(y ~ catg(k) + age, d)
  twin_lm <- stats::lm(y ~ g + age, d)
  twin_glm <- stats::glm(b ~ g + age, stats::binomial, d)
  twin_Glm <- stats::glm(b ~ g + offset(age / 90), stats::binomial, d)
  # The coding is that of the fit, not of the option in force.
  withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
  for (p in list(
    list(ols, twin_lm),
    list(lrm, twin_glm),
    list(Glm, twin_Glm)
  )) {
    got <- cn_rows(p[[1]])
    want <- cn_rows(p[[2]])
    expect_equal(got$term, c("g1", "g2"))
    expect_equal(got$factor_level, want$factor_level)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-4)
  }
  expect_no_match(
    paste(capture.output(table_regression(ols_k)), collapse = " "),
    "(ref.)",
    fixed = TRUE
  )
  # predict() of ols and lrm go by another coding; a Glm is its glm.
  for (fit in list(ols, lrm)) {
    expect_warning(
      got <- cn_rows(fit, c("b", "ame")),
      "its `predict()` codes `g` by `contr.treatment`",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_false(any(got$estimate_type == "ame" & !is.na(got$estimate)))
  }
  ame <- function(fit) {
    x <- cn_rows(fit, c("b", "ame"))
    x$estimate[x$estimate_type == "ame" & !is.na(x$estimate)]
  }
  expect_length(ame(Glm), 2L)
  expect_equal(ame(Glm), ame(twin_Glm), tolerance = 1e-5)
  # Under the default coding, and without the data of the fit.
  fit <- rms::ols(y ~ g + age, d)
  got <- cn_rows(fit)
  expect_equal(got$role, c("reference", "estimate", "estimate"))
  # Data changed since: no design gives the fitted values back.
  d$l <- factor(letters[d$k + 1])
  fit_l <- rms::ols(y ~ l + age, d)
  d$age <- rev(d$age)
  expect_null(.rms_contrast_specs(fit_l))
  d <- d[1:20, ]
  expect_null(.rms_contrast_specs(fit))
  # The design a fit keeps still tells its coding.
  expect_equal(.rms_contrast_specs(ols)$g, "contr.sum")
  expect_equal(cn_rows(ols)$factor_level, c("g1", "g2"))
  ols$x[1, 1] <- 7
  expect_null(.rms_contrast_specs(ols))
})

test_that("a sum-coded cph has the survival differences of its coxph", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- cn_data()
  Surv <- survival::Surv
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  cph <- rms::cph(Surv(time, ev) ~ g + age, d, x = TRUE, y = TRUE, eps = 1e-8)
  cox <- survival::coxph(Surv(time, ev) ~ g + age, d)
  rows <- function(fit) {
    withr::local_seed(4)
    x <- cn_rows(fit, c("b", "rmst"), tau = 1, boot_n = 4)
    x[x$estimate_type != "B" & !is.na(x$estimate), ]
  }
  for (option in c("contr.sum", "contr.treatment")) {
    withr::local_options(contrasts = c(option, "contr.poly"))
    got <- rows(cph)
    want <- rows(cox)
    expect_equal(want$factor_level, c("1", "2"))
    expect_equal(got$factor_level, want$factor_level)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-5)
    expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
  }
})
