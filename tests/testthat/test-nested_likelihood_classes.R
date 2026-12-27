# `nested = TRUE` on the likelihood classes (n. 239).
#
# Until 0.13 compute_nested_comparisons() routed only coxph and multinom
# to the likelihood-ratio pair path; every other likelihood class fell
# through to the least-squares path, read summary()$r.squared, and died
# with a bare locale-translated base error. These tests pin the routing,
# the statistics against stats::anova() as oracle, and the refusals.

skip_if_no <- function(...) {
  for (p in c(...)) {
    skip_if_not_installed(p)
  }
}

# ---- fixtures -------------------------------------------------------------

lung_nested <- function() {
  d <- survival::lung
  d[!is.na(d$ph.ecog) & !is.na(d$wt.loss), ]
}

survreg_pair <- function() {
  d <- lung_nested()
  list(
    m1 = survival::survreg(survival::Surv(time, status) ~ age, data = d),
    m2 = survival::survreg(
      survival::Surv(time, status) ~ age + ph.ecog,
      data = d
    )
  )
}

polr_pair <- function() {
  d <- MASS::housing
  list(
    m1 = MASS::polr(Sat ~ Infl, data = d, weights = Freq, Hess = TRUE),
    m2 = MASS::polr(Sat ~ Infl + Type, data = d, weights = Freq, Hess = TRUE)
  )
}

gls_ml_pair <- function() {
  d <- nlme::Ovary
  list(
    m1 = nlme::gls(follicles ~ sin(2 * pi * Time), data = d, method = "ML"),
    m2 = nlme::gls(
      follicles ~ sin(2 * pi * Time) + cos(2 * pi * Time),
      data = d,
      method = "ML"
    )
  )
}


# ---- 1. the bare crash is gone -------------------------------------------

# The failure mode n. 239 named: `if (is.finite(r2_c) && r2_c < 1)` where
# summary() has no $r.squared. is.finite(NULL) is logical(0), `&&` on a
# zero-length operand is NA, and `if (NA)` aborts with base R's
# "missing value where TRUE/FALSE needed" -- in whatever language the
# session runs in. No class may reach it any more.
test_that("nested pairs on likelihood classes no longer abort bare", {
  skip_if_no("survival", "MASS", "nlme", "ordinal")
  pairs <- list(
    survreg = survreg_pair(),
    polr = polr_pair(),
    gls = gls_ml_pair(),
    clm = list(
      m1 = ordinal::clm(rating ~ temp, data = ordinal::wine),
      m2 = ordinal::clm(rating ~ temp + contact, data = ordinal::wine)
    )
  )
  for (nm in names(pairs)) {
    out <- expect_no_error(
      compute_nested_comparisons(list(pairs[[nm]]$m1, pairs[[nm]]$m2))
    )
    expect_identical(nrow(out), 1L, info = nm)
    expect_true(is.finite(out$lrt_change[1L]), info = nm)
    expect_true(is.finite(out$p_change[1L]), info = nm)
  }
})


# ---- 2. oracles: the LRT equals stats::anova() ----------------------------

# survreg. anova.survreg reports the LRT in the "Deviance" column with
# "Pr(>Chi)"; the pinned values are the printed anova() table.
test_that("survreg pair: LRT / p match stats::anova() exactly", {
  skip_if_no("survival")
  p <- survreg_pair()
  av <- stats::anova(p$m1, p$m2)
  got <- compute_nested_comparisons(list(p$m1, p$m2))
  expect_identical(got$lrt_change[1L], av[["Deviance"]][2L])
  expect_identical(got$p_change[1L], av[["Pr(>Chi)"]][2L])
  # Oracle pinned against the printed table (df = 1).
  expect_equal(got$lrt_change[1L], 12.3700891143, tolerance = 1e-9)
  expect_equal(got$p_change[1L], 0.000436266783097, tolerance = 1e-9)
  expect_equal(av[["Df"]][2L], 1)
  expect_equal(
    got$p_change[1L],
    stats::pchisq(got$lrt_change[1L], df = 1, lower.tail = FALSE),
    tolerance = 1e-9
  )
  # No least-squares tokens: survreg has no R-squared.
  expect_true(is.na(got$r2_change[1L]))
  expect_true(is.na(got$f_change[1L]))
})

# polr. anova.polr reports "LR stat." + "Pr(Chi)"; the added term is a
# 3-level factor, so df = 3.
test_that("polr pair: LRT / p match stats::anova() exactly", {
  skip_if_no("MASS")
  p <- polr_pair()
  av <- stats::anova(p$m1, p$m2)
  got <- compute_nested_comparisons(list(p$m1, p$m2))
  expect_identical(got$lrt_change[1L], av[["LR stat."]][2L])
  expect_identical(got$p_change[1L], av[["Pr(Chi)"]][2L])
  expect_equal(got$lrt_change[1L], 49.96000679, tolerance = 1e-8)
  expect_equal(got$p_change[1L], 8.1474049729e-11, tolerance = 1e-8)
  expect_equal(av[["   Df"]][2L], 3)
})

# gls fitted by ML. anova.gls reports "L.Ratio" + "p-value".
test_that("gls (ML) pair: LRT / p match stats::anova() exactly", {
  skip_if_no("nlme")
  p <- gls_ml_pair()
  av <- stats::anova(p$m1, p$m2)
  got <- compute_nested_comparisons(list(p$m1, p$m2))
  expect_identical(got$lrt_change[1L], av[["L.Ratio"]][2L])
  expect_identical(got$p_change[1L], av[["p-value"]][2L])
  expect_equal(got$lrt_change[1L], 5.89345119597, tolerance = 1e-9)
  expect_equal(got$p_change[1L], 0.0151972886897, tolerance = 1e-9)
  expect_equal(av[["df"]][2L] - av[["df"]][1L], 1)
})

# clm. anova.clm reports "LR.stat" + "Pr(>Chisq)".
test_that("clm pair: LRT / p match stats::anova() exactly", {
  skip_if_no("ordinal")
  m1 <- ordinal::clm(rating ~ temp, data = ordinal::wine)
  m2 <- ordinal::clm(rating ~ temp + contact, data = ordinal::wine)
  av <- stats::anova(m1, m2)
  got <- compute_nested_comparisons(list(m1, m2))
  expect_identical(got$lrt_change[1L], av[["LR.stat"]][2L])
  expect_identical(got$p_change[1L], av[["Pr(>Chisq)"]][2L])
  expect_equal(got$lrt_change[1L], 11.0430043135, tolerance = 1e-9)
  expect_equal(got$p_change[1L], 0.000890224809486, tolerance = 1e-12)
})


# ---- 3. the logLik fallback for classes with no anova() method -----------

# betareg, pscl and flexsurv ship no two-model anova(); the LRT is
# recomputed from the likelihoods. lmtest::lrtest() is the independent
# implementation of the same quantity.
test_that("classes without an anova() method get the logLik LRT", {
  skip_if_no("betareg", "pscl", "lmtest")
  data("GasolineYield", package = "betareg", envir = environment())
  data("bioChemists", package = "pscl", envir = environment())
  cases <- list(
    betareg = list(
      m1 = betareg::betareg(yield ~ batch, data = GasolineYield),
      m2 = betareg::betareg(yield ~ batch + temp, data = GasolineYield)
    ),
    zeroinfl = list(
      m1 = pscl::zeroinfl(art ~ fem | 1, data = bioChemists),
      m2 = pscl::zeroinfl(art ~ fem + mar | 1, data = bioChemists)
    )
  )
  for (nm in names(cases)) {
    m1 <- cases[[nm]]$m1
    m2 <- cases[[nm]]$m2
    expect_error(stats::anova(m1, m2)) # sanity: no anova method
    got <- compute_nested_comparisons(list(m1, m2))
    oracle <- lmtest::lrtest(m1, m2)
    expect_equal(got$lrt_change[1L], oracle$Chisq[2L], tolerance = 1e-10)
    expect_equal(
      got$p_change[1L],
      oracle[["Pr(>Chisq)"]][2L],
      tolerance = 1e-12
    )
  }
})

test_that("betareg LRT is pinned to a value, not just to the oracle", {
  skip_if_no("betareg")
  data("GasolineYield", package = "betareg", envir = environment())
  m1 <- betareg::betareg(yield ~ batch, data = GasolineYield)
  m2 <- betareg::betareg(yield ~ batch + temp, data = GasolineYield)
  got <- compute_nested_comparisons(list(m1, m2))
  expect_equal(got$lrt_change[1L], 104.984236, tolerance = 1e-7)
  expect_equal(got$p_change[1L], 1.23111e-24, tolerance = 1e-5)
})

# pscl registers no nobs method: `nested = TRUE` used to die inside the
# validator's vapply, before any comparison was computed.
test_that(".spicy_nobs covers zeroinfl / hurdle", {
  skip_if_no("pscl")
  data("bioChemists", package = "pscl", envir = environment())
  z <- pscl::zeroinfl(art ~ fem | 1, data = bioChemists)
  h <- pscl::hurdle(art ~ fem | 1, data = bioChemists)
  expect_error(stats::nobs(z)) # sanity: no method
  expect_identical(.spicy_nobs(z), 915)
  expect_identical(.spicy_nobs(h), 915)
})


# ---- 4. the REML refusal --------------------------------------------------

# Pinheiro & Bates (2000) Section 2.2.5 p. 76 / Section 2.4.2 p. 87: the
# restricted likelihood carries a term that changes with the fixed-effects
# design, so an LRT across different fixed effects is not valid. nlme's own
# anova() warns and prints the statistic anyway; spicy refuses.
test_that("REML gls with different fixed effects is refused, not computed", {
  skip_if_no("nlme")
  d <- nlme::Ovary
  m1 <- nlme::gls(follicles ~ sin(2 * pi * Time), data = d)
  m2 <- nlme::gls(follicles ~ sin(2 * pi * Time) + cos(2 * pi * Time), data = d)
  expect_identical(m1$method, "REML")
  expect_error(
    compute_nested_comparisons(list(m1, m2)),
    class = "spicy_invalid_input"
  )
  expect_error(
    compute_nested_comparisons(list(m1, m2)),
    "REML fits whose fixed effects differ"
  )
})

test_that("REML lme with different fixed effects is refused too", {
  skip_if_no("nlme")
  d <- nlme::Orthodont
  m1 <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = d)
  m2 <- nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = d)
  expect_identical(m1$method, "REML")
  expect_error(
    compute_nested_comparisons(list(m1, m2)),
    class = "spicy_invalid_input"
  )
})

# The guard is about the FIXED effects only: a REML pair that differs in
# the random structure is exactly the comparison REML is valid for
# (Pinheiro & Bates Section 2.4.1, p. 83).
test_that("REML lme differing only in the random structure still compares", {
  skip_if_no("nlme")
  d <- nlme::Orthodont
  m1 <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = d)
  m2 <- nlme::lme(distance ~ age, random = ~ age | Subject, data = d)
  got <- expect_no_error(compute_nested_comparisons(list(m1, m2)))
  expect_true(is.finite(got$lrt_change[1L]))
  av <- suppressWarnings(stats::anova(m1, m2))
  expect_equal(got$lrt_change[1L], av[["L.Ratio"]][2L], tolerance = 1e-10)
})

# ML fits are never touched by the guard.
test_that("gls fitted by ML is compared, not refused", {
  skip_if_no("nlme")
  p <- gls_ml_pair()
  expect_no_error(compute_nested_comparisons(list(p$m1, p$m2)))
})

# The same guard, the other engine (register n. 244(b)). glmmTMB(REML =
# TRUE) refuses this comparison in its own words; the mixed pair path
# used to wrap that abort in tryCatch and en-dash the change column.
tmb_reml_pair <- function() {
  skip_if_no("glmmTMB", "lme4")
  d <- lme4::sleepstudy
  list(
    m1 = glmmTMB::glmmTMB(
      Reaction ~ Days + (1 | Subject),
      data = d,
      REML = TRUE
    ),
    m2 = glmmTMB::glmmTMB(
      Reaction ~ Days + I(Days^2) + (1 | Subject),
      data = d,
      REML = TRUE
    ),
    m3 = glmmTMB::glmmTMB(
      Reaction ~ Days + (Days | Subject),
      data = d,
      REML = TRUE
    )
  )
}

test_that("REML glmmTMB with different fixed effects is refused", {
  p <- tmb_reml_pair()
  expect_true(is_reml_glmmTMB_fit(p$m1))
  # The engine's own verdict, which the tryCatch used to swallow.
  expect_error(suppressMessages(stats::anova(p$m1, p$m2)))
  err <- expect_error(
    compute_nested_comparisons(list(p$m1, p$m2)),
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err),
    "REML fits whose fixed effects differ",
    fixed = TRUE
  )
  # The remedy is glmmTMB's own switch, not nlme's.
  expect_match(conditionMessage(err), "REML = FALSE", fixed = TRUE)
  expect_false(grepl("method = \"ML\"", conditionMessage(err), fixed = TRUE))
})

test_that("REML glmmTMB differing only in the random structure compares", {
  p <- tmb_reml_pair()
  got <- expect_no_error(compute_nested_comparisons(list(p$m1, p$m3)))
  expect_true(is.finite(got$lrt_change[1L]))
  av <- suppressWarnings(suppressMessages(stats::anova(p$m1, p$m3)))
  expect_equal(got$lrt_change[1L], av[["Chisq"]][2L], tolerance = 1e-10)
})

test_that("glmmTMB fitted by ML is never touched by the guard", {
  skip_if_no("glmmTMB", "lme4")
  d <- lme4::sleepstudy
  m1 <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = d)
  m2 <- glmmTMB::glmmTMB(
    Reaction ~ Days + I(Days^2) + (1 | Subject),
    data = d
  )
  expect_false(is_reml_glmmTMB_fit(m1))
  got <- expect_no_error(compute_nested_comparisons(list(m1, m2)))
  expect_true(is.finite(got$lrt_change[1L]))
})

# The fixed-effects signature reads through the random-effects bars for
# glmmTMB and leaves every other class on stats::formula().
test_that("nested_fixed_formula strips the bars for glmmTMB only", {
  skip_if_no("glmmTMB", "lme4")
  d <- lme4::sleepstudy
  m <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = d)
  expect_identical(
    deparse1(nested_fixed_formula(m)),
    "Reaction ~ Days"
  )
  expect_identical(fixed_terms_key(m), "Days&(Intercept)")
  lm_fit <- lm(mpg ~ wt, data = mtcars)
  expect_identical(
    deparse1(nested_fixed_formula(lm_fit)),
    deparse1(stats::formula(lm_fit))
  )
})


# ---- 5. least-squares families keep the F path ---------------------------

# MASS::rlm keeps summary()$r.squared at logical NA and leaves
# adj.r.squared out of the summary entirely (length 0); its anova() table
# deliberately leaves F and Pr(>F) empty, an M-estimator having no F
# test. The zero-length adj.r.squared used to abort the one-row
# data.frame with "arguments imply differing number of rows: 1, 0".
test_that("rlm pair: least-squares path, undefined stats NA not fatal", {
  skip_if_no("MASS")
  m1 <- MASS::rlm(mpg ~ wt, data = mtcars)
  m2 <- MASS::rlm(mpg ~ wt + hp, data = mtcars)
  expect_identical(length(summary(m2)$adj.r.squared), 0L) # sanity: the trap
  got <- expect_no_error(compute_nested_comparisons(list(m1, m2)))
  expect_true(is.na(got$r2_change[1L]))
  expect_true(is.na(got$adj_r2_change[1L]))
  expect_true(is.na(got$f_change[1L]))
  expect_true(is.na(got$p_change[1L]))
  # AIC / BIC / deviance stay defined and are unchanged by the reroute.
  expect_true(is.finite(got$aic_change[1L]))
  expect_equal(got$deviance_change[1L], 81.96091, tolerance = 1e-5)
  expect_identical(
    default_nested_tokens(list(m1, m2)),
    c("r2_change", "f_change", "p_change")
  )
})

# ...and the PUBLIC path never gets there: an rlm hierarchy has no
# nested comparison of any kind, so the request is refused rather than
# rendered as a table with the change rows silently missing (register
# n. 244(c)).
test_that("rlm declares no nested test and `nested = TRUE` is refused", {
  skip_if_no("MASS")
  m1 <- MASS::rlm(mpg ~ wt, data = mtcars)
  m2 <- MASS::rlm(mpg ~ wt + hp, data = mtcars)
  fr <- as_regression_frame(m1)
  expect_false(fr$info$supports$nested_lrt)
  err <- expect_error(
    table_regression(list(m1, m2), nested = TRUE),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "`rlm`", fixed = TRUE)
  expect_match(conditionMessage(err), "M-estimation", fixed = TRUE)
  # No internal object name leaks into the sentence.
  expect_false(grepl("fit_curr|fit_prev", conditionMessage(err)))
})

test_that("an explicit change token on an rlm pair names the token", {
  skip_if_no("MASS")
  m1 <- MASS::rlm(mpg ~ wt, data = mtcars)
  m2 <- MASS::rlm(mpg ~ wt + hp, data = mtcars)
  for (tok in c("lrt_change", "aic_change", "r2_change", "p_change")) {
    err <- expect_error(
      table_regression(
        list(m1, m2),
        show_fit_stats = c("nobs", tok)
      ),
      class = "spicy_invalid_input"
    )
    expect_match(conditionMessage(err), tok, fixed = TRUE, info = tok)
  }
  # The arm is not conditioned on `nested`, so it fires on a single fit
  # and on a `nested = FALSE` pair alike -- and the remedy has to be
  # something those callers have not already done. "Drop the token" is,
  # and it is the one the homologous glm arm offers.
  err <- expect_error(
    table_regression(
      list(m1, m2),
      nested = FALSE,
      show_fit_stats = c("nobs", "aic_change")
    ),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "Drop the token", fixed = TRUE)
  expect_false(grepl("with `nested = FALSE`", conditionMessage(err)))
  err1 <- expect_error(
    table_regression(m1, show_fit_stats = c("nobs", "aic_change")),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err1), "Drop the token", fixed = TRUE)
})

test_that("the rlm change refusal leaves the plain rlm table alone", {
  skip_if_no("MASS")
  m1 <- MASS::rlm(mpg ~ wt, data = mtcars)
  m2 <- MASS::rlm(mpg ~ wt + hp, data = mtcars)
  expect_no_error(table_regression(list(m1, m2), output = "data.frame"))
  # A MIXED hierarchy is not claimed by the all-rlm arm; the capability
  # guard refuses it, naming the incapable class.
  lm1 <- lm(mpg ~ wt, data = mtcars)
  err <- expect_error(
    table_regression(list(lm1, m2), nested = TRUE),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "`rlm`", fixed = TRUE)
})

# nls is least squares without the lm class; its nested test is the
# extra-sum-of-squares F that anova.nls reports (Bates & Watts 1988).
test_that("nls pair rides the F path with no R-squared", {
  set.seed(11)
  d <- data.frame(x = 1:20)
  d$y <- 3 * exp(0.1 * d$x) + stats::rnorm(20, sd = 0.5)
  m1 <- stats::nls(y ~ a * exp(b * x), data = d, start = list(a = 3, b = 0.1))
  m2 <- stats::nls(
    y ~ a * exp(b * x) + cc,
    data = d,
    start = list(a = 3, b = 0.1, cc = 0)
  )
  got <- expect_no_error(compute_nested_comparisons(list(m1, m2)))
  av <- stats::anova(m1, m2)
  expect_identical(got$f_change[1L], av[["F value"]][2L])
  expect_identical(got$p_change[1L], av[["Pr(>F)"]][2L])
  expect_true(is.na(got$r2_change[1L]))
  expect_identical(
    default_nested_tokens(list(m1, m2)),
    c("r2_change", "f_change", "p_change")
  )
})


# ---- 6. class-aware default tokens ---------------------------------------

test_that("likelihood classes default to the LRT tokens", {
  skip_if_no("survival", "MASS", "nlme")
  p <- survreg_pair()
  expect_identical(
    default_nested_tokens(list(p$m1, p$m2)),
    c("lrt_change", "p_change")
  )
  q <- polr_pair()
  expect_identical(
    default_nested_tokens(list(q$m1, q$m2)),
    c("lrt_change", "p_change")
  )
  g <- gls_ml_pair()
  expect_identical(
    default_nested_tokens(list(g$m1, g$m2)),
    c("lrt_change", "p_change")
  )
})

test_that("rq keeps the Wald-F tokens despite logLik.rq existing", {
  skip_if_no("quantreg")
  m1 <- quantreg::rq(mpg ~ wt, data = mtcars, tau = 0.5)
  m2 <- quantreg::rq(mpg ~ wt + hp, data = mtcars, tau = 0.5)
  expect_identical(
    default_nested_tokens(list(m1, m2)),
    c("f_change", "p_change")
  )
})


# ---- 7. end-to-end rendering: NA change stats are dashes, not errors -----

test_that("a nested survreg table renders LRT rows and no R2 dashes", {
  skip_if_no("survival")
  p <- survreg_pair()
  out <- paste(
    capture.output(print(
      table_regression(
        list(p$m1, p$m2),
        nested = TRUE,
        show_columns = c("b", "p")
      )
    )),
    collapse = "\n"
  )
  expect_match(out, "Δχ²", fixed = TRUE)
  expect_match(out, "p (change)", fixed = TRUE)
  expect_false(grepl("ΔR²", out, fixed = TRUE))
})

# Asking explicitly for a variance-explained token on a likelihood fit is
# refused, in the same words and for the same reason glm has always been
# refused. It used to be accepted and then silently ignored: the change
# is NA for every model, and the renderer drops a fit-stat row that is
# empty across the whole table rather than printing an all-dash one --
# so the row the user asked for simply was not there, with nothing said.
# (A row NA for SOME models still renders with en-dashes; the lm control
# below is that case, and is unaffected.)
test_that("explicit R2-change tokens on a likelihood fit are refused", {
  skip_if_no("survival")
  p <- survreg_pair()
  err <- tryCatch(
    table_regression(
      list(p$m1, p$m2),
      nested = TRUE,
      show_columns = c("b", "p"),
      show_fit_stats = c("r2_change", "lrt_change", "p_change")
    ),
    error = identity
  )
  expect_s3_class(err, "spicy_invalid_input")
  msg <- paste(conditionMessage(err), collapse = " ")
  expect_match(msg, "\"r2_change\"", fixed = TRUE)
  expect_match(msg, "survreg", fixed = TRUE)
  # The token that IS defined is not swept up with it, and is named.
  expect_false(grepl("lrt_change\" in", msg, fixed = TRUE))
  expect_match(msg, "lrt_change", fixed = TRUE)

  # The default hierarchy is untouched: it never asks for the token.
  out <- paste(
    capture.output(print(
      table_regression(
        list(p$m1, p$m2),
        nested = TRUE,
        show_columns = c("b", "p")
      )
    )),
    collapse = "\n"
  )
  expect_match(out, "Δχ²", fixed = TRUE)
  expect_false(grepl("ΔR²", out, fixed = TRUE))
})

test_that("the refusal covers the likelihood path and spares quantile fits", {
  # rq is the carve-out: logLik.rq is a pseudo-likelihood on the
  # check-loss objective, but anova.rq gives a real Wald-type F, so
  # `f_change` is defined there -- and is what the class-aware default
  # selects.
  skip_if_no("quantreg")
  q1 <- quantreg::rq(mpg ~ wt, data = mtcars)
  q2 <- quantreg::rq(mpg ~ wt + hp, data = mtcars)
  out <- expect_no_error(table_regression(
    list(q1, q2),
    nested = TRUE,
    show_fit_stats = c("f_change", "p_change"),
    output = "data.frame"
  ))
  expect_s3_class(out, "data.frame")

  # lm keeps every least-squares token.
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  expect_no_error(table_regression(
    list(m1, m2),
    nested = TRUE,
    show_fit_stats = c("r2_change", "f_change", "p_change"),
    output = "data.frame"
  ))
})

test_that("all_likelihood_path() decides rq before it decides likelihood", {
  skip_if_no("quantreg")
  q <- quantreg::rq(mpg ~ wt, data = mtcars)
  expect_false(spicy:::all_likelihood_path(list(q, q)))
  expect_false(spicy:::all_likelihood_path(list(lm(mpg ~ wt, mtcars))))
  # glm rides its own, older arm: it inherits "lm".
  expect_false(spicy:::all_likelihood_path(
    list(glm(am ~ wt, mtcars, family = binomial()))
  ))
  skip_if_no("survival")
  p <- survreg_pair()
  expect_true(spicy:::all_likelihood_path(list(p$m1, p$m2)))
})

test_that("lm control: a partially-NA change row renders with an en-dash", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  out <- paste(
    capture.output(print(
      table_regression(list(m1, m2), nested = TRUE, show_columns = c("b", "p"))
    )),
    collapse = "\n"
  )
  expect_match(out, "ΔR²", fixed = TRUE)
  expect_match(out, "–", fixed = TRUE) # en-dash for Model 1
})


# ---- 8. baselines that must not move --------------------------------------

test_that("coxph and multinom pairs are unchanged by the reroute", {
  skip_if_no("survival", "nnet")
  d <- lung_nested()
  c1 <- survival::coxph(survival::Surv(time, status) ~ age, data = d)
  c2 <- survival::coxph(
    survival::Surv(time, status) ~ age + ph.ecog,
    data = d
  )
  av <- stats::anova(c1, c2, test = "LRT")
  got <- compute_nested_comparisons(list(c1, c2))
  expect_identical(got$lrt_change[1L], av[["Chisq"]][2L])
  expect_identical(got$p_change[1L], av[["Pr(>|Chi|)"]][2L])

  m1 <- nnet::multinom(gear ~ wt, data = mtcars, trace = FALSE)
  m2 <- nnet::multinom(gear ~ wt + hp, data = mtcars, trace = FALSE)
  avm <- stats::anova(m1, m2)
  gotm <- compute_nested_comparisons(list(m1, m2))
  expect_identical(gotm$lrt_change[1L], avm[["LR stat."]][2L])
  expect_identical(gotm$p_change[1L], avm[["Pr(Chi)"]][2L])
})

test_that("lm and glm pairs are unchanged by the reroute", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  av <- stats::anova(m1, m2)
  got <- compute_nested_comparisons(list(m1, m2))
  expect_identical(got$f_change[1L], av[["F"]][2L])
  expect_identical(got$p_change[1L], av[["Pr(>F)"]][2L])
  expect_equal(
    got$r2_change[1L],
    summary(m2)$r.squared - summary(m1)$r.squared,
    tolerance = 1e-12
  )

  g1 <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial)
  g2 <- stats::glm(am ~ wt + hp, data = mtcars, family = stats::binomial)
  avg <- stats::anova(g1, g2, test = "LRT")
  gotg <- compute_nested_comparisons(list(g1, g2))
  expect_identical(gotg$lrt_change[1L], avg[["Deviance"]][2L])
  expect_identical(gotg$p_change[1L], avg[["Pr(>Chi)"]][2L])
})


# ---- 9. the routing helpers, exercised directly --------------------------

# The guards that keep a doubtful pair from producing a number. They are
# reached through the public path only by classes not installed here, so
# they are asserted where they live.
test_that("loglik_lrt refuses a pair it cannot vouch for", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  # The happy path, so the refusals below are not vacuous.
  ok <- loglik_lrt(m1, m2)
  expect_equal(
    ok$stat,
    2 * (as.numeric(stats::logLik(m2)) - as.numeric(stats::logLik(m1))),
    tolerance = 1e-12
  )
  expect_equal(
    ok$p,
    stats::pchisq(ok$stat, df = 1, lower.tail = FALSE),
    tolerance = 1e-12
  )
  # No likelihood at all on one side.
  expect_null(loglik_lrt(structure(list(), class = "nothing"), m2))
  expect_null(loglik_lrt(m1, structure(list(), class = "nothing")))
  # The second model is not the larger one: df_diff < 1.
  expect_null(loglik_lrt(m2, m1))
  expect_null(loglik_lrt(m1, m1))
})

test_that("the numeric guards keep a missing quantity out of the data.frame", {
  expect_identical(scalar_or_na(NULL), NA_real_)
  expect_identical(scalar_or_na(numeric(0)), NA_real_)
  expect_identical(scalar_or_na(c(1, 2)), NA_real_)
  expect_identical(scalar_or_na("x"), NA_real_)
  expect_identical(scalar_or_na(NaN), NA_real_)
  expect_identical(scalar_or_na(2.5), 2.5)
  expect_false(usable_anova_table(NULL))
  expect_false(usable_anova_table(data.frame(a = 1)))
  expect_true(usable_anova_table(data.frame(a = 1:2)))
  stub <- structure(list(), class = "nothing")
  expect_identical(ic_or_na(stats::AIC, stub), NA_real_)
  expect_identical(deviance_or_na(stub), NA_real_)
  expect_identical(aicc_of(stub, 10), NA_real_)
  expect_false(comparable_nobs(stub, stub))
  expect_false(has_usable_loglik(stub))
})

# The intercept marker is part of the fixed-effects signature, so a
# no-intercept pair takes the other arm of the key builder -- and is
# refused on the same grounds.
test_that("the REML guard covers no-intercept nlme fits", {
  skip_if_no("nlme")
  d <- nlme::Ovary
  m1 <- nlme::gls(follicles ~ sin(2 * pi * Time) - 1, data = d)
  m2 <- nlme::gls(
    follicles ~ sin(2 * pi * Time) + cos(2 * pi * Time) - 1,
    data = d
  )
  expect_false(grepl("(Intercept)", fixed_terms_key(m1), fixed = TRUE))
  expect_error(
    compute_nested_comparisons(list(m1, m2)),
    class = "spicy_invalid_input"
  )
  # The key is what separates them: same terms, same key; different
  # terms, different key. (The earlier form compared m1 with itself and
  # asserted nothing.)
  m1_again <- nlme::gls(follicles ~ sin(2 * pi * Time) - 1, data = d)
  expect_identical(fixed_terms_key(m1), fixed_terms_key(m1_again))
  expect_false(identical(fixed_terms_key(m1), fixed_terms_key(m2)))
  # And a no-intercept REML pair with the SAME fixed effects is let
  # through, exactly as the intercept case is, and has no parameter to test.
  m2_same <- nlme::gls(follicles ~ sin(2 * pi * Time) - 1, data = d)
  expect_warning(
    compute_nested_comparisons(list(m1, m2_same)),
    "no more degrees of freedom than Model 1 \\(change of 0\\)",
    class = "spicy_undefined_stat"
  )
})


# ---- 10. an anova() that REFUSED is not an anova() that is absent -------

# A class with no anova() method never engaged with the comparison, and
# recomputing the LRT from the likelihoods is a service. A class whose
# anova() method exists and RAISED is a model-comparison method saying no
# -- and falling back there computes a number the engine has just
# declared meaningless.
test_that("a REML/ML nlme pair is refused, not silently recomputed", {
  skip_if_no("nlme")
  d <- nlme::Ovary
  reml <- nlme::gls(follicles ~ sin(2 * pi * Time), data = d)
  ml2 <- nlme::gls(
    follicles ~ sin(2 * pi * Time) + cos(2 * pi * Time),
    data = d,
    method = "ML"
  )
  expect_identical(reml$method, "REML")
  expect_identical(ml2$method, "ML")

  # Sanity: nlme itself refuses, and the engine's sentence is the one the
  # refusal must carry. Captured here rather than written out: it is
  # locale-translated.
  engine <- tryCatch(
    stats::anova(reml, ml2),
    error = function(e) conditionMessage(e)
  )
  expect_true(is.character(engine))

  err <- tryCatch(
    compute_nested_comparisons(list(reml, ml2)),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), engine, fixed = TRUE)
  expect_match(
    conditionMessage(err),
    "their own `anova()` method refused",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    "different methods (REML and ML)",
    fixed = TRUE
  )

  # The number the fallback used to print, and the honest one it is not.
  wrong <- 2 *
    (as.numeric(stats::logLik(ml2)) - as.numeric(stats::logLik(reml)))
  expect_equal(wrong, 6.846349006, tolerance = 1e-8)
  ml1 <- nlme::gls(follicles ~ sin(2 * pi * Time), data = d, method = "ML")
  honest <- compute_nested_comparisons(list(ml1, ml2))
  expect_equal(honest$lrt_change[1L], 5.89345119597, tolerance = 1e-9)
  expect_false(isTRUE(all.equal(honest$lrt_change[1L], wrong)))
})

test_that("nested_anova_method_exists distinguishes absence from refusal", {
  skip_if_no("nlme", "betareg", "pscl")
  data("GasolineYield", package = "betareg", envir = environment())
  data("bioChemists", package = "pscl", envir = environment())
  # Has a method.
  expect_true(nested_anova_method_exists(
    nlme::gls(follicles ~ sin(2 * pi * Time), data = nlme::Ovary)
  ))
  expect_true(nested_anova_method_exists(stats::lm(mpg ~ wt, data = mtcars)))
  # Has none.
  expect_false(nested_anova_method_exists(
    betareg::betareg(yield ~ batch, data = GasolineYield)
  ))
  expect_false(nested_anova_method_exists(
    pscl::zeroinfl(art ~ fem | 1, data = bioChemists)
  ))
  expect_false(nested_anova_method_exists(structure(list(), class = "nothing")))
})

test_that("the classes with no anova() method still serve exact lrtest values", {
  skip_if_no("betareg", "pscl", "lmtest")
  data("GasolineYield", package = "betareg", envir = environment())
  data("bioChemists", package = "pscl", envir = environment())
  cases <- list(
    betareg = list(
      betareg::betareg(yield ~ batch, data = GasolineYield),
      betareg::betareg(yield ~ batch + temp, data = GasolineYield)
    ),
    hurdle = list(
      pscl::hurdle(art ~ fem | 1, data = bioChemists),
      pscl::hurdle(art ~ fem + mar | 1, data = bioChemists)
    )
  )
  for (nm in names(cases)) {
    got <- compute_nested_comparisons(cases[[nm]])
    oracle <- lmtest::lrtest(cases[[nm]][[1L]], cases[[nm]][[2L]])
    expect_equal(
      got$lrt_change[1L],
      oracle$Chisq[2L],
      tolerance = 1e-10,
      info = nm
    )
  }
})

# A pair fitted on different samples is settled before anova() is asked,
# so the refusal never relays a sentence that is about the samples.
test_that("mismatched n keeps the all-NA contract, not a refusal", {
  g_a <- suppressWarnings(
    stats::glm(am ~ wt, data = mtcars[1:20, ], family = stats::binomial)
  )
  g_b <- stats::glm(am ~ wt + hp, data = mtcars, family = stats::binomial)
  expect_true(nobs_conflict(g_a, g_b))
  got <- expect_no_error(compute_one_pair_lrt(g_a, g_b))
  expect_true(all(vapply(got, is.na, logical(1))))
})

test_that("nobs_conflict treats an unknown count as no evidence", {
  m <- stats::lm(mpg ~ wt, data = mtcars)
  stub <- structure(list(), class = "nothing")
  expect_false(nobs_conflict(stub, m))
  expect_false(nobs_conflict(m, m))
  expect_true(nobs_conflict(m, stats::lm(mpg ~ wt, data = mtcars[1:20, ])))
})


# ---- 11. one admissibility rule for both routes -------------------------

# Handed the models the other way round, anova.survreg answers
# Deviance -12.37 on Df -1 with Pr(>Chi) .0004, and anova.glm -9.12 with
# .0025: a negative chi-square carrying a significant p. The likelihood
# route always refused such a pair; the anova route printed it.
test_that("a reversed pair yields no chi-square on the anova route", {
  skip_if_no("survival")
  p <- survreg_pair()
  expect_warning(
    reversed <- compute_nested_comparisons(list(p$m2, p$m1)),
    "no more degrees of freedom than Model 1 \\(change of -1\\)",
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(reversed$lrt_change[1L]))
  expect_true(is.na(reversed$p_change[1L]))
  # The signed information criteria are meaningful in either order and
  # still travel: only the test statistic is withheld.
  expect_equal(reversed$aic_change[1L], 10.3700891143, tolerance = 1e-8)
  # The right way round is untouched.
  forward <- compute_nested_comparisons(list(p$m1, p$m2))
  expect_equal(forward$lrt_change[1L], 12.3700891143, tolerance = 1e-9)
})

test_that("the rule reaches glm and coxph too", {
  skip_if_no("survival")
  g1 <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial)
  g2 <- stats::glm(am ~ wt + hp, data = mtcars, family = stats::binomial)
  expect_warning(
    reversed <- compute_nested_comparisons(list(g2, g1)),
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(reversed$lrt_change[1L]))
  expect_equal(
    compute_nested_comparisons(list(g1, g2))$lrt_change[1L],
    9.116974335,
    tolerance = 1e-8
  )
  d <- lung_nested()
  c1 <- survival::coxph(survival::Surv(time, status) ~ age, data = d)
  c2 <- survival::coxph(
    survival::Surv(time, status) ~ age + ph.ecog,
    data = d
  )
  expect_warning(
    reversed <- compute_nested_comparisons(list(c2, c1)),
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(reversed$lrt_change[1L]))
  expect_equal(
    compute_nested_comparisons(list(c1, c2))$lrt_change[1L],
    12.49692011,
    tolerance = 1e-8
  )
})

test_that("lrt_admissible states the rule both routes obey", {
  expect_true(lrt_admissible(3.2, 1))
  expect_true(lrt_admissible(0, 2))
  expect_true(lrt_admissible(3.2, NA_real_)) # unknown df is not evidence
  expect_false(lrt_admissible(-3.2, 1)) # negative chi-square
  expect_false(lrt_admissible(3.2, 0)) # same parameter count
  expect_false(lrt_admissible(3.2, -1)) # reversed
  expect_false(lrt_admissible(NA_real_, 1))
  expect_false(lrt_admissible(Inf, 1))
})

test_that("a gam pair adding one df, rounded just under 1, is admitted", {
  skip_if_no("mgcv")
  # set.seed(5): logLik.gam's df is a sum of edf, and it rose by
  # 0.99999999999999778 here, which a strict `< 1` refused.
  set.seed(5)
  d <- data.frame(x1 = stats::rnorm(150), x2 = stats::rnorm(150))
  d$y <- 1 + 0.5 * d$x1 + 0.3 * d$x2 + stats::rnorm(150, sd = 2)
  m1 <- mgcv::gam(y ~ x1, data = d)
  m2 <- mgcv::gam(y ~ x1 + x2, data = d)
  out <- compute_nested_comparisons(list(m1, m2))
  av <- stats::anova(m1, m2, test = "LRT")
  expect_true(is.finite(out$lrt_change[1L]))
  expect_equal(out$p_change[1L], av[["Pr(>Chi)"]][2L], tolerance = 1e-8)
  # Rounding is absorbed; a genuine fractional increase is still refused.
  expect_true(lrt_admissible(3.2, 1 - 2.2e-15))
  expect_false(lrt_admissible(3.2, 0.6))
})

test_that("loglik_df_increase reports the added parameters, or NA", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  expect_equal(loglik_df_increase(m1, m2), 1)
  expect_equal(loglik_df_increase(m2, m1), -1)
  expect_true(is.na(loglik_df_increase(
    structure(list(), class = "nothing"),
    m2
  )))
})


# A method can also decline by returning a table with nothing in it --
# no error to relay, but still nothing to compare. Reached directly
# rather than marked nocov: the arm is plainly callable, and the last
# nocov written on that reasoning in this file turned out to be a
# fiction.
test_that("the refusal also covers a method that raised nothing", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  err <- tryCatch(
    abort_nested_anova_refused(m1, m2, NULL),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err),
    "the method returned no model-comparison table",
    fixed = TRUE
  )
})


test_that("the refusal's reason is true for every class that can hear it", {
  # The reason names what SPICY reports for the hierarchy, not what the
  # estimator is. "No analog outside the least-squares framework" was
  # false for fixest::feols(), which IS least squares with a real R^2
  # and is nevertheless routed to the likelihood pair.
  skip_if_no("survival")
  p <- survreg_pair()
  reason <- function(models) {
    err <- tryCatch(
      table_regression(
        models,
        nested = TRUE,
        show_fit_stats = c("r2_change", "p_change")
      ),
      error = identity
    )
    paste(conditionMessage(err), collapse = " ")
  }
  msg <- reason(list(p$m1, p$m2))
  expect_match(msg, "likelihood-ratio chi-square", fixed = TRUE)
  expect_false(grepl("least-squares framework", msg, fixed = TRUE))

  skip_if_no("fixest")
  d <- mtcars
  d$g <- factor(d$cyl)
  f1 <- fixest::feols(mpg ~ wt | g, data = d)
  f2 <- fixest::feols(mpg ~ wt + hp | g, data = d)
  # feols reaches the arm ...
  expect_true(spicy:::all_likelihood_path(list(f1, f2)))
  # ... and is not told something false about its own estimator.
  expect_false(grepl(
    "least-squares framework",
    reason(list(f1, f2)),
    fixed = TRUE
  ))
})


test_that("the predicate is not paid for on a call that asks no token", {
  # `all_likelihood_path()` calls stats::logLik() on every model, and
  # logLik() is not free on every class -- logLik.brmsfit() builds the
  # whole ndraws x nobs pointwise matrix. The TOKENS are therefore
  # tested first, so a plain call never pays for a question about change
  # tokens it did not ask. Mocking the predicate to raise is the
  # sharpest way to say "never called".
  skip_if_no("survival")
  p <- survreg_pair()
  local_mocked_bindings(
    has_usable_loglik = function(fit) stop("predicate consulted")
  )
  expect_no_error(table_regression(p$m1, output = "data.frame"))

  # And it IS consulted the moment a change token is on the table.
  expect_error(
    table_regression(
      list(p$m1, p$m2),
      nested = TRUE,
      show_fit_stats = c("r2_change", "p_change")
    ),
    "predicate consulted"
  )
})


test_that("a quantile hierarchy refuses the tokens it cannot report", {
  # `all_likelihood_path()` excludes rq by CLASS, which left the exact
  # silence the likelihood arm ends: r2_change, adj_r2_change,
  # f2_change and lrt_change were all accepted on an rq pair and all
  # rendered nothing, because compute_one_pair_rq() hard-codes the four
  # to NA and the renderer drops an all-NA fit-stat row. The exception
  # belongs on the token, not the class.
  skip_if_no("quantreg")
  q1 <- quantreg::rq(mpg ~ wt, data = mtcars)
  q2 <- quantreg::rq(mpg ~ wt + hp, data = mtcars)

  # The four the pair cannot produce.
  for (tok in c("r2_change", "adj_r2_change", "f2_change", "lrt_change")) {
    err <- tryCatch(
      table_regression(
        list(q1, q2),
        nested = TRUE,
        show_fit_stats = c(tok, "p_change"),
        output = "data.frame"
      ),
      error = identity
    )
    expect_s3_class(err, "spicy_invalid_input")
    msg <- paste(conditionMessage(err), collapse = " ")
    expect_match(msg, tok, fixed = TRUE, info = tok)
    # rq is pointed at its OWN test, not at the LRT the other classes get.
    expect_match(msg, "f_change", fixed = TRUE, info = tok)
    expect_match(msg, "anova.rq()", fixed = TRUE, info = tok)
  }

  # lrt_change is refused on its own grounds: rq never reaches the
  # likelihood route, and logLik.rq is a pseudo-likelihood.
  err <- tryCatch(
    table_regression(
      list(q1, q2),
      nested = TRUE,
      show_fit_stats = c("lrt_change", "p_change"),
      output = "data.frame"
    ),
    error = identity
  )
  expect_match(
    paste(conditionMessage(err), collapse = " "),
    "pseudo-likelihood",
    fixed = TRUE
  )

  # And what rq CAN report is untouched, defaults included.
  expect_no_error(table_regression(
    list(q1, q2),
    nested = TRUE,
    show_fit_stats = c("f_change", "p_change"),
    output = "data.frame"
  ))
  expect_no_error(
    table_regression(list(q1, q2), nested = TRUE, output = "data.frame")
  )
  expect_identical(
    spicy:::default_nested_tokens(list(q1, q2)),
    c("f_change", "p_change")
  )
})

test_that("fixest pairs: the change test / p match anova() on the glm twins", {
  skip_if_no("fixest")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  fams <- list(
    Gamma = list(Gamma("log"), "mpg", "| cyl", "+ cyl"),
    gaussian = list(gaussian(), "mpg", "| cyl", "+ cyl"),
    poisson = list(poisson(), "carb", "| cyl", "+ cyl"),
    binomial = list(binomial(), "am", "", ""),
    inverse.gaussian = list(inverse.gaussian("log"), "mpg", "", ""),
    # No likelihood: the change of deviance over the dispersion, as
    # anova.glm() tests the twins.
    quasipoisson = list(quasipoisson(), "carb", "| cyl", "+ cyl"),
    quasibinomial = list(quasibinomial(), "am", "", "")
  )
  for (nm in names(fams)) {
    fm <- fams[[nm]][[1]]
    y <- fams[[nm]][[2]]
    f <- function(rhs) stats::as.formula(paste(y, "~", rhs))
    # Default convergence on both sides: the two engines run the same
    # IRLS iterations, and their tests agree.
    fx <- function(rhs) fixest::feglm(f(rhs), d, family = fm)
    gl <- function(rhs) stats::glm(f(rhs), data = d, family = fm)
    fx0 <- fx(paste("wt", fams[[nm]][[3]]))
    fx1 <- fx(paste("wt + hp", fams[[nm]][[3]]))
    g0 <- gl(paste("wt", fams[[nm]][[4]]))
    g1 <- gl(paste("wt + hp", fams[[nm]][[4]]))
    # A family whose dispersion is estimated takes the F test
    # anova(test = "F") reports for the twins; Poisson and binomial the
    # LR chi-square.
    disp <- !nm %in% c("poisson", "binomial")
    av <- stats::anova(g0, g1, test = if (disp) "F" else "LRT")
    stat_tok <- if (disp) "f_change" else "lrt_change"
    stat <- if (disp) av$F[2L] else av$Deviance[2L]
    p_ref <- av[[if (disp) "Pr(>F)" else "Pr(>Chi)"]][2L]
    df <- as.data.frame(table_regression(
      list(fx0, fx1),
      nested = TRUE,
      show_fit_stats = c(stat_tok, "deviance_change", "p_change")
    ))
    got <- function(v) df[["Model 2: B"]][df$variable == v]
    # Except for the inverse Gaussian, whose fits of the two engines
    # differ in their slopes by about 1e-6 on these data (a flat
    # optimum): its test agrees to 1e-4. And except for the quasi
    # families, whose coefficients and deviances agree to 1e-15 but
    # whose dispersion summary.glm() computes from the working weights
    # and residuals of the last IRLS iteration, one step behind the
    # fit; the twin test divides by the Pearson chi-square of the fit
    # itself, which a tighter glm.control(epsilon) brings to the same
    # value. They agree to 1e-5 at the default tolerance.
    tol <- switch(
      nm,
      inverse.gaussian = 1e-4,
      quasipoisson = ,
      quasibinomial = 1e-5,
      1e-10
    )
    expect_equal(got(stat_tok), stat, tolerance = tol, label = nm)
    expect_equal(got("p_change"), p_ref, tolerance = tol, label = nm)
    expect_equal(
      got("deviance_change"),
      av$Deviance[2L],
      tolerance = 1e-6,
      label = nm
    )
  }
})

test_that("fixest pairs: weighted, feols and fenegbin change tests match their twins", {
  skip_if_no("fixest", "lmtest", "MASS")
  d <- mtcars
  lr_of <- function(fits, tok = "lrt_change") {
    df <- as.data.frame(table_regression(
      fits,
      nested = TRUE,
      show_fit_stats = c(tok, "p_change")
    ))
    c(
      df[["Model 2: B"]][df$variable == tok],
      df[["Model 2: B"]][df$variable == "p_change"]
    )
  }
  # A weighted Gamma pair: anova.glm(test = "F") on the weighted twins.
  fw0 <- fixest::feglm(mpg ~ wt, d, family = Gamma("log"), weights = ~qsec)
  fw1 <- fixest::feglm(
    mpg ~ wt + hp,
    d,
    family = Gamma("log"),
    weights = ~qsec
  )
  g0 <- stats::glm(mpg ~ wt, data = d, family = Gamma("log"), weights = qsec)
  g1 <- stats::glm(
    mpg ~ wt + hp,
    data = d,
    family = Gamma("log"),
    weights = qsec
  )
  av <- stats::anova(g0, g1, test = "F")
  expect_equal(
    lr_of(list(fw0, fw1), "f_change"),
    c(av$F[2L], av[["Pr(>F)"]][2L]),
    tolerance = 1e-8
  )
  # A weighted feols pair: lmtest::lrtest() on the weighted lm() twins.
  lw <- lmtest::lrtest(
    stats::lm(mpg ~ wt, data = d, weights = qsec),
    stats::lm(mpg ~ wt + hp, data = d, weights = qsec)
  )
  expect_equal(
    lr_of(list(
      fixest::feols(mpg ~ wt, d, weights = ~qsec),
      fixest::feols(mpg ~ wt + hp, d, weights = ~qsec)
    )),
    c(lw$Chisq[2L], lw[["Pr(>Chisq)"]][2L]),
    tolerance = 1e-10
  )
  # A fenegbin pair: lmtest::lrtest() on the glm.nb() twins (theta is
  # estimated by each engine, to about 1e-6).
  q <- MASS::quine
  ln <- lmtest::lrtest(
    MASS::glm.nb(Days ~ Sex + Age, data = q),
    MASS::glm.nb(Days ~ Sex + Age + Eth, data = q)
  )
  expect_equal(
    lr_of(list(
      fixest::fenegbin(Days ~ Sex + Age, data = q),
      fixest::fenegbin(Days ~ Sex + Age + Eth, data = q)
    )),
    c(ln$Chisq[2L], ln[["Pr(>Chisq)"]][2L]),
    tolerance = 1e-5
  )
})

test_that("nested AICc rows and their change count the parameters of the AIC", {
  skip_if_no("fixest", "survival", "MASS", "broom")
  # Hand oracle: -2 logLik + 2k + 2k(k + 1) / (n - k - 1), k and n those
  # of logLik() and nobs() (of the lm() twin for feols).
  aicc <- function(m) {
    l <- stats::logLik(m)
    k <- attr(l, "df")
    n <- stats::nobs(m)
    -2 * as.numeric(l) + 2 * k + 2 * k * (k + 1) / (n - k - 1)
  }
  d <- mtcars
  h <- MASS::housing
  lung <- survival::lung
  cases <- list(
    feols = list(
      list(
        fixest::feols(mpg ~ wt, data = d),
        fixest::feols(mpg ~ wt + hp, data = d)
      ),
      list(stats::lm(mpg ~ wt, data = d), stats::lm(mpg ~ wt + hp, data = d))
    ),
    coxph = list(
      list(
        survival::coxph(survival::Surv(time, status) ~ age, data = lung),
        survival::coxph(survival::Surv(time, status) ~ age + sex, data = lung)
      )
    ),
    polr = list(
      list(
        MASS::polr(Sat ~ Infl, data = h, weights = Freq, Hess = TRUE),
        MASS::polr(Sat ~ Infl + Type, data = h, weights = Freq, Hess = TRUE)
      )
    ),
    glm = list(
      list(
        stats::glm(am ~ wt, data = d, family = stats::binomial),
        stats::glm(am ~ wt + hp, data = d, family = stats::binomial)
      )
    )
  )
  for (nm in names(cases)) {
    fits <- cases[[nm]][[1L]]
    twins <- if (length(cases[[nm]]) > 1L) cases[[nm]][[2L]] else fits
    tab <- table_regression(
      fits,
      nested = TRUE,
      show_fit_stats = c("aicc", "aicc_change")
    )
    df <- as.data.frame(tab)
    row <- function(v, j) df[[sprintf("Model %d: B", j)]][df$variable == v]
    oracle <- vapply(twins, aicc, numeric(1))
    # The AICc row is the AICc, not its change.
    expect_equal(c(row("aicc", 1L), row("aicc", 2L)), oracle, label = nm)
    expect_equal(row("aicc_change", 2L), diff(oracle), label = nm)
    expect_equal(
      as.data.frame(broom::glance(tab))$AICc,
      oracle,
      label = nm
    )
  }
})

# ---- A pair without a change test says so ---------------------------------

test_that("a gam pair whose edf grow by a little under 1 keeps its test", {
  skip_on_cran()
  skip_if_no("mgcv")
  # The REML search leaves the edf of the unchanged smooth a few 1e-3 away
  # from one fit to the next.
  set.seed(2)
  d <- data.frame(x = rnorm(200), z = rnorm(200), w = rnorm(200))
  d$y <- 1 + 0.5 * d$x + 0.4 * d$z + 0.2 * d$w + rnorm(200)
  m1 <- mgcv::gam(y ~ x + s(z), data = d, method = "REML")
  m2 <- mgcv::gam(y ~ x + w + s(z), data = d, method = "REML")
  expect_equal(loglik_df_increase(m1, m2), 1, tolerance = 0.01)
  tbl <- table_regression(list(m1, m2), nested = TRUE, output = "data.frame")
  chi2 <- tbl[["Model 2: B"]][tbl$variable == "lrt_change"]
  p <- tbl[["Model 2: B"]][tbl$variable == "p_change"]
  av <- stats::anova(m1, m2, test = "LRT")
  expect_length(chi2, 1L)
  expect_equal(chi2, av$Deviance[2L] / summary(m2)$dispersion)
  expect_equal(p, av[["Pr(>Chi)"]][2L])
  expect_true(lrt_admissible(3.2, 0.995))
  expect_false(lrt_admissible(3.2, 0.98))
})

test_that("a gam pair whose edf grow by less than 1 warns", {
  skip_on_cran()
  skip_if_no("mgcv")
  set.seed(3)
  d <- data.frame(x = rnorm(200), z = rnorm(200), w = rnorm(200))
  d$y <- 1 + 0.5 * d$x + 0.3 * sin(2 * d$z) + 0.2 * d$w + rnorm(200)
  m1 <- mgcv::gam(y ~ x + s(z), data = d)
  m2 <- mgcv::gam(y ~ x + w + s(z), data = d)
  expect_lt(loglik_df_increase(m1, m2), 0.9)
  expect_warning(
    tbl <- table_regression(list(m1, m2), nested = TRUE, output = "data.frame"),
    "no change test of Model 2 against Model 1.*effective degrees of freedom grow",
    class = "spicy_undefined_stat"
  )
  expect_false(any(c("lrt_change", "p_change") %in% tbl$variable))
  # Stacked, the pair keeps its number.
  expect_warning(
    table_regression(list(m1, m2), nested = TRUE, layout = "stacked"),
    "no change test of Model 2 against Model 1",
    class = "spicy_undefined_stat"
  )
})

test_that("a larger selection model that fits worse warns", {
  skip_on_cran()
  skip_if_no("sampleSelection")
  set.seed(3)
  n <- 300
  d <- data.frame(x = rnorm(n), z = rnorm(n), w = rnorm(n))
  u <- rnorm(n)
  d$sel <- d$z + u > 0
  d$y <- ifelse(d$sel, 1 + d$x + 0.5 * u + rnorm(n, sd = 0.9), NA)
  m1 <- sampleSelection::selection(sel ~ z, y ~ x, data = d)
  m2 <- sampleSelection::selection(sel ~ z, y ~ x + w, data = d)
  start <- coef(m2)
  start[] <- c(coef(m1)[1:4] * 0.5, 0, 1, 0)
  # Stopped short of its maximum.
  low <- sampleSelection::selection(
    sel ~ z,
    y ~ x + w,
    data = d,
    start = start,
    iterlim = 1
  )
  expect_lt(as.numeric(logLik(low)), as.numeric(logLik(m1)))
  expect_warning(
    out <- compute_nested_comparisons(list(m1, low)),
    "log-likelihood of Model 2 is lower than that of Model 1",
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(out$lrt_change[1L]))
  expect_true(is.na(out$p_change[1L]))
  expect_no_warning(out <- compute_nested_comparisons(list(m1, m2)))
  expect_equal(
    out$lrt_change[1L],
    2 * (as.numeric(logLik(m2)) - as.numeric(logLik(m1))),
    tolerance = 1e-8
  )
})

test_that("a pair without a test always has a reason", {
  skip_on_cran()
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  expect_warning(
    warn_nested_no_test(m1, m2, 2L),
    "Model 3 against Model 2.*no finite test statistic",
    class = "spicy_undefined_stat"
  )
})

test_that("an IV feols pair has a Wald test or none, never a likelihood ratio", {
  skip_on_cran()
  skip_if_no("fixest")
  set.seed(4)
  d <- data.frame(i = rnorm(200), z = rnorm(200))
  u <- rnorm(200)
  d$e <- d$i + u + rnorm(200)
  d$y <- 1 + d$e + 0.3 * d$z - u + rnorm(200)
  iid <- list(
    fixest::feols(y ~ 1 | e ~ i, d, vcov = "iid"),
    fixest::feols(y ~ z | e ~ i, d, vcov = "iid")
  )
  expect_warning(
    tbl <- table_regression(iid, nested = TRUE, output = "data.frame"),
    "two-stage least squares.*no likelihood",
    class = "spicy_undefined_stat"
  )
  expect_true("nobs" %in% tbl$variable)
  expect_false(any(grepl("change", tbl$variable)))
  # Beside an OLS fit too.
  ols <- fixest::feols(y ~ z, d, vcov = "iid")
  expect_warning(
    out <- compute_nested_comparisons(list(ols, iid[[2L]])),
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(out$lrt_change[1L]))
  robust <- list(
    fixest::feols(y ~ 1 | e ~ i, d, vcov = "hetero"),
    fixest::feols(y ~ z | e ~ i, d, vcov = "hetero")
  )
  expect_no_warning(
    tbl <- table_regression(robust, nested = TRUE, output = "data.frame")
  )
  w <- fixest::wald(robust[[2L]], "^z$", print = FALSE)
  expect_equal(
    tbl[["Model 2: B"]][tbl$variable == "wald_f_change"],
    w$stat,
    tolerance = 1e-6
  )
})

test_that("a table left without a change row gives one signal, with the reason", {
  skip_on_cran()
  skip_if_no("fixest")
  set.seed(4)
  d <- data.frame(i = rnorm(200), z = rnorm(200), z2 = rnorm(200))
  u <- rnorm(200)
  d$e <- d$i + u + rnorm(200)
  d$y <- 1 + d$e + 0.3 * d$z - u + rnorm(200)
  iv <- list(
    fixest::feols(y ~ 1 | e ~ i, d, vcov = "iid"),
    fixest::feols(y ~ z | e ~ i, d, vcov = "iid")
  )
  other_rows <- list(lm(y ~ z, d[1:100, ]), lm(y ~ z + e, d[101:200, ]))
  for (layout in c("columns", "stacked")) {
    expect_no_warning(expect_error(
      table_regression(
        iv,
        nested = TRUE,
        layout = layout,
        show_fit_stats = c("lrt_change", "p_change")
      ),
      "no value for any model.*two-stage least squares.*no likelihood",
      class = "spicy_invalid_input"
    ))
    # Any pair without a test, not the IV one alone.
    expect_no_warning(expect_error(
      table_regression(
        other_rows,
        nested = TRUE,
        layout = layout,
        show_fit_stats = "f_change"
      ),
      "no value for any model.*fitted on different data",
      class = "spicy_invalid_input"
    ))
    # One pair of two has its test: the table stands, with the warning.
    expect_warning(
      tbl <- table_regression(
        c(
          list(
            fixest::feols(y ~ z, d, vcov = "iid"),
            fixest::feols(y ~ z + z2, d, vcov = "iid")
          ),
          list(fixest::feols(y ~ z + z2 | e ~ i, d, vcov = "iid"))
        ),
        nested = TRUE,
        layout = layout,
        show_fit_stats = c("nobs", "lrt_change"),
        output = "data.frame"
      ),
      "no change test of Model 3 against Model 2",
      class = "spicy_undefined_stat"
    )
    expect_true("lrt_change" %in% tbl$variable)
  }
})

test_that("a likelihood ratio negative by numerical noise is 0, a larger one is refused", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("survival")
  skip_if_not_installed("fixest")
  skip_if_not_installed("rms")
  set.seed(1)
  n <- 200L
  d <- data.frame(x = rnorm(n), z = rnorm(n))
  d$o <- cut(d$x + rnorm(n), 3L, labels = 1:3, ordered_result = TRUE)
  d$t <- rexp(n, exp(0.3 * d$x))
  d$s <- rbinom(n, 1L, 0.7)
  d$cnt <- rpois(n, exp(0.3 * d$x))
  # The log-likelihood of the larger fit, moved to `by` under that of the
  # smaller one.
  move <- list(
    polr = function(a, b, by) {
      b$deviance <- a$deviance + 2 * by
      b
    },
    coxph = function(a, b, by) {
      b$loglik[2L] <- a$loglik[2L] - by
      b
    },
    fixest = function(a, b, by) {
      b$loglik <- a$loglik - by
      b
    },
    rms = function(a, b, by) {
      b$deviance[2L] <- a$deviance[2L] + 2 * by
      b$stats["Model L.R."] <- a$stats["Model L.R."] - 2 * by
      b
    }
  )
  surv <- survival::Surv
  pairs <- list(
    polr = list(
      MASS::polr(o ~ x, d, Hess = TRUE),
      MASS::polr(o ~ x + z, d, Hess = TRUE)
    ),
    coxph = list(
      survival::coxph(surv(t, s) ~ x, d),
      survival::coxph(surv(t, s) ~ x + z, d)
    ),
    fixest = list(
      fixest::fepois(cnt ~ x, d, notes = FALSE),
      fixest::fepois(cnt ~ x + z, d, notes = FALSE)
    ),
    rms = list(
      rms::lrm(s ~ x, d, x = TRUE, y = TRUE),
      rms::lrm(s ~ x + z, d, x = TRUE, y = TRUE)
    )
  )
  for (cl in names(pairs)) {
    a <- pairs[[cl]][[1L]]
    b <- pairs[[cl]][[2L]]
    expect_no_warning(
      cmp <- compute_nested_comparisons(list(a, move[[cl]](a, b, 1e-4)))
    )
    expect_identical(c(cmp$lrt_change, cmp$p_change), c(0, 1), label = cl)
    expect_warning(
      cmp <- compute_nested_comparisons(list(a, move[[cl]](a, b, 1))),
      "the likelihood ratio is negative (-2)",
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    expect_true(is.na(cmp$lrt_change) && is.na(cmp$p_change), label = cl)
  }
})

test_that("a Cox pair that is not nested has no chi-square from an absolute value", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lung <- survival::lung
  lung$sex <- factor(lung$sex)
  lung <- lung[stats::complete.cases(lung), ]
  surv <- survival::Surv
  small <- survival::coxph(surv(time, status) ~ ph.ecog, lung)
  other <- survival::coxph(surv(time, status) ~ meal.cal + wt.loss, lung)
  # anova.coxph() prints the absolute value.
  av <- stats::anova(small, other)
  expect_gt(av$Chisq[2L], 1)
  expect_lt(diff(av$loglik), 0)
  expect_warning(
    cmp <- compute_nested_comparisons(list(small, other)),
    "The log-likelihood of Model 2 is lower",
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(cmp$lrt_change) && is.na(cmp$p_change))
})

test_that("a feols pair whose second model instruments a regressor says so", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  set.seed(1)
  n <- 200L
  d <- data.frame(inst = rnorm(n), z = rnorm(n), w = rnorm(n))
  u <- rnorm(n)
  d$e <- d$inst + u
  d$y <- d$e + 0.4 * d$z + u + rnorm(n)
  said <- function(first, second) {
    msgs <- character(0)
    withCallingHandlers(
      check_nested_terms(list(first, second), call = NULL),
      warning = function(w) {
        msgs <<- c(msgs, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    msgs
  }
  iv <- fixest::feols(y ~ z + w | e ~ inst, d)
  m <- said(fixest::feols(y ~ e, d), iv)
  expect_length(m, 1L)
  expect_match(m, "Model 1 and Model 2 are not nested", fixed = TRUE)
  expect_match(m, "that Model 2 instruments: `e`.", fixed = TRUE)
  # A term really absent keeps its own warning.
  iv <- fixest::feols(y ~ w + I(w^2) + I(z^2) | log(e + 9) ~ inst, d)
  m <- said(fixest::feols(y ~ log(e + 9) + z, d), iv)
  expect_length(m, 2L)
  expect_match(m[1L], "instruments: `log(e + 9)`.", fixed = TRUE)
  expect_match(
    m[2L],
    "does not contain the term(s) `z` of Model 1",
    fixed = TRUE
  )
})

test_that("a feols pair instrumented in one model has no test under any variance", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  set.seed(1)
  n <- 200L
  d <- data.frame(inst = rnorm(n), i2 = rnorm(n), z = rnorm(n), w = rnorm(n))
  u <- rnorm(n)
  d$cl <- rep(1:40, 5)
  d$e <- d$inst + u
  d$e2 <- d$i2 + u
  d$y <- d$e + 0.4 * d$z + u + rnorm(n)
  said <- function(first, second) {
    msgs <- character(0)
    tbl <- withCallingHandlers(
      table_regression(list(first, second), nested = TRUE),
      warning = function(w) {
        msgs <<- c(msgs, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_s3_class(tbl, "spicy_regression_table")
    msgs
  }
  iv_formula <- y ~ z + w | e ~ inst
  want <- said(fixest::feols(y ~ e, d), fixest::feols(iv_formula, d))
  expect_length(want, 2L)
  for (v in list("HC1", ~cl)) {
    ols <- fixest::feols(y ~ e, d, vcov = v)
    iv <- fixest::feols(iv_formula, d, vcov = v)
    expect_identical(said(ols, iv), want)
    # The other order: the regressor is no longer instrumented.
    m <- said(iv, fixest::feols(y ~ z + w + e + I(w^2), d, vcov = v))
    expect_match(m, "has no change test of Model 2", fixed = TRUE)
  }
  # Two IV fits, the second instrumenting one regressor more: no Wald test
  # is suggested, since none exists.
  m <- said(
    fixest::feols(y ~ e2 | e ~ inst, d, vcov = "HC1"),
    fixest::feols(y ~ z + w | e + e2 ~ inst + i2, d, vcov = "HC1")
  )
  expect_length(m, 2L)
  expect_match(m[1L], "that Model 2 instruments: `e2`.", fixed = TRUE)
  expect_no_match(m[2L], "Wald test", fixed = TRUE)
})

# A term moved from the formula of a clm to `nominal =` is still in the
# model, with one effect per threshold: the pair is nested, and its test is
# that of anova(). Moved to `scale =`, it leaves the location part.
test_that("a clm term moved to `nominal =` keeps the pair nested", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  w <- ordinal::wine
  m1 <- ordinal::clm(rating ~ temp + contact, data = w)
  m2 <- ordinal::clm(rating ~ temp, nominal = ~contact, data = w)
  expect_no_warning(
    tb <- table_regression(
      list(m1, m2),
      nested = TRUE,
      output = "data.frame"
    )
  )
  av <- stats::anova(m1, m2)
  cell <- function(v) tb[["Model 2: B"]][tb$variable == v]
  expect_equal(cell("lrt_change"), av$LR.stat[2L], tolerance = 1e-8)
  expect_equal(cell("p_change"), av[["Pr(>Chisq)"]][2L], tolerance = 1e-8)

  # Its scale effects cannot stand for a location effect.
  moved <- ordinal::clm(
    rating ~ temp,
    scale = ~ contact + bottle,
    data = w,
    control = ordinal::clm.control(maxIter = 50L, convergence = "silent")
  )
  expect_warning(
    check_nested_terms(list(m1, moved), call = NULL),
    "does not contain the term(s) `contact` of Model 1",
    fixed = TRUE,
    class = "spicy_caveat"
  )
})

test_that("symmetric2 thresholds do not hold a term moved to `nominal =`", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- withr::with_seed(3L, {
    u <- stats::rbinom(400L, 1L, 0.5)
    data.frame(
      u = u,
      y = cut(
        3 * u - 1.5 + stats::rlogis(400L),
        c(-Inf, -2, -0.7, 0.7, 2, Inf),
        ordered_result = TRUE
      )
    )
  })
  fits <- function(threshold) {
    list(
      ordinal::clm(y ~ u, data = d, threshold = threshold),
      ordinal::clm(y ~ 1, nominal = ~u, data = d, threshold = threshold)
    )
  }
  free <- fits("symmetric")
  expect_no_warning(check_nested_terms(free, call = NULL))
  zero <- fits("symmetric2")
  expect_warning(
    check_nested_terms(zero, call = NULL),
    "does not contain the term(s) `u` of Model 1",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  ll <- function(m) as.numeric(stats::logLik(m))
  expect_gt(ll(free[[2L]]) - ll(free[[1L]]), 0)
  expect_lt(ll(zero[[2L]]) - ll(zero[[1L]]), 0)
})

test_that("a term of `nominal =` or `scale =` that the next clm drops is warned about", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  w <- ordinal::wine
  m <- function(f, ...) ordinal::clm(f, data = w, ...)
  nominal <- m(rating ~ temp, nominal = ~contact)
  scaled <- m(rating ~ temp, scale = ~contact)
  warned <- function(m1, m2, terms) {
    expect_warning(
      check_nested_terms(list(m1, m2), call = NULL),
      paste0("Model 2 does not contain the term(s) ", terms, " of Model 1."),
      fixed = TRUE,
      class = "spicy_caveat"
    )
  }
  # One effect per threshold in Model 1, a single one in Model 2.
  warned(
    nominal,
    m(rating ~ temp + contact + judge),
    "`contact` of `nominal =`"
  )
  warned(nominal, m(rating ~ judge), "`temp`, `contact` of `nominal =`")
  warned(scaled, m(rating ~ temp + judge), "`contact` of `scale =`")
  expect_no_warning({
    check_nested_terms(
      list(nominal, m(rating ~ temp + judge, nominal = ~contact)),
      call = NULL
    )
    check_nested_terms(
      list(scaled, m(rating ~ temp + judge, scale = ~contact)),
      call = NULL
    )
  })
})
