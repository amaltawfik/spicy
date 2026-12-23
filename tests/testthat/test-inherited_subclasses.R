# Objects that reach a frame method by inheriting from a supported class
# (dev/decisions/2026-11-19-inherited-subclasses.md). The refused ones
# are refused by name, with spicy_unsupported_class, through
# table_regression() and through the frame method alike. The kept ones
# give the numbers of their own summary().

.inh_lung <- function() {
  stats::na.omit(survival::lung[, c("time", "status", "age", "inst", "sex")])
}

.expect_inherited_refusal <- function(
  fit,
  cls,
  head = sprintf("`%s` fits are not supported", cls)
) {
  expect_error(
    table_regression(fit),
    regexp = head,
    fixed = TRUE,
    class = "spicy_unsupported_class"
  )
  expect_error(as_regression_frame(fit), class = "spicy_unsupported_class")
}

# The coefficient rows of a frame against a coefficient matrix of
# summary(): estimate, standard error and p-value, by term.
.expect_frame_matches <- function(fit, sm, est, se, p) {
  fr <- as_regression_frame(fit)$coefs
  expect_identical(fr$term, rownames(sm))
  expect_equal(fr$estimate, unname(sm[, est]), tolerance = 1e-8)
  expect_equal(fr$std_error, unname(sm[, se]), tolerance = 1e-8)
  expect_equal(fr$p_value, unname(sm[, p]), tolerance = 1e-8)
  expect_s3_class(table_regression(fit), "spicy_table")
}


# ---- Refused --------------------------------------------------------------

test_that("survival::clogit() is refused", {
  skip_if_not_installed("survival")
  # clogit() calls coxph() and strata() by their bare names.
  coxph <- survival::coxph
  strata <- survival::strata
  fit <- survival::clogit(
    case ~ spontaneous + induced + strata(stratum),
    data = infert
  )
  .expect_inherited_refusal(fit, "clogit")
})

test_that("a multi-state coxph is refused", {
  skip_if_not_installed("survival")
  d <- survival::mgus2
  d$etime <- ifelse(d$pstat == 0, d$futime, d$ptime)
  d$event <- factor(
    ifelse(d$pstat == 0, 2 * d$death, 1),
    0:2,
    labels = c("censor", "pcm", "death")
  )
  fit <- survival::coxph(
    survival::Surv(etime, event) ~ age,
    data = d,
    id = id
  )
  .expect_inherited_refusal(fit, "coxphms")
})

test_that("a coxph with a pspline() or a non-sparse frailty() term is refused", {
  skip_if_not_installed("survival")
  d <- .inh_lung()
  pspline <- survival::pspline
  frailty <- survival::frailty
  .expect_inherited_refusal(
    survival::coxph(
      survival::Surv(time, status) ~ pspline(age) + sex,
      data = d
    ),
    "coxph.penal",
    head = "A `coxph` fit with the term `pspline(age)` is not supported"
  )
  fit <- suppressWarnings(survival::coxph(
    survival::Surv(time, status) ~ age + frailty(inst, sparse = FALSE),
    data = d
  ))
  # The class is not named: a sparse frailty and a ridge() term are
  # `coxph.penal` fits too, and they keep their table.
  .expect_inherited_refusal(
    fit,
    "coxph.penal",
    head = "A `coxph` fit with the term `frailty(inst, sparse = FALSE)` is not supported"
  )
})

test_that("survey::svysurvreg() is refused", {
  skip_if_not_installed("survival")
  skip_if_not_installed("survey")
  d <- .inh_lung()
  d$w <- 1
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  fit <- survey::svysurvreg(survival::Surv(time, status) ~ age, design = des)
  .expect_inherited_refusal(fit, "svysurvreg")
})

test_that("a multivariate lm (mlm) and an aov fit are refused", {
  .expect_inherited_refusal(
    stats::lm(cbind(mpg, qsec) ~ wt + hp, data = mtcars),
    "mlm"
  )
  .expect_inherited_refusal(stats::aov(mpg ~ wt, data = mtcars), "aov")
})

test_that("nlme::nlme() and nlme::gnls() are refused", {
  skip_if_not_installed("nlme")
  fit <- nlme::nlme(
    height ~ SSasymp(age, Asym, R0, lrc),
    data = datasets::Loblolly,
    fixed = Asym + R0 + lrc ~ 1,
    random = Asym ~ 1,
    start = c(Asym = 103, R0 = -8.5, lrc = -3.3)
  )
  .expect_inherited_refusal(fit, "nlme")
  fit <- nlme::gnls(
    weight ~ SSlogis(Time, Asym, xmid, scal),
    data = nlme::Soybean,
    weights = nlme::varPower()
  )
  .expect_inherited_refusal(fit, "gnls")
})

test_that("rms::Rq() and rms::Gls() are refused", {
  skip_if_not_installed("rms")
  skip_if_not_installed("quantreg")
  skip_if_not_installed("nlme")
  .expect_inherited_refusal(rms::Rq(mpg ~ wt, data = mtcars), "Rq")
  .expect_inherited_refusal(rms::Gls(mpg ~ wt, data = mtcars), "Gls")
})

test_that("MASS::glmmPQL() is refused, and stays refused under fallback", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nlme")
  # A logistic fit: the lme table gave it the linear title, residual SD,
  # ICC and R-squared of its working response.
  fit <- suppressMessages(MASS::glmmPQL(
    y ~ trt + I(week > 2),
    random = ~ 1 | ID,
    family = stats::binomial,
    data = MASS::bacteria,
    verbose = FALSE
  ))
  .expect_inherited_refusal(fit, "glmmPQL")
  expect_error(
    table_regression(fit),
    "`lme4::glmer()` or `glmmTMB::glmmTMB()`",
    fixed = TRUE,
    class = "spicy_unsupported_class"
  )
  # The refusal, not the warning that `fallback` is ignored.
  expect_no_warning(expect_error(
    table_regression(fit, fallback = "parameters"),
    "working response",
    class = "spicy_unsupported_class"
  ))
})

test_that("the random-effect classes of mclogit and mclogit() are refused by name", {
  skip_on_cran()
  # Their classes, as mclogit 0.9.15 sets them: an lm frame once failed
  # inside on them ("missing value where TRUE/FALSE needed"). The real
  # fits were checked on 2026-12-17 (dev/decisions/2026-12-17-refus.md).
  # An mblogit() fit without random effects has its own frame since
  # 2026-12-18 (test-mblogit.R).
  fake <- function(cls) structure(list(), class = c(cls, "lm"))
  expect_null(spicy:::.inherited_subclass_reason(fake(c("mblogit", "mclogit"))))
  mmb <- fake(c("mmblogit", "mblogit", "mmclogit", "mclogit"))
  .expect_inherited_refusal(mmb, "mmblogit")
  expect_error(
    table_regression(mmb),
    paste0(
      "random-effect models of mclogit.*Without random effects, ",
      "`mclogit::mblogit\\(\\)` and `nnet::multinom\\(\\)` are supported"
    ),
    class = "spicy_unsupported_class"
  )
  # No tidier gives its interval on the z test of summary().
  expect_no_warning_except_deprecated(expect_error(
    table_regression(mmb, fallback = "broom"),
    class = "spicy_unsupported_class"
  ))
  mc <- fake("mclogit")
  .expect_inherited_refusal(mc, "mclogit")
  err <- expect_error(table_regression(mc), class = "spicy_unsupported_class")
  expect_match(conditionMessage(err), "conditional logit model", fixed = TRUE)
  expect_match(
    conditionMessage(err),
    '`fallback = "parameters"` builds the rows',
    fixed = TRUE
  )
  expect_no_match(conditionMessage(err), "multinom", fixed = TRUE)
  .expect_inherited_refusal(fake(c("mmclogit", "mclogit")), "mmclogit")
})

test_that("robustbase::nlrob() is refused by name", {
  skip_on_cran()
  # Its classes, c("nlrob", "nls"): the nls table gave it the title, note
  # and Gaussian AIC of nonlinear least squares. robustbase is not a
  # dependency of this test.
  fit <- structure(list(), class = c("nlrob", "nls"))
  .expect_inherited_refusal(fit, "nlrob")
  expect_error(
    table_regression(fit),
    "a robust nonlinear regression",
    fixed = TRUE,
    class = "spicy_unsupported_class"
  )
})

test_that("the subclasses measured on 2026-12-18 are refused by name", {
  skip_on_cran()
  # Their classes, as the packages set them. The real fits were run on
  # 2026-12-18 (dev/decisions/2026-12-18-sous-classes-liste-blanche.md:
  # lm.beta 1.7-2, lmPerm 2.1.6, segmented 2.3-0, brglm 0.7.3, arm 1.14,
  # gnm 1.1, gam 1.22-8, scam 1.2-23, mfp 1.5.5.1, gamlss 5.5-5); none of
  # these packages is a dependency.
  fake <- function(cls) structure(list(), class = cls)
  cases <- list(
    list(c("lm.beta", "lm"), "lm.beta", 'with `standardized = "basic"`'),
    list(c("lmp", "lm"), "lmp", "tested by permutation"),
    list(
      c("segmented", "lm"),
      "segmented",
      "in place of the estimated breakpoint"
    ),
    list(c("segmented", "glm", "lm"), "segmented", "broken-line regression"),
    list(c("brglm", "glm", "lm"), "brglm", "method = brglm2::brglmFit"),
    list(c("bayesglm", "glm", "lm"), "bayesglm", "`rstanarm::stan_glm()`"),
    list(c("gnm", "glm", "lm"), "gnm", "Without nonlinear terms"),
    list(c("Gam", "glm", "lm"), "Gam", "`mgcv::gam()`"),
    list(c("scam", "glm", "lm"), "scam", "shape-constrained"),
    list(c("mfp", "glm", "lm"), "mfp", "glm(fit$formula"),
    list(c("gamlss", "gam", "glm", "lm"), "gamlss", "one linear predictor")
  )
  for (cs in cases) {
    fit <- fake(cs[[1]])
    .expect_inherited_refusal(fit, cs[[2]])
    expect_error(
      table_regression(fit),
      cs[[3]],
      fixed = TRUE,
      class = "spicy_unsupported_class"
    )
  }
})

test_that("the remedy of an lm.beta fit gives its standardized coefficients", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- MASS::birthwt
  d$race <- factor(d$race, 1:3, c("white", "black", "other"))
  fit <- stats::lm(bwt ~ age + lwt + race + smoke, data = d)
  fr <- as_regression_frame(fit, standardized = "basic")$coefs
  beta <- fr[fr$estimate_type == "beta" & !is.na(fr$estimate), ]
  # lm.beta::lm.beta() multiplies each coefficient by sd(x) / sd(y), x the
  # column of the model matrix (lm.beta 1.7-2, source read and run on
  # 2026-12-18: -0.01415356 for age, 0.16773621 for lwt). Computed here on
  # the same fit: a closed form, at 1e-10.
  x <- stats::model.matrix(fit)[, -1L]
  by_hand <- stats::coef(fit)[-1L] *
    apply(x, 2L, stats::sd) /
    stats::sd(d$bwt)
  expect_equal(
    beta$estimate[match(names(by_hand), beta$term)],
    unname(by_hand),
    tolerance = 1e-10
  )
})

test_that("blme fits are refused by name", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # blme's classes are S4 subclasses of lme4's; blme is not a dependency,
  # so the classes are declared here, on a real lme4 fit.
  where <- new.env()
  on.exit(
    {
      removeClass("blmerMod", where = where)
      removeClass("bglmerMod", where = where)
    },
    add = TRUE
  )
  blmer <- setClass("blmerMod", contains = "lmerMod", where = where)
  bglmer <- setClass("bglmerMod", contains = "glmerMod", where = where)
  fit <- blmer(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy))
  .expect_inherited_refusal(fit, "blmerMod")
  expect_error(
    table_regression(fit),
    "`lme4::lmer()`, or with `rstanarm::stan_lmer()`",
    fixed = TRUE,
    class = "spicy_unsupported_class"
  )
  fit <- bglmer(lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = stats::binomial
  ))
  .expect_inherited_refusal(fit, "bglmerMod")
  expect_error(
    table_regression(fit),
    "a maximum-likelihood fit",
    fixed = TRUE,
    class = "spicy_unsupported_class"
  )
})

test_that("a survreg with a pspline() term is refused", {
  skip_on_cran()
  skip_if_not_installed("survival")
  pspline <- survival::pspline
  fit <- survival::survreg(
    survival::Surv(time, status) ~ pspline(age) + sex,
    data = .inh_lung()
  )
  .expect_inherited_refusal(
    fit,
    "survreg.penal",
    head = "A `survreg` fit with the term `pspline(age)` is not supported"
  )
})

test_that("survey::svyivreg() is refused", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("AER")
  data(api, package = "survey", envir = environment())
  des <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    fpc = ~fpc,
    data = apiclus1
  )
  fit <- survey::svyivreg(api00 ~ ell + meals | ell + emer, design = des)
  .expect_inherited_refusal(fit, "svyivreg")
})

# A class no one checked, put in front of a fit of each parent class: the
# refusal names it and its parent, and its remedy gives the parent table.
.expect_unverified_refusal <- function(fit, parent) {
  class(fit) <- c("spicyunchecked", class(fit))
  err <- expect_error(table_regression(fit), class = "spicy_unsupported_class")
  expect_match(
    conditionMessage(err),
    sprintf("The class `spicyunchecked` inherits from `%s`", parent),
    fixed = TRUE
  )
  expect_error(as_regression_frame(fit), class = "spicy_unsupported_class")
  class(fit) <- setdiff(class(fit), "spicyunchecked")
  expect_s3_class(table_regression(fit), "spicy_table")
}

test_that("an unchecked subclass is refused for every parent class", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nlme")
  skip_if_not_installed("survival")
  skip_if_not_installed("mgcv")
  d <- MASS::birthwt
  .expect_unverified_refusal(stats::lm(bwt ~ age + lwt, data = d), "lm")
  .expect_unverified_refusal(
    stats::glm(low ~ age + lwt, data = d, family = stats::binomial),
    "glm"
  )
  .expect_unverified_refusal(
    stats::nls(
      density ~ SSlogis(log(conc), Asym, xmid, scal),
      data = subset(datasets::DNase, Run == 1)
    ),
    "nls"
  )
  .expect_unverified_refusal(
    nlme::lme(distance ~ age, random = ~ 1 | Subject, data = nlme::Orthodont),
    "lme"
  )
  .expect_unverified_refusal(
    nlme::gls(distance ~ age, data = nlme::Orthodont),
    "gls"
  )
  .expect_unverified_refusal(
    mgcv::gam(bwt ~ s(lwt) + smoke, data = d),
    "gam"
  )
  .expect_unverified_refusal(
    survival::coxph(survival::Surv(time, status) ~ age, data = .inh_lung()),
    "coxph"
  )
  .expect_unverified_refusal(
    survival::survreg(survival::Surv(time, status) ~ age, data = .inh_lung()),
    "survreg"
  )
  .expect_unverified_refusal(
    MASS::polr(Sat ~ Infl, weights = Freq, data = MASS::housing, Hess = TRUE),
    "polr"
  )
  # Two unchecked classes: the remedy names both.
  fit <- stats::lm(bwt ~ age, data = d)
  class(fit) <- c("a1", "a2", class(fit))
  expect_error(
    table_regression(fit),
    'class(fit) <- setdiff(class(fit), c("a1", "a2"))',
    fixed = TRUE,
    class = "spicy_unsupported_class"
  )
})

test_that("an unchecked S4 subclass of lme4 is refused, without the class() remedy", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  where <- new.env()
  on.exit(removeClass("spicyuncheckedS4", where = where), add = TRUE)
  gen <- setClass("spicyuncheckedS4", contains = "lmerMod", where = where)
  fit <- gen(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy))
  .expect_inherited_refusal(fit, "spicyuncheckedS4")
  err <- expect_error(table_regression(fit), class = "spicy_unsupported_class")
  expect_match(conditionMessage(err), "inherits from `lmerMod`", fixed = TRUE)
  expect_no_match(conditionMessage(err), "setdiff", fixed = TRUE)
})

test_that("an unchecked subclass is refused by every entry of table_regression()", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("parameters")
  d <- MASS::birthwt
  m1 <- stats::lm(bwt ~ age, data = d)
  m2 <- stats::lm(bwt ~ age + lwt, data = d)
  class(m2) <- c("spicyunchecked", class(m2))
  g <- stats::glm(low ~ age + lwt, data = d, family = stats::binomial)
  class(g) <- c("spicyunchecked", class(g))
  for (call in list(
    quote(table_regression(list(m1, m2))),
    quote(table_regression(list(m1, m2), nested = TRUE)),
    quote(table_regression(m2, show_columns = c("b", "ame"))),
    quote(table_regression(g, show_columns = c("b", "ame")))
  )) {
    expect_error(
      eval(call),
      "`spicyunchecked` fits are not supported",
      fixed = TRUE,
      class = "spicy_unsupported_class"
    )
  }
})

test_that("a refused object in a list of models is refused", {
  expect_error(
    table_regression(list(
      stats::lm(mpg ~ wt, data = mtcars),
      stats::aov(mpg ~ wt, data = mtcars)
    )),
    class = "spicy_unsupported_class"
  )
})


# ---- Kept -----------------------------------------------------------------

test_that("a coxph with a sparse frailty keeps its table, without RMST or risk difference", {
  skip_if_not_installed("survival")
  frailty <- survival::frailty
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + frailty(inst),
    data = .inh_lung()
  )
  sm <- summary(fit)$coefficients
  .expect_frame_matches(fit, sm["age", , drop = FALSE], "coef", "se(coef)", "p")
  expect_error(
    table_regression(
      fit,
      show_columns = c("b", "rmst"),
      tau = 300,
      boot_n = 10
    ),
    regexp = "frailty term",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(
      fit,
      show_columns = c("b", "risk_diff"),
      at_time = 300,
      boot_n = 10
    ),
    regexp = "frailty term",
    class = "spicy_invalid_input"
  )
})

test_that("a coxph with a ridge() term keeps its table", {
  skip_if_not_installed("survival")
  ridge <- survival::ridge
  fit <- survival::coxph(
    survival::Surv(time, status) ~ ridge(age, sex, theta = 1),
    data = .inh_lung()
  )
  .expect_frame_matches(fit, summary(fit)$coefficients, "coef", "se(coef)", "p")
})

test_that("a glm with a family object from MASS or statmod keeps its table", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("statmod")
  fit <- stats::glm(
    carb ~ wt,
    family = MASS::negative.binomial(2),
    data = mtcars
  )
  .expect_frame_matches(
    fit,
    summary(fit)$coefficients,
    "Estimate",
    "Std. Error",
    "Pr(>|t|)"
  )
  fit <- stats::glm(
    mpg ~ wt,
    family = statmod::tweedie(var.power = 1.5, link.power = 0),
    data = mtcars
  )
  .expect_frame_matches(
    fit,
    summary(fit)$coefficients,
    "Estimate",
    "Std. Error",
    "Pr(>|t|)"
  )
})

# The verified subclasses (.VERIFIED_SUBCLASSES): the table is the one of
# their own summary().

test_that("the subclasses of the list keep the table of their summary()", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- MASS::birthwt
  # forecast::tslm(), dynlm::dynlm() and rsm::rsm() return an lm fit with
  # their class in front, and their summary() gives the coefficients of
  # summary.lm(): equal at 1e-16 on the real fits of 2026-12-18 (forecast
  # 8, dynlm 0.3-6, rsm 2.10-6). None is a dependency.
  for (cls in c("tslm", "dynlm", "rsm")) {
    fit <- stats::lm(bwt ~ age + lwt + smoke, data = d)
    class(fit) <- c(cls, class(fit))
    .expect_frame_matches(
      fit,
      stats::coef(stats::summary.lm(fit)),
      "Estimate",
      "Std. Error",
      "Pr(>|t|)"
    )
  }
  # logbin::logbin(): a log-binomial glm, equal to summary.logbin() at 0
  # on the real fit (logbin 2.0.6).
  fit <- stats::glm(
    low ~ smoke + ht,
    data = d,
    family = stats::binomial(link = "log"),
    start = c(-1, 0, 0)
  )
  class(fit) <- c("logbin", class(fit))
  .expect_frame_matches(
    fit,
    stats::coef(stats::summary.glm(fit)),
    "Estimate",
    "Std. Error",
    "Pr(>|z|)"
  )
})

test_that("a survreg with a ridge() term keeps its table", {
  skip_on_cran()
  skip_if_not_installed("survival")
  ridge <- survival::ridge
  fit <- survival::survreg(
    survival::Surv(time, status) ~ ridge(age, sex, theta = 1),
    data = .inh_lung()
  )
  expect_s3_class(fit, "survreg.penal")
  sm <- summary(fit)$table
  .expect_frame_matches(
    fit,
    sm[rownames(sm) != "Log(scale)", , drop = FALSE],
    "Value",
    "Std. Error",
    "p"
  )
})

test_that("bam, replicate-weight survey fits and an ML brnb keep their table", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  skip_if_not_installed("brglm2")
  skip_if_not_installed("MASS")
  d <- MASS::birthwt
  fit <- mgcv::bam(bwt ~ s(lwt) + smoke, data = d)
  .expect_frame_matches(fit, summary(fit)$p.table, 1, 2, 4)
  rdes <- survey::as.svrepdesign(
    survey::svydesign(ids = ~1, weights = ~1, data = d),
    type = "JK1"
  )
  fit <- survey::svyglm(
    low ~ age + smoke,
    design = rdes,
    family = stats::quasibinomial
  )
  expect_s3_class(fit, "svrepglm")
  .expect_frame_matches(fit, summary(fit)$coefficients, 1, 2, 4)
  lu <- .inh_lung()
  lu$w <- 1
  rdes <- survey::as.svrepdesign(
    survey::svydesign(ids = ~1, weights = ~w, data = lu),
    type = "JK1"
  )
  fit <- survey::svycoxph(
    survival::Surv(time, status) ~ age + sex,
    design = rdes
  )
  expect_s3_class(fit, "svrepcoxph")
  expect_s3_class(table_regression(fit), "spicy_table")
  fit <- brglm2::brnb(ftv ~ age + smoke, data = d, type = "ML")
  .expect_frame_matches(fit, summary(fit)$coefficients, 1, 2, 4)
})
