# The note says which AME a mixed model gets: the average slope of the
# conditional predictions, each observation with the estimated random
# effects of its groups, held fixed in the standard errors. Not said for
# an identity link with random intercepts only, whose AME does not depend
# on the random effects, nor when no AME column is shown.

am_data <- function() {
  set.seed(5)
  n <- 240
  d <- data.frame(x = rnorm(n), g = factor(sample(letters[1:8], n, TRUE)))
  u <- rnorm(8, 0, 0.6)[as.integer(d$g)]
  s <- rnorm(8, 0, 0.3)[as.integer(d$g)]
  d$yb <- rbinom(n, 1, plogis(0.3 + 0.8 * d$x + u))
  d$y <- 1 + (0.5 + s) * d$x + u + rnorm(n)
  d
}

am_note <- function(
  m,
  show_columns = c("b", "se", "ame", "ame_se"),
  ame_re = "conditional"
) {
  out <- utils::capture.output(print(suppressWarnings(suppressMessages(
    table_regression(m, show_columns = show_columns, ame_re = ame_re)
  ))))
  paste(out, collapse = "\n")
}

am_sentence <- "AME of a mixed model: conditional on the estimated random effects, held fixed in the standard errors."
am_marginal <- "AME of a mixed model: averaged over the normal distribution of the random effects (Gauss-Hermite quadrature), with the variance parameters in the delta-method standard errors."
am_zero <- "AME of a mixed model: with every random effect set to zero."

test_that("a logit glmer with an AME column: the sentence", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- am_data()
  fit <- lme4::glmer(yb ~ x + (1 | g), d, family = binomial)
  expect_match(am_note(fit), am_sentence, fixed = TRUE)
})

test_that("the sentence of each `ame_re`, by model when they differ", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- am_data()
  fit <- lme4::glmer(yb ~ x + (1 | g), d, family = binomial)
  expect_match(am_note(fit, ame_re = NULL), am_marginal, fixed = TRUE)
  expect_match(am_note(fit, ame_re = "zero"), am_zero, fixed = TRUE)
  # A random-slope lmer: at zero (the marginal AME of an identity link),
  # nothing to say.
  rs <- lme4::lmer(y ~ x + (x | g), d)
  expect_no_match(
    am_note(rs, ame_re = NULL),
    "AME of a mixed model",
    fixed = TRUE
  )
  # A zero-inflated glmmTMB keeps the conditional AME: the sentences
  # differ, so each opens with its model.
  skip_if_not_installed("glmmTMB")
  d$cnt <- rpois(nrow(d), exp(0.2 + 0.3 * d$x))
  zi <- glmmTMB::glmmTMB(
    cnt ~ x + (1 | g),
    ziformula = ~1,
    family = poisson,
    data = d
  )
  out <- am_note(list(fit, zi), ame_re = NULL)
  expect_match(out, paste0("Model 1: ", am_marginal), fixed = TRUE)
  expect_match(out, "Model 2: AME of a mixed model: conditional", fixed = TRUE)
})

test_that("a random-intercept lmer: no sentence; a random slope: the sentence", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- am_data()
  ri <- lme4::lmer(y ~ x + (1 | g), d)
  expect_no_match(am_note(ri), "AME of a mixed model", fixed = TRUE)
  rs <- lme4::lmer(y ~ x + (x | g), d)
  expect_match(am_note(rs), am_sentence, fixed = TRUE)
})

test_that("a glm beside a glmer: the sentence once", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- am_data()
  out <- am_note(list(
    glm(yb ~ x, binomial, d),
    lme4::glmer(yb ~ x + (1 | g), d, family = binomial)
  ))
  expect_equal(
    lengths(regmatches(
      out,
      gregexpr("AME of a mixed model", out, fixed = TRUE)
    )),
    1
  )
})

test_that("a random-slope lmer beside a glmer: the sentence names its model", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- am_data()
  out <- am_note(
    list(
      lme4::lmer(y ~ x + (x | g), d),
      lme4::glmer(yb ~ x + (1 | g), d, family = binomial)
    ),
    ame_re = NULL
  )
  expect_match(out, paste0("Model 2: ", am_marginal), fixed = TRUE)
  expect_no_match(out, "Model 1: AME of a mixed model", fixed = TRUE)
  expect_equal(
    lengths(regmatches(
      out,
      gregexpr("AME of a mixed model", out, fixed = TRUE)
    )),
    1
  )
})

test_that("the sentence in French", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  withr::local_options(spicy.language = "fr")
  d <- am_data()
  fit <- lme4::glmer(yb ~ x + (1 | g), d, family = binomial)
  expect_match(
    am_note(fit),
    paste0(
      "AME d'un modèle mixte\u00A0: conditionnel aux effets ",
      "aléatoires estimés, tenus pour fixes dans les erreurs standards."
    ),
    fixed = TRUE
  )
})

test_that("no AME column: no sentence", {
  skip_if_not_installed("lme4")
  d <- am_data()
  fit <- lme4::glmer(yb ~ x + (1 | g), d, family = binomial)
  expect_no_match(
    am_note(fit, show_columns = c("b", "se", "p")),
    "AME of a mixed model",
    fixed = TRUE
  )
})

test_that("a logit glmmTMB gets the sentence too", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  d <- am_data()
  fit <- glmmTMB::glmmTMB(yb ~ x + (1 | g), d, family = binomial)
  expect_match(am_note(fit), am_sentence, fixed = TRUE)
})

test_that("a glmmTMB with random effects in the zi part only: the conditional sentence", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  # The delta method does not hold these random effects.
  fit <- glmmTMB::glmmTMB(
    TICKS ~ YEAR,
    ziformula = ~ (1 | LOCATION),
    family = poisson,
    data = lme4::grouseticks
  )
  note <- am_note(fit, show_columns = c("b", "ame"), ame_re = NULL)
  expect_match(note, sub(", held .*", ".", am_sentence), fixed = TRUE)
  expect_no_match(note, am_marginal, fixed = TRUE)
  expect_no_match(note, am_zero, fixed = TRUE)
})

test_that("an identity link with a zero-inflation: the sentence", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  d <- am_data()
  d$y[d$yb == 0] <- 0
  fit <- glmmTMB::glmmTMB(y ~ x + (1 | g), d, ziformula = ~x)
  expect_match(am_note(fit), am_sentence, fixed = TRUE)
  expect_match(am_note(fit, ame_re = "zero"), am_zero, fixed = TRUE)
})

test_that("a multilevel brms fit: the sentence without the standard errors", {
  .skip_unless_local_stan()
  skip_if_not_installed("brms")
  skip_if_not_installed("posterior")
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  fit <- .stan_cached_fit(
    "brms_multilevel",
    .STAN_CACHE_PKGS_BRMS,
    function() {
      set.seed(5)
      brms::brm(
        Reaction ~ Days + (1 | Subject),
        data = lme4::sleepstudy,
        chains = 1,
        iter = 400,
        refresh = 0,
        silent = 2,
        backend = "rstan"
      )
    }
  )
  cols <- c("b", "ame")
  # Identity link, random intercepts only: no sentence.
  expect_no_match(am_note(fit, cols), "AME of a mixed model", fixed = TRUE)
  # Read as a model with a random slope, the Bayesian sentence, which
  # stops before the standard errors: the draws carry the group-level
  # uncertainty.
  local_mocked_bindings(
    find_random_slopes = function(...) list(random = "Days"),
    .package = "insight"
  )
  out <- am_note(fit, cols)
  expect_match(
    out,
    "AME of a mixed model: conditional on the estimated group-level effects.",
    fixed = TRUE
  )
  expect_no_match(out, "held fixed", fixed = TRUE)
})

test_that("a frame without a fit or without AME rows is not a mixed AME", {
  fr <- as_regression_frame(lm(mpg ~ wt, mtcars))
  expect_identical(.ame_mixed_kind(fr), NA_character_)
})

test_that("the AME beside the coefficient of a transformed predictor names its unit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  bw <- MASS::birthwt
  cols <- c("b", "ame")
  unit <- "AME of a transformed predictor: per unit of the variable itself."
  any_unit <- "transformed predictor"
  # The unit the sentence states: the slope in lwt, B / lwt on average.
  fit <- lm(bwt ~ log(lwt) + age, data = bw)
  out <- table_regression(fit, show_columns = cols, output = "long")
  expect_equal(
    out$estimate[out$estimate_type == "ame" & out$term == "log(lwt)"],
    coef(fit)[["log(lwt)"]] * mean(1 / bw$lwt),
    tolerance = 1e-5
  )
  expect_match(am_note(fit, cols), unit, fixed = TRUE)
  expect_match(
    am_note(lm(bwt ~ scale(lwt) + age, data = bw), cols),
    unit,
    fixed = TRUE
  )
  # Said under "sd" for a standard deviation.
  sd_note <- utils::capture.output(print(
    table_regression(fit, show_columns = cols, ame_type = "sd")
  ))
  expect_match(
    paste(sd_note, collapse = "\n"),
    "AME of a transformed predictor: per standard deviation of the variable itself.",
    fixed = TRUE
  )
  # Said for one-column matrices that transform, not for one that does not.
  one <- function(...) cbind(...)
  for (f in list(bwt ~ cbind(lwt) + age, bwt ~ one(lwt) + age)) {
    expect_match(am_note(lm(f, data = bw), cols), "average slope", fixed = TRUE)
    expect_no_match(am_note(lm(f, data = bw), cols), any_unit, fixed = TRUE)
  }
  for (f in list(
    bwt ~ scale(lwt) + age,
    bwt ~ poly(lwt, 1) + age,
    bwt ~ cbind(lwt = log(lwt)) + age,
    bwt ~ cbind(log(lwt)) + age
  )) {
    expect_match(am_note(lm(f, data = bw), cols), unit, fixed = TRUE)
  }
  # A function that gives its transformed column the name of its argument.
  named <- function(x) matrix(log(x), dimnames = list(NULL, "lwt"))
  expect_match(
    am_note(lm(bwt ~ named(lwt) + age, data = bw), cols),
    unit,
    fixed = TRUE
  )
  # Not said: no AME, no transform, or an AME on a row of its own.
  expect_no_match(am_note(fit, c("b", "se")), any_unit, fixed = TRUE)
  for (f in list(
    bwt ~ lwt + factor(race),
    bwt ~ lwt + I(lwt^2),
    bwt ~ poly(lwt, 2) + age,
    bwt ~ log(lwt / age)
  )) {
    expect_no_match(am_note(lm(f, data = bw), cols), any_unit, fixed = TRUE)
  }
  skip_if_not_installed("nnet")
  mn <- nnet::multinom(factor(race) ~ log(lwt), data = bw, trace = FALSE)
  expect_match(am_note(mn, cols), unit, fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    am_note(fit, cols),
    "AME d'un pr\u00E9dicteur transform\u00E9\u00A0: par unit\u00E9 de la variable elle-m\u00EAme.",
    fixed = TRUE
  )
})

test_that("a frame without the position of its levels shows no transform", {
  expect_false(.ame_beside_transform(NULL))
})

test_that("the AME of a variable of one term sits on the row of that term", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  d$slow <- as.integer(d$Reaction > 300)
  ame_of <- function(fit) {
    out <- broom::tidy(table_regression(fit, show_columns = c("b", "ame")))
    out[out$estimate_type %in% "ame", ]
  }
  for (term in c("log(Days + 1)", "sqrt(Days + 2)", "I(Days^2)")) {
    f <- stats::reformulate(term, "Reaction")
    fits <- list(
      lm(f, data = d),
      glm(stats::update(f, slow ~ .), data = d, family = binomial),
      lme4::lmer(stats::update(f, . ~ . + (1 | Subject)), data = d)
    )
    for (fit in fits) {
      ame <- ame_of(fit)
      ref <- if (inherits(fit, "merMod")) {
        marginaleffects::avg_slopes(fit, re.form = NA)
      } else {
        marginaleffects::avg_slopes(fit)
      }
      expect_equal(ame$term, term)
      expect_equal(ame$estimate, ref$estimate, tolerance = 1e-5)
      expect_equal(ame$std.error, ref$std.error, tolerance = 1e-3)
    }
  }
  # Several terms, or a term of two variables: the variable keeps its row.
  d$z <- d$Days + as.integer(d$Subject)
  expect_true("Days" %in% ame_of(lm(Reaction ~ log(Days + 1) * z, d))$term)
  expect_true("Days" %in% ame_of(lm(Reaction ~ Days + I(Days^2), d))$term)
  expect_setequal(ame_of(lm(Reaction ~ I(Days * z), d))$term, c("Days", "z"))
})

test_that("the AME of a multinom term sits on the row of each outcome", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  fit <- nnet::multinom(
    factor(gear) ~ log(wt + 1),
    data = mtcars,
    trace = FALSE,
    maxit = 500
  )
  out <- broom::tidy(table_regression(fit, show_columns = c("b", "ame")))
  expect_false(any(grepl("wt$", out$term)))
  ame <- out$term[out$estimate_type %in% "ame"]
  expect_true(all(grepl("log(wt + 1)", ame, fixed = TRUE)))
})

test_that("the AME of a column of a matrix term sits on the row of that column", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  # The first-order term of a response surface (rsm) is a cbind().
  FO <- function(...) cbind(...)
  PQ <- function(x1, x2) cbind(`x1^2` = x1^2, `x2^2` = x2^2)
  cube <- function(x1, z) cbind(x1 = x1^3, z)
  d <- data.frame(
    x1 = sin(1:90),
    x2 = cos((1:90) * 1.7),
    z = (1:90) %% 7,
    id = rep(1:15, 6)
  )
  d$y <- 1 + d$x1 - 0.5 * d$x2 + d$x1^2 + 0.1 * d$z + sin((1:90) * 2.3)
  d$yb <- as.integer(d$y > 1.5)
  d$k <- factor((1:90 + d$id) %% 3)
  cols <- c("b", "ame", "ame_se")
  on <- c("FO(x1, x2)x1", "FO(x1, x2)x2")
  long <- function(fit, ...) {
    table_regression(fit, show_columns = cols, output = "long", ...)
  }
  # Identity link: the AME of x1 is the coefficient of its column, under a
  # cluster-robust matrix too (the contrast route of the lm).
  fit <- lm(y ~ FO(x1, x2) + z, data = d)
  for (out in list(
    long(fit),
    long(fit, vcov = "CR2", cluster = d$id)
  )) {
    ame <- out[out$estimate_type %in% "ame", ]
    b <- out[out$estimate_type %in% "B", ]
    expect_setequal(ame$term, c(on, "z"))
    at <- match(ame$term, b$term)
    expect_equal(ame$estimate, b$estimate[at], tolerance = 1e-6)
    expect_equal(ame$std.error, b$std.error[at], tolerance = 1e-5)
  }
  # One line per column, no sentence on a transform.
  shown <- utils::capture.output(print(
    table_regression(fit, show_columns = cols)
  ))
  expect_length(grep("^ *x[12] ", shown), 2L)
  expect_no_match(paste(shown, collapse = "\n"), "transformed predictor")
  # The quantity is named when no other AME is there to name it.
  expect_match(
    am_note(lm(y ~ FO(x1, x2), data = d), cols),
    "AME of a continuous predictor: average slope",
    fixed = TRUE
  )
  # Not for a factor with a level named after it, alone in the model.
  d$treatment <- factor(rep(c("control", "treatment"), 45))
  for (f in list(y ~ treatment, y ~ factor(treatment))) {
    note <- am_note(lm(f, data = d), cols)
    expect_match(note, "average marginal effect", fixed = TRUE)
    expect_no_match(note, "average slope", fixed = TRUE)
  }
  ame_terms <- function(fit) {
    out <- long(fit)
    out$term[out$estimate_type %in% "ame"]
  }
  # The variable in other terms as well, as `x1` in `x1 + I(x1^2)`.
  fit2 <- lm(y ~ FO(x1, x2) + PQ(x1, x2), data = d)
  expect_setequal(ame_terms(fit2), on)
  expect_setequal(
    ame_terms(glm(yb ~ FO(x1, x2), data = d, family = binomial)),
    on
  )
  # A column under another name, or two such terms: a row of its own.
  expect_setequal(
    ame_terms(lm(y ~ cbind(a = x1, x2 = z), data = d)),
    c("x1", "z")
  )
  expect_setequal(
    ame_terms(lm(y ~ FO(x1, x2) + cube(x1, z), data = d)),
    c("x1", "FO(x1, x2)x2", "cube(x1, z)z")
  )
})

test_that("the frame route sets the AME of a matrix column on its row too", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  skip_if_not_installed("broom")
  on <- c("cbind(wt, hp)wt", "cbind(wt, hp)hp")
  cols <- c("b", "ame")
  coefs <- as_regression_frame(
    MASS::rlm(mpg ~ cbind(wt, hp), data = mtcars),
    show_columns = cols
  )$coefs
  ame <- coefs[coefs$estimate_type == "ame", ]
  b <- coefs[match(on, coefs$term), ]
  expect_identical(ame$term, on[match(ame$label, c("wt", "hp"))])
  expect_setequal(ame$label, c("wt", "hp"))
  expect_equal(
    ame$estimate[match(on, ame$term)],
    b$estimate,
    tolerance = 1e-6
  )
  expect_identical(unique(ame$parent_var), "cbind(wt, hp)")
  # One row per outcome, none of its own for wt or hp.
  d <- transform(mtcars, hp = hp / 100)
  fit <- nnet::multinom(factor(gear) ~ cbind(wt, hp), data = d, trace = FALSE)
  out <- broom::tidy(table_regression(fit, show_columns = cols))
  ame <- out$term[out$estimate_type %in% "ame"]
  expect_length(ame, 6L)
  expect_true(all(grepl("cbind(wt, hp)", ame, fixed = TRUE)))
})

test_that("a GEE has no random effects: no sentence", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  skip_if_not_installed("marginaleffects")
  d <- am_data()
  d <- d[order(d$g), ]
  for (fit in list(
    geepack::geeglm(yb ~ x, family = binomial, data = d, id = g),
    geepack::geeglm(y ~ x, data = d, id = g)
  )) {
    # insight calls it mixed.
    expect_true(insight::is_mixed_model(fit))
    out <- am_note(fit, ame_re = NULL)
    expect_match(out, nb("AME = average marginal effect"), fixed = TRUE)
    expect_no_match(out, "mixed model", fixed = TRUE)
  }
})

test_that("the sentence is for the classes the registry gives random effects", {
  skip_on_cran()
  # A frame that shows an AME, with the fit of each class.
  kind <- function(id) {
    .ame_mixed_kind(structure(
      list(
        coefs = data.frame(estimate_type = "ame", estimate = 1),
        info = list()
      ),
      fit = .class_fixture(id)
    ))
  }
  expect_identical(kind("glmer"), "note_ame_mixed_marginal")
  for (id in c("geeglm", "mmrm", "clmm", "plm_random", "gls")) {
    expect_length(.reg_ame_re_values(.CLASS_FIXTURES[[id]]$class), 0L)
    expect_identical(kind(id), NA_character_, label = id)
  }
})
