# Follow-ups to the three blocks of 2026-11-19: the smooth terms of a GAM,
# the precision of a betareg and the error terms of a selection model
# (dev/decisions/2026-11-19-gam-smooth-terms-block.md,
# 2026-11-19-betareg-precision-block.md, 2026-11-19-selection-error-terms.md).

fu_pima <- function() {
  rbind(MASS::Pima.tr, MASS::Pima.te)
}

fu_gam <- function() {
  mgcv::gam(
    type ~ s(age) + bmi + glu + npreg,
    family = stats::binomial,
    data = fu_pima(),
    method = "REML"
  )
}

fu_mroz <- function() {
  e <- new.env()
  utils::data("Mroz87", package = "sampleSelection", envir = e)
  d <- e$Mroz87
  d$kids <- d$kids5 + d$kids618 > 0
  d
}

fu_selection <- function(two_step = FALSE) {
  f <- if (two_step) sampleSelection::heckit else sampleSelection::selection
  f(
    lfp ~ age + I(age^2) + faminc + kids + educ,
    wage ~ exper + I(exper^2) + educ + city,
    data = fu_mroz()
  )
}

fu_terms <- function(tb) {
  as.data.frame(tb)$term
}

# ---- 1. A pattern of `keep` / `drop` equal to a term name ---------------

test_that("keep and drop select a term by its exact name", {
  set.seed(1)
  d <- data.frame(
    bili = stats::rexp(60),
    age = stats::runif(60, 20, 80),
    cyl = factor(sample(c(4, 6, 8), 60, TRUE))
  )
  d$y <- stats::rnorm(60)
  fit <- lm(y ~ log(bili) + I(age^2) + factor(cyl), data = d)
  long <- function(...) {
    fu_terms(table_regression(fit, output = "long", ...))
  }
  expect_no_warning(kept <- long(keep = "log(bili)"))
  expect_setequal(setdiff(kept, "(Intercept)"), "log(bili)")
  expect_no_warning(kept <- long(keep = "I(age^2)"))
  expect_setequal(setdiff(kept, "(Intercept)"), "I(age^2)")
  expect_no_warning(kept <- long(keep = "factor(cyl)8"))
  expect_setequal(setdiff(kept, "(Intercept)"), "factor(cyl)8")
  expect_no_warning(dropped <- long(drop = "log(bili)"))
  expect_false("log(bili)" %in% dropped)
  expect_true("I(age^2)" %in% dropped)
  # An ordinary regular expression is unchanged.
  expect_setequal(
    setdiff(long(keep = "^factor"), "(Intercept)"),
    c("factor(cyl)4", "factor(cyl)6", "factor(cyl)8")
  )
  # A pattern that is a name and a regular expression finding other terms
  # keeps the union.
  fit2 <- lm(mpg ~ wt + I(wt^2), data = mtcars)
  expect_setequal(
    setdiff(
      fu_terms(table_regression(fit2, keep = "wt", output = "long")),
      "(Intercept)"
    ),
    c("wt", "I(wt^2)")
  )
})

test_that("keep selects a smooth term by its mgcv label", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("MASS")
  tb <- table_regression(fu_gam(), keep = "s(age)", output = "long")
  expect_setequal(setdiff(fu_terms(tb), "(Intercept)"), "s(age)")
})

test_that("a term name that is no regular expression selects its term", {
  d <- data.frame(y = stats::rnorm(20), x = stats::rnorm(20))
  names(d)[2] <- "a("
  fit <- lm(y ~ `a(`, data = d)
  nm <- names(stats::coef(fit))[2]
  expect_false(spicy:::.is_valid_perl_regex(nm))
  expect_no_warning(tb <- table_regression(fit, keep = nm, output = "long"))
  expect_true(nm %in% fu_terms(tb))
  expect_false(
    nm %in% fu_terms(table_regression(fit, drop = nm, output = "long"))
  )
  # Neither a name nor a regular expression: refused, in the name of the
  # function called.
  err <- expect_error(
    table_regression(fit, keep = "("),
    "term names or regular expressions",
    class = "spicy_invalid_input"
  )
  expect_identical(rlang::call_name(conditionCall(err)), "table_regression")
  expect_match(conditionMessage(err), "\"(\" is neither", fixed = TRUE)
  # Two of them, in `drop`: one sentence, in the plural.
  expect_error(
    table_regression(fit, drop = c("(", "[")),
    "`drop` must hold term names or regular expressions; \"(\", \"[\" are neither.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

# ---- 2. `labels` renames the rows of a block -----------------------------

# The row names of the console table.
fu_rows <- function(tb) {
  out <- utils::capture.output(print(tb))
  trimws(sub("│.*$", "", out))
}

# The "The terms of this table: ..." sentence of a warning.
fu_terms_sentence <- function(w) {
  sub(".*(The terms of this table: .*)$", "\\1", conditionMessage(w))
}

test_that("labels renames a smooth term, and its warning lists keep's terms", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("MASS")
  fit <- fu_gam()
  tb <- expect_no_warning(table_regression(
    fit,
    labels = c("s(age)" = "Age (smooth)")
  ))
  expect_true("Age (smooth)" %in% fu_rows(tb))
  expect_false("s(age)" %in% fu_rows(tb))
  # The flat layout names it too, without the indent of a block row.
  flat <- table_regression(
    fit,
    labels = c("s(age)" = "Age (smooth)"),
    factor_layout = "flat"
  )
  expect_true("Age (smooth)" %in% flat$Variable)
  expect_true("  Age (smooth)" %in% tb$Variable)
  # One list of terms for the two warnings.
  w_lab <- expect_warning(
    table_regression(fit, labels = c(nope = "x")),
    class = "spicy_unknown_name"
  )
  w_keep <- expect_warning(
    table_regression(fit, keep = "nope"),
    class = "spicy_no_match"
  )
  expect_identical(fu_terms_sentence(w_lab), fu_terms_sentence(w_keep))
  expect_match(conditionMessage(w_lab), "\"s(age)\"", fixed = TRUE)
  expect_no_match(conditionMessage(w_lab), "s(age).1", fixed = TRUE)
})

test_that("labels renames the Precision and Error terms rows", {
  skip_if_not_installed("betareg")
  skip_if_not_installed("sampleSelection")
  e <- new.env()
  utils::data("FoodExpenditure", package = "betareg", envir = e)
  fe <- e$FoodExpenditure
  fe$share <- fe$food / fe$income
  beta <- betareg::betareg(share ~ income + persons | persons, data = fe)
  tb <- expect_no_warning(table_regression(
    beta,
    labels = c("Precision::persons" = "Household size", persons = "Persons")
  ))
  expect_true(all(c("Household size", "Persons") %in% fu_rows(tb)))
  for (two_step in c(FALSE, TRUE)) {
    fit <- fu_selection(two_step)
    lab <- c(rho = "Rho", sigma = "Sigma", invMillsRatio = "Lambda")
    if (!two_step) {
      lab <- lab[1:2]
    }
    tb <- expect_no_warning(table_regression(
      fit,
      labels = lab
    ))
    expect_true(all(unname(lab) %in% fu_rows(tb)))
  }
})

# ---- 3. The equations of a selection model in French ---------------------

test_that("the selection and outcome sub-rows follow the table language", {
  skip_if_not_installed("sampleSelection")
  skip_if_not_installed("broom")
  fit <- fu_selection()
  # Beside another model, the equations are sub-rows (alone, they are
  # column groups: test-regression_frame_flexsurv_selection.R).
  fits <- list(A = fit, B = fit)
  withr::local_options(spicy.language = "fr")
  rows <- fu_rows(table_regression(fits))
  expect_true(all(c("sélection", "résultat") %in% rows))
  expect_false(any(c("selection", "outcome") %in% rows))
  # The terms stay the names of coef(): keep, drop and tidy() read them.
  td <- broom::tidy(table_regression(fit))
  expect_true(all(c("selection: age", "outcome: exper") %in% td$term))
  kept <- table_regression(fits, keep = "selection: age", output = "long")
  expect_true("selection: age" %in% fu_terms(kept))
  expect_false("outcome: exper" %in% fu_terms(kept))
  withr::local_options(spicy.language = NULL)
  rows <- fu_rows(table_regression(fits))
  expect_true(all(c("selection", "outcome") %in% rows))
})

# ---- 4. The sentence on the components left on the link scale -----------

# The printed table on one line, its line breaks read as spaces.
fu_print <- function(tb) {
  gsub(" +", " ", paste(utils::capture.output(print(tb)), collapse = " "))
}

test_that("the not-exponentiated sentence names the component rows", {
  skip_if_not_installed("pscl")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("betareg")
  e <- new.env()
  utils::data("bioChemists", package = "pscl", envir = e)
  utils::data("FoodExpenditure", package = "betareg", envir = e)
  fe <- e$FoodExpenditure
  fe$share <- fe$food / fe$income
  fits <- list(
    # A probit zero part: a logit one is exponentiated, as odds ratios.
    pscl::zeroinfl(
      art ~ fem + ment | ment,
      data = e$bioChemists,
      link = "probit"
    ),
    glmmTMB::glmmTMB(
      count ~ mined,
      dispformula = ~DOY,
      family = glmmTMB::nbinom2,
      data = glmmTMB::Salamanders
    ),
    betareg::betareg(share ~ income + persons | persons, data = fe)
  )
  en <- "The component rows stay on the link scale (not exponentiated)."
  fr <- paste0(
    "Les lignes des composantes restent sur l'échelle du lien ",
    "(non exponentiées)."
  )
  for (fit in fits) {
    out <- fu_print(table_regression(fit, exponentiate = TRUE))
    expect_match(out, en, fixed = TRUE)
    expect_no_match(out, "Left on the link scale", fixed = TRUE)
    out <- withr::with_options(
      list(spicy.language = "fr"),
      fu_print(table_regression(fit, exponentiate = TRUE))
    )
    expect_match(out, fr, fixed = TRUE)
  }
})

# ---- 5. A GAM under a robust variance: no test promised -------------------

test_that("the smooth-terms sentence promises no test under a robust variance", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("MASS")
  skip_if_not_installed("sandwich")
  fit <- fu_gam()
  edf_only <- "Smooth terms: effective degrees of freedom (edf). The test"
  full <- "Smooth terms: effective degrees of freedom (edf) and approximate test of each term."
  out <- fu_print(table_regression(fit, vcov = "CR1", cluster = ~npreg))
  expect_match(out, edf_only, fixed = TRUE)
  expect_no_match(out, "approximate test", fixed = TRUE)
  # A model-based variance keeps the test and the sentence.
  expect_match(fu_print(table_regression(fit)), full, fixed = TRUE)
  # One GAM with its test, one without: the full sentence holds for the
  # first, and the second is named.
  # (The cluster is ignored by the classical model, which warns.)
  out <- fu_print(suppressWarnings(table_regression(
    list(A = fit, B = fit),
    vcov = list("classical", "CR1"),
    cluster = ~npreg
  )))
  expect_match(out, full, fixed = TRUE)
  expect_match(out, "B: The test of the smooth terms", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  out <- fu_print(table_regression(fit, vcov = "CR1", cluster = ~npreg))
  expect_match(
    out,
    "Termes lissés\u00A0: degrés de liberté effectifs.",
    fixed = TRUE
  )
})

# ---- 6. A selection model with a binary outcome --------------------------

test_that("the note says the outcome equation of a binary outcome is a probit", {
  skip_if_not_installed("sampleSelection")
  d <- fu_mroz()
  d$high_wage <- d$wage > stats::median(d$wage[d$lfp == 1])
  fit <- sampleSelection::selection(
    lfp ~ age + I(age^2) + faminc + kids + educ,
    high_wage ~ exper + educ + city,
    data = d
  )
  out <- fu_print(table_regression(fit))
  expect_match(
    out,
    "Outcome observed for 428 of 753. Outcome equation: probit.",
    fixed = TRUE
  )
  # A continuous outcome has no such sentence.
  expect_no_match(
    fu_print(table_regression(fu_selection())),
    "Outcome equation",
    fixed = TRUE
  )
  out <- withr::with_options(
    list(spicy.language = "fr"),
    fu_print(table_regression(fit))
  )
  expect_match(out, "Équation de résultat\u00A0: probit.", fixed = TRUE)
})

# ---- 7. tidy(): a row without a test has no test type and no df ----------

test_that("the error-term rows without a statistic have no test_type or df", {
  skip_if_not_installed("sampleSelection")
  skip_if_not_installed("broom")
  for (two_step in c(FALSE, TRUE)) {
    td <- broom::tidy(table_regression(fu_selection(two_step)))
    none <- is.na(td$statistic)
    expect_true(any(none))
    expect_true(all(is.na(td$test_type[none])))
    expect_true(all(is.na(td$df[none])))
    # The tested rows keep their t on the residual df.
    expect_true(all(td$test_type[!none] == "t"))
    expect_true(all(td$df[!none] == 740))
  }
  td <- broom::tidy(table_regression(fu_selection()))
  expect_true(is.na(td$df[td$term == "Error terms::sigma"]))
  td <- broom::tidy(table_regression(fu_selection(TRUE)))
  expect_true(all(is.na(td$df[
    td$term %in% c("Error terms::sigma", "Error terms::rho")
  ])))
})

# ---- 8. A nested comparison with a GAM -----------------------------------

test_that("the note says the change test of a GAM is approximate", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("MASS")
  glm_fit <- stats::glm(
    type ~ age + bmi + glu + npreg,
    family = stats::binomial,
    data = fu_pima()
  )
  en <- paste0(
    "Change test of an additive model: approximate, on the difference ",
    "in effective degrees of freedom."
  )
  out <- fu_print(table_regression(
    list(GLM = glm_fit, GAM = fu_gam()),
    nested = TRUE
  ))
  expect_match(out, en, fixed = TRUE)
  # Side by side without nesting, or two glm fits nested: no sentence.
  expect_no_match(
    fu_print(table_regression(list(GLM = glm_fit, GAM = fu_gam()))),
    "Change test of an additive model",
    fixed = TRUE
  )
  glm0 <- stats::update(glm_fit, . ~ . - npreg)
  expect_no_match(
    fu_print(table_regression(list(glm0, glm_fit), nested = TRUE)),
    "Change test of an additive model",
    fixed = TRUE
  )
  out <- withr::with_options(
    list(spicy.language = "fr"),
    fu_print(table_regression(
      list(GLM = glm_fit, GAM = fu_gam()),
      nested = TRUE
    ))
  )
  expect_match(
    out,
    paste0(
      "Test de variation d'un modèle additif\u00A0: approché, ",
      "sur la différence des degrés de liberté effectifs."
    ),
    fixed = TRUE
  )
})

# ---- 9. The gam part of a gamm() fit -------------------------------------

test_that("the gam part of a gamm() fit is refused", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("nlme")
  set.seed(1)
  d <- data.frame(x = stats::runif(120), g = factor(rep(1:12, 10)))
  d$y <- sin(2 * pi * d$x) + stats::rnorm(12)[d$g] + stats::rnorm(120, sd = 0.3)
  fit <- mgcv::gamm(y ~ s(x), random = list(g = ~1), data = d)
  expect_error(
    table_regression(fit$gam),
    "`gam` part of a `mgcv::gamm()` fit",
    fixed = TRUE,
    class = "spicy_unsupported_class"
  )
  expect_error(
    as_regression_frame(fit$gam, model_id = "M1"),
    class = "spicy_unsupported_class"
  )
  # A gam() fit is not caught.
  expect_s3_class(
    table_regression(mgcv::gam(y ~ s(x) + s(g, bs = "re"), data = d)),
    "spicy_regression_table"
  )
})

# ---- 10. The note names a relabeled component intercept ------------------

test_that("the exponentiated component intercept is named as its row shows", {
  skip_if_not_installed("pscl")
  e <- new.env()
  utils::data("bioChemists", package = "pscl", envir = e)
  fit <- pscl::zeroinfl(art ~ fem + ment | ment, data = e$bioChemists)
  out <- fu_print(table_regression(fit, exponentiate = TRUE))
  expect_match(out, "The (Intercept) row estimates", fixed = TRUE)
  out <- fu_print(table_regression(
    fit,
    exponentiate = TRUE,
    labels = c("Zero-inflation::(Intercept)" = "ZI constant")
  ))
  expect_match(out, "ZI constant", fixed = TRUE)
  expect_match(out, "The ZI constant row estimates", fixed = TRUE)
})

# ---- 11. The equations of a flat selection table in French ---------------

test_that("a flat selection table names its equations in the table language", {
  skip_if_not_installed("sampleSelection")
  fit <- fu_selection()
  fits <- list(A = fit, B = fit)
  rows <- withr::with_options(
    list(spicy.language = "fr"),
    fu_rows(table_regression(fits, factor_layout = "flat"))
  )
  expect_true("sélection\u00A0: age" %in% rows)
  expect_true("résultat\u00A0: exper" %in% rows)
  expect_false("selection: age" %in% rows)
  rows <- fu_rows(table_regression(fits, factor_layout = "flat"))
  expect_true(all(c("selection: age", "outcome: exper") %in% rows))
})

# ---- 12. A label reaches the rows of its variable in every block ---------

fu_blocks_data <- function() {
  set.seed(5)
  n <- 400L
  d <- data.frame(x = rnorm(n), z = rnorm(n))
  d$g <- factor(sample(c("a", "b", "c"), n, TRUE))
  d$h <- factor(sample(c("u", "v"), n, TRUE))
  d$y <- rpois(n, exp(0.3 + 0.3 * d$x)) * rbinom(n, 1, 0.7)
  d$o <- cut(
    1 + d$x + rnorm(n),
    3,
    labels = c("lo", "mi", "hi"),
    ordered_result = TRUE
  )
  d
}

test_that("labels reach the rows of a component", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- fu_blocks_data()
  fit <- pscl::zeroinfl(y ~ x + g | z + g + x * h, data = d)
  labs <- c(x = "Age", z = "Income", g = "Group", gb = "Beta", h = "Sex")
  tb <- expect_no_warning_except_deprecated(
    table_regression(fit, labels = labs)
  )
  rows <- fu_rows(tb)
  zero <- rows[seq(match("Zero-inflation:", rows) + 1L, length(rows))]
  expect_true(all(
    c("Age", "Income", "Group: a (ref.)", "Group: Beta", "Group: c") %in% zero
  ))
  expect_true("Age \u00d7 Sex: v" %in% zero)
  expect_false(any(c("x", "z", "g: b") %in% rows))
  # The variable labels of the data, by the same rule.
  attr(d$z, "label") <- "Income (CHF)"
  fit <- pscl::zeroinfl(y ~ x | z, data = d)
  expect_true("Income (CHF)" %in% fu_rows(table_regression(fit, labels = TRUE)))
})

test_that("labels reach the nominal and scale effects of a clm", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- fu_blocks_data()
  fit <- ordinal::clm(o ~ x, nominal = ~ z + g, scale = ~h, data = d)
  labs <- c(z = "Income", g = "Group", gb = "Beta", h = "Sex")
  tb <- expect_no_warning(table_regression(fit, labels = labs))
  rows <- fu_rows(tb)
  expect_true(all(
    c(
      "Income @ lo | mi",
      "Group: Beta @ mi | hi",
      "Group: c @ lo | mi",
      "Sex: v"
    ) %in%
      rows
  ))
  # The label of a coefficient alone, and the name of one row, which wins.
  rows <- fu_rows(table_regression(
    fit,
    labels = c(gb = "Beta", "lo|mi.gb" = "Beta, low")
  ))
  expect_true(all(c("Beta, low", "Beta @ mi | hi", "gc @ lo | mi") %in% rows))
})

test_that("a flat table names the reference level of a component as its others", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  fit <- pscl::zeroinfl(y ~ x | g, data = fu_blocks_data())
  rows <- fu_rows(table_regression(fit, factor_layout = "flat"))
  zi <- "Zero-inflation: "
  expect_true(all(paste0(zi, c("ga (ref.)", "gb")) %in% rows))
  rows <- fu_rows(
    table_regression(fit, factor_layout = "flat", labels = c(g = "Group"))
  )
  expect_true(all(paste0(zi, c("Group: a (ref.)", "Group: b")) %in% rows))
})

test_that("a flat table names the component of a row, as it has no header", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  skip_if_not_installed("ordinal")
  d <- fu_blocks_data()
  fit <- pscl::zeroinfl(y ~ x * h | z + x * h, data = d)
  tb <- table_regression(fit, factor_layout = "flat")
  rows <- fu_rows(tb)
  zi <- "Zero-inflation: "
  expect_true(all(c("(Intercept)", "x", "hv") %in% rows))
  # A level is written as in the main block.
  want <- c("(Intercept)", "z", "x", "hu (ref.)", "hv", "x \u00d7 hv")
  expect_true(all(paste0(zi, want) %in% rows))
  expect_identical(sum(rows == "(Intercept)"), 1L)
  # The names of the rows are those of the model.
  expect_true("Zero-inflation::hv" %in% broom::tidy(tb)$term)
  # The label of one row is shown as typed.
  rows <- fu_rows(table_regression(
    fit,
    factor_layout = "flat",
    labels = c(z = "Income", "Zero-inflation::x" = "Age (zeros)")
  ))
  expect_true(all(c("Zero-inflation: Income", "Age (zeros)") %in% rows))
  # The label of a level alone, or that of its variable.
  rows <- fu_rows(table_regression(
    fit,
    factor_layout = "flat",
    labels = c(hv = "V")
  ))
  expect_true(all(c("V", paste0(zi, c("V", "x \u00d7 V"))) %in% rows))
  rows <- fu_rows(table_regression(
    fit,
    factor_layout = "flat",
    labels = c(h = "Sex")
  ))
  want <- c("Sex: u (ref.)", "Sex: v", "x \u00d7 Sex: v")
  expect_true(all(paste0(zi, want) %in% rows))
  withr::with_options(list(spicy.language = "fr"), {
    rows <- fu_rows(table_regression(fit, factor_layout = "flat"))
    expect_true(
      "Inflation de z\u00e9ros\u00a0: hv" %in% rows
    )
  })
  # The scale effects of a clm; its other blocks are read without.
  fit <- ordinal::clm(o ~ x + h, nominal = ~g, scale = ~h, data = d)
  rows <- fu_rows(table_regression(fit, factor_layout = "flat"))
  expect_true(all(
    c("hv", "Scale effects: hv", "gb @ lo | mi", "lo | mi") %in% rows
  ))
  rows <- fu_rows(
    table_regression(fit, factor_layout = "flat", labels = c(h = "Sex"))
  )
  expect_true("Scale effects: Sex: v" %in% rows)
})

test_that("labels reach the random slopes", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- fu_blocks_data()
  d$id <- factor(rep(1:40, each = 10))
  set.seed(6)
  d$v <- 1 + d$x + rnorm(40)[d$id] + rnorm(40)[d$id] * d$x + rnorm(400)
  fit <- suppressMessages(lme4::lmer(v ~ z + (x | id), data = d))
  labs <- c(x = "Age", "(Intercept)" = "Constant")
  rows <- fu_rows(expect_no_warning(table_regression(fit, labels = labs)))
  expect_true(all(
    c(
      "\u03c3 id Constant",
      "\u03c3 id Age",
      "\u03c1 id (Constant, Age)",
      "\u03c3 (Residual)"
    ) %in%
      rows
  ))
  # The name of one row wins.
  rows <- fu_rows(table_regression(fit, labels = c("re::id::x" = "Slope")))
  expect_true(all(c("Slope", "\u03c1 id ((Intercept), x)") %in% rows))
  # The slope of a factor and of an interaction.
  slope <- ifelse(d$h == "u", rnorm(40)[d$id], rnorm(40)[d$id])
  d$v <- d$x * slope + rnorm(400)
  fit <- lme4::lmer(v ~ z + (0 + x:h | id), data = d)
  labs <- c(x = "Age", h = "Sex", hu = "Men")
  rows <- fu_rows(expect_no_warning(table_regression(fit, labels = labs)))
  expect_true(all(
    c("\u03c3 id Age \u00d7 Sex: Men", "\u03c3 id Age \u00d7 Sex: v") %in% rows
  ))
})

test_that("labels reach the smooth terms", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  d <- fu_blocks_data()
  fit <- mgcv::gam(
    x ~ s(z) + s(z, by = h, k = 4) + s(log(y + 1), k = 4),
    data = d
  )
  labs <- c(z = "Income", h = "Sex", hv = "Women")
  rows <- fu_rows(expect_no_warning(table_regression(fit, labels = labs)))
  expect_true(all(
    c(
      "s(Income)",
      "s(Income) \u00d7 Sex: u",
      "s(Income) \u00d7 Sex: Women",
      "s(log(y + 1))"
    ) %in%
      rows
  ))
  rows <- fu_rows(table_regression(fit, labels = c("s(z)" = "Smooth")))
  expect_true(all(c("Smooth", "s(z):hu") %in% rows))
})

test_that("labels reach the coefficients of the alternatives of a mlogit", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  data(Fishing, package = "mlogit", envir = environment())
  Fishing$rich <- factor(ifelse(Fishing$income > 4000, "yes", "no"))
  d <- mlogit::dfidx(Fishing, varying = 2:9, choice = "mode")
  fit <- mlogit::mlogit(mode ~ price | rich, data = d)
  labs <- c(
    "(Intercept)" = "Constant",
    rich = "Income",
    "richyes:pier" = "Pier"
  )
  tb <- expect_no_warning(table_regression(fit, labels = labs))
  rows <- fu_rows(tb)
  expect_identical(sum(rows == "Constant"), 3L)
  expect_identical(sum(rows == "Income: yes"), 2L)
  expect_true("Pier" %in% rows)
  rows <- fu_rows(table_regression(fit, labels = labs, factor_layout = "flat"))
  expect_true(all(c("Constant:boat", "Income: yes:boat", "Pier") %in% rows))
})

test_that("labels reach the interactions of the nominal and scale effects", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- fu_blocks_data()
  fit <- ordinal::clm(o ~ 1, nominal = ~ x + g + x:g, scale = ~ x:h, data = d)
  labs <- c(x = "Age", gb = "Beta", h = "Sex")
  rows <- fu_rows(expect_no_warning(table_regression(fit, labels = labs)))
  expect_true(all(
    c(
      "Age @ lo | mi",
      "Age \u00d7 Beta @ mi | hi",
      "Age \u00d7 gc @ lo | mi",
      "Age \u00d7 Sex: v"
    ) %in%
      rows
  ))
  expect_true(all(
    c("x \u00d7 gb @ lo | mi", "x \u00d7 h: v") %in%
      fu_rows(table_regression(fit))
  ))
  # A ":" in a level: the names are not cut.
  levels(d$g)[2L] <- "b:1"
  fit <- ordinal::clm(o ~ 1, nominal = ~ x + g + x:g, data = d)
  rows <- fu_rows(table_regression(fit, labels = c(x = "Age", g = "Group")))
  expect_true(all(
    c("Age @ lo | mi", "Group: b:1 @ lo | mi", "x:gb:1 @ lo | mi") %in% rows
  ))
})

test_that("labels name a variable of a component's interaction alone", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- fu_blocks_data()
  fit <- pscl::zeroinfl(y ~ x | z:g, data = d)
  labs <- c(z = "Income", g = "Group", gb = "Beta")
  rows <- fu_rows(expect_no_warning_except_deprecated(
    table_regression(fit, labels = labs)
  ))
  expect_true(all(
    c("Income \u00d7 Group: a", "Income \u00d7 Group: Beta") %in% rows
  ))
  # A variable of the data the component does not hold still warns.
  expect_warning(
    table_regression(fit, labels = c(h = "Sex")),
    class = "spicy_unknown_name"
  )
})

# ---- 13. The reference levels of a component -----------------------------

# The first column of the console body and of the typed body, which agree.
fu_stub <- function(tb) {
  out <- trimws(tb$Variable)
  expect_identical(trimws(attr(tb, "structured")$body$Variable), out)
  out
}

test_that("the annotation names the reference of every factor of a component", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  fit <- pscl::zeroinfl(y ~ x + g | z + h + g, data = fu_blocks_data())
  show <- function(...) {
    fu_stub(table_regression(fit, reference_style = "annotation", ...))
  }
  expect_true(all(
    c("g: [ref: a]", "Zero-inflation: [ref: h: u; g: a]") %in% show()
  ))
  labs <- c(h = "Sex", hu = "U", ga = "Alpha")
  expect_true(all(
    c("g: [ref: Alpha]", "Zero-inflation: [ref: Sex: U; g: Alpha]") %in%
      show(labels = labs)
  ))
  # Flat: beside the first level of each factor, never the intercept.
  zi <- "Zero-inflation: "
  rows <- show(factor_layout = "flat")
  want <- c("(Intercept)", "z", "hv [vs u]", "gb [vs a]", "gc")
  expect_true(all(c("gb [vs a]", "gc", paste0(zi, want)) %in% rows))
  rows <- show(factor_layout = "flat", labels = labs)
  want <- c("Sex: v [vs U]", "gb [vs Alpha]")
  expect_true(all(c("gb [vs Alpha]", paste0(zi, want)) %in% rows))
  withr::local_options(spicy.language = "fr")
  expect_true(
    "Inflation de z\u00e9ros\u00a0: [r\u00e9f.\u00a0: h\u00a0: u\u00a0; g\u00a0: a]" %in%
      show()
  )
})

test_that("models that disagree on the reference of a component's factor", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- fu_blocks_data()
  d2 <- d
  d2$h <- stats::relevel(d$h, "v")
  fits <- list(
    pscl::zeroinfl(y ~ x | h + g, data = d),
    pscl::zeroinfl(y ~ x | h + g, data = d2)
  )
  # The cell of each model says which level is its own.
  tb <- table_regression(
    fits,
    reference_style = "annotation",
    show_columns = "b"
  )
  rows <- fu_stub(tb)
  expect_true("Zero-inflation: [ref: g: a]" %in% rows)
  cells <- vapply(unclass(tb), as.character, character(length(rows)))
  at <- match(c("h: u", "h: v"), rows)
  expect_false(anyNA(at))
  expect_identical(trimws(cells[at[1L], 2L]), "(ref.)", ignore_attr = TRUE)
  expect_identical(trimws(cells[at[2L], 3L]), "(ref.)", ignore_attr = TRUE)
  tb <- table_regression(fits, reference_style = "footer")
  expect_match(
    gsub("\u00a0", " ", attr(tb, "note")),
    paste0(
      "Reference categories: Zero-inflation: h: u (Model 1), h: v (Model 2); ",
      "Zero-inflation: g: a."
    ),
    fixed = TRUE
  )
})

test_that("the reference note labels the levels of a component", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  fit <- pscl::zeroinfl(y ~ x + g | h, data = fu_blocks_data())
  note <- function(labels, ...) {
    tb <- table_regression(
      fit,
      reference_style = "footer",
      labels = labels,
      ...
    )
    gsub("\u00a0", " ", attr(tb, "note"))
  }
  labs <- c(h = "Sex", hu = "U", ga = "Alpha")
  want <- "Reference categories: g = Alpha; Zero-inflation: Sex: U."
  expect_match(note(labs), want, fixed = TRUE)
  expect_match(note(labs, factor_layout = "flat"), want, fixed = TRUE)
  expect_match(
    note(c("Zero-inflation::hu" = "No")),
    "g = a; Zero-inflation: No.",
    fixed = TRUE
  )
})

test_that("the note gives the references of a generic vglm once", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  d <- fu_blocks_data()
  fit <- VGAM::vglm(z ~ x + g + h, VGAM::uninormal(zero = NULL), data = d)
  tb <- table_regression(fit, reference_style = "footer")
  expect_match(
    gsub("\u00a0", " ", attr(tb, "note")),
    "Reference categories: g = a; h = u.",
    fixed = TRUE
  )
  rows <- fu_stub(table_regression(
    fit,
    reference_style = "annotation",
    factor_layout = "flat"
  ))
  expect_true(all(
    c("mean::x", "mean::gb [vs a]", "loglink(sd)::hv [vs u]") %in% rows
  ))
  # A factor that `drop` takes out is not named.
  rows <- fu_stub(table_regression(
    fit,
    reference_style = "annotation",
    drop = "::h"
  ))
  expect_true("mean: [ref: g: a]" %in% rows)
})

# ---- 14. A grouping factor and the levels of an interaction --------------

test_that("labels name the grouping factors of the random effects", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- data.frame(
    y = datasets::ChickWeight$weight,
    time = datasets::ChickWeight$Time,
    chick = factor(as.character(datasets::ChickWeight$Chick)),
    diet = datasets::ChickWeight$Diet
  )
  fit <- lme4::lmer(y ~ time + (1 + time | chick), data = d)
  labs <- c(chick = "Bird", time = "Day")
  rows <- fu_stub(expect_no_warning(table_regression(fit, labels = labs)))
  expect_true(all(
    c(
      "\u03c3 Bird (Intercept)",
      "\u03c3 Bird Day",
      "\u03c1 Bird ((Intercept), Day)",
      "\u03c3 (Residual)",
      "Groups (Bird)"
    ) %in%
      rows
  ))
  # The factor alone, and the name of one row, which wins.
  rows <- fu_stub(table_regression(
    fit,
    labels = c(chick = "Bird", "re::chick::time" = "Slope")
  ))
  expect_true(all(c("\u03c3 Bird (Intercept)", "Slope") %in% rows))
  # The names of tidy() and of glance() stay those of the model.
  tb <- table_regression(fit, labels = labs)
  expect_true("re::chick::time" %in% broom::tidy(tb)$term)
  expect_true("n.groups.chick" %in% names(broom::glance(tb)))
  # Without the block, and with the fit statistics in the note.
  tb <- expect_no_warning(table_regression(
    fit,
    labels = labs,
    show_re = FALSE,
    fit_stats_layout = "note"
  ))
  expect_match(attr(tb, "note"), "Groups (Bird)", fixed = TRUE)
  # The variable label of the data.
  attr(d$chick, "label") <- "Animal"
  fit <- lme4::lmer(y ~ time + (1 | chick), data = d)
  rows <- fu_stub(table_regression(fit, labels = TRUE))
  expect_true(all(c("\u03c3 Animal (Intercept)", "Groups (Animal)") %in% rows))
  # A model without random effects has no such name.
  expect_warning(
    table_regression(lm(y ~ time, data = d), labels = c(chick = "Bird")),
    class = "spicy_unknown_name"
  )
})

test_that("labels name a nested grouping factor by its parts or whole", {
  skip_on_cran()
  group <- spicy:::.reg_group_label
  expect_identical(group("class:school", c(school = "S")), "class:S")
  expect_identical(
    group("class:school", c("class:school" = "C in S")),
    "C in S"
  )
  expect_identical(group("school", NULL), "school")
})

test_that("labels name the levels of a factor found in an interaction alone", {
  skip_on_cran()
  d <- fu_blocks_data()
  fit <- stats::lm(z ~ x:g, data = d)
  labs <- c(gb = "Beta")
  rows <- fu_stub(expect_no_warning(table_regression(fit, labels = labs)))
  expect_true(all(c("x \u00d7 a", "x \u00d7 Beta") %in% rows))
  rows <- fu_stub(expect_no_warning(
    table_regression(fit, labels = labs, factor_layout = "flat")
  ))
  expect_true(all(c("x \u00d7 ga", "x \u00d7 Beta") %in% rows))
  # A level no row shows still warns.
  fit <- stats::lm(z ~ x + x:g, data = d)
  expect_warning(
    table_regression(fit, labels = c(ga = "Alpha")),
    class = "spicy_unknown_name"
  )
})

# ---- 15. The variable of the reference note -------------------------------

test_that("the reference note names a variable as the header of its rows", {
  skip_on_cran()
  d <- fu_blocks_data()
  note <- function(fit, ...) {
    tb <- expect_no_warning(
      table_regression(fit, reference_style = "footer", ...)
    )
    gsub("\u00a0", " ", attr(tb, "note"))
  }
  fit <- stats::lm(z ~ x + g, data = d)
  labs <- c(g = "Group", ga = "Alpha")
  expect_match(
    note(fit, labels = labs),
    "categories: Group = Alpha.",
    fixed = TRUE
  )
  expect_match(note(fit), "categories: g = a.", fixed = TRUE)
  # A flat table shows the name of the variable ("gb"), and no label.
  expect_match(
    note(fit, labels = labs, factor_layout = "flat"),
    "categories: g = Alpha.",
    fixed = TRUE
  )
  # Two models of different references.
  d2 <- d
  d2$g <- stats::relevel(d2$g, "b")
  expect_match(
    note(list(fit, stats::lm(z ~ x + g, data = d2)), labels = c(g = "Group")),
    "categories: Group = a (Model 1), b (Model 2).",
    fixed = TRUE
  )
  # The variable label of the data, and a non-syntactic name.
  d$`g 2` <- d$g
  attr(d$g, "label") <- "Study group"
  fit <- stats::lm(z ~ g, data = d)
  expect_match(note(fit, labels = TRUE), "Study group = a.", fixed = TRUE)
  fit <- stats::lm(z ~ `g 2`, data = d)
  expect_match(note(fit), "categories: g 2 = a.", fixed = TRUE)
})

# ---- 16. A non-syntactic variable in a component --------------------------

test_that("a non-syntactic variable reads in a component as in the main block", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- fu_blocks_data()
  d$`g 2` <- d$g
  d$`z 2` <- d$z
  fit <- pscl::zeroinfl(y ~ x + `g 2` | `g 2` + `z 2`, data = d)
  rows <- fu_rows(table_regression(fit))
  want <- c("g 2: a (ref.)", "g 2: b", "g 2: c", "z 2")
  expect_identical(utils::tail(rows[rows %in% want], 4L), want)
  expect_false(any(grepl("`", rows, fixed = TRUE)))
  zi <- "Zero-inflation: "
  rows <- fu_rows(table_regression(fit, factor_layout = "flat"))
  expect_true(all(
    paste0(zi, c("g 2a (ref.)", "g 2b", "g 2c", "z 2")) %in% rows
  ))
  labs <- c("g 2" = "Group", "z 2" = "Income")
  rows <- fu_rows(expect_no_warning_except_deprecated(
    table_regression(fit, labels = labs)
  ))
  expect_true(all(c("Group: a (ref.)", "Group: b", "Income") %in% rows))
  # The reference outside its row.
  tb <- table_regression(fit, reference_style = "footer")
  expect_match(
    gsub("\u00a0", " ", attr(tb, "note")),
    "categories: g 2 = a; Zero-inflation: g 2: a.",
    fixed = TRUE
  )
  rows <- fu_rows(table_regression(
    fit,
    reference_style = "annotation",
    factor_layout = "flat"
  ))
  expect_true(paste0(zi, "g 2b [vs a]") %in% rows)
  # The names of tidy() stay those of the model.
  expect_true(
    "Zero-inflation::`g 2`b" %in% broom::tidy(table_regression(fit))$term
  )
})

test_that("a non-syntactic factor of the dispersion or precision has its reference", {
  skip_on_cran()
  d <- fu_blocks_data()
  d$`g 2` <- d$g
  want <- c("g 2: a (ref.)", "g 2: b", "g 2: c")
  skip_if_not_installed("betareg")
  d$p <- stats::plogis(d$x / 2 + d$z / 2)
  fit <- betareg::betareg(p ~ x | `g 2`, data = d)
  rows <- fu_rows(table_regression(fit))
  expect_identical(rows[startsWith(rows, "g 2")], want)
  # A term that is an expression keeps its name.
  fit <- betareg::betareg(p ~ x | factor(h), data = d)
  rows <- fu_rows(table_regression(fit))
  expect_true(all(c("factor(h): u (ref.)", "factor(h): v") %in% rows))
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(z ~ x, dispformula = ~`g 2`, data = d)
  rows <- fu_rows(table_regression(fit))
  expect_identical(rows[startsWith(rows, "g 2")], want)
})

test_that("a non-syntactic factor loses its backticks in the rows of a vglm", {
  skip_on_cran()
  skip_if_not_installed("VGAM", "1.1-15")
  d <- fu_blocks_data()
  d$`g 2` <- d$g
  fit <- VGAM::vglm(z ~ `g 2`, VGAM::uninormal(zero = NULL), data = d)
  rows <- fu_rows(table_regression(fit))
  expect_identical(
    rows[startsWith(rows, "g 2")],
    rep(c("g 2: a (ref.)", "g 2: b", "g 2: c"), 2L)
  )
  rows <- fu_rows(table_regression(fit, factor_layout = "flat"))
  expect_true(all(
    c("mean::g 2a (ref.)", "mean::g 2b", "loglink(sd)::g 2a (ref.)") %in% rows
  ))
  # The effects that differ by cut-point.
  fit <- VGAM::vglm(
    o ~ x + `g 2`,
    VGAM::cumulative(parallel = FALSE ~ `g 2`),
    data = d
  )
  rows <- fu_rows(table_regression(fit))
  expect_true(all(c("g 2b @ lo | mi", "g 2c @ mi | hi") %in% rows))
})

# ---- 17. The grouping factors of the models without random effects --------

test_that("labels name the fixed effects a model absorbs", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  d <- fu_blocks_data()
  d$`h 2` <- d$h
  labs <- c(g = "Group", h = "Sex")
  fit <- fixest::feols(z ~ x | g + h, data = d, notes = FALSE)
  tb <- expect_no_warning(table_regression(fit, labels = labs))
  rows <- fu_stub(tb)
  at <- match("Fixed effects:", rows)
  expect_identical(rows[at + 1:2], c("Group", "Sex"))
  # The typed body the other engines read, whose keys stay the names.
  body <- as_structured(tb)$body
  expect_true(all(c("  Group", "  Sex") %in% body$Variable))
  expect_true(all(c("g", "h") %in% body$.level))
  # The fit statistics in the note.
  tb <- expect_no_warning(
    table_regression(fit, labels = labs, fit_stats_layout = "note")
  )
  expect_match(
    gsub("\u00a0", " ", attr(tb, "note")),
    "Fixed effects: Group, Sex;",
    fixed = TRUE
  )
  # Combined effects, by their parts, and a non-syntactic name.
  fit <- fixest::feols(z ~ x | g^h, data = d, notes = FALSE)
  rows <- fu_stub(expect_no_warning(table_regression(fit, labels = labs)))
  expect_true("Group^Sex" %in% rows)
  fit <- fixest::feols(z ~ x | `h 2`, data = d, notes = FALSE)
  expect_true("h 2" %in% fu_stub(table_regression(fit)))
  rows <- fu_stub(expect_no_warning(
    table_regression(fit, labels = c("h 2" = "Sex"))
  ))
  expect_true("Sex" %in% rows)
  # The variable label of the data.
  skip_if_not_installed("insight")
  attr(d$g, "label") <- "Study group"
  fit <- fixest::feols(z ~ x | g, data = d, notes = FALSE)
  expect_true("Study group" %in% fu_stub(table_regression(fit, labels = TRUE)))
})

test_that("labels name the clusters a GEE counts", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- fu_blocks_data()
  d$id <- rep(1:40, each = 10L)
  fit <- geepack::geeglm(z ~ x, id = id, data = d)
  tb <- expect_no_warning_except_deprecated(
    table_regression(fit, labels = c(id = "Person"))
  )
  expect_true("Groups (Person)" %in% fu_stub(tb))
  expect_true("n.groups.id" %in% names(broom::glance(tb)))
  skip_if_not_installed("insight")
  attr(d$id, "label") <- "Respondent"
  fit <- geepack::geeglm(z ~ x, id = id, data = d)
  rows <- fu_stub(table_regression(fit, labels = TRUE))
  expect_true("Groups (Respondent)" %in% rows)
})

test_that("labels name the subjects a repeated-measures model counts", {
  skip_on_cran()
  skip_if_not_installed("mmrm")
  d <- data.frame(
    visit = factor(rep(1:4, 40L)),
    id = factor(rep(1:40, each = 4L)),
    x = fu_blocks_data()$x[1:160]
  )
  d$y <- d$x + fu_blocks_data()$z[1:160]
  fit <- mmrm::mmrm(y ~ x + us(visit | id), data = d)
  rows <- fu_stub(expect_no_warning(
    table_regression(fit, labels = c(id = "Patient"))
  ))
  expect_true("Groups (Patient)" %in% rows)
})

# ---- 18. A transformed term in a component --------------------------------

test_that("a transformed factor of a component has its header and reference", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- fu_blocks_data()
  d$l <- d$x > 0
  show <- function(...) {
    fu_rows(expect_no_warning_except_deprecated(table_regression(...)))
  }
  fit <- pscl::zeroinfl(y ~ x | factor(h) + relevel(g, "b") + z, data = d)
  rows <- show(fit)
  at <- match("Zero-inflation:", rows)
  expect_identical(
    rows[at + 1:7],
    c(
      "(Intercept)",
      "factor(h): u (ref.)",
      "factor(h): v",
      "relevel(g, \"b\"): b (ref.)",
      "relevel(g, \"b\"): a",
      "relevel(g, \"b\"): c",
      "z"
    )
  )
  rows <- show(fit, labels = c("factor(h)" = "Sex"))
  expect_true(all(c("Sex: u (ref.)", "Sex: v") %in% rows))
  # A name with a "::" in it, and a logical, which no fit keeps levels of.
  fit <- pscl::hurdle(y ~ x | base::factor(g) + l + I(z > 0), data = d)
  rows <- show(fit)
  expect_identical(
    rows[grepl("^(base::factor|l|I)\\b.*: ", rows)],
    c(
      "base::factor(g): a (ref.)",
      "base::factor(g): b",
      "base::factor(g): c",
      "l: FALSE (ref.)",
      "l: TRUE",
      "I(z > 0): FALSE (ref.)",
      "I(z > 0): TRUE"
    )
  )
})

test_that("a transformed factor of a glmmTMB or betareg part has its reference", {
  skip_on_cran()
  d <- fu_blocks_data()
  d$s <- as.character(d$g)
  d$l <- d$x > 0
  skip_if_not_installed("betareg")
  d$p <- stats::plogis(d$x / 2 + d$z / 2)
  rows <- fu_rows(table_regression(betareg::betareg(p ~ x | l, data = d)))
  expect_true(all(c("l: FALSE (ref.)", "l: TRUE") %in% rows))
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(
    y ~ x,
    ziformula = ~ factor(h),
    family = stats::poisson(),
    data = d
  )
  rows <- fu_rows(table_regression(fit))
  expect_true(all(c("factor(h): u (ref.)", "factor(h): v") %in% rows))
  # A character variable and a logical, as in the main block.
  fit <- glmmTMB::glmmTMB(z ~ x, dispformula = ~ s + l, data = d)
  rows <- fu_rows(table_regression(fit))
  expect_true(all(
    c("s: a (ref.)", "s: b", "s: c", "l: FALSE (ref.)", "l: TRUE") %in% rows
  ))
})

test_that("a label reaches the trends of an ordered factor in a clm", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- fu_blocks_data()
  d$g <- factor(d$g, ordered = TRUE)
  fit <- ordinal::clm(o ~ x, scale = ~g, data = d)
  rows <- fu_rows(expect_no_warning(table_regression(
    fit,
    labels = c(g = "Dose")
  )))
  expect_true(all(c("Dose: .L", "Dose: .Q") %in% rows))
})

# ---- 19. The reference note of a multinomial model beside another ---------

test_that("the reference note names a factor of a multinomial model once", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- fu_blocks_data()
  d2 <- d
  d2$h <- stats::relevel(d$h, "v")
  refs <- function(...) {
    tb <- table_regression(
      list(...),
      reference_style = "footer",
      labels = c(h = "Sex")
    )
    note <- gsub("\u00a0", " ", attr(tb, "note"))
    sub("^.*(Reference categories: [^.]*[.]).*$", "\\1", note)
  }
  m <- nnet::multinom(g ~ x + h, data = d, trace = FALSE)
  m2 <- nnet::multinom(g ~ x + h, data = d2, trace = FALSE)
  one <- stats::glm(o == "lo" ~ h, stats::binomial(), data = d)
  other <- stats::glm(o == "lo" ~ h, stats::binomial(), data = d2)
  expect_identical(refs(m), "Reference categories: Sex = u.")
  expect_identical(refs(m, one), "Reference categories: Sex = u.")
  expect_identical(refs(one, m), "Reference categories: Sex = u.")
  two <- "Reference categories: Sex = u (Model 1), v (Model 2)."
  expect_identical(refs(m, m2), two)
  expect_identical(refs(m, other), two)
  skip_if_not_installed("mclogit")
  b <- mclogit::mblogit(g ~ x + h, data = d, trace = FALSE)
  expect_identical(refs(b, one), "Reference categories: Sex = u.")
  skip_if_not_installed("VGAM", "1.1-15")
  v <- VGAM::vglm(g ~ x + h, VGAM::multinomial(), data = d)
  expect_identical(refs(v, m), "Reference categories: Sex = u.")
})

# ---- 20. The variables a note names ---------------------------------------

fu_note <- function(tb) {
  gsub("\u00a0", " ", attr(tb, "note"))
}

test_that("a note names its variables as labels do", {
  skip_on_cran()
  d <- fu_blocks_data()
  d$id <- rep(1:40, each = 10L)
  d$w <- d$x^2 + 1
  d$`e 2` <- d$z / 10
  d$k <- factor(d$g, ordered = TRUE)
  labs <- c(id = "Person", w = "Weight", "e 2" = "Exposure", k = "Dose")
  fit <- stats::lm(z ~ x + k, data = d, weights = w, offset = `e 2`)
  show <- function(...) {
    fu_note(expect_no_warning(
      table_regression(fit, vcov = "CR2", cluster = ~id, ...)
    ))
  }
  note <- show(labels = labs)
  expect_match(note, "Weights: Weight. Offset: Exposure.", fixed = TRUE)
  expect_match(note, "(CR2), clusters by Person.", fixed = TRUE)
  expect_match(note, "Ordered factor Dose:", fixed = TRUE)
  # A flat table keeps the names of its rows; the clusters have none there.
  note <- show(labels = labs, factor_layout = "flat")
  expect_match(note, "Ordered factor k:", fixed = TRUE)
  expect_match(note, "clusters by Person.", fixed = TRUE)
  # `note_labels` wins, and a name only the note shows is no unknown one.
  note <- show(labels = labs, note_labels = c(id = "respondent"))
  expect_match(note, "clusters by respondent.", fixed = TRUE)
  expect_match(show(), "clusters by id.", fixed = TRUE)
  expect_warning(
    table_regression(fit, note_labels = c(id = "respondent")),
    class = "spicy_unknown_name"
  )
  # The labels of the data; an expression keeps its own.
  attr(d$id, "label") <- "Respondent"
  attr(d$w, "label") <- "Sampling weight"
  fit <- stats::lm(z ~ x + offset(log(w)) + offset(`e 2`), data = d)
  note <- show(labels = TRUE)
  expect_match(note, "clusters by Respondent.", fixed = TRUE)
  expect_match(note, "Offset: log(w) + e 2.", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    show(labels = TRUE),
    "grappes d\u00e9finies par Respondent.",
    fixed = TRUE
  )
})

test_that("every label of clustered standard errors ends with the clusters", {
  skip_on_cran()
  # .reg_map_note_vars() finds the name there.
  for (lang in c("en", "fr")) {
    withr::local_options(spicy.language = lang)
    by <- spicy:::spicy_fmt("note_vcov_cluster_named", "id")
    for (key in c("cluster_by", "fixest_cluster", "jackknife_cluster")) {
      label <- spicy:::spicy_fmt(paste0("note_vcov_", key), "id")
      expect_true(endsWith(label, by))
    }
    expect_true(endsWith(
      spicy:::spicy_fmt("note_vcov_bootstrap_cluster", "", "id"),
      by
    ))
    expect_true(endsWith(spicy:::spicy_fmt("note_vcov_cr", "CR2", by), by))
    expect_true(endsWith(spicy:::spicy_fmt("note_vcov_cr1s", by), by))
  }
})

test_that("the clusters of a fixest fit take their labels", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  d <- fu_blocks_data()
  d$id <- rep(1:40, each = 10L)
  attr(d$id, "label") <- "Person"
  attr(d$g, "label") <- "Group"
  note <- function(cluster, ...) {
    fit <- fixest::feols(z ~ x | h, d, cluster = cluster, notes = FALSE)
    fu_note(expect_no_warning(table_regression(fit, ...)))
  }
  labs <- c(id = "Person", g = "Group")
  expect_match(
    note(~ id + g, labels = labs),
    "by Person & Group.",
    fixed = TRUE
  )
  expect_match(note(~ id^g, labels = labs), "by Person^Group.", fixed = TRUE)
  skip_if_not_installed("insight")
  expect_match(note(~ id^g, labels = TRUE), "by Person^Group.", fixed = TRUE)
})

test_that("the labels are those of the data of the fit, not of a namesake", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("nlme")
  nm <- "fu_labels_shadow"
  skip_if(exists(nm, envir = globalenv(), inherits = FALSE))
  d <- fu_blocks_data()
  d$id <- rep(1:40, each = 10L)
  d$z <- d$z + sin(d$id)
  attr(d$x, "label") <- "Exposure"
  attr(d$id, "label") <- "Person"
  other <- d
  attr(other$x, "label") <- "Wrong"
  attr(other$id, "label") <- "Wrong"
  assign(nm, other, envir = globalenv())
  withr::defer(rm(list = nm, envir = globalenv()))
  inside <- function(fu_labels_shadow, kind) {
    switch(
      kind,
      feols = fixest::feols(
        z ~ x | h,
        fu_labels_shadow,
        cluster = ~id,
        notes = FALSE
      ),
      gls = nlme::gls(z ~ x, fu_labels_shadow),
      lme = nlme::lme(z ~ x, fu_labels_shadow, random = ~ 1 | id)
    )
  }
  for (kind in c("feols", "gls", "lme")) {
    out <- paste(
      capture.output(print(table_regression(inside(d, kind), labels = TRUE))),
      collapse = " "
    )
    expect_match(out, "Exposure", fixed = TRUE, label = kind)
    expect_no_match(out, "Wrong", fixed = TRUE, label = kind)
    if (kind != "gls") {
      expect_match(out, "Person", fixed = TRUE, label = kind)
    }
  }
})

test_that("the notes of a repeated-measures or design-based fit take labels", {
  skip_on_cran()
  d <- fu_blocks_data()
  d$id <- factor(rep(1:80, each = 5L))
  d$visit <- factor(rep(1:5, 80L))
  d$arm <- factor(rep(c("a", "b"), each = 200L))
  d$w <- rep(c(1, 2), each = 200L)
  attr(d$id, "label") <- "Patient"
  attr(d$arm, "label") <- "Trial arm"
  skip_if_not_installed("survey")
  des <- survey::svydesign(~id, strata = ~arm, weights = ~w, data = d)
  fit <- survey::svyglm(z ~ x, design = des)
  want <- "Design: stratified (Trial arm), cluster (Patient)"
  expect_match(
    fu_note(table_regression(fit, labels = TRUE)),
    want,
    fixed = TRUE
  )
  labs <- c(id = "Patient", arm = "Trial arm")
  tb <- expect_no_warning(table_regression(fit, labels = labs))
  expect_match(fu_note(tb), want, fixed = TRUE)
  skip_if_not_installed("mmrm")
  fit <- mmrm::mmrm(z ~ x + cs(visit | arm / id), data = d)
  note <- fu_note(expect_no_warning(table_regression(fit, labels = labs)))
  expect_match(note, "Within-subject covariance (Patient):", fixed = TRUE)
  expect_match(note, "separate for each level of Trial arm.", fixed = TRUE)
})

test_that("the notes of a panel or a Firth fit take labels", {
  skip_on_cran()
  d <- fu_blocks_data()
  d$id <- rep(1:80, each = 5L)
  d$t <- rep(c(1, 2, 4, 5, 6), 80L)
  d$fixed <- d$id %% 7
  labs <- c(id = "Person", fixed = "Region")
  skip_if_not_installed("plm")
  fit <- plm::plm(z ~ x + fixed, d, index = c("id", "t"), model = "within")
  expect_warning(
    tb <- table_regression(fit, labels = labs),
    class = "spicy_caveat"
  )
  expect_match(
    fu_note(tb),
    "(no variation within Person): Region.",
    fixed = TRUE
  )
  # A gap in the time of some persons only.
  fit <- plm::plm(z ~ x, d[-3L, ], index = c("id", "t"), model = "fd")
  expect_warning(
    tb <- table_regression(fit, labels = labs["id"]),
    class = "spicy_caveat"
  )
  expect_match(fu_note(tb), "gaps in time within Person.", fixed = TRUE)
  skip_if_not_installed("logistf")
  d$b <- as.integer(d$o == "lo")
  fit <- logistf::logistf(b ~ x + z, d, plconf = 2)
  note <- fu_note(table_regression(fit, labels = c(z = "Income")))
  expect_match(note, "not computed for (Intercept), Income.", fixed = TRUE)
})

test_that("the notes of a table of outcomes or of a screen take labels", {
  skip_on_cran()
  d <- fu_blocks_data()
  d$id <- rep(1:40, each = 10L)
  attr(d$id, "label") <- "Person"
  by <- "clusters by Person."
  note <- function(...) {
    fu_note(expect_no_warning(
      table_regression_uv(d, z, c(x, g), vcov = "CR1", cluster = d$id, ...)
    ))
  }
  expect_match(note(labels = TRUE), by, fixed = TRUE)
  expect_match(note(labels = c(id = "Person")), by, fixed = TRUE)
  expect_match(note(note_labels = c(id = "Person")), by, fixed = TRUE)
  expect_match(note(), "clusters by id.", fixed = TRUE)
  tb <- expect_no_warning(table_regression_outcomes(
    d,
    c(z, y),
    x,
    vcov = "CR1",
    cluster = d$id,
    note_labels = c(id = "Person")
  ))
  expect_match(fu_note(tb), by, fixed = TRUE)
  # Fitted models: the clusters of a GEE.
  skip_if_not_installed("geepack")
  fits <- list(
    A = geepack::geeglm(z ~ x, id = id, data = d),
    B = geepack::geeglm(y ~ x, id = id, data = d)
  )
  for (labs in list(TRUE, c(id = "Person"))) {
    tb <- expect_no_warning_except_deprecated(
      table_regression_outcomes(outcomes = fits, exposure = x, labels = labs)
    )
    expect_match(fu_note(tb), by, fixed = TRUE)
  }
})

test_that("the strata and random effects of fitted outcomes take labels", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- fu_blocks_data()
  d$id <- rep(1:40, each = 10L)
  d$time <- exp(d$z) + 0.01
  d$ev <- as.integer(d$x > -1)
  attr(d$id, "label") <- "Person"
  attr(d$h, "label") <- "Sex"
  cox <- function(s) {
    survival::coxph(
      survival::Surv(time, ev == s) ~ x + strata(h) + survival::frailty(id),
      data = d
    )
  }
  strata <- survival::strata
  fits <- list(A = cox(1L), B = cox(0L))
  note <- function(...) {
    fu_note(expect_no_warning(
      table_regression_outcomes(outcomes = fits, exposure = x, ...)
    ))
  }
  want <- "Stratified by Sex. Random effects: Person."
  labs <- c(h = "Sex", id = "Person")
  expect_match(note(labels = labs), want, fixed = TRUE)
  expect_match(note(note_labels = labs), want, fixed = TRUE)
  skip_if_not_installed("insight")
  expect_match(note(labels = TRUE), want, fixed = TRUE)
  # A name neither the rows nor the note show.
  expect_warning(
    table_regression_outcomes(
      outcomes = fits,
      exposure = x,
      note_labels = c(zz = "Nothing")
    ),
    class = "spicy_unknown_name"
  )
})
