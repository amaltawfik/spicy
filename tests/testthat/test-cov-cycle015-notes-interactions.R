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

test_that("the interactions of a brms fit are read under the names brms gives", {
  skip_on_cran()
  # A stand-in for a brms fit: its formula, its data, no Stan model. The
  # names are those brms 2.24.1 gives the coefficients of this model
  # (the fixture of test-regression_frame_stan.R).
  d <- expand.grid(
    dose = factor(
      c("none", "low dose", "2+"),
      levels = c("none", "low dose", "2+")
    ),
    sex = factor(c("Female", "Male")),
    x = c(1, 3, 4)
  )
  d$y <- seq_len(nrow(d))
  f <- y ~ x * dose + dose * sex
  fit <- structure(
    list(
      formula = structure(list(formula = f), class = "brmsformula"),
      data = d
    ),
    class = "brmsfit"
  )
  local_mocked_bindings(
    .reg_coef_keys_of = function(fit) {
      c(
        "(Intercept)",
        "x",
        "doselowdose",
        "dose2P",
        "sexMale",
        "x:doselowdose",
        "x:dose2P",
        "doselowdose:sexMale",
        "dose2P:sexMale"
      )
    }
  )
  parts <- spicy:::.reg_interaction_parts(fit)
  expect_identical(
    names(parts),
    c("x:doselowdose", "x:dose2P", "doselowdose:sexMale", "dose2P:sexMale")
  )
  first <- parts[["doselowdose:sexMale"]]
  expect_identical(first$term, "dose:sex")
  expect_identical(first$parts[[1L]]$level, "low dose")
  expect_identical(first$parts[[1L]]$key, "doselowdose")
  expect_identical(first$parts[[2L]]$level, "Male")
  # Every character brms renames.
  expect_identical(
    spicy:::.brms_coef_names("a b(c)[d],\"e'f?+-*/^=$:g"),
    "abcdefPMMUDEEQUSD:g"
  )
})

test_that("the names spicy gives a brms coefficient are those of brms", {
  skip_on_cran()
  skip_if_not_installed("brms")
  brms_ns <- asNamespace("brms")
  skip_if_not(
    exists("rename", envir = brms_ns, inherits = FALSE),
    "brms has no rename() any more"
  )
  x <- c(
    "a b(c)[d],\"e'f?+-*/^=$:g",
    "doselow dose:sexMale",
    "I(x^2):factor(g)2+",
    "poly(age, 2)1:regionNorth-East"
  )
  expect_identical(
    spicy:::.brms_coef_names(x),
    get("rename", envir = brms_ns, inherits = FALSE)(x)
  )
})

test_that("a factor of a brms fit keeps its header, reference and levels", {
  skip_on_cran()
  # A stand-in for a brms fit, as above: levels that brms spells
  # otherwise, a numeric predictor, an ordered factor ("^4" gives "E4").
  dose <- c("no dose", "low dose", "2+")
  o <- paste0("o", 1:5)
  d <- data.frame(
    y = 1:15,
    x = 15:1,
    dose = factor(rep(dose, 5), levels = dose),
    o = factor(rep(o, each = 3), levels = o, ordered = TRUE)
  )
  f <- y ~ x + dose + o
  fit <- structure(
    list(
      formula = structure(list(formula = f), class = "brmsformula"),
      data = d
    ),
    class = "brmsfit"
  )
  ols <- lm(f, data = d)
  by_lm <- spicy:::detect_factor_term_meta(ols)
  terms_lm <- spicy:::detect_factor_terms(ols)
  expect_length(terms_lm, 2L)
  cf <- c(
    "(Intercept)",
    "x",
    "doselowdose",
    "dose2P",
    "o.L",
    "o.Q",
    "o.C",
    "oE4"
  )
  local_mocked_bindings(
    .spicy_fixed_coef_names = function(fit) cf
  )
  meta <- spicy:::detect_factor_term_meta(fit)
  expect_identical(names(meta), cf[-(1:2)])
  expect_identical(unname(meta), unname(by_lm))
  expect_identical(meta$dose2P$factor_level, "2+")
  terms <- spicy:::detect_factor_terms(fit)
  expect_identical(
    lapply(terms, `[`, c("factor_term", "reference_level", "contrast_type")),
    lapply(terms_lm, `[`, c("factor_term", "reference_level", "contrast_type"))
  )
  expect_identical(terms[[1L]]$reference_level, "no dose")
  # The reference row is named as the other levels are.
  ref <- spicy:::.stan_reference_rows(fit, has_pd = TRUE)
  expect_identical(ref$term, "dosenodose")
  expect_identical(ref$label, "no dose")
})

test_that("a character or factor() predictor of a brms fit has a reference", {
  skip_on_cran()
  # A stand-in for a brms fit: brms keeps `factor(wave)` as a column of
  # its data, beside `wave`. The response and the grouping variable are
  # character too, and are no predictor.
  d <- data.frame(
    y = rep(c("no", "yes"), 9),
    dose = rep(c("none", "low dose", "2+"), 6),
    wave = rep(c(4, 6, 8), each = 6),
    id = rep(c("i", "j"), 9)
  )
  d[["factor(wave)"]] <- factor(d$wave)
  fit <- structure(
    list(
      formula = structure(
        list(formula = y ~ dose + factor(wave) + (1 | id)),
        class = "brmsformula"
      ),
      data = d
    ),
    class = "brmsfit"
  )
  expect_identical(
    spicy:::.spicy_get_xlevels(fit),
    list(dose = sort(unique(d$dose)), "factor(wave)" = c("4", "6", "8"))
  )
  cf <- c(
    "(Intercept)",
    "doselowdose",
    "dosenone",
    "factorwave6",
    "factorwave8"
  )
  local_mocked_bindings(
    .spicy_fixed_coef_names = function(fit) cf
  )
  ref <- spicy:::.stan_reference_rows(fit, has_pd = TRUE)
  expect_identical(ref$parent_var, c("dose", "factor(wave)"))
  expect_identical(ref$label, c("2+", "4"))
  meta <- spicy:::detect_factor_term_meta(fit)
  expect_identical(meta$doselowdose$factor_level, "low dose")
  expect_identical(meta$factorwave8$factor_term, "factor(wave)")
})

test_that("a level shares its row between brms and another class", {
  skip_on_cran()
  dose <- c("no dose", "low dose", "2+")
  d <- data.frame(
    y = c(1, 4, 2, 8, 5, 7, 1, 8, 2),
    dose = factor(rep(dose, 3), levels = dose)
  )
  ols <- lm(y ~ dose, data = d)
  frame <- spicy:::as_regression_frame(ols)
  # A stand-in for the frame of a brms fit: the names brms gives.
  fit <- structure(
    list(
      formula = structure(list(formula = y ~ dose), class = "brmsformula"),
      data = d
    ),
    class = "brmsfit"
  )
  bayes <- frame
  bayes$coefs$term <- spicy:::.brms_coef_names(bayes$coefs$term)
  bayes$coefs$term[bayes$coefs$term == "Intercept"] <- "(Intercept)"
  attr(bayes, "fit") <- fit
  own <- c("(Intercept)", "dosenodose", "doselowdose", "dose2P")
  expect_setequal(bayes$coefs$term, own)
  shared <- c("(Intercept)", "doseno dose", "doselow dose", "dose2+")

  for (frames in list(list(frame, bayes), list(bayes, frame))) {
    out <- spicy:::align_frames(frames, c("M1", "M2"), interactions = TRUE)
    rows <- out$coefs_aligned
    expect_identical(unique(rows$term), shared)
    # Each model keeps its own names for keep, drop and tidy().
    named <- split(
      spicy:::.reg_coef_terms(rows, out$coef_terms),
      rows$model_id
    )
    named <- lapply(named, unique)
    is_brms <- c(M1 = identical(frames[[1L]], bayes))
    is_brms[["M2"]] <- !is_brms[["M1"]]
    expect_identical(named[[names(which(is_brms))]], own)
    expect_identical(named[[names(which(!is_brms))]], shared)
  }
  # The machine outputs align by the names the models give.
  long <- spicy:::align_frames(list(frame, bayes), c("M1", "M2"))
  expect_setequal(long$coefs_aligned$term, c(shared, own))
  # Alone, a brms fit keeps its names.
  alone <- spicy:::align_frames(list(bayes), "M1", interactions = TRUE)
  expect_identical(unique(alone$coefs_aligned$term), own)

  # Either name labels the shared row; the one of the row wins.
  local_mocked_bindings(
    .reg_coef_keys_of = function(fit) {
      if (inherits(fit, "brmsfit")) own else names(stats::coef(fit))
    }
  )
  terms <- function(labels) {
    spicy:::.reg_variable_labels(
      labels,
      list(ols, fit),
      list(frame, bayes)
    )$terms
  }
  expect_identical(terms(c(dose2P = "high"))[["dose2+"]], "high")
  both <- terms(c(dose2P = "high", "dose2+" = "two or more"))
  expect_identical(both[["dose2+"]], "two or more")
})

test_that("a coefficient and the AME of its level share a row in brms names", {
  skip_on_cran()
  dose <- c("low dose", "no dose", "2+")
  d <- data.frame(
    y = c(1, 4, 2, 8, 5, 7, 1, 8, 2),
    dose = factor(rep(dose, 3), levels = dose)
  )
  # The name of a coefficient under this coding is not that of its level.
  stats::contrasts(d$dose) <- stats::contr.treatment(3, base = 2)
  frame <- as_regression_frame(
    lm(y ~ dose, data = d),
    show_columns = c("b", "ame")
  )
  # A stand-in for the frame of a brms fit: the names brms gives.
  frame$coefs$term <- .brms_coef_names(frame$coefs$term)
  attr(frame, "fit") <- structure(
    list(
      formula = structure(list(formula = y ~ dose), class = "brmsformula"),
      data = d
    ),
    class = "brmsfit"
  )
  local_mocked_bindings(
    .spicy_fixed_coef_names = function(fit) c("(Intercept)", "dose1", "dose3")
  )
  out <- align_frames(list(frame), "M1", interactions = TRUE)
  rows <- out$coefs_aligned
  rows <- rows[rows$factor_term %in% "dose", ]
  own <- c("doselowdose", "dosenodose", "dose2P")
  for (type in c("B", "ame")) {
    expect_setequal(rows$term[rows$estimate_type == type], own)
  }
})

test_that("an interaction shares its rows between brms and another class", {
  skip_on_cran()
  dose <- c("no dose", "low dose", "2+")
  d <- data.frame(
    y = c(1, 4, 2, 8, 5, 7, 1, 8, 2, 3, 5, 4),
    x = c(1, 5, 2, 7, 3, 9, 4, 6, 1, 8, 2, 5),
    dose = factor(rep(dose, 4), levels = dose)
  )
  ols <- lm(y ~ x * dose, data = d)
  frame <- spicy:::as_regression_frame(ols)
  # A stand-in for the frame of a brms fit: the names brms gives.
  bayes <- frame
  bayes$coefs$term <- spicy:::.brms_coef_names(bayes$coefs$term)
  bayes$coefs$term[bayes$coefs$term == "Intercept"] <- "(Intercept)"
  # A row of an interaction is its own parent and its own label.
  inter <- grepl(":", bayes$coefs$term, fixed = TRUE)
  bayes$coefs[inter, c("parent_var", "label")] <- bayes$coefs$term[inter]
  attr(bayes, "fit") <- structure(
    list(
      formula = structure(list(formula = y ~ x * dose), class = "brmsformula"),
      data = d
    ),
    class = "brmsfit"
  )
  own <- unique(bayes$coefs$term)
  local_mocked_bindings(
    .reg_coef_keys_of = function(fit) {
      if (inherits(fit, "brmsfit")) own else names(stats::coef(fit))
    }
  )
  expect_true("x:doselowdose" %in% own)
  for (frames in list(list(frame, bayes), list(bayes, frame))) {
    out <- spicy:::align_frames(frames, c("M1", "M2"), interactions = TRUE)
    rows <- out$coefs_aligned
    expect_setequal(rows$term, frame$coefs$term)
    expect_setequal(out$term_order, frame$coefs$term)
    named <- split(spicy:::.reg_coef_terms(rows, out$coef_terms), rows$model_id)
    is_brms <- c(M1 = identical(frames[[1L]], bayes))
    is_brms[["M2"]] <- !is_brms[["M1"]]
    expect_setequal(named[[names(which(is_brms))]], own)
    expect_setequal(named[[names(which(!is_brms))]], frame$coefs$term)
  }
  # The name brms gives labels the shared row.
  terms <- spicy:::.reg_variable_labels(
    c("x:dose2P" = "High slope"),
    list(ols, attr(bayes, "fit")),
    list(frame, bayes)
  )$terms
  expect_identical(terms[["x:dose2+"]], "High slope")
})

test_that("the interactions of a selection model are rows of a block", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  set.seed(5)
  d <- data.frame(
    dose = factor(rep(c("none", "low", "high"), 60), c("none", "low", "high")),
    x = stats::rnorm(180),
    z = stats::rnorm(180)
  )
  d$y <- d$x + as.integer(d$dose) + stats::rnorm(180)
  d$s <- as.integer(d$z + stats::rnorm(180) > -0.4)
  fit <- sampleSelection::selection(s ~ z, y ~ x * dose, data = d)
  ols <- lm(y ~ x * dose, data = d)
  rows <- function(models) {
    trimws(table_regression(models, show_columns = "b")$Variable)
  }
  times <- "\u00d7"
  wanted <- c(paste("x", times, c("dose:", "low", "high")))
  for (models in list(fit, list(ols, fit), list(fit, ols))) {
    shown <- rows(models)
    expect_identical(shown[grepl(times, shown)], wanted)
  }
  td <- broom::tidy(table_regression(fit, show_columns = "b"))
  expect_true("outcome: x:doselow" %in% td$term)
  # A fit that cannot be decomposed follows the model beside it.
  frame <- spicy:::as_regression_frame(ols)
  other <- frame
  attr(other, "fit") <- structure(list(), class = "unknown")
  out <- spicy:::align_frames(
    list(frame, other),
    c("M1", "M2"),
    interactions = TRUE
  )$coefs_aligned
  inter <- out[out$term == "x:doselow" & out$estimate_type == "B", ]
  expect_identical(inter$model_id, c("M1", "M2"))
  expect_identical(inter$factor_term, c("x:dose", "x:dose"))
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

test_that("an rms spline interaction label names its rows", {
  skip_on_cran()
  skip_if_not_installed("rms")
  # rcs() found where model.frame() evaluates the formula.
  fo <- mpg ~ rcs(hp, 3) * am
  environment(fo) <- list2env(list(rcs = rms::rcs), parent = environment())
  fit <- rms::ols(fo, data = mtcars)
  key <- attr(stats::terms(fit), "term.labels")[[3L]]
  # The rows ("hp:am", "hp':am") are found through the spline's columns.
  expect_identical(
    spicy:::.reg_interaction_rows(list(fit), key)[[key]],
    c("hp:am", "hp':am")
  )
  expect_no_warning(
    tab <- table_regression(fit, labels = stats::setNames("HP x AM", key))
  )
  expect_true("HP x AM:" %in% tab$Variable)
})

test_that("a fixest i() interaction label names its rows", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  fit <- fixest::feols(mpg ~ i(cyl):wt + hp | gear, data = mtcars)
  expect_no_warning(
    tab <- table_regression(fit, labels = c("i(cyl):wt" = "Cyl x wt"))
  )
  expect_true("Cyl x wt:" %in% tab$Variable)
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

test_that("a transformed term shares its row between brms and another class", {
  skip_on_cran()
  ols <- lm(mpg ~ wt + I(wt^2) + log(hp + 1), data = mtcars)
  frame <- spicy:::as_regression_frame(ols)
  # A stand-in for the frame of a brms fit: the names brms gives.
  bayes <- frame
  own <- spicy:::.brms_coef_names(frame$coefs$term)
  own[own == "Intercept"] <- "(Intercept)"
  expect_true(all(c("IwtE2", "loghpP1") %in% own))
  bayes$coefs[c("term", "parent_var", "label")] <- own
  attr(bayes, "fit") <- structure(list(data = mtcars), class = "brmsfit")
  for (frames in list(list(frame, bayes), list(bayes, frame))) {
    out <- spicy:::align_frames(frames, c("M1", "M2"), interactions = TRUE)
    rows <- out$coefs_aligned
    expect_setequal(out$term_order, names(coef(ols)))
    named <- split(spicy:::.reg_coef_terms(rows, out$coef_terms), rows$model_id)
    brms_id <- if (identical(frames[[1L]], bayes)) "M1" else "M2"
    expect_setequal(named[[brms_id]], own)
    expect_setequal(named[[setdiff(names(named), brms_id)]], names(coef(ols)))
  }
  # The name brms gives labels the shared row.
  local_mocked_bindings(
    .reg_coef_keys_of = function(fit) {
      if (inherits(fit, "brmsfit")) own else names(stats::coef(fit))
    }
  )
  terms <- spicy:::.reg_variable_labels(
    c(IwtE2 = "Weight squared"),
    list(ols, attr(bayes, "fit")),
    list(frame, bayes)
  )$terms
  expect_identical(terms[["I(wt^2)"]], "Weight squared")
})
