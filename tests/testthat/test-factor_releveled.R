# The table of a fit does not depend on the order the levels of a factor
# have in its data at the time of the table.

releveled_data <- function() {
  withr::local_seed(30)
  n <- 240L
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(rep(c("a", "b", "c"), length.out = n)),
    id = factor(rep(1:24, each = 10L)),
    t = factor(rep(1:10, 24L))
  )
  eta <- 0.5 * d$x + (d$g == "b") - 0.3 * (d$g == "c")
  d$y <- eta + 0.7 * stats::rnorm(24L)[d$id] + stats::rnorm(n)
  d$z <- as.integer(eta + stats::rlogis(n) > 0)
  d$count <- stats::rpois(n, exp(0.3 * eta))
  d$prop <- stats::plogis(d$y)
  d$level <- cut(
    eta + stats::rlogis(n),
    c(-Inf, -0.5, 1, Inf),
    labels = c("low", "mid", "high"),
    ordered_result = TRUE
  )
  d$time <- stats::rexp(n, exp(eta))
  d$event <- rep(c(1, 1, 1, 0), length.out = n)
  d
}

# The rows of a table and the messages of its warnings.
said_table <- function(fit, ...) {
  said <- character()
  tab <- withCallingHandlers(
    table_regression(fit, ..., output = "long"),
    warning = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  tab <- as.data.frame(tab)
  attributes(tab) <- attributes(tab)[c("names", "row.names", "class")]
  list(rows = tab, said = said)
}

expect_same_table <- function(after, before, info) {
  expect_equal(after$said, before$said, info = info)
  p <- intersect("p.value", names(before$rows))
  numbers <- setdiff(names(before$rows), p)
  expect_equal(
    after$rows[numbers],
    before$rows[numbers],
    tolerance = 1e-3,
    info = info
  )
  for (v in p) {
    expect_equal(is.na(after$rows[[v]]), is.na(before$rows[[v]]), info = info)
    gap <- abs(after$rows[[v]] - before$rows[[v]])
    expect_lt(max(c(0, gap), na.rm = TRUE), 1e-3)
  }
}

changed_orders <- list(
  reversed = function(g) factor(as.character(g), levels = c("c", "b", "a")),
  moved = function(g) stats::relevel(factor(as.character(g)), ref = "b"),
  ordered = function(g) factor(g, levels = c("c", "a", "b"), ordered = TRUE),
  character = as.character
)
with_ame <- c("b", "se", "p", "ame", "ame_se", "ame_p")

# The tables of the fit `call`, made on `d`, before and after each change
# of `g`. `call` is evaluated here, so its data are the `d` of this frame.
expect_releveled <- function(
  call,
  ...,
  d = releveled_data(),
  changes = changed_orders
) {
  whole <- d
  fit <- suppressMessages(suppressWarnings(eval(call)))
  before <- suppressMessages(said_table(fit, ...))
  expect_true(any(!is.na(before$rows$estimate)))
  if ("ame" %in% list(...)$show_columns) {
    ame <- before$rows[before$rows$estimate_type == "ame", ]
    terms <- sub("^.*: ", "", ame$term[!is.na(ame$estimate)])
    expect_true(all(c("gb", "gc") %in% terms))
  }
  for (how in names(changes)) {
    d$g <- changes[[how]](whole$g)
    after <- suppressMessages(said_table(fit, ...))
    expect_same_table(after, before, paste(deparse1(call[[1L]]), how))
  }
}

skip_unless <- function(...) {
  skip_on_cran()
  for (pkg in c("marginaleffects", ...)) {
    skip_if_not_installed(pkg)
  }
}

test_that("lm and glm tables keep the levels of the fit", {
  skip_unless("MASS", "clubSandwich")
  expect_releveled(quote(lm(y ~ x + g, data = d)), show_columns = with_ame)
  expect_releveled(quote(lm(y ~ x * g, data = d)), show_columns = with_ame)
  expect_releveled(
    quote(lm(y ~ x * g, data = d)),
    show_columns = with_ame,
    vcov = "CR2",
    cluster = ~id
  )
  expect_releveled(
    quote(glm(z ~ x + g, family = binomial, data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(MASS::glm.nb(count ~ x + g, data = d)),
    show_columns = with_ame
  )
  # The factor written in the formula, a subset, a tibble.
  before <- changed_orders[c("reversed", "moved", "ordered")]
  fit_in <- quote(lm(y ~ x + factor(g), data = d, subset = x > -1))
  d <- releveled_data()
  whole <- d
  fit <- eval(fit_in)
  tab <- said_table(fit, show_columns = with_ame)
  expect_true("factor(g)b" %in% tab$rows$term)
  for (how in names(before)) {
    d$g <- before[[how]](whole$g)
    expect_same_table(said_table(fit, show_columns = with_ame), tab, how)
  }
})

test_that("a fit without `data` keeps the levels of the fit", {
  skip_unless()
  d <- releveled_data()
  y <- d$y
  x <- d$x
  g <- d$g
  fit <- lm(y ~ x + g)
  before <- said_table(fit, show_columns = with_ame)
  g <- changed_orders$reversed(g)
  after <- said_table(fit, show_columns = with_ame)
  expect_same_table(after, before, "no data")
})

test_that("a labelled factor put in another order keeps its label", {
  skip_unless("nlme")
  d <- releveled_data()
  attr(d$g, "label") <- "Group"
  fit <- nlme::gls(y ~ x + g, data = d)
  printed <- function() {
    capture.output(print(table_regression(fit, labels = TRUE)))
  }
  before <- printed()
  expect_true(any(grepl("Group", before, fixed = TRUE)))
  d$g <- structure(changed_orders$reversed(d$g), label = "Group")
  expect_equal(printed(), before)
})

test_that("mixed and gls tables keep the levels of the fit", {
  skip_unless("nlme", "lme4", "glmmTMB")
  expect_releveled(
    quote(nlme::gls(y ~ x + g, data = d)),
    show_columns = with_ame
  )
  expect_releveled(quote(nlme::gls(y ~ x * g, data = d)))
  # Without its copy of the data, an lme reads those of the call.
  lme <- quote(nlme::lme(y ~ x + g, random = ~ 1 | id, data = d))
  expect_releveled(lme, show_columns = with_ame)
  lme$keep.data <- FALSE
  expect_releveled(lme, show_columns = with_ame)
  expect_releveled(lme, standardized = "refit")
  expect_releveled(
    quote(lme4::lmer(y ~ x + g + (1 | id), data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(lme4::glmer(z ~ x + g + (1 | id), family = binomial, data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(glmmTMB::glmmTMB(
      count ~ x + g + (1 | id),
      family = poisson,
      data = d
    )),
    show_columns = with_ame
  )
})

test_that("mmrm and lmerTest tables keep the levels of the fit", {
  skip_unless("mmrm", "lmerTest", "lme4")
  expect_releveled(
    quote(mmrm::mmrm(y ~ x + g + ar1(t | id), data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(lmerTest::lmer(y ~ x + g + (1 | id), data = d)),
    show_columns = with_ame
  )
})

test_that("ordinal and multinomial tables keep the levels of the fit", {
  skip_unless("MASS", "ordinal", "nnet")
  expect_releveled(
    quote(MASS::polr(level ~ x + g, data = d, Hess = TRUE)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(ordinal::clm(level ~ x + g, data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(nnet::multinom(level ~ x + g, data = d, trace = FALSE)),
    show_columns = with_ame
  )
  # A predictor whose values changed is still refused.
  d <- releveled_data()
  fit <- nnet::multinom(level ~ x + g, data = d, trace = FALSE)
  d$x <- d$x + 1
  expect_error(table_regression(fit), class = "spicy_invalid_input")
})

test_that("rq, lmrob, betareg and gam tables keep the levels of the fit", {
  skip_unless("quantreg", "robustbase", "betareg", "mgcv")
  expect_releveled(
    quote(quantreg::rq(y ~ x + g, data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(robustbase::lmrob(y ~ x + g, data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(betareg::betareg(prop ~ x + g, data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(mgcv::gam(z ~ x + g, family = binomial, data = d)),
    show_columns = with_ame
  )
})

test_that("ols, lrm, geeglm and vglm tables keep the levels of the fit", {
  skip_unless("rms", "geepack", "VGAM")
  expect_releveled(
    quote(rms::ols(y ~ x + g, data = d, x = TRUE, y = TRUE)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(rms::lrm(z ~ x + g, data = d, x = TRUE, y = TRUE)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(geepack::geeglm(z ~ x + g, id = id, family = binomial, data = d)),
    show_columns = with_ame
  )
  expect_releveled(
    quote(VGAM::vglm(count ~ x + g, VGAM::poissonff, data = d)),
    show_columns = with_ame
  )
})

test_that("ivreg, plm, tobit and zeroinfl tables keep the levels of the fit", {
  skip_unless("ivreg", "plm", "AER", "pscl")
  iv <- quote(ivreg::ivreg(y ~ x + g, data = d))
  expect_releveled(iv, show_columns = with_ame)
  panel <- quote(plm::plm(y ~ x + g, data = d, index = c("id", "t")))
  expect_releveled(panel, show_columns = with_ame)
  # An ordered factor, which the terms of these two classes do not say.
  d <- releveled_data()
  d$g <- factor(d$g, ordered = TRUE)
  expect_releveled(iv, show_columns = with_ame, d = d)
  expect_releveled(panel, show_columns = with_ame, d = d)
  expect_releveled(
    quote(AER::tobit(y ~ x + g, data = d)),
    show_columns = c(with_ame, "vif")
  )
  expect_releveled(
    quote(pscl::zeroinfl(count ~ x + g | 1, data = d)),
    show_columns = with_ame
  )
})

test_that("a survey table, which keeps its data, does not change", {
  skip_unless("survey")
  expect_releveled(
    quote(survey::svyglm(
      z ~ x + g,
      design = survey::svydesign(~1, data = d, weights = ~1),
      family = quasibinomial
    )),
    show_columns = with_ame
  )
})

test_that("the estimands of coxph and survreg keep the levels of the fit", {
  skip_unless("survival")
  expect_releveled(
    quote(survival::survreg(survival::Surv(time, event) ~ x + g, data = d)),
    show_columns = with_ame
  )
  for (call in list(
    quote(survival::coxph(survival::Surv(time, event) ~ x + g, data = d)),
    quote(survival::survreg(survival::Surv(time, event) ~ x + g, data = d))
  )) {
    d <- releveled_data()
    whole <- d
    fit <- eval(call)
    tab <- function() {
      withr::local_seed(1)
      said_table(
        fit,
        show_columns = c("b", "rmst", "risk_diff"),
        tau = 2,
        at_time = 1,
        boot_n = 10
      )
    }
    before <- tab()
    expect_true(all(
      c("rmst", "risk_diff") %in%
        before$rows$estimate_type[!is.na(before$rows$estimate)]
    ))
    for (how in names(changed_orders)) {
      d$g <- changed_orders[[how]](whole$g)
      expect_same_table(tab(), before, how)
    }
  }
})

test_that("an unused level more or less does not change the table", {
  skip_unless("nlme")
  added <- list(
    added = function(g) factor(as.character(g), levels = c("z", "a", "b", "c"))
  )
  d <- releveled_data()
  unused <- d
  unused$g <- added$added(d$g)
  for (call in list(
    quote(lm(y ~ x + g, data = d)),
    quote(glm(z ~ x + g, family = binomial, data = d)),
    quote(nlme::gls(y ~ x + g, data = d))
  )) {
    expect_releveled(call, show_columns = with_ame, changes = added)
    if (!identical(call[[1L]], quote(nlme::gls))) {
      expect_releveled(
        call,
        show_columns = with_ame,
        d = unused,
        changes = list(dropped = droplevels)
      )
    }
  }
})

# The AME of `fit` are not computed: one warning on the data, or on the
# prediction that fails on them, and no number.
expect_no_ame <- function(fit, said) {
  tab <- said_table(fit, show_columns = with_ame)
  expect_equal(sum(grepl(said, tab$said, fixed = TRUE)), 1L)
  ame <- tab$rows[tab$rows$estimate_type == "ame", ]
  expect_true(all(is.na(ame$estimate)))
  expect_true(any(tab$rows$estimate_type == "B"))
}

test_that("a renamed level is data that changed: no AME, the table stands", {
  skip_unless("plm", "nlme")
  whole <- releveled_data()
  renamed <- whole
  levels(renamed$g)[2L] <- "z"
  d <- whole
  fits <- list(
    lm(y ~ x + g, data = d),
    glm(z ~ x + g, family = binomial, data = d),
    plm::plm(y ~ x + g, data = d, index = c("id", "t")),
    plm::plm(y ~ x + g, data = d, index = c("id", "t"), model = "random"),
    nlme::gls(y ~ x + g, data = d)
  )
  d <- renamed
  expect_no_ame(fits[[1L]], "Unable to compute predicted values")
  expect_no_ame(fits[[2L]], "Unable to compute predicted values")
  changed <- "the data of the fit are no longer those it was fitted on."
  expect_no_ame(fits[[3L]], changed)
  expect_no_ame(fits[[4L]], changed)
  expect_no_ame(fits[[5L]], "AME")
})

test_that("a plm whose predictor changed has no AME, one reordered has", {
  skip_unless("plm")
  whole <- releveled_data()
  d <- whole
  fit <- plm::plm(y ~ x * g, data = d, index = c("id", "t"))
  before <- said_table(fit, show_columns = with_ame)
  d$x <- 2 * d$x
  changed <- "the data of the fit are no longer those it was fitted on."
  expect_no_ame(fit, changed)
  d <- whole[rev(seq_len(nrow(whole))), ]
  expect_same_table(said_table(fit, show_columns = with_ame), before, "rows")
})

test_that("data refused for a gls or an lme serve no AME", {
  skip_unless("nlme")
  whole <- releveled_data()
  d <- whole
  fits <- list(
    nlme::gls(y ~ x + g, data = d),
    nlme::lme(y ~ x + g, random = ~ 1 | id, data = d, keep.data = FALSE)
  )
  d$y <- d$y + 1
  changed <- "the data of the fit are no longer those it was fitted on."
  for (fit in fits) {
    expect_no_ame(fit, changed)
    expect_no_ame(fit, "cannot be found")
  }
  d <- whole
  d$x <- d$x + 1
  expect_no_ame(fits[[1L]], "no longer match its fitted values")
})

test_that("fixest tables keep the levels of the fit", {
  skip_unless("fixest")
  orders <- changed_orders[c("reversed", "moved", "ordered", "character")]
  # The reference put last, as `contr.SAS()` takes it, or left where it is.
  orders$last <- function(g) factor(g, levels = c("b", "c", "a"))
  orders$kept <- function(g) factor(g, levels = c("a", "c", "b"))
  for (call in list(
    quote(fixest::feols(y ~ x + g, data = d)),
    quote(fixest::feols(y ~ x * g, data = d)),
    # The slopes of `x` name every level, the effects of `g` all but one.
    quote(fixest::feols(y ~ g + x:g, data = d)),
    quote(fixest::feols(y ~ x:g, data = d)),
    quote(fixest::feglm(z ~ x + g, family = binomial, data = d)),
    quote(fixest::fenegbin(count ~ x + g, data = d))
  )) {
    d <- releveled_data()
    fit <- suppressMessages(eval(call))
    before <- said_table(fit, show_columns = c(with_ame, "vif"))
    rows <- before$rows
    # A model with an interaction has no VIF.
    plain <- !any(grepl(":", rows$term, fixed = TRUE))
    expect_equal("vif" %in% rows$estimate_type, plain)
    expect_true("ga" %in% rows$term[rows$is_reference])
    expect_releveled(call, show_columns = c(with_ame, "vif"), changes = orders)
  }
})

test_that("a factor ordered at a fixest fit, then reordered, has no AME", {
  skip_unless("fixest")
  # The fit names `g.L` and `g.Q`, which say nothing of the order.
  d <- releveled_data()
  d$g <- factor(d$g, ordered = TRUE)
  fit <- fixest::feols(y ~ x + g, data = d)
  before <- said_table(fit, show_columns = with_ame)$rows
  expect_true(all(
    c("gb", "gc") %in% before$term[before$estimate_type == "ame"]
  ))
  d$g <- factor(d$g, levels = c("c", "b", "a"), ordered = TRUE)
  expect_no_ame(
    fit,
    "the data of the fit are no longer those it was fitted on."
  )
})

test_that("a character variable made a factor keeps the levels of the fit", {
  skip_unless("nlme")
  d <- releveled_data()
  d$g <- as.character(d$g)
  for (call in list(
    quote(nlme::gls(y ~ x + g, data = d)),
    # The slopes of `x` name every level, the effects of `g` all but one.
    quote(nlme::gls(y ~ g + x:g, data = d)),
    quote(nlme::lme(y ~ x + g, random = ~ 1 | id, data = d, keep.data = FALSE))
  )) {
    expect_releveled(
      call,
      show_columns = with_ame,
      d = d,
      changes = changed_orders[c("reversed", "moved", "ordered")]
    )
  }
})

test_that("the call of a fit is rewritten only when a level moved", {
  skip_on_cran()
  d <- releveled_data()
  d$s <- as.character(d$g)
  fit <- lm(y ~ x + s + g, data = d)
  expect_identical(.fit_on_own_levels(fit)$call, fit$call)
  d$g <- changed_orders$reversed(d$g)
  own <- .fit_on_own_levels(fit)$call
  expect_equal(levels(own$data$g), c("a", "b", "c"))
  expect_equal(.call_data_text(own), "d")
  expect_equal(.call_data_text(quote(lm(y ~ x))), "data")
  # A fit without a call is left as it is.
  fit$call <- NULL
  expect_null(.fit_on_own_levels(fit)$call)
})

test_that("a message names the data, never their content", {
  skip_unless("logistf")
  d <- releveled_data()
  fit <- logistf::logistf(z ~ x + g, data = d, subset = d$x > 0)
  before <- said_table(fit)$said
  expect_true(any(grepl("subset(d, ", before, fixed = TRUE)))
  d$g <- changed_orders$reversed(d$g)
  expect_equal(said_table(fit)$said, before)
})

rev_levels <- function(g) factor(g, levels = rev(levels(g)))

# The table of `call`, whose TERM holds `g` or `k` on the levels `own`, is the
# table of a fit on data put on these levels first, and stays so when
# `g` is reordered after the fit.
expect_ame_on_term <- function(call, term, own, ...) {
  d <- releveled_data()
  d$k <- as.integer(d$g)
  whole <- d
  v <- all.vars(str2lang(term))
  with_term <- function(term) {
    do.call(substitute, list(call, list(TERM = str2lang(term))))
  }
  quiet <- function(e) suppressMessages(suppressWarnings(e))
  fit <- quiet(eval(with_term(term)))
  d[[v]] <- factor(d[[v]], levels = own)
  first <- suppressMessages(said_table(quiet(eval(with_term(v))), ...))
  ame <- first$rows[first$rows$estimate_type == "ame", ]
  # The terms of a multinom table start with the category of its response.
  level <- sub("^.*: ", "", ame$term)
  expect_equal(unique(level[ame$is_reference]), paste0(v, own[1L]))
  expect_true(all(paste0(v, own[-1L]) %in% level[!is.na(ame$estimate)]))
  for (how in c("as fitted", "reordered")) {
    d <- whole
    if (how == "reordered") {
      d$g <- changed_orders$reversed(d$g)
    }
    after <- suppressMessages(said_table(fit, ...))
    for (col in intersect(c("term", "factor_term"), names(after$rows))) {
      after$rows[[col]] <- sub(term, v, after$rows[[col]], fixed = TRUE)
    }
    expect_same_table(after, first, paste(deparse1(call[[1L]]), term, how))
  }
}

own_terms <- list(
  'relevel(g, "b")' = c("b", "a", "c"),
  'factor(g, levels = c("c", "a", "b"))' = c("c", "a", "b"),
  'relevel(factor(k), "2")' = c("2", "1", "3")
)

test_that("AME of a factor reordered in the formula are on its rows", {
  skip_unless("clubSandwich", "MASS")
  terms <- c(own_terms, list("rev_levels(g)" = c("c", "b", "a")))
  for (term in names(terms)) {
    own <- terms[[term]]
    linear <- quote(lm(y ~ x + TERM, data = d))
    expect_ame_on_term(linear, term, own, show_columns = with_ame)
    expect_ame_on_term(
      linear,
      term,
      own,
      show_columns = with_ame,
      vcov = "CR2",
      cluster = ~id
    )
    expect_ame_on_term(
      quote(glm(z ~ x * TERM, family = binomial, data = d)),
      term,
      own,
      show_columns = with_ame
    )
    expect_ame_on_term(
      quote(MASS::polr(level ~ x + TERM, data = d, Hess = TRUE)),
      term,
      own,
      show_columns = with_ame
    )
  }
})

test_that("AME of a factor reordered in a mixed or survey fit: same rows", {
  skip_unless("lme4", "nlme", "survey")
  for (term in names(own_terms)) {
    for (call in list(
      quote(lme4::glmer(z ~ x + TERM + (1 | id), family = binomial, data = d)),
      quote(nlme::gls(y ~ x + TERM, data = d)),
      quote(nlme::lme(y ~ x + TERM, random = ~ 1 | id, data = d)),
      quote(survey::svyglm(
        z ~ x + TERM,
        design = survey::svydesign(~1, data = d, weights = ~1),
        family = quasibinomial
      ))
    )) {
      expect_ame_on_term(call, term, own_terms[[term]], show_columns = with_ame)
    }
  }
})

test_that("AME of a factor reordered in a fixest, nnet or plm fit: same rows", {
  skip_unless("fixest", "nnet", "plm")
  for (term in names(own_terms)) {
    for (call in list(
      quote(fixest::feols(y ~ x + TERM | id, data = d)),
      quote(nnet::multinom(level ~ x + TERM, data = d, trace = FALSE)),
      quote(plm::plm(y ~ x + TERM, data = d, index = c("id", "t")))
    )) {
      expect_ame_on_term(call, term, own_terms[[term]], show_columns = with_ame)
    }
  }
})

# The levels in the order the data end with: another order on the data of a
# prediction, all at one level.
last_first <- function(g) factor(g, levels = unique(rev(as.character(g))))

test_that("a term that orders the levels itself is not evaluated again", {
  skip_unless("nlme", "plm", "logistf", "mclogit", "VGAM")
  for (call in list(
    quote(nlme::lme(y ~ x + TERM, random = ~ 1 | id, data = d)),
    quote(plm::plm(y ~ x + TERM, data = d, index = c("id", "t"))),
    quote(logistf::logistf(z ~ x + TERM, data = d)),
    quote(mclogit::mblogit(level ~ x + TERM, data = d, trace = FALSE)),
    quote(VGAM::vglm(count ~ x + TERM, VGAM::poissonff, data = d))
  )) {
    for (term in c("rev_levels(g)", "last_first(g)")) {
      own <- c("c", "b", "a")
      expect_ame_on_term(call, term, own, show_columns = with_ame)
    }
  }
})

# `k:x`, `s(x, by = k)` or the part for the zeros reads the number that
# `factor(k)` holds: the AME of `k` is that of its levels, moved in both.
test_that("a number read by factor(k) and by another term has the levels", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("nlme")
  skip_if_not_installed("pscl")
  d <- releveled_data()
  d$k <- as.integer(d$g)
  # The mean change of the predictions of all the rows with `k` at 2 and at
  # 3, from those with `k` at 1.
  by_hand <- function(fit, ...) {
    all <- do.call(rbind, lapply(1:3, function(l) transform(d, k = l)))
    m <- colMeans(matrix(stats::predict(fit, all, ...), nrow(d)))
    m[2:3] - m[1L]
  }
  # R 4.7 deprecates `structure(.Names = )`, which coef() of pscl 1.5.9 still
  # calls: that warning is not the table's.
  not_ours <- function(w) {
    if (grepl(".Names", conditionMessage(w), fixed = TRUE)) {
      invokeRestart("muffleWarning")
    }
  }
  expect_levels <- function(fit, hand, ...) {
    expect_no_warning(
      rows <- withCallingHandlers(
        table_regression(
          fit,
          show_columns = with_ame,
          ...,
          output = "long"
        ),
        deprecatedWarning = not_ours
      )
    )
    rows <- rows[rows$estimate_type == "ame", ]
    at <- match(paste0("factor(k)", 2:3), rows$term)
    expect_equal(rows$estimate[at], hand, tolerance = 1e-5)
    expect_false(anyNA(rows$p.value[at]))
  }
  fit <- stats::lm(y ~ factor(k) + k:x, d)
  expect_levels(fit, by_hand(fit))
  expect_levels(fit, by_hand(fit), vcov = "CR2", cluster = d$id)
  fit <- stats::glm(z ~ factor(k) + k:x, stats::binomial(), d)
  expect_levels(fit, by_hand(fit, type = "response"))
  fit <- mgcv::gam(y ~ factor(k) + s(x, by = k), data = d)
  expect_levels(fit, by_hand(fit))
  fit <- nlme::gls(y ~ factor(k) + k:x, d)
  expect_levels(fit, by_hand(fit))
  fit <- suppressWarnings(pscl::zeroinfl(count ~ factor(k) + x | k, d))
  expect_levels(fit, by_hand(fit))
  # A 0/1 number with a coefficient of its own keeps its row.
  d$on <- as.integer(d$k > 1)
  expect_own_row <- function(fit, ...) {
    rows <- table_regression(
      fit,
      show_columns = with_ame,
      ...,
      output = "long"
    )
    rows <- rows[rows$estimate_type == "ame", ]
    at <- function(value) {
      mean(stats::predict(fit, transform(d, on = value), type = "response"))
    }
    expect_setequal(rows$term, c("on", "x"))
    expect_equal(
      rows$estimate[rows$term == "on"],
      at(1) - at(0),
      tolerance = 1e-5
    )
  }
  fit <- stats::lm(y ~ on + factor(on):x, d)
  expect_own_row(fit)
  expect_own_row(fit, vcov = "CR2", cluster = d$id)
  expect_own_row(stats::glm(z ~ on + factor(on):x, stats::binomial(), d))
})

test_that("a polr with an offset has the AME of a factor of the formula", {
  skip_unless("MASS")
  call <- quote(MASS::polr(
    level ~ x + TERM + offset(x / 9),
    data = d,
    Hess = TRUE
  ))
  for (term in names(own_terms)) {
    expect_ame_on_term(call, term, own_terms[[term]], show_columns = with_ame)
  }
})

# The AME rows of a table, "term = estimate" for each level of `g`.
ame_rows_of <- function(fit) {
  rows <- said_table(fit, show_columns = with_ame)$rows
  rows <- rows[rows$estimate_type == "ame" & !is.na(rows$estimate), ]
  stats::setNames(rows$estimate, rows$term)
}

test_that("AME stay on the levels of the data where the term cannot tell", {
  skip_unless()
  d <- releveled_data()
  plain <- ame_rows_of(lm(y ~ x + g, data = d))
  expect_equal(names(plain), c("x", "gb", "gc"))
  # A term that recodes the variable, or a variable in two terms.
  for (fit in list(
    lm(y ~ x + factor(toupper(g)), data = d),
    lm(y ~ x + factor(g, levels = c("b", "a", "c"), labels = 1:3), data = d),
    lm(y ~ x + g + relevel(g, "b"):x, data = d)
  )) {
    got <- ame_rows_of(fit)
    expect_equal(names(got), c("x", "gb", "gc"))
    expect_equal(got[["gb"]], plain[["gb"]], tolerance = 0.05)
  }
})

test_that("a gls or an lme without `data` has the table of one with it", {
  skip_unless("nlme")
  d <- releveled_data()
  y <- d$y
  x <- d$x
  g <- d$g
  id <- d$id
  pairs <- list(
    list(nlme::gls(y ~ x + g), nlme::gls(y ~ x + g, data = d)),
    list(
      nlme::lme(y ~ x + g, random = ~ 1 | id),
      nlme::lme(y ~ x + g, random = ~ 1 | id, data = d)
    )
  )
  for (pair in pairs) {
    with_data <- said_table(pair[[2L]], show_columns = with_ame)
    expect_true(all(c("ga", "gb", "gc") %in% with_data$rows$term))
    g <- d$g
    expect_same_table(
      said_table(pair[[1L]], show_columns = with_ame),
      with_data,
      "no data"
    )
    g <- changed_orders$reversed(d$g)
    expect_same_table(
      said_table(pair[[1L]], show_columns = with_ame),
      with_data,
      "no data, reordered"
    )
    # Variables that changed are not the data of the fit.
    y <- d$y + 1
    changed <- said_table(pair[[1L]], show_columns = with_ame)
    expect_true(any(grepl("cannot be found", changed$said, fixed = TRUE)))
    # The fit holds the levels of the factor.
    expect_true("ga" %in% changed$rows$term[changed$rows$is_reference])
    y <- d$y
  }
})

test_that("a response put in another order keeps the categories of the fit", {
  skip_unless("MASS", "ordinal", "nnet", "lme4")
  whole <- releveled_data()
  whole$yes <- factor(ifelse(whole$z == 1L, "yes", "no"))
  for (call in list(
    quote(MASS::polr(level ~ x + g, data = d, Hess = TRUE)),
    quote(ordinal::clm(level ~ x + g, data = d)),
    quote(nnet::multinom(level ~ x + g, data = d, trace = FALSE)),
    quote(glm(yes ~ x + g, family = binomial, data = d)),
    quote(lme4::glmer(yes ~ x + g + (1 | id), family = binomial, data = d))
  )) {
    d <- whole
    fit <- suppressMessages(eval(call))
    before <- said_table(fit, show_columns = with_ame)
    expect_true("ame" %in% before$rows$estimate_type)
    d$level <- factor(d$level, rev(levels(d$level)), ordered = TRUE)
    d$yes <- factor(d$yes, c("yes", "no"))
    after <- said_table(fit, show_columns = with_ame)
    expect_same_table(after, before, deparse1(call[[1L]]))
  }
})

test_that("each fit on imputed data keeps its levels", {
  skip_unless("mice")
  d <- releveled_data()
  sets <- lapply(1:3, function(i) {
    d$x[1:20] <- d$x[1:20] + i / 10
    d
  })
  fits <- mice::as.mira(lapply(1:3, function(i) {
    eval(bquote(lm(y ~ x + g, data = sets[[.(i)]])))
  }))
  before <- said_table(fits, show_columns = with_ame)
  expect_true(all(
    c("gb", "gc") %in% before$rows$term[before$rows$estimate_type == "ame"]
  ))
  sets <- lapply(sets, function(d) {
    d$g <- changed_orders$reversed(d$g)
    d
  })
  after <- said_table(fits, show_columns = with_ame)
  expect_same_table(after, before, "imputed data")
})

test_that("a gls or an lme whose data are gone keeps its reference row", {
  skip_unless("nlme")
  whole <- releveled_data()
  whole$s <- as.character(whole$g)
  for (call in list(
    quote(nlme::gls(y ~ x + VAR, data = d)),
    quote(nlme::lme(
      y ~ x + VAR,
      random = ~ 1 | id,
      data = d,
      keep.data = FALSE
    ))
  )) {
    d <- whole
    of <- function(v) eval(do.call(substitute, list(call, list(VAR = v))))
    fit <- of(quote(g))
    wrapped <- of(quote(relevel(g, "b")))
    character <- of(quote(s))
    rows <- said_table(fit)$rows
    expect_equal(rows$term[rows$is_reference], "ga")
    d <- whole[1:50, ]
    changed <- said_table(fit)
    expect_equal(changed$rows, rows)
    expect_true(any(grepl(
      "reference rows of the character variables",
      changed$said,
      fixed = TRUE
    )))
    rows <- said_table(wrapped)$rows
    expect_equal(rows$term[rows$is_reference], 'relevel(g, "b")b')
    # A fit keeps no level of a character variable.
    rows <- said_table(character)$rows
    expect_true(all(c("sb", "sc") %in% rows$term))
    expect_false(any(rows$is_reference))
  }
})

test_that("a fixest fit whose data are gone says it has no reference row", {
  skip_unless("fixest")
  d <- releveled_data()
  fit <- fixest::feols(y ~ x + g, data = d)
  alone <- fixest::feols(y ~ x, data = d)
  rows <- said_table(fit)$rows
  expect_equal(rows$term[rows$is_reference], "ga")
  d <- NULL
  gone <- said_table(fit)
  expect_equal(gone$rows$term, c("(Intercept)", "x", "gb", "gc"))
  expect_length(gone$said, 1L)
  expect_match(gone$said, "no reference row for the factors", fixed = TRUE)
  expect_length(said_table(alone)$said, 0L)
})

test_that("a lean fixest fit has the AME of a whole one", {
  skip_unless("fixest")
  # A lean fit keeps no environment. fixest has functions `d`, `l`, `f`.
  put <- function(d) assign("d", d, envir = globalenv())
  withr::defer(rm(list = "d", envir = globalenv()))
  whole <- releveled_data()
  holed <- whole
  holed$x[1:20] <- NA
  same <- function(lean, fit) {
    after <- said_table(lean, show_columns = with_ame)
    before <- said_table(fit, show_columns = with_ame)
    expect_true("ame" %in% before$rows$estimate_type)
    expect_same_table(after, before, deparse1(lean$call))
  }
  put(whole)
  same(
    fixest::feols(y ~ x * g, data = d, lean = TRUE),
    fixest::feols(y ~ x * g, data = d)
  )
  some <- fixest::feols(y ~ x * g, data = d, subset = ~ x > 0, lean = TRUE)
  same(some, fixest::feols(y ~ x * g, data = d, subset = ~ x > 0))
  put(holed)
  same(
    fixest::feols(y ~ x * g, data = d, lean = TRUE),
    fixest::feols(y ~ x * g, data = d)
  )
  put(whole)
  fit <- fixest::feols(y ~ x * g, data = d, lean = TRUE)
  put(whole[1:100, ])
  lost <- said_table(fit, show_columns = with_ame)
  expect_false("ame" %in% lost$rows$estimate_type)
  # The other warning is about the reference row of `g`, gone with the data.
  gone <- "The table has no reference row"
  expect_length(lost$said, 2L)
  expect_match(lost$said, gone, fixed = TRUE, all = FALSE)
  now <- "(100 rows now, 240 when fitted)"
  expect_match(lost$said, now, fixed = TRUE, all = FALSE)
  put(transform(whole, x = rev(x)))
  changed <- said_table(fit, show_columns = with_ame)
  expect_false("ame" %in% changed$rows$estimate_type)
  expect_length(changed$said, 2L)
  expect_match(changed$said, gone, fixed = TRUE, all = FALSE)
  now <- "no longer those it was fitted on"
  expect_match(changed$said, now, fixed = TRUE, all = FALSE)
})
