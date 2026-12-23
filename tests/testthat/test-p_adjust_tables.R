# p_adjust_tables(): one family of tests over several tables. The oracle
# is stats::p.adjust() on the raw p-values of the same tables built
# without adjustment, bound in the order of the calls.

.pat_data <- function() {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am)
  d$vs <- factor(d$vs)
  d$gear <- factor(d$gear)
  d
}

# The one p-value of each test of a descriptive table's long output.
.pat_desc_p <- function(x, col = "p.value") {
  as.vector(tapply(x[[col]], x$variable, function(p) p[!is.na(p)][1])[
    unique(x$variable)
  ])
}

# The p-values of the coefficients' family of a regression table's long
# output: the B rows, intercept and reference levels out.
.pat_reg_p <- function(x, col = "p.value") {
  keep <- x$estimate_type == "B" & !x$is_intercept & !is.na(x$p.value)
  x[[col]][keep]
}

test_that("the family over the tables equals p.adjust() on the raw p-values", {
  skip_on_cran()
  d <- .pat_data()
  fit <- lm(mpg ~ wt + qsec + cyl, data = d)
  raw <- c(
    .pat_desc_p(table_continuous(
      d,
      c(mpg, hp, drat),
      by = am,
      output = "long"
    )),
    .pat_desc_p(table_categorical(d, c(cyl, gear), by = vs, output = "long")),
    .pat_reg_p(table_regression(fit, output = "long")),
    .pat_desc_p(table_continuous_lm(d, c(mpg, hp), by = vs, output = "long"))
  )
  expect_length(raw, 11L)
  for (method in setdiff(stats::p.adjust.methods, "none")) {
    res <- p_adjust_tables(
      a = table_continuous(d, c(mpg, hp, drat), by = am, output = "long"),
      b = table_categorical(d, c(cyl, gear), by = vs, output = "long"),
      c = table_regression(fit, output = "long"),
      e = table_continuous_lm(d, c(mpg, hp), by = vs, output = "long"),
      method = method
    )
    expect_named(res, c("a", "b", "c", "e"))
    got <- c(
      .pat_desc_p(res$a),
      .pat_desc_p(res$b),
      .pat_reg_p(res$c),
      .pat_desc_p(res$e)
    )
    expect_equal(got, stats::p.adjust(raw, method = method))
    # The raw values stay beside the adjusted ones.
    unadj <- c(
      .pat_desc_p(res$a, "p_unadjusted"),
      .pat_desc_p(res$b, "p_unadjusted"),
      .pat_reg_p(res$c, "p_unadjusted"),
      .pat_desc_p(res$e, "p_unadjusted")
    )
    expect_equal(unadj, raw)
  }
})

test_that("each note says the family, its tables and the method", {
  skip_on_cran()
  d <- .pat_data()
  fit <- lm(mpg ~ wt + qsec + cyl, data = d)
  res <- p_adjust_tables(
    ds = table_continuous(d, mpg, by = am),
    dc = table_categorical(d, c(cyl, gear), by = vs),
    rg = table_regression(fit, show_columns = c("b", "p", "p_adj"))
  )
  expect_match(
    attr(res$ds, "note"),
    "P-value: Welch t-test. Adjusted for 7 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_match(
    attr(res$dc, "note"),
    "Adjusted for 7 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_match(
    attr(res$rg, "note"),
    paste(
      "p adj.: p-values adjusted for 7 tests across 3 tables (Holm method).",
      "p: unadjusted p-values of the coefficients."
    ),
    fixed = TRUE
  )
  # The printed table carries the note it was built with.
  expect_true(any(grepl(
    "across 3 tables",
    capture.output(print(res$rg)),
    fixed = TRUE
  )))
  # The typed view gives the size of the whole family.
  expect_identical(as_structured(res$ds)$col_meta$p$p_adjust_m, 7L)
  meta <- as_structured(res$rg)$col_meta[["p adj."]]
  expect_identical(meta$p_adjust, "holm")
  expect_identical(meta$p_adjust_m, 7L)

  withr::local_options(spicy.language = "fr")
  fr <- p_adjust_tables(
    ds = table_continuous(d, mpg, by = am),
    dc = table_categorical(d, c(cyl, gear), by = vs, p_value = TRUE),
    rg = table_regression(lm(mpg ~ wt, data = d))
  )
  expect_match(
    attr(fr$ds, "note"),
    "Ajustée pour 4 tests sur 3 tableaux (méthode de Holm).",
    fixed = TRUE
  )
  expect_match(
    attr(fr$dc, "note"),
    "Ajustées pour 4 tests sur 3 tableaux (méthode de Holm).",
    fixed = TRUE
  )
  expect_match(
    attr(fr$rg, "note"),
    nb("Valeurs p ajustées pour 4 tests sur 3 tableaux (méthode de Holm)."),
    fixed = TRUE
  )
})

test_that("the AME p-values are a family of their own, a hidden one stays out", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- .pat_data()
  logit <- glm(vs ~ mpg + am, data = d, family = binomial)
  logit2 <- glm(vs ~ hp, data = d, family = binomial)
  plain <- function(fit) {
    broom::tidy(table_regression(
      fit,
      show_columns = c("b", "p", "ame", "ame_p")
    ))
  }
  t1 <- plain(logit)
  t2 <- plain(logit2)
  ame_p <- function(td) td$p.value[td$estimate_type == "ame"]
  # AME shown without their p-values (r3): they stay out of the AME
  # family. The warning that says so is given once, not at each of the
  # two evaluations.
  expect_warning(
    res <- p_adjust_tables(
      r1 = table_regression(logit, show_columns = c("b", "p", "ame", "ame_p")),
      r2 = table_regression(logit2, show_columns = c("b", "p", "ame", "ame_p")),
      r3 = table_regression(logit, show_columns = c("b", "p", "ame"))
    ),
    class = "spicy_warning"
  )
  ame_raw <- c(ame_p(t1), ame_p(t2))
  expect_length(ame_raw, 3L)
  expect_equal(
    c(ame_p(broom::tidy(res$r1)), ame_p(broom::tidy(res$r2))),
    stats::p.adjust(ame_raw, method = "holm")
  )
  # The coefficients of the three tables, 2 + 1 + 2.
  expect_match(
    attr(res$r1, "note"),
    paste(
      "P-values adjusted for 5 tests across 3 tables (Holm method).",
      "AME p-values adjusted for 3 tests across 2 tables (Holm method)."
    ),
    fixed = TRUE
  )
  expect_false(grepl("AME p-values adjusted", attr(res$r3, "note")))
  # The hidden AME p-values of r3 are adjusted within their table.
  expect_equal(
    ame_p(broom::tidy(res$r3)),
    stats::p.adjust(ame_p(t1), method = "holm")
  )
})

test_that("a table's own default adjustment gives way to the family", {
  skip_on_cran()
  d <- .pat_data()
  raw_oc <- table_regression_outcomes(
    d,
    outcomes = c(mpg, qsec),
    exposure = cyl,
    p_adjust = "none",
    output = "long"
  )
  raw_uv <- table_regression_uv(
    d,
    outcome = mpg,
    predictors = c(wt, hp),
    output = "long"
  )
  res <- p_adjust_tables(
    oc = table_regression_outcomes(
      d,
      outcomes = c(mpg, qsec),
      exposure = cyl,
      output = "long"
    ),
    uv = table_regression_uv(
      d,
      outcome = mpg,
      predictors = c(wt, hp),
      output = "long"
    ),
    bt = table_battery(d, c(vs, am), by = cyl, output = "long"),
    method = "BH"
  )
  raw_bt <- table_battery(
    d,
    c(vs, am),
    by = cyl,
    p_adjust = "none",
    output = "long"
  )
  raw <- c(.pat_reg_p(raw_oc), .pat_reg_p(raw_uv), .pat_desc_p(raw_bt))
  got <- c(.pat_reg_p(res$oc), .pat_reg_p(res$uv), .pat_desc_p(res$bt))
  # 4 exposure rows, 2 x 2 coefficients of the univariable and the
  # multivariable models, 2 items.
  expect_length(raw, 10L)
  expect_equal(got, stats::p.adjust(raw, method = "BH"))
})

test_that("a coefficient and its beta enter the family once, each adjusted", {
  skip_on_cran()
  d <- .pat_data()
  raw_c <- .pat_desc_p(table_continuous(
    d,
    c(mpg, hp),
    by = am,
    output = "long"
  ))
  coef_p <- function(x, type) {
    t <- broom::tidy(x)
    t <- t[t$estimate_type == type & !t$is_intercept & !is.na(t$p.value), ]
    stats::setNames(t$p.value, t$term)
  }
  check <- function(fit, sc, lead) {
    alone <- suppressWarnings(table_regression(
      fit,
      show_columns = sc,
      standardized = "refit",
      stars = TRUE,
      p_adjust = "none"
    ))
    raw <- list(B = coef_p(alone, "B"), beta = coef_p(alone, "beta"))
    expect_true(length(raw$B) >= 3L)
    res <- suppressWarnings(p_adjust_tables(
      c = table_continuous(d, c(mpg, hp), by = am),
      r = table_regression(
        fit,
        show_columns = sc,
        standardized = "refit",
        stars = TRUE
      )
    ))
    n <- length(raw_c)
    # The oracle: the family with the lead's raw p-values, each writing
    # substituted in turn and read at its positions.
    oracle <- function(type) {
      stats::p.adjust(c(raw_c, raw[[type]][names(raw$B)]), "holm")[-seq_len(n)]
    }
    for (type in c("B", "beta")) {
      expect_equal(
        unname(coef_p(res$r, type)[names(raw$B)]),
        unname(oracle(type)),
        info = paste(type, paste(sc, collapse = ","))
      )
    }
    # The descriptive table reads the family that the lead entered.
    expect_equal(
      broom::glance(res$c)$p.value,
      unname(stats::p.adjust(c(raw_c, raw[[lead]][names(raw$B)]), "holm"))[
        seq_len(n)
      ]
    )
    expect_match(
      attr(res$r, "note"),
      sprintf("adjusted for %d tests across 2 tables", n + length(raw$B)),
      fixed = TRUE
    )
    res
  }
  fit <- lm(mpg ~ wt + qsec + cyl, data = d)
  # Stars on beta alone: the beta writing enters; it equals B's here.
  res <- check(fit, c("beta", "ci"), "beta")
  wt <- grep("^ wt ", capture.output(print(res$r)), value = TRUE)
  expect_match(wt, "-0.63**", fixed = TRUE)
  expect_no_match(wt, "***", fixed = TRUE)
  # b, beta and p: B enters, and beta reads the same adjusted values.
  check(fit, c("b", "beta", "p"), "B")
  # An interaction under "refit": the two writings test differently, each
  # adjusted for the same multiplicity.
  check(lm(mpg ~ wt * qsec, data = d), c("beta", "ci"), "beta")
})

test_that("a table of fitted outcomes joins with its exposure rows", {
  skip_on_cran()
  d <- .pat_data()
  m <- list(
    MPG = lm(mpg ~ am + wt, data = d),
    VS = glm(vs ~ am + wt, family = binomial, data = d)
  )
  raw <- c(
    .pat_reg_p(table_regression_outcomes(
      outcomes = m,
      exposure = am,
      p_adjust = "none",
      output = "long"
    )),
    .pat_desc_p(table_continuous(d, hp, by = am, output = "long"))
  )
  expect_length(raw, 3L)
  res <- p_adjust_tables(
    oc = table_regression_outcomes(outcomes = m, exposure = am),
    c = table_continuous(d, hp, by = am, output = "long")
  )
  long <- broom::tidy(res$oc)
  got <- c(long$p.value[!is.na(long$p.value)], .pat_desc_p(res$c))
  expect_equal(got, stats::p.adjust(raw, method = "holm"))
  # The family's sentence replaces the table's own, beside the design's.
  note <- attr(res$oc, "note")
  expect_match(note, "Adjusted for wt.", fixed = TRUE)
  expect_match(
    note,
    "P-values adjusted for 3 tests across 2 tables (Holm method).",
    fixed = TRUE
  )
  expect_no_match(note, "across the 2 outcomes", fixed = TRUE)
})

test_that("survey tables join the family", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  des <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = apiclus1,
    fpc = ~fpc
  )
  raw <- c(
    .pat_desc_p(table_continuous_svy(
      des,
      c(api00, api99),
      by = sch.wide,
      output = "long"
    )),
    .pat_desc_p(table_categorical_svy(
      des,
      stype,
      by = sch.wide,
      output = "long"
    ))
  )
  res <- p_adjust_tables(
    s1 = table_continuous_svy(
      des,
      c(api00, api99),
      by = sch.wide,
      output = "long"
    ),
    s2 = table_categorical_svy(des, stype, by = sch.wide, output = "long")
  )
  expect_length(raw, 3L)
  expect_equal(
    c(.pat_desc_p(res$s1), .pat_desc_p(res$s2)),
    stats::p.adjust(raw, method = "holm")
  )
})

test_that("a stack of the tables says the family once", {
  skip_on_cran()
  d <- .pat_data()
  res <- p_adjust_tables(
    A = table_regression(lm(mpg ~ wt + qsec, data = d)),
    B = table_regression(lm(mpg ~ wt, data = d)),
    C = table_regression(lm(mpg ~ hp, data = d))
  )
  note <- attr(table_stack(!!!res), "note")
  expect_identical(
    lengths(regmatches(note, gregexpr("adjusted for", note, fixed = TRUE))),
    1L
  )
  expect_match(
    note,
    "P-values adjusted for 4 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_false(grepl("within each model", note, fixed = TRUE))
})

# The user's code runs where the user's code runs: in an environment of
# the global workspace, not in the package's namespace as a test does.
.pat_user_env <- function() {
  env <- new.env(parent = globalenv())
  env$d <- .pat_data()
  env$keep <- new.env()
  env
}

test_that("a table the user's code builds within a call keeps its own adjustment", {
  skip_on_cran()
  user <- .pat_user_env()
  d <- user$d
  inner_raw <- .pat_desc_p(table_continuous(
    d,
    c(qsec, drat),
    by = am,
    output = "long"
  ))
  family_raw <- c(
    .pat_desc_p(table_continuous(d, mpg, by = am, output = "long")),
    .pat_desc_p(table_continuous(d, hp, by = am, output = "long"))
  )
  expect_length(inner_raw, 2L)
  check <- function(res, inner, inner_note = TRUE) {
    # The family counts the two tables of the call, one test each.
    expect_match(
      attr(res$a, "note"),
      "Adjusted for 2 tests across 2 tables (Holm method).",
      fixed = TRUE
    )
    got <- c(
      .pat_desc_p(as.data.frame(broom::glance(res$a))),
      .pat_desc_p(as.data.frame(broom::glance(res$b)))
    )
    expect_equal(got, stats::p.adjust(family_raw, method = "holm"))
    # The inner table keeps its own family of two, and says it.
    expect_equal(
      .pat_desc_p(as.data.frame(broom::glance(inner))),
      if (inner_note) {
        stats::p.adjust(inner_raw, method = "holm")
      } else {
        inner_raw
      }
    )
    if (inner_note) {
      expect_match(
        attr(inner, "note"),
        "Adjusted for 2 tests (Holm method).",
        fixed = TRUE
      )
    }
    expect_no_match(attr(inner, "note"), "across", fixed = TRUE)
  }

  # Built in an argument of the call.
  res <- evalq(
    p_adjust_tables(
      a = table_continuous(
        d,
        mpg,
        by = am,
        note_add = {
          keep$t <- table_continuous(
            d,
            c(qsec, drat),
            by = am,
            p_adjust = "holm"
          )
          "x"
        }
      ),
      b = table_continuous(d, hp, by = am)
    ),
    user
  )
  check(res, user$keep$t)

  # Built by a function of the user, called in an argument while the
  # model is fitted.
  evalq(
    helper <- function(dat) {
      keep$t <- table_continuous(dat, c(qsec, drat), by = am, p_adjust = "holm")
      lm(mpg ~ wt, data = dat)
    },
    user
  )
  res <- evalq(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am),
      b = table_continuous(d, hp, by = am),
      r = table_regression(helper(d), show_columns = c("b", "p"))
    ),
    user
  )
  expect_match(
    attr(res$r, "note"),
    "P-values adjusted for 3 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_equal(
    .pat_desc_p(as.data.frame(broom::glance(user$keep$t))),
    stats::p.adjust(inner_raw, method = "holm")
  )
  expect_no_match(attr(user$keep$t, "note"), "across", fixed = TRUE)

  # Without `p_adjust`, the inner table shows its raw p-values.
  res <- evalq(
    p_adjust_tables(
      a = table_continuous(
        d,
        mpg,
        by = am,
        note_add = {
          keep$t <- table_continuous(d, c(qsec, drat), by = am)
          "x"
        }
      ),
      b = table_continuous(d, hp, by = am)
    ),
    user
  )
  check(res, user$keep$t, inner_note = FALSE)
})

test_that("a file an inner table writes is written once, with its own note", {
  skip_on_cran()
  user <- .pat_user_env()
  user$ht <- withr::local_tempfile(fileext = ".html")
  user$keep$n <- 0L
  res <- evalq(
    p_adjust_tables(
      a = table_continuous(
        d,
        mpg,
        by = am,
        note_add = {
          keep$n <- keep$n + 1L
          table_continuous(
            d,
            c(qsec, drat),
            by = am,
            p_adjust = "holm",
            file = ht
          )
          "x"
        }
      ),
      b = table_continuous(d, hp, by = am)
    ),
    user
  )
  # The argument is evaluated at both evaluations; the file is written at
  # the second only.
  expect_identical(user$keep$n, 2L)
  html <- paste(readLines(user$ht, warn = FALSE), collapse = " ")
  expect_match(html, "Adjusted for 2 tests (Holm method).", fixed = TRUE)
  # In the text of the table: the script of its page has the word too.
  expect_no_match(sub(".*<table", "", html), "across", fixed = TRUE)
})

test_that("every table function sets its level first", {
  skip_on_cran()
  # covr wraps each statement of a body in a counter: the guard reads the
  # functions as they are written.
  skip_on_covr()
  ns <- asNamespace("spicy")
  for (f in spicy:::.P_FAMILY_FUNS) {
    expect_identical(
      body(get(f, envir = ns))[[2L]],
      quote(.p_family_enter(parent.frame())),
      info = f
    )
  }
  # An on.exit() without `add = TRUE` would erase the exit that brings the
  # level back down.
  on_exits <- function(e) {
    if (!is.call(e)) {
      return(list())
    }
    here <- if (identical(e[[1L]], as.name("on.exit"))) list(e)
    c(here, unlist(lapply(as.list(e)[-1L], on_exits), recursive = FALSE))
  }
  for (f in spicy:::.P_FAMILY_FUNS) {
    for (e in on_exits(body(get(f, envir = ns)))) {
      # on.exit() is primitive: `add` by name, or second by position.
      args <- as.list(e)[-1L]
      add <- if ("add" %in% names(args)) args$add else args[2L][[1L]]
      expect_true(isTRUE(add), info = f)
    }
  }
})

# The coefficient rows of a regression table's long output that enter
# the family, keyed by table, category and term: the cut-points of an
# ordinal model (`a|b`) keep their p-value and stay out.
.pat_coef_p <- function(x, k) {
  keep <- x$estimate_type == "B" &
    !x$is_intercept &
    !is.na(x$p.value) &
    !grepl("|", x$term, fixed = TRUE)
  stats::setNames(
    x$p.value[keep],
    paste(k, x$outcome_level[keep], x$term[keep])
  )
}

test_that("models of every family join it with their coefficients", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  skip_if_not_installed("lme4")
  skip_if_not_installed("survival")
  d <- .pat_data()
  d$gear_o <- factor(d$gear, ordered = TRUE)
  fits <- list(
    ord = MASS::polr(gear_o ~ wt + am, data = d, Hess = TRUE),
    mn = nnet::multinom(gear ~ wt, data = d, trace = FALSE),
    mx = lme4::lmer(mpg ~ wt + (1 | cyl), data = d),
    lm = lm(mpg ~ wt + qsec, data = d)
  )
  raw <- unlist(lapply(names(fits), function(k) {
    .pat_coef_p(table_regression(fits[[k]], output = "long"), k)
  }))
  # polr: 2 coefficients, its cut-points out; multinom: 1 per category
  # (2); lmer: 1; lm: 2.
  expect_length(raw, 7L)
  res <- p_adjust_tables(
    ord = table_regression(fits$ord, output = "long"),
    mn = table_regression(fits$mn, output = "long"),
    mx = table_regression(fits$mx, output = "long"),
    lm = table_regression(fits$lm, output = "long", drop = "qsec"),
    lm2 = table_regression(fits$lm, output = "long", keep = "qsec"),
    method = "BY"
  )
  raw <- c(raw, .pat_coef_p(table_regression(fits$lm, output = "long"), "lm2"))
  adj <- stats::p.adjust(raw, method = "BY")
  got <- unlist(lapply(names(res), function(k) .pat_coef_p(res[[k]], k)))
  # `keep` and `drop` hide rows of the family, they do not take them out.
  expect_length(got, 7L)
  expect_equal(got, adj[names(got)])
  # The cut-points keep their own p-value.
  cut <- grepl("|", res$ord$term, fixed = TRUE)
  expect_true(any(cut))
  expect_equal(
    res$ord$p.value[cut],
    table_regression(fits$ord, output = "long")$p.value[cut]
  )
})

test_that("the survival estimands join their own families", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lu <- survival::lung
  lu <- lu[stats::complete.cases(lu[, c("time", "status", "age", "sex")]), ]
  lu$sex <- factor(lu$sex)
  f1 <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = lu)
  f2 <- survival::coxph(survival::Surv(time, status) ~ sex, data = lu)
  sc <- c("b", "p", "rmst", "rmst_p", "risk_diff", "risk_diff_p")
  # The estimands' standard errors draw at random: the same seed before
  # the tables alone and before the family.
  set.seed(3)
  a1 <- table_regression(
    f1,
    show_columns = sc,
    tau = 365,
    boot_n = 20L,
    at_time = 365,
    output = "long"
  )
  a2 <- table_regression(
    f2,
    show_columns = sc,
    tau = 365,
    boot_n = 20L,
    at_time = 365,
    output = "long"
  )
  set.seed(3)
  res <- p_adjust_tables(
    one = table_regression(
      f1,
      show_columns = sc,
      tau = 365,
      boot_n = 20L,
      at_time = 365,
      output = "long"
    ),
    two = table_regression(
      f2,
      show_columns = sc,
      tau = 365,
      boot_n = 20L,
      at_time = 365,
      output = "long"
    )
  )
  for (type in c("B", "rmst", "risk_diff")) {
    pick <- function(x) {
      x$p.value[x$estimate_type == type & !x$is_intercept & !is.na(x$p.value)]
    }
    raw <- c(pick(a1), pick(a2))
    expect_true(length(raw) >= 2L, info = type)
    expect_equal(
      c(pick(res$one), pick(res$two)),
      stats::p.adjust(raw, method = "holm"),
      info = type
    )
  }
})

test_that("stars on b keep the coefficients' sentence beside an estimand's", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lu <- survival::lung
  lu <- lu[stats::complete.cases(lu[, c("time", "status", "age", "sex")]), ]
  lu$sex <- factor(lu$sex)
  f1 <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = lu)
  sc <- c("b", "rmst", "rmst_p")
  # The stars read the coefficients' adjusted p-values: the note says
  # they are adjusted, though no p column shows them.
  alone <- attr(
    table_regression(
      f1,
      show_columns = sc,
      tau = 365,
      boot_n = 20L,
      stars = TRUE,
      p_adjust = "holm"
    ),
    "note"
  )
  expect_match(
    alone,
    paste(
      "P-values adjusted for 2 tests in each family",
      "(coefficients and dRMST; Holm method)."
    ),
    fixed = TRUE
  )
  expect_match(alone, "RMST", fixed = TRUE)
  res <- p_adjust_tables(
    a = table_regression(
      f1,
      show_columns = sc,
      tau = 365,
      boot_n = 20L,
      stars = TRUE
    ),
    b = table_continuous(lu, age, by = sex)
  )
  fam <- attr(res$a, "note")
  expect_match(
    fam,
    "adjusted for 3 tests across 2 tables (Holm method)",
    fixed = TRUE
  )
  expect_match(fam, "RMST", fixed = TRUE)
})

test_that("glance() gives the raw p beside the adjusted one", {
  skip_on_cran()
  d <- .pat_data()
  check <- function(adj, raw) {
    g <- broom::glance(adj)
    expect_identical(
      names(g)[match("p.value", names(g)) + 1L],
      "p_unadjusted"
    )
    expect_equal(g$p_unadjusted, broom::glance(raw)$p.value)
    expect_false("p_unadjusted" %in% names(broom::glance(raw)))
  }
  check(
    table_continuous(d, c(mpg, hp), by = am, p_adjust = "holm"),
    table_continuous(d, c(mpg, hp), by = am, p_adjust = "none")
  )
  check(
    table_categorical(d, c(cyl, vs), by = am, p_adjust = "holm"),
    table_categorical(d, c(cyl, vs), by = am, p_adjust = "none")
  )
  check(
    table_outcome(d, mpg, select = c(am, vs), p_adjust = "holm"),
    table_outcome(d, mpg, select = c(am, vs), p_adjust = "none")
  )
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  des <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = apiclus1,
    fpc = ~fpc
  )
  check(
    table_continuous_svy(
      des,
      c(api00, api99),
      by = sch.wide,
      p_adjust = "holm"
    ),
    table_continuous_svy(des, c(api00, api99), by = sch.wide, p_adjust = "none")
  )
  check(
    table_categorical_svy(
      des,
      c(stype, both),
      by = sch.wide,
      p_adjust = "holm"
    ),
    table_categorical_svy(des, c(stype, both), by = sch.wide, p_adjust = "none")
  )
  check(
    table_outcome_svy(
      des,
      api00,
      select = c(sch.wide, stype),
      p_adjust = "holm"
    ),
    table_outcome_svy(
      des,
      api00,
      select = c(sch.wide, stype),
      p_adjust = "none"
    )
  )
})

test_that("the dRisk p-values alone make a family", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lu <- survival::lung
  lu <- lu[stats::complete.cases(lu[, c("time", "status", "age", "sex")]), ]
  lu$sex <- factor(lu$sex)
  f1 <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = lu)
  f2 <- survival::coxph(survival::Surv(time, status) ~ sex, data = lu)
  sc <- c("b", "risk_diff", "risk_diff_p")
  pick <- function(x) {
    x$p.value[
      x$estimate_type == "risk_diff" & !x$is_intercept & !is.na(x$p.value)
    ]
  }
  set.seed(4)
  raw <- c(
    pick(table_regression(
      f1,
      show_columns = sc,
      at_time = 365,
      boot_n = 20L,
      p_adjust = "none",
      output = "long"
    )),
    pick(table_regression(
      f2,
      show_columns = sc,
      at_time = 365,
      boot_n = 20L,
      p_adjust = "none",
      output = "long"
    ))
  )
  expect_true(length(raw) >= 2L)
  set.seed(4)
  res <- p_adjust_tables(
    one = table_regression(
      f1,
      show_columns = sc,
      at_time = 365,
      boot_n = 20L,
      output = "long"
    ),
    two = table_regression(
      f2,
      show_columns = sc,
      at_time = 365,
      boot_n = 20L,
      output = "long"
    )
  )
  expect_equal(c(pick(res$one), pick(res$two)), stats::p.adjust(raw, "holm"))
})

test_that("p_unadjusted comes with an adjustment and only with one", {
  skip_on_cran()
  d <- .pat_data()
  check <- function(build) {
    for (f in list(broom::tidy, broom::glance)) {
      adj <- f(build("holm"))
      raw <- f(build("none"))
      if (any(!is.na(raw$p.value))) {
        expect_true("p_unadjusted" %in% names(adj))
        expect_equal(adj$p_unadjusted, raw$p.value)
      }
      expect_false("p_unadjusted" %in% names(raw))
    }
  }
  check(function(m) table_battery(d, c(vs, am), by = cyl, p_adjust = m))
  check(function(m) table_continuous_lm(d, c(mpg, hp), by = am, p_adjust = m))
  # The global test of glance() is not adjusted: tidy() only.
  mr <- function(m) {
    broom::tidy(table_multiresponse(
      sochealth,
      select = starts_with("info_"),
      by = sex,
      p_adjust = m
    ))
  }
  expect_false("p_unadjusted" %in% names(mr("none")))
  expect_equal(mr("holm")$p_unadjusted, mr("none")$p.value)
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  apiclus1$e1 <- factor(apiclus1$api00 > 650)
  apiclus1$e2 <- factor(apiclus1$api99 > 650)
  des <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = apiclus1,
    fpc = ~fpc
  )
  check(function(m) {
    table_battery_svy(des, c(e1, e2), by = sch.wide, p_adjust = m)
  })
})

test_that("a survey table and a regression table share the family", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  des <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = apiclus1,
    fpc = ~fpc
  )
  fit <- lm(api00 ~ ell + meals, data = apiclus1)
  raw <- c(
    .pat_desc_p(table_categorical_svy(
      des,
      stype,
      by = sch.wide,
      output = "long"
    )),
    .pat_reg_p(table_regression(fit, output = "long"))
  )
  expect_length(raw, 3L)
  res <- p_adjust_tables(
    s = table_categorical_svy(des, stype, by = sch.wide, output = "long"),
    r = table_regression(fit, output = "long")
  )
  expect_equal(
    c(.pat_desc_p(res$s), .pat_reg_p(res$r)),
    stats::p.adjust(raw, method = "holm")
  )
})

test_that("stars follow the family's p-values, a table of stars joins it", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  d <- .pat_data()
  fit <- lm(mpg ~ wt + qsec + am + drat, data = d)
  raw <- c(
    .pat_reg_p(table_regression(fit, output = "long")),
    .pat_desc_p(table_continuous(
      d,
      c(hp, disp, drat),
      by = vs,
      output = "long"
    ))
  )
  res <- p_adjust_tables(
    r = table_regression(
      fit,
      show_columns = c("b", "se"),
      stars = TRUE,
      output = "tinytable"
    ),
    c = table_continuous(d, c(hp, disp, drat), by = vs),
    method = "bonferroni"
  )
  adj <- stats::p.adjust(raw, method = "bonferroni")[1:4]
  stars <- ifelse(
    adj < .001,
    "***",
    ifelse(adj < .01, "**", ifelse(adj < .05, "*", ""))
  )
  # The phantoms of the cells (R/cells_rich.R) as padding.
  cells <- spicy:::.cell_marks_flat(res$r@data[[2L]])
  coef_cells <- cells[c(2L, 3L, 6L, 7L)]
  expect_identical(gsub("[^*]", "", coef_cells), stars)
  # The composed cell of `se_layout` and `ci_layout = "inline"` carries
  # the same stars.
  inline <- p_adjust_tables(
    r = table_regression(
      fit,
      show_columns = c("b", "se", "ci"),
      se_layout = "inline",
      ci_layout = "inline",
      stars = TRUE,
      output = "tinytable"
    ),
    c = table_continuous(d, c(hp, disp, drat), by = vs),
    method = "bonferroni"
  )
  cells <- spicy:::.cell_marks_flat(inline$r@data[[2L]][c(2L, 3L, 6L, 7L)])
  expect_true(all(grepl("[[]", cells)))
  expect_identical(gsub("[^*]", "", cells), stars)
  # A table that shows its p-values by stars alone is refused no more;
  # one that shows neither p nor stars is.
  expect_error(
    p_adjust_tables(
      a = table_regression(fit, show_columns = c("b", "partial_f")),
      b = table_continuous(d, hp, by = vs)
    ),
    class = "spicy_p_adjust_tables_no_p"
  )
})

test_that("the p cells of a family table agree across the engines", {
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable", "0.9.10")
  d <- .pat_data()
  fit <- lm(mpg ~ wt + qsec, data = d)
  # The p column, the last one, its spaces taken out.
  p_cells <- function(x) {
    v <- spicy:::.cell_marks_flat(as.character(x[[ncol(x)]]))
    v <- gsub("[[:space:]\u00A0\u2009\u202F]", "", v)
    v[nzchar(v)]
  }
  built <- lapply(c("tinytable", "gt", "flextable"), function(eng) {
    res <- p_adjust_tables(
      r = table_regression(fit, output = eng),
      c = table_continuous(d, hp, by = am)
    )
    switch(
      eng,
      tinytable = p_cells(res$r@data),
      gt = p_cells(res$r[["_data"]]),
      flextable = p_cells(res$r$body$dataset)
    )
  })
  expect_length(built[[1L]], 3L)
  expect_identical(built[[2L]], built[[1L]])
  expect_identical(built[[3L]], built[[1L]])
})

test_that("conditions: warn = 2, a message once, an error at the second evaluation", {
  skip_on_cran()
  d <- .pat_data()
  ok <- quote(table_continuous(d, hp, by = am))
  # A warning made an error is an error of the table.
  withr::local_options(warn = 2)
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, digits = {
        warning("careful")
        1
      }),
      b = !!ok
    ),
    class = "spicy_p_adjust_tables_failed"
  )
  withr::local_options(warn = 0)
  expect_null(spicy:::.p_family$state)
  # A message is given once.
  n <- 0L
  withCallingHandlers(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, digits = {
        message("hello")
        1
      }),
      b = !!ok
    ),
    message = function(m) {
      if (grepl("hello", conditionMessage(m), fixed = TRUE)) {
        n <<- n + 1L
      }
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(n, 1L)
  # An error at the second evaluation only.
  k <- 0L
  second <- function() {
    k <<- k + 1L
    if (k == 2L) {
      stop("second time")
    }
    1
  }
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, digits = second()),
      b = !!ok
    ),
    class = "spicy_p_adjust_tables_failed"
  )
  expect_identical(k, 2L)
  expect_null(spicy:::.p_family$state)
})

test_that("a p-value that is NA stays out of the family", {
  skip_on_cran()
  d <- .pat_data()
  # A variable with no variance in one group: its test returns no p-value.
  d$flat <- ifelse(d$am == "0", 1, d$mpg)
  d$flat[d$am == "1"][1] <- NA
  alone <- table_continuous(d, c(mpg, hp), by = am, output = "long")
  raw <- .pat_desc_p(alone)
  res <- p_adjust_tables(
    a = table_continuous(d, c(mpg, hp), by = am, output = "long"),
    b = table_regression(
      lm(mpg ~ wt + I(wt * 0), data = d),
      output = "long"
    )
  )
  rb <- .pat_reg_p(table_regression(
    lm(mpg ~ wt + I(wt * 0), data = d),
    output = "long"
  ))
  # The aliased term has no p-value: one coefficient enters.
  expect_length(rb, 1L)
  expect_equal(
    c(.pat_desc_p(res$a), .pat_reg_p(res$b)),
    stats::p.adjust(c(raw, rb), method = "holm")
  )
})

test_that("a joined interval and an interaction header leave the family intact", {
  skip_on_cran()
  d <- .pat_data()
  # `cyl * am`: the interaction rows sit under a header of their own,
  # which is no test.
  fi <- lm(mpg ~ cyl * am + wt, data = d)
  fj <- lm(mpg ~ wt + qsec, data = d)
  raw <- c(
    .pat_reg_p(table_regression(fi, output = "long")),
    .pat_reg_p(table_regression(fj, output = "long"))
  )
  expect_length(raw, 8L)
  res <- p_adjust_tables(
    i = table_regression(fi, output = "long"),
    j = table_regression(fj, ci_layout = "joined", output = "long")
  )
  expect_equal(
    c(.pat_reg_p(res$i), .pat_reg_p(res$j)),
    stats::p.adjust(raw, method = "holm")
  )
  shown <- p_adjust_tables(
    i = table_regression(fi),
    j = table_regression(fj, ci_layout = "joined")
  )
  for (tb in shown) {
    expect_match(
      attr(tb, "note"),
      "P-values adjusted for 8 tests across 2 tables (Holm method).",
      fixed = TRUE
    )
  }
})

test_that("a stack of descriptive tables says their family, not one per panel", {
  skip_on_cran()
  d <- .pat_data()
  res <- p_adjust_tables(
    A = table_continuous(d, c(mpg, hp), by = am),
    B = table_continuous(d, qsec, by = am),
    C = table_regression(lm(mpg ~ wt, data = d))
  )
  note <- attr(table_stack(A = res$A, B = res$B), "note")
  expect_match(
    note,
    "P-values adjusted for 4 tests across 3 tables (Holm method).",
    fixed = TRUE
  )
  expect_identical(
    lengths(regmatches(note, gregexpr("adjusted", note, fixed = TRUE))),
    1L
  )
  expect_no_match(note, "within each panel", fixed = TRUE)
  # Beside a panel adjusted on its own, each panel says its family.
  mixed <- attr(
    table_stack(
      A = res$A,
      B = table_continuous(d, qsec, by = am, p_adjust = "holm")
    ),
    "note"
  )
  mixed_lines <- strsplit(mixed, "\n", fixed = TRUE)[[1L]]
  expect_match(
    mixed_lines[[2L]],
    "^A: .*P-values adjusted for 4 tests across 3 tables \\(Holm method\\)\\.$"
  )
  expect_match(
    mixed_lines[[3L]],
    "^B: .*P-values adjusted for 1 test \\(Holm method\\)\\.$"
  )
})

test_that("calls written in every way are accepted", {
  skip_on_cran()
  d <- .pat_data()
  v <- "am"
  injected <- list(
    x = rlang::expr(table_continuous(d, c(mpg, hp), by = !!rlang::sym(v))),
    y = rlang::expr(spicy::table_categorical(d, cyl, by = am))
  )
  res <- p_adjust_tables(
    !!!injected,
    z = d |> table_continuous(drat, by = all_of(v))
  )
  expect_named(res, c("x", "y", "z"))
  expect_match(attr(res$z, "note"), "4 tests across 3 tables", fixed = TRUE)

  # Inside a function, with its own arguments, and in a loop.
  f <- function(dat, by_var, ...) {
    p_adjust_tables(
      one = table_continuous(dat, c(mpg, hp), by = all_of(by_var), ...),
      two = table_categorical(dat, cyl, by = all_of(by_var))
    )
  }
  out <- lapply(c("am", "vs"), function(b) f(d, b, digits = 1))
  expect_length(out, 2L)
  raw <- c(
    .pat_desc_p(table_continuous(d, c(mpg, hp), by = vs, output = "long")),
    .pat_desc_p(table_categorical(d, cyl, by = vs, output = "long"))
  )
  got <- as_structured(out[[2L]]$one)$col_meta$p$p_unadjusted
  expect_equal(got[!is.na(got)], raw[1:2])
})

test_that("each refusal has its class", {
  skip_on_cran()
  d <- .pat_data()
  ok <- quote(table_continuous(d, hp, by = am))
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am),
      b = !!ok,
      method = "none"
    ),
    class = "spicy_p_adjust_tables_method"
  )
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am),
      b = !!ok,
      method = c("holm", "BH")
    ),
    class = "spicy_p_adjust_tables_method"
  )
  expect_error(
    p_adjust_tables(a = table_continuous(d, mpg, by = am)),
    class = "spicy_p_adjust_tables_too_few"
  )
  expect_error(
    p_adjust_tables(a = table_continuous(d, mpg, by = am), !!ok),
    class = "spicy_p_adjust_tables_names"
  )
  expect_error(
    p_adjust_tables(a = table_continuous(d, mpg, by = am), a = !!ok),
    class = "spicy_p_adjust_tables_names"
  )
  # An unnamed method is told to be named.
  err <- expect_error(
    p_adjust_tables(a = table_continuous(d, mpg, by = am), b = !!ok, "BH"),
    class = "spicy_p_adjust_tables_names"
  )
  expect_match(conditionMessage(err), "method = \"BH\"", fixed = TRUE)
  # The pipe of magrittr hides the call: refused with the reason.
  pipe <- rlang::expr(d %>% table_continuous(hp, by = am))
  err <- expect_error(
    p_adjust_tables(a = !!pipe, b = !!ok),
    class = "spicy_p_adjust_tables_not_table"
  )
  expect_match(conditionMessage(err), "native pipe", fixed = TRUE)
  built <- table_continuous(d, mpg, by = am)
  for (bad in list(quote(built), quote(print(built)), quote(freq(d$cyl)))) {
    err <- expect_error(
      p_adjust_tables(a = !!bad, b = !!ok),
      class = "spicy_p_adjust_tables_not_table"
    )
    expect_s3_class(err, "spicy_invalid_input")
  }
  # A wrapped call is told to write the table's own call.
  fw <- function() table_continuous(d, hp, by = am)
  wrapped <- list(
    quote(fw()),
    quote(do.call(table_regression, list(lm(mpg ~ wt, data = d))))
  )
  for (bad in wrapped) {
    err <- expect_error(
      p_adjust_tables(a = !!bad, b = !!ok),
      class = "spicy_p_adjust_tables_not_table"
    )
    expect_match(
      conditionMessage(err),
      "Write the call of the table function itself",
      fixed = TRUE
    )
  }
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, p_adjust = "BH"),
      b = !!ok
    ),
    class = "spicy_p_adjust_tables_has_p_adjust"
  )
  # Written through `...` and with a partial name.
  expect_error(
    p_adjust_tables(
      a = table_regression_uv(
        d,
        outcome = mpg,
        predictors = wt,
        p_adjust = "BH"
      ),
      b = !!ok
    ),
    class = "spicy_p_adjust_tables_has_p_adjust"
  )
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, p_adj = "BH"),
      b = !!ok
    ),
    class = "spicy_p_adjust_tables_has_p_adjust"
  )
  for (none in list(
    quote(table_continuous(d, mpg)),
    quote(table_continuous(d, mpg, by = am, p_value = FALSE)),
    quote(table_regression(
      lm(mpg ~ wt, data = d),
      show_columns = c("b", "ci")
    )),
    quote(table_regression(lm(mpg ~ wt, data = d), show_columns = "partial_f"))
  )) {
    expect_error(
      p_adjust_tables(a = !!none, b = !!ok),
      class = "spicy_p_adjust_tables_no_p"
    )
  }
  err <- expect_error(
    p_adjust_tables(a = table_continuous(d, nonexistent, by = am), b = !!ok),
    class = "spicy_p_adjust_tables_failed"
  )
  expect_s3_class(err$parent, "spicy_missing_column")
  expect_match(conditionMessage(err), "\"a\"", fixed = TRUE)
  # Nothing is left behind by a refusal.
  expect_null(spicy:::.p_family$state)
})

test_that("p-values that change between the two evaluations are refused", {
  skip_on_cran()
  d <- .pat_data()
  k <- 0
  drift <- function() {
    k <<- k + 1
    out <- d
    out$mpg <- out$mpg + c(rep(5 * k, 10), rep(0, 22))
    out
  }
  expect_error(
    p_adjust_tables(
      a = table_continuous(drift(), mpg, by = am),
      b = table_continuous(d, hp, by = am)
    ),
    class = "spicy_p_adjust_tables_mismatch"
  )
  expect_null(spicy:::.p_family$state)
})

test_that("however a call ends, a table adjusts within itself afterwards", {
  skip_on_cran()
  d <- .pat_data()
  fit <- lm(mpg ~ wt + qsec + cyl, data = d)
  raw <- .pat_reg_p(table_regression(fit, output = "long"))
  expect_length(raw, 4L)
  own_adjustment <- function() {
    expect_null(spicy:::.p_family$state)
    got <- .pat_reg_p(table_regression(fit, p_adjust = "holm", output = "long"))
    expect_equal(got, stats::p.adjust(raw, method = "holm"))
  }
  ok <- quote(table_continuous(d, hp, by = am))
  # An error at the first evaluation.
  expect_error(
    p_adjust_tables(a = table_continuous(d, nonexistent, by = am), b = !!ok),
    class = "spicy_p_adjust_tables_failed"
  )
  own_adjustment()
  # An error at the second.
  k <- 0
  drift <- function() {
    k <<- k + 1
    out <- d
    out$mpg <- out$mpg + c(rep(5 * k, 10), rep(0, 22))
    out
  }
  expect_error(
    p_adjust_tables(a = table_continuous(drift(), mpg, by = am), b = !!ok),
    class = "spicy_p_adjust_tables_mismatch"
  )
  own_adjustment()
  # An interrupt.
  stopped <- tryCatch(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, digits = rlang::interrupt()),
      b = !!ok
    ),
    interrupt = function(cnd) "interrupted"
  )
  expect_identical(stopped, "interrupted")
  own_adjustment()
})

test_that("a call inside another is refused", {
  skip_on_cran()
  d <- .pat_data()
  inner <- function() {
    p_adjust_tables(
      x = table_continuous(d, mpg, by = am),
      y = table_continuous(d, hp, by = am)
    )
    1
  }
  expect_error(
    p_adjust_tables(
      a = table_continuous(d, qsec, by = am, digits = inner()),
      b = table_continuous(d, drat, by = am)
    ),
    class = "spicy_p_adjust_tables_nested"
  )
  expect_null(spicy:::.p_family$state)
})

test_that("a family that one table alone enters reads as its own", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- .pat_data()
  logit <- glm(vs ~ mpg + am, data = d, family = binomial)
  res <- p_adjust_tables(
    r1 = table_regression(logit, show_columns = c("b", "p", "ame", "ame_p")),
    r2 = table_regression(lm(mpg ~ wt, data = d))
  )
  note <- attr(res$r1, "note")
  expect_match(
    note,
    paste(
      "P-values adjusted for 3 tests across 2 tables (Holm method).",
      "AME p-values adjusted for 2 tests (Holm method)."
    ),
    fixed = TRUE
  )
  expect_no_match(note, "across 1", fixed = TRUE)
})

test_that("random draws repeat, and the generator ends where plain calls leave it", {
  skip_on_cran()
  d <- .pat_data()
  withr::local_seed(42)
  res <- p_adjust_tables(
    a = table_continuous_lm(
      d,
      c(mpg, hp),
      by = am,
      vcov = "bootstrap",
      boot_n = 50,
      output = "long"
    ),
    b = table_continuous(d, qsec, by = am, output = "long")
  )
  after <- .Random.seed
  set.seed(42)
  plain <- table_continuous_lm(
    d,
    c(mpg, hp),
    by = am,
    vcov = "bootstrap",
    boot_n = 50,
    output = "long"
  )
  invisible(table_continuous(d, qsec, by = am, output = "long"))
  expect_identical(after, .Random.seed)
  expect_equal(res$a$p_unadjusted, plain$p.value)

  # No seed yet and no draw: none is left behind.
  withr::local_preserve_seed()
  if (exists(".Random.seed", envir = globalenv())) {
    rm(".Random.seed", envir = globalenv())
  }
  p_adjust_tables(
    a = table_continuous(d, mpg, by = am),
    b = table_continuous(d, qsec, by = am)
  )
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("files are written once, at the second evaluation", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("officer")
  skip_if_not_installed("tinytable")
  d <- .pat_data()
  dir <- withr::local_tempdir()
  xl <- file.path(dir, "t.xlsx")
  wd <- file.path(dir, "t.docx")
  ht <- file.path(dir, "t.html")
  res <- p_adjust_tables(
    a = table_continuous(
      d,
      c(mpg, hp),
      by = am,
      output = "excel",
      excel_path = xl,
      excel_sheet = "A"
    ),
    b = table_regression(
      lm(mpg ~ wt, data = d),
      output = "excel",
      excel_path = xl,
      excel_sheet = "B",
      excel_append = TRUE
    ),
    c = table_categorical(d, cyl, by = am, output = "word", word_path = wd),
    e = table_continuous_lm(
      d,
      mpg,
      by = am,
      output = "word",
      word_path = wd,
      word_append = TRUE
    ),
    f = table_continuous(d, qsec, by = am, file = ht)
  )
  expect_identical(res$a, xl)
  expect_identical(res$f, ht)
  # Appended once each: two sheets, two tables.
  expect_identical(
    unname(openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(xl))),
    c("A", "B")
  )
  s <- officer::docx_summary(officer::read_docx(wd))
  expect_identical(
    sum(grepl("^Table", s$text[s$content_type == "paragraph"])),
    2L
  )
  expect_true(file.exists(ht))
  expect_true(any(grepl("across 5 tables", readLines(ht, warn = FALSE))))
})

test_that("a warning of a table is given once", {
  skip_on_cran()
  d <- .pat_data()
  n <- 0L
  withCallingHandlers(
    p_adjust_tables(
      a = table_continuous(d, mpg, by = am, excel_path = "unused.xlsx"),
      b = table_continuous(d, qsec, by = am)
    ),
    warning = function(w) {
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n, 1L)
})

test_that("every file the tables write waits for the second evaluation", {
  skip_on_cran()
  # Each call that writes a file or the clipboard sits under
  # `if (.spicy_writes())`, on the line before it. code_book() and
  # copy_clipboard() are no table of p_adjust_tables().
  files <- list.files(
    test_path("..", "..", "R"),
    pattern = "[.]R$",
    full.names = TRUE
  )
  skip_if(length(files) == 0L, "sources not available")
  files <- files[
    !basename(files) %in% c("code_book-xlsx.R", "copy_clipboard.R")
  ]
  writer <- "wb_save\\(|write_clip\\(|save_as_docx\\(|save_tt\\(|print\\(doc, target"
  n <- 0L
  for (f in files) {
    src <- readLines(f, warn = FALSE)
    hit <- grep(writer, src)
    hit <- hit[!grepl("^\\s*#", src[hit]) & !grepl("`", src[hit])]
    for (i in hit) {
      n <- n + 1L
      expect_true(
        grepl("if (.spicy_writes())", src[i - 1L], fixed = TRUE),
        info = paste0(basename(f), ":", i)
      )
    }
  }
  expect_gt(n, 10L)
})

test_that("a table with rows below enters the family, its rows intact", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  m2 <- lm(qsec ~ hp + factor(gear), data = mtcars)
  sc <- c("b", "se", "ci", "p", "partial_f", "partial_p")
  below_roles <- c("below_se", "below_ci")
  coef_p <- function(df) {
    df$p[df$.row_role %in% c("coef", "level") & df$variable != "(Intercept)"]
  }
  term_p <- function(df) {
    v <- df[["p (F)"]]
    v[!is.na(v)]
  }
  under <- function(df) df$B[df$.row_role %in% below_roles]
  df_of <- function(...) as.data.frame(table_regression(...))
  alone <- under(df_of(m1, se_layout = "below", ci_layout = "below"))
  raw1 <- df_of(m1, show_columns = sc)
  raw2 <- df_of(m2, show_columns = sc)
  expect_length(alone, 8L)
  for (tests in c(FALSE, TRUE)) {
    cols <- if (tests) sc else c("b", "se", "ci", "p")
    res <- p_adjust_tables(
      a = table_regression(
        m1,
        show_columns = cols,
        se_layout = "below",
        ci_layout = "below"
      ),
      b = table_regression(m2, show_columns = cols),
      method = "holm"
    )
    a <- as.data.frame(res$a)
    b <- as.data.frame(res$b)
    expect_equal(
      c(coef_p(a), coef_p(b)),
      stats::p.adjust(c(coef_p(raw1), coef_p(raw2)), method = "holm")
    )
    expect_identical(under(a), alone)
    expect_true(all(is.na(a$p[a$.row_role %in% below_roles])))
    note <- attr(res$a, "note")
    expect_match(
      note,
      "Standard errors in parentheses. 95% CIs in brackets.",
      fixed = TRUE
    )
    expect_match(
      note,
      "P-values adjusted for 6 tests across 2 tables (Holm method).",
      fixed = TRUE
    )
    if (tests) {
      expect_equal(
        c(term_p(a), term_p(b)),
        stats::p.adjust(c(term_p(raw1), term_p(raw2)), method = "holm")
      )
      expect_match(
        note,
        "p (F): p-values adjusted for 4 tests across 2 tables (Holm method).",
        fixed = TRUE
      )
    }
  }
  # `p_adjust` of the table alone.
  x <- table_regression(
    m1,
    show_columns = sc,
    se_layout = "below",
    ci_layout = "below",
    p_adjust = "holm"
  )
  df <- as.data.frame(x)
  expect_equal(coef_p(df), stats::p.adjust(coef_p(raw1), method = "holm"))
  expect_equal(term_p(df), stats::p.adjust(term_p(raw1), method = "holm"))
  expect_identical(under(df), alone)
  expect_match(
    attr(x, "note"),
    paste(
      "Standard errors in parentheses. 95% CIs in brackets.",
      "P-values adjusted for 3 tests (Holm method).",
      "p (F): p-values adjusted for 2 tests (Holm method)."
    ),
    fixed = TRUE
  )
})
