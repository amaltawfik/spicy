# ---------------------------------------------------------------------------
# table_outcome_svy(): the design twin of table_outcome().
#
# The witnesses fall in five groups:
#   * ORACLES -- every number is survey's own: pinned at 17 significant
#     digits (survey 4.5, `api`) where test-table_continuous_svy.R pinned
#     the same domain, read off a direct call to survey otherwise;
#   * the TWIN -- the `Overall` row is `table_continuous_svy(select = )`,
#     each level the domain of `table_continuous_svy(by = )`;
#   * CONTINUITY with `table_outcome()` on a design of equal weights;
#   * an INDEPENDENT oracle, the two-stratum micro design whose variances
#     are exact rationals;
#   * the REFUSALS and DEGRADATIONS, one per branch, and the outputs.
# ---------------------------------------------------------------------------

.osvy_design <- function(which = "clus1") {
  skip_if_not_installed("survey", "4.5")
  data(api, package = "survey", envir = environment())
  switch(
    which,
    clus1 = survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1,
      fpc = ~fpc
    ),
    strat = survey::svydesign(
      id = ~1,
      strata = ~stype,
      weights = ~pw,
      data = apistrat,
      fpc = ~fpc
    ),
    rep1 = survey::as.svrepdesign(survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1,
      fpc = ~fpc
    )),
    micro = survey::svydesign(
      id = ~psu,
      strata = ~st,
      weights = ~w,
      data = data.frame(
        st = c("A", "A", "A", "B", "B", "B"),
        psu = 1:6,
        y = c(10, 14, 12, 22, 26, 30),
        w = c(5, 5, 5, 2, 2, 2)
      )
    ),
    # LINEAR calibration on a continuous total: 28 of the 183 weights go
    # negative.
    neg = survey::calibrate(
      survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc),
      ~api99,
      c(`(Intercept)` = 6194, api99 = 6194 * 500),
      calfun = "linear"
    )
  )
}

.osvy_long <- function(...) {
  suppressWarnings(table_outcome_svy(..., output = "long"))
}

# survey's own numbers for `var` on the domain `keep` of `d`, by direct
# calls: the oracle of a domain no other file pinned.
.osvy_oracle <- function(d, keep, var = "api00", qrule = "math") {
  sub <- d[keep, ]
  f <- stats::as.formula(paste0("~", var))
  m <- survey::svymean(f, sub, na.rm = TRUE)
  ci <- stats::confint(m, df = survey::degf(sub))
  q <- survey::svyquantile(
    f,
    sub,
    c(0.25, 0.5, 0.75),
    na.rm = TRUE,
    ci = FALSE,
    se = FALSE,
    qrule = qrule
  )
  list(
    mean = unname(stats::coef(m)),
    se = unname(survey::SE(m))[[1L]],
    ci = unname(ci[1L, ]),
    sd = sqrt(unname(stats::coef(survey::svyvar(f, sub, na.rm = TRUE)))),
    q = as.numeric(q[[1L]]),
    degf = survey::degf(sub)
  )
}

# ---- oracles --------------------------------------------------------------

test_that("the Overall row and the levels are survey's own (cluster design)", {
  d <- .osvy_design("clus1")
  out <- .osvy_long(d, api00, select = c(stype, sch.wide))
  expect_identical(
    out$.row_role,
    c(
      "summary",
      "factor_header",
      rep("level", 3L),
      "factor_header",
      "level",
      "level"
    )
  )
  expect_identical(out$level, c(NA, NA, "E", "H", "M", NA, "No", "Yes"))
  ov <- out[1L, ]
  expect_equal(ov$mean, 644.16939890710387, tolerance = 1e-12)
  expect_equal(ov$se, 23.542240693781036, tolerance = 1e-12)
  expect_equal(
    c(ov$ci_lower, ov$ci_upper),
    c(593.67631446332553, 694.66248335088221),
    tolerance = 1e-12
  )
  expect_equal(ov$sd, 105.74886663549471, tolerance = 1e-12)
  expect_equal(c(ov$q1, ov$median, ov$q3), c(552, 652, 719))
  expect_identical(ov$degf, 14)
  expect_identical(ov$n, 183L)
  # The domains of `stype`, the numbers test-table_continuous_svy.R pins
  # for `by = stype`, each with the degrees of freedom of its PSU.
  lv <- out[out$variable == "stype" & out$.row_role == "level", ]
  expect_equal(
    lv$mean,
    c(648.86805555555554, 618.57142857142856, 631.44000000000005),
    tolerance = 1e-12
  )
  expect_equal(
    lv$se,
    c(22.362408893831887, 38.020249359407529, 31.609465227245526),
    tolerance = 1e-12
  )
  expect_identical(lv$degf, c(14, 7, 11))
  expect_identical(lv$n, c(144L, 14L, 25L))
  # The domains of `sch.wide`, pinned (survey 4.5), then against direct
  # calls to survey.
  sw <- out[out$variable == "sch.wide" & out$.row_role == "level", ]
  expect_equal(
    sw$mean,
    c(608.04347826086962, 649.36249999999995),
    tolerance = 1e-12
  )
  expect_equal(
    sw$se,
    c(28.987688541354743, 23.42657039917427),
    tolerance = 1e-12
  )
  expect_equal(
    c(sw$ci_lower, sw$ci_upper),
    c(
      542.4687709940805,
      599.11750366428168,
      673.61818552765874,
      699.60749633571822
    ),
    tolerance = 1e-12
  )
  expect_equal(
    sw$sd,
    c(89.555203016640959, 107.12066243612722),
    tolerance = 1e-12
  )
  expect_equal(c(sw$q1, sw$median, sw$q3), c(547, 553, 614, 657, 696, 724))
  expect_identical(sw$degf, c(9, 14))
  expect_identical(sw$n, c(23L, 160L))
  for (g in c("No", "Yes")) {
    ref <- .osvy_oracle(d, d$variables$sch.wide == g)
    row <- out[out$variable == "sch.wide" & out$level %in% g, ]
    expect_equal(row$mean, ref$mean, tolerance = 1e-12, info = g)
    expect_equal(row$se, ref$se, tolerance = 1e-12, info = g)
    expect_equal(c(row$ci_lower, row$ci_upper), ref$ci, tolerance = 1e-12)
    expect_equal(row$sd, ref$sd, tolerance = 1e-12, info = g)
    expect_equal(c(row$q1, row$median, row$q3), ref$q, tolerance = 1e-12)
    expect_equal(row$degf, ref$degf)
  }
  # The header rows describe nothing.
  hd <- out[out$.row_role == "factor_header", ]
  expect_true(all(is.na(hd$mean)) && all(is.na(hd$n)) && all(is.na(hd$degf)))
})

test_that("the Overall row and each block are the rows of the twin", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  cols <- c("mean", "sd", "se", "ci_lower", "ci_upper", "median", "q1", "q3")
  out <- .osvy_long(d, api00, select = c(stype, sch.wide))
  whole <- suppressWarnings(
    table_continuous_svy(d, select = api00, output = "long")
  )
  for (v in c(cols, "n", "weighted_n", "degf")) {
    expect_equal(out[[v]][[1L]], whole[[v]][[1L]], tolerance = 1e-12, info = v)
  }
  for (g in c("stype", "sch.wide")) {
    by <- suppressWarnings(table_continuous_svy(
      d,
      select = api00,
      by = !!g,
      output = "long"
    ))
    rows <- out[out$variable == g & out$.row_role == "level", ]
    for (v in c(cols, "n", "weighted_n", "degf")) {
      expect_equal(rows[[v]], by[[v]], tolerance = 1e-12, info = paste(g, v))
    }
  }
})

test_that("each block carries survey's test of its observed levels", {
  d <- .osvy_design("clus1")
  out <- .osvy_long(d, api00, select = c(stype, sch.wide), statistic = TRUE)
  hd <- out[out$.row_role == "factor_header", ]
  expect_identical(hd$test_type, c("design_f", "design_t"))
  expect_equal(hd$statistic[[1L]], 1.27820074251777616, tolerance = 1e-12)
  expect_identical(c(hd$df[[1L]], hd$df.residual[[1L]]), c(2, 12))
  expect_equal(hd$p.value[[1L]], 0.31387976824321751, tolerance = 1e-12)
  expect_equal(hd$statistic[[2L]], 2.108989847792919203, tolerance = 1e-12)
  expect_identical(hd$df[[2L]], 13)
  expect_true(is.na(hd$df.residual[[2L]]))
  expect_equal(hd$p.value[[2L]], 0.054908817089046651, tolerance = 1e-12)
  # The level rows carry no test.
  expect_true(all(is.na(out$p.value[out$.row_role != "factor_header"])))
  # Against direct calls to survey.
  tt <- survey::svyttest(api00 ~ sch.wide, d)
  expect_equal(hd$p.value[[2L]], unname(tt$p.value), tolerance = 1e-12)
  rt <- survey::regTermTest(survey::svyglm(api00 ~ stype, design = d), ~stype)
  expect_equal(hd$statistic[[1L]], as.numeric(rt$Ftest), tolerance = 1e-12)
  expect_equal(hd$p.value[[1L]], as.numeric(rt$p), tolerance = 1e-12)
})

test_that("the rank tests are survey's, the three-group swap included", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  out <- .osvy_long(
    d,
    api00,
    select = c(stype, sch.wide),
    test = "nonparametric",
    statistic = TRUE
  )
  hd <- out[out$.row_role == "factor_header", ]
  expect_identical(hd$test_type, c("design_f", "design_t"))
  expect_equal(hd$statistic[[1L]], 2.22397482137552860 / 2, tolerance = 1e-12)
  expect_identical(c(hd$df[[1L]], hd$df.residual[[1L]]), c(2, 12))
  expect_equal(hd$p.value[[1L]], 0.36054678485732611, tolerance = 1e-12)
  expect_equal(hd$statistic[[2L]], 2.229818667888981754, tolerance = 1e-12)
  expect_equal(hd$p.value[[2L]], 0.044015702394679203, tolerance = 1e-12)
  # A median without a mean takes the rank test unasked, and says so in
  # the note; asked for, the Welch test runs with a caveat.
  med <- .osvy_long(d, api00, select = sch.wide, show_columns = c("med", "n"))
  expect_equal(
    med$p.value[[2L]],
    0.044015702394679203,
    tolerance = 1e-12
  )
  expect_warning(
    table_outcome_svy(
      d,
      api00,
      select = sch.wide,
      show_columns = c("med", "n"),
      test = "welch"
    ),
    class = "spicy_caveat"
  )
  expect_warning(
    st <- table_outcome_svy(d, api00, select = sch.wide, test = "student"),
    class = "spicy_ignored_arg"
  )
  expect_equal(
    st$p.value[[2L]],
    0.054908817089046651,
    tolerance = 1e-12
  )
})

test_that("`qrule` reaches survey, and the note names the rule", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  tok <- c("m", "q1", "med", "q3")
  keep <- d$variables$stype == "H"
  for (rule in c("math", "school", "hf7")) {
    out <- .osvy_long(
      d,
      api00,
      select = stype,
      show_columns = tok,
      qrule = rule
    )
    ref <- .osvy_oracle(d, keep, qrule = rule)
    expect_equal(
      c(out$q1[[4L]], out$median[[4L]], out$q3[[4L]]),
      ref$q,
      tolerance = 1e-12,
      info = rule
    )
  }
  # "spicy" is the type-7 rule of `table_outcome(weights = )`.
  sp <- .osvy_long(
    d,
    api00,
    select = stype,
    show_columns = tok,
    qrule = "spicy"
  )
  sub <- d[keep, ]
  expect_equal(
    c(sp$q1[[4L]], sp$median[[4L]], sp$q3[[4L]]),
    .wtd_quantile7(
      sub$variables$api00,
      stats::weights(sub),
      probs = c(0.25, 0.5, 0.75)
    ),
    tolerance = 1e-12
  )
  note <- attr(
    table_outcome_svy(d, api00, select = stype, show_columns = tok),
    "note"
  )
  expect_match(note, "Quantiles: Hyndman-Fan type 1.", fixed = TRUE)
  note <- attr(
    table_outcome_svy(
      d,
      api00,
      select = stype,
      show_columns = tok,
      qrule = "school"
    ),
    "note"
  )
  expect_match(note, "Quantiles: Hyndman-Fan type 2.", fixed = TRUE)
  # No quantile shown, no sentence.
  expect_no_match(attr(table_outcome_svy(d, api00, stype), "note"), "Quantiles")
  expect_error(
    table_outcome_svy(d, api00, select = stype, qrule = "nope"),
    class = "spicy_invalid_input"
  )
})

test_that("the domains match gtsummary 2.7.0, whose quantiles are qrule 'math'", {
  skip_on_cran()
  # Constants read off gtsummary 2.7.0 (survey 4.5), never called here:
  #   tb <- gtsummary::tbl_svycontinuous(
  #     dclus1, variable = api00, include = c(stype, sch.wide),
  #     statistic = everything() ~ "{mean} {sd} {median} {p25} {p75}"
  #   )
  #   tb$cards[[1]]   # columns group1_level, stat_name, stat
  # Its quartiles are those of qrule = "math": under "school" the H median
  # would be 634.5 and the Yes quartiles 553.5, 659, 726.5.
  d <- .osvy_design("clus1")
  out <- .osvy_long(
    d,
    api00,
    select = c(stype, sch.wide),
    show_columns = c("m", "sd", "med", "q1", "q3")
  )
  lv <- out[out$.row_role == "level", ]
  expect_identical(lv$level, c("E", "H", "M", "No", "Yes"))
  expect_equal(
    lv$mean,
    c(
      648.86805555555554,
      618.57142857142856,
      631.44000000000005,
      608.04347826086962,
      649.36249999999995
    ),
    tolerance = 1e-12
  )
  expect_equal(
    lv$sd,
    c(
      106.16415884264389,
      96.740504829803712,
      109.06384980062519,
      89.555203016640959,
      107.12066243612722
    ),
    tolerance = 1e-12
  )
  expect_equal(lv$median, c(652, 608, 642, 614, 657))
  expect_equal(lv$q1, c(553, 529, 547, 547, 553))
  expect_equal(lv$q3, c(729, 703, 699, 696, 724))
})

test_that("a stratified design: the Overall row, a block and the design effect", {
  skip_on_cran()
  d <- .osvy_design("strat")
  out <- .osvy_long(
    d,
    api00,
    select = sch.wide,
    show_columns = c("m", "sd", "se", "ci", "n", "weighted_n", "deff"),
    deff = TRUE
  )
  expect_equal(out$mean[[1L]], 662.28736315932076, tolerance = 1e-12)
  expect_equal(out$se[[1L]], 9.4089408027845831, tolerance = 1e-12)
  expect_equal(
    c(out$ci_lower[[1L]], out$ci_upper[[1L]]),
    c(643.73218827208620, 680.84253804655532),
    tolerance = 1e-12
  )
  expect_equal(out$sd[[1L]], 123.25009616964741, tolerance = 1e-12)
  expect_identical(out$n[[1L]], 200L)
  expect_equal(out$weighted_n[[1L]], 6193.9999580383301, tolerance = 1e-12)
  expect_equal(out$deff[[1L]], 1.2044572685377175, tolerance = 1e-12)
  expect_identical(out$degf[[1L]], 197)
  for (g in c("No", "Yes")) {
    keep <- d$variables$sch.wide == g
    ref <- .osvy_oracle(d, keep)
    row <- out[out$level %in% g, ]
    expect_equal(row$mean, ref$mean, tolerance = 1e-12, info = g)
    expect_equal(row$se, ref$se, tolerance = 1e-12, info = g)
    expect_equal(row$degf, ref$degf)
    dm <- survey::svymean(~api00, d[keep, ], deff = TRUE)
    expect_equal(row$deff, unname(survey::deff(dm)), tolerance = 1e-12)
  }
  note <- attr(table_outcome_svy(d, api00, select = sch.wide), "note")
  expect_match(note, "Design: stratified (stype)", fixed = TRUE)
  rep <- attr(
    table_outcome_svy(d, api00, select = sch.wide, deff = "replace"),
    "note"
  )
  expect_match(rep, "WITH replacement", fixed = TRUE)
})

test_that("a replicate design: the same point estimates, its own errors", {
  skip_on_cran()
  out <- .osvy_long(.osvy_design("rep1"), api00, select = stype)
  expect_equal(out$mean[[1L]], 644.16939890710387, tolerance = 1e-12)
  expect_equal(out$se[[1L]], 26.329360589527614, tolerance = 1e-12)
  expect_equal(out$weighted_n[[1L]], 6194.0003242492676, tolerance = 1e-12)
  expect_equal(
    out$mean[3:5],
    c(648.86805555555554, 618.57142857142856, 631.44000000000005),
    tolerance = 1e-12
  )
  note <- attr(table_outcome_svy(.osvy_design("rep1"), api00, stype), "note")
  expect_match(note, "replicate weights (JK1), 15 replicates", fixed = TRUE)
  expect_match(
    note,
    "Std. errors: design-based (replicate weights, JK1).",
    fixed = TRUE
  )
})

# ---- continuity with table_outcome() ----------------------------------------

test_that("on a design of equal weights, the cells are those of table_outcome()", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  data(api, package = "survey", envir = environment())
  d <- apiclus1[, c("api00", "stype", "sch.wide")]
  d$stype[1:5] <- NA
  des <- survey::svydesign(ids = ~1, weights = ~1, data = d)
  tok <- c("m", "sd", "ci", "q1", "med", "q3", "n")
  svy <- .osvy_long(
    des,
    api00,
    select = c(stype, sch.wide),
    show_columns = tok,
    qrule = "spicy"
  )
  plain <- table_outcome(
    d,
    api00,
    select = c(stype, sch.wide),
    show_columns = tok,
    output = "long"
  )
  expect_identical(svy$level, plain$level)
  expect_identical(svy$.row_role, plain$.row_role)
  expect_identical(svy$n, plain$n)
  # survey's variance of equal weights is `var()`, and the type-7 rule
  # is the same function: exact on every row, the (Missing) level
  # included.
  for (v in c("mean", "sd", "q1", "median", "q3")) {
    expect_equal(svy[[v]], plain[[v]], tolerance = 1e-12, info = v)
  }
  # The interval of the Overall row is the t interval of the sample:
  # s / sqrt(n) on n - 1 degrees of freedom.
  expect_equal(svy$ci_lower[[1L]], plain$ci_lower[[1L]], tolerance = 1e-12)
  expect_equal(svy$ci_upper[[1L]], plain$ci_upper[[1L]], tolerance = 1e-12)
  # Within a level it is not: survey's domain variance is not the
  # variance of a separate sample, and the two intervals differ.
  lv <- which(svy$.row_role == "level")
  expect_false(isTRUE(all.equal(svy$ci_lower[lv], plain$ci_lower[lv])))
  # Nor are the tests: a design-based t against Welch's.
  expect_false(isTRUE(all.equal(svy$p.value, plain$p.value)))
})

# ---- an oracle that does not come from survey -----------------------------

test_that("the two-stratum micro design matches a hand linearization", {
  skip_on_cran()
  out <- .osvy_long(
    .osvy_design("micro"),
    y,
    select = st,
    show_columns = c("m", "sd", "se", "ci", "n", "weighted_n"),
    p_value = FALSE
  )
  # Overall: the rational variance 492/441 of test-table_continuous_svy.R.
  expect_equal(out$mean[[1L]], 16)
  expect_equal(out$se[[1L]]^2, 492 / 441, tolerance = 1e-12)
  expect_identical(out$degf[[1L]], 4)
  expect_equal(
    c(out$ci_lower[[1L]], out$ci_upper[[1L]]),
    c(13.067403257405918, 18.932596742594082),
    tolerance = 1e-12
  )
  # Each stratum is a domain of three PSUs: z = w (y - ybar) / sum(w),
  # variance 3/2 * sum(z^2), that is 4/3 in A (10, 14, 12) and 16/3 in
  # B (22, 26, 30), on 2 degrees of freedom; svyvar is 4 and 16.
  a <- out[out$level %in% "A", ]
  b <- out[out$level %in% "B", ]
  expect_equal(c(a$mean, b$mean), c(12, 26))
  expect_equal(c(a$se, b$se)^2, c(4 / 3, 16 / 3), tolerance = 1e-12)
  expect_equal(c(a$sd, b$sd), c(2, 4), tolerance = 1e-12)
  expect_identical(c(a$degf, b$degf), c(2, 2))
  expect_equal(
    c(a$ci_lower, a$ci_upper),
    12 + c(-1, 1) * stats::qt(0.975, 2) * 2 / sqrt(3),
    tolerance = 1e-12
  )
  expect_identical(c(a$n, b$n), c(3L, 3L))
  expect_equal(c(a$weighted_n, b$weighted_n), c(15, 6))
})

# ---- the levels of a block ---------------------------------------------------

test_that("the missing values of a grouping are a domain, or leave the block", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  d$variables$s2 <- d$variables$stype
  d$variables$s2[1:4] <- NA
  shown <- .osvy_long(d, api00, select = s2, statistic = TRUE)
  expect_identical(shown$level[6L], "(Missing)")
  expect_identical(shown$.row_role[6L], "missing")
  expect_identical(shown$n[6L], 4L)
  # Four rows of one district: a domain of one PSU, no degrees of freedom,
  # so no standard error and no interval; its mean stays.
  expect_identical(shown$degf[6L], 0)
  expect_true(is.na(shown$se[6L]) && is.na(shown$ci_lower[6L]))
  expect_false(is.na(shown$mean[6L]))
  dropped <- .osvy_long(d, api00, select = s2, drop_na = TRUE, statistic = TRUE)
  expect_false("missing" %in% dropped$.row_role)
  # The (Missing) level is never compared: the same test either way.
  expect_equal(shown$p.value[[2L]], dropped$p.value[[2L]], tolerance = 1e-12)
  expect_identical(sum(shown$n[3:6]), shown$n[[1L]])
  note <- attr(
    suppressWarnings(table_outcome_svy(d, api00, select = s2, drop_na = TRUE)),
    "note"
  )
  expect_match(note, "Missing values removed: 4 for s2.", fixed = TRUE)
  # A grouping no observation holds is refused under drop_na = TRUE.
  d$variables$none <- NA_character_
  expect_error(
    table_outcome_svy(d, api00, select = none, drop_na = TRUE),
    class = "spicy_invalid_data"
  )
})

test_that("an empty declared level keeps its row, survey is not asked", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  d$variables$f <- factor(
    as.character(d$variables$stype),
    levels = c("E", "H", "M", "Z")
  )
  expect_no_warning(out <- table_outcome_svy(d, api00, f, output = "long"))
  z <- out[out$level %in% "Z", ]
  expect_identical(z$n, 0L)
  expect_true(is.na(z$mean) && is.na(z$se) && is.na(z$degf))
  # The comparison runs on the three levels with data.
  ref <- .osvy_long(d, api00, select = stype)
  expect_equal(out$p.value[[2L]], ref$p.value[[2L]], tolerance = 1e-12)
  expect_identical(.no_data_groups(1:3, c("a", "b", "c"), "z"), character(0))
})

test_that("a level where the outcome has no data shows a dash and is named", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  d$variables$y <- d$variables$api00
  d$variables$y[d$variables$stype == "H"] <- NA
  x <- table_outcome_svy(d, y, select = c(stype, sch.wide))
  long <- .osvy_long(d, y, select = c(stype, sch.wide))
  h <- long[long$level %in% "H", ]
  expect_true(is.na(h$n) && is.na(h$mean))
  expect_match(attr(x, "note"), "No data for y in H.", fixed = TRUE)
  # Its rows are not missing values of the outcome.
  expect_no_match(attr(x, "note"), "Missing values removed")
  ref <- suppressWarnings(table_continuous_svy(
    d,
    select = y,
    by = stype,
    output = "long"
  ))
  expect_equal(long$p.value[[2L]], ref$p.value[[1L]], tolerance = 1e-12)
})

test_that("missing and declared missing values of the outcome are counted", {
  skip_on_cran()
  skip_if_not_installed("labelled")
  d <- .osvy_design("clus1")
  y <- d$variables$api00
  y[1:3] <- NA
  y[4:5] <- 999
  d$variables$y <- labelled::labelled_spss(y, na_values = 999)
  note <- attr(table_outcome_svy(d, y, select = stype), "note")
  expect_match(note, "Missing values removed: 3 for y.", fixed = TRUE)
  expect_match(note, "Declared missing values removed: 2 for y.", fixed = TRUE)
  out <- .osvy_long(d, y, select = stype)
  expect_identical(out$n[[1L]], 178L)
  zap <- .osvy_long(d, y, select = stype, user_na = FALSE)
  expect_identical(zap$n[[1L]], 180L)
})

# ---- refusals and degradations ----------------------------------------------

test_that("the refusals of the twin, one per branch", {
  d <- .osvy_design("clus1")
  data(api, package = "survey", envir = environment())
  expect_error(
    table_outcome_svy(apiclus1, api00, select = stype),
    class = "spicy_wrong_regime"
  )
  err <- expect_error(
    table_outcome(d, api00, select = stype),
    class = "spicy_wrong_regime"
  )
  expect_match(conditionMessage(err), "table_outcome_svy(design", fixed = TRUE)
  expect_error(
    table_outcome_svy(
      d,
      api00,
      select = stype,
      show_columns = c("m", "med_ci")
    ),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_outcome_svy(d, api00, select = stype, show_columns = c("m", "deff")),
    "requires `deff = TRUE`"
  )
  expect_error(
    table_outcome_svy(
      d,
      api00,
      select = stype,
      show_columns = list(api00 = "m")
    ),
    "character vector here"
  )
  expect_error(table_outcome_svy(d, select = stype), "`outcome` is required")
  expect_error(table_outcome_svy(d, api00), "`select` is required")
  err <- expect_error(
    table_outcome_svy(d, api00, select = NULL),
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err),
    "`select` selects no column",
    fixed = TRUE
  )
  expect_match(conditionMessage(err), "where(is.factor)", fixed = TRUE)
  expect_error(
    table_outcome_svy(d, c(api00, api99), select = stype),
    "exactly one column"
  )
  expect_error(
    table_outcome_svy(d, stype, select = sch.wide),
    class = "spicy_not_implemented"
  )
  expect_error(
    table_outcome_svy(d, api00, select = c(stype, api00)),
    class = "spicy_invalid_input"
  )
  err <- expect_error(
    table_outcome_svy(d, api00, select = c(stype, pw)),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "table_continuous(<data>", fixed = TRUE)
  expect_error(
    table_outcome_svy(d, api00, select = stype, p_value = "yes"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_outcome_svy(d, api00, select = stype, labels = c(stype = "Overall")),
    class = "spicy_label_collision"
  )
  expect_error(
    table_outcome_svy(d, api00, select = stype, df = -1),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_outcome_svy(d, api00, select = stype, digits = 1.5),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_outcome_svy(d, api00, select = stype, p_adjust = "nope"),
    class = "spicy_invalid_input"
  )
  two <- survey::twophase(
    id = list(~id, ~id),
    subset = ~in2,
    data = data.frame(
      id = 1:20,
      y = seq_len(20),
      g = rep(c("a", "b"), 10),
      in2 = rep(c(TRUE, FALSE), 10)
    )
  )
  expect_error(
    table_outcome_svy(two, y, select = g),
    class = "spicy_unsupported"
  )
})

test_that("arguments that reach nothing warn", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  expect_warning(
    table_outcome_svy(
      d,
      api00,
      select = stype,
      test = "nonparametric",
      p_value = FALSE
    ),
    class = "spicy_ignored_arg"
  )
  expect_warning(
    table_outcome_svy(
      d,
      api00,
      select = stype,
      show_columns = "m",
      show_n = TRUE
    ),
    class = "spicy_ignored_arg"
  )
  expect_warning(
    table_outcome_svy(d, api00, select = stype, show_columns = "m", ci = TRUE),
    class = "spicy_ignored_arg"
  )
  d$variables$many <- seq_len(nrow(d$variables)) %% 25
  expect_warning(
    table_outcome_svy(d, api00, select = many, p_value = FALSE),
    class = "spicy_caveat"
  )
})

test_that("a stratum with a single PSU leaves a dash, a warning and a sentence", {
  skip_on_cran()
  d <- .svy_lonely_design()
  withr::local_options(
    survey.lonely.psu = "fail",
    survey.adjust.domain.lonely = FALSE
  )
  expect_warning(
    x <- table_outcome_svy(d, api00, select = sch.wide),
    class = "spicy_svy_estimation_failed"
  )
  long <- suppressWarnings(table_outcome_svy(
    d,
    api00,
    sch.wide,
    output = "long"
  ))
  expect_true(is.na(long$mean[long$level %in% "No"]))
  expect_false(is.na(long$mean[long$level %in% "Yes"]))
  expect_match(attr(x, "note"), .SVY_LONELY_EN, fixed = TRUE)
})

test_that("negative weights keep the cells and withhold every test", {
  skip_on_cran()
  d <- .osvy_design("neg")
  expect_warning(
    x <- table_outcome_svy(d, api00, select = c(stype, sch.wide)),
    class = "spicy_negative_weights_no_test"
  )
  long <- .osvy_long(d, api00, select = c(stype, sch.wide))
  expect_identical(long$n[[1L]], 183L)
  expect_true(all(is.na(long$p.value)))
  expect_false(anyNA(long$mean[long$.row_role != "factor_header"]))
  expect_match(attr(x, "note"), "28 of 183 rows", fixed = TRUE)
  expect_match(
    attr(x, "note"),
    "a design-based test is not defined when the weights change sign",
    fixed = TRUE
  )
  expect_no_match(attr(x, "note"), "Each block compares", fixed = TRUE)
})

test_that("an outcome with no variance, or constant within levels, is not compared", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  d$variables$k <- 5
  w <- expect_warning(
    table_outcome_svy(d, k, select = stype),
    class = "spicy_undefined_stat"
  )
  expect_match(
    conditionMessage(w),
    "`stype` (the outcome has no variance)",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(w),
    "The other blocks are unaffected.",
    fixed = TRUE
  )
  d$variables$kk <- as.numeric(d$variables$stype)
  w <- expect_warning(
    table_outcome_svy(d, kk, select = c(stype, sch.wide)),
    class = "spicy_undefined_stat"
  )
  expect_match(
    conditionMessage(w),
    "`stype` (the residual variance is zero)",
    fixed = TRUE
  )
  long <- .osvy_long(d, kk, select = c(stype, sch.wide))
  expect_true(is.na(long$p.value[[2L]]))
  expect_false(is.na(long$p.value[[6L]]))
  # The twin's own wording is unchanged.
  w <- expect_warning(
    table_continuous_svy(d, select = k, by = stype),
    class = "spicy_undefined_stat"
  )
  expect_match(
    conditionMessage(w),
    "(the variable has no variance)",
    fixed = TRUE
  )
  expect_match(conditionMessage(w), "Other selected variables", fixed = TRUE)
})

test_that("`df` moves the intervals, not the tests, and the note says so", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  out <- .osvy_long(d, api00, select = stype, df = 30)
  ref <- .osvy_long(d, api00, select = stype)
  m <- survey::svymean(~api00, d)
  expect_equal(
    out$ci_lower[[1L]],
    stats::confint(m, df = 30)[[1L]],
    tolerance = 1e-12
  )
  expect_equal(out$p.value[[2L]], ref$p.value[[2L]], tolerance = 1e-12)
  note <- attr(table_outcome_svy(d, api00, select = stype, df = 30), "note")
  expect_match(
    note,
    "30 degrees of freedom (supplied by the df argument)",
    fixed = TRUE
  )
})

test_that("`p_adjust` adjusts the p-values of the blocks", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  out <- .osvy_long(d, api00, select = c(stype, sch.wide), p_adjust = "holm")
  raw <- c(0.31387976824321751, 0.054908817089046651)
  hd <- out$.row_role == "factor_header"
  expect_equal(out$p_unadjusted[hd], raw, tolerance = 1e-12)
  expect_equal(out$p.value[hd], stats::p.adjust(raw, "holm"), tolerance = 1e-12)
  note <- attr(
    table_outcome_svy(d, api00, select = c(stype, sch.wide), p_adjust = "holm"),
    "note"
  )
  expect_match(note, "Adjusted for 2 tests (Holm method).", fixed = TRUE)
})

# ---- the note ----------------------------------------------------------------

test_that("the note: the design, the inference, then what the table says", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  note <- attr(table_outcome_svy(d, api00, select = c(stype, sch.wide)), "note")
  expect_true(startsWith(note, nb("Note. N = 183 (weighted 6194). ")))
  pos <- .svy_note_positions(
    note,
    nb(c(
      "Design: cluster (dnum), 15 PSUs",
      "degrees of freedom vary by group (7",
      "Std. errors: design-based (Taylor linearization).",
      "P-values: design-based Wald test (stype); design-based t-test (sch.wide).",
      "The group comparison uses 12 (stype) and 13 (sch.wide)",
      "Each block compares api00 across the levels of one variable",
      "Overall = the whole analytic sample.",
      "CI = confidence interval of the mean"
    ))
  )
  expect_true(all(pos > 0))
  expect_false(is.unsorted(pos))
  # p_value = FALSE: no comparison, nothing said of one.
  quiet <- attr(
    table_outcome_svy(d, api00, select = stype, p_value = FALSE),
    "note"
  )
  expect_no_match(quiet, "P-value|Each block|group comparison")
})

# ---- outputs -----------------------------------------------------------------

test_that("the long output, the data frame and the object agree", {
  d <- .osvy_design("clus1")
  x <- table_outcome_svy(d, api00, select = c(stype, sch.wide))
  expect_s3_class(x, "spicy_outcome_svy_table")
  expect_s3_class(x, "spicy_table")
  long <- table_outcome_svy(
    d,
    api00,
    select = c(stype, sch.wide),
    output = "long"
  )
  expect_true(all(
    c("se", "deff", "degf", "df", "df.residual", "p.value") %in% names(long)
  ))
  expect_false(any(c("df1", "df2", "es_type") %in% names(long)))
  df <- table_outcome_svy(
    d,
    api00,
    select = c(stype, sch.wide),
    output = "data.frame"
  )
  expect_identical(df, as.data.frame(x))
  expect_equal(df$M, long$mean, tolerance = 1e-12)
  expect_equal(df$p, long$p.value, tolerance = 1e-12)
  for (fr in list(x, long, df)) {
    expect_identical(attr(fr, "note"), attr(x, "note"))
  }
  expect_identical(attr(x, "title"), "Descriptive statistics of api00")
  st <- as_structured(x)
  expect_identical(st$body$.row_role, long$.row_role)
  expect_identical(st$body$.level, long$level)
})

test_that("tidy() carries survey's standard error, glance() the tests", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .osvy_design("clus1")
  x <- table_outcome_svy(d, api00, select = c(stype, sch.wide))
  long <- .osvy_long(d, api00, select = c(stype, sch.wide))
  td <- broom::tidy(x)
  rows <- long[long$.row_role != "factor_header", ]
  expect_equal(td$std.error, rows$se, tolerance = 1e-12)
  expect_equal(td$conf.low, rows$ci_lower, tolerance = 1e-12)
  expect_true(all(td$outcome == "api00"))
  gl <- broom::glance(x)
  expect_identical(gl$variable, c("stype", "sch.wide"))
  expect_equal(
    gl$p.value,
    c(0.31387976824321751, 0.054908817089046651),
    tolerance = 1e-12
  )
  expect_identical(gl$nobs, c(183L, 183L))
  expect_true(all(is.na(gl$es_value)))
  # The plain table keeps sd / sqrt(n).
  plain <- broom::tidy(table_outcome(sochealth, bmi, select = sex))
  expect_equal(plain$std.error, plain$sd / sqrt(plain$n), tolerance = 1e-12)
})

test_that("the rendering engines and the files", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  d <- .osvy_design("clus1")
  run <- function(...) {
    table_outcome_svy(d, api00, select = c(stype, sch.wide), ...)
  }
  expect_s4_class(run(output = "tinytable"), "tinytable")
  expect_s3_class(run(output = "gt"), "gt_tbl")
  expect_s3_class(run(output = "flextable"), "flextable")
  path <- withr::local_tempfile(fileext = ".xlsx")
  expect_identical(run(output = "excel", excel_path = path), path)
  expect_identical(openxlsx2::wb_load(path)$sheet_names, "Outcome")
  cells <- unlist(openxlsx2::wb_to_df(path, col_names = FALSE))
  expect_true(any(grepl(
    "Descriptive statistics of api00",
    cells,
    fixed = TRUE
  )))
  skip_if_not_installed("officer")
  docx <- withr::local_tempfile(fileext = ".docx")
  expect_identical(run(output = "word", word_path = docx), docx)
  expect_true(file.exists(docx))
})

test_that("the console table, in English and in French", {
  skip_on_cran()
  d <- .osvy_design("clus1")
  expect_snapshot(table_outcome_svy(d, api00, select = c(stype, sch.wide)))
  expect_snapshot(table_outcome_svy(
    d,
    api00,
    select = stype,
    show_columns = c("m", "se", "ci", "n", "deff"),
    deff = TRUE,
    statistic = TRUE
  ))
  withr::local_options(spicy.language = "fr")
  x <- table_outcome_svy(d, api00, select = c(stype, sch.wide))
  expect_snapshot(x)
  # The French note puts its no-break space before a colon.
  expect_match(attr(x, "note"), "Plan de sondage[\u00A0\u202F]: ")
})
