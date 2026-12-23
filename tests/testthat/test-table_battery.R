# table_battery(): a battery of items rated on one scale (issue #13; ADR
# dev/decisions/2026-11-10-table-battery.md).
#
# Oracles, all independent of spicy: `prop.table(table())` for the row
# percentages of each item, `xtabs()` for the weighted ones,
# `chisq.test(table(item, group))` for the item tests, Holm's adjustment
# written out by hand, and `freq()` as a cross-check of one item. The data
# are the four life_sat_* items of sochealth, rated 1 to 5, given the
# labels of a satisfaction scale, and small frames built for the edges.

.bat_fig <- intToUtf8(0x2007L) # figure space: the decimal-alignment padding
.bat_bar <- intToUtf8(0x2502L) # the rule after the stub of the console

.BAT_SL <- c(
  "Very dissatisfied",
  "Dissatisfied",
  "Neutral",
  "Satisfied",
  "Very satisfied"
)
.BAT_ITEMS <- c(
  "life_sat_health",
  "life_sat_work",
  "life_sat_relationships",
  "life_sat_standard"
)

.bat_sat <- function() {
  d <- as.data.frame(sochealth[c("sex", "age_group", "weight")])
  for (v in .BAT_ITEMS) {
    d[[v]] <- factor(sochealth[[v]], levels = 1:5, labels = .BAT_SL)
  }
  d
}

.bat_tbl <- function(...) {
  table_battery(.bat_sat(), tidyselect::all_of(.BAT_ITEMS), ...)
}

# Holm's step-down adjustment, written out.
.bat_holm <- function(p) {
  m <- length(p)
  o <- order(p)
  adj <- pmin(1, cummax((m - seq_len(m) + 1) * p[o]))
  out <- numeric(m)
  out[o] <- adj
  out
}

# A small battery with a level nobody chose, a missing group and an item
# without data in one group.
.bat_small <- function() {
  lv <- c("Agree", "Neutral", "Disagree", "Unused")
  data.frame(
    g = factor(c(rep("A", 6), rep("B", 6), NA)),
    q1 = factor(
      c(
        "Agree",
        "Agree",
        "Neutral",
        "Disagree",
        "Agree",
        NA,
        "Disagree",
        "Disagree",
        "Neutral",
        "Agree",
        "Disagree",
        "Disagree",
        "Agree"
      ),
      levels = lv
    ),
    q2 = factor(
      c(
        "Neutral",
        "Agree",
        "Agree",
        "Agree",
        "Neutral",
        "Agree",
        NA,
        NA,
        NA,
        NA,
        NA,
        NA,
        "Agree"
      ),
      levels = lv
    ),
    stringsAsFactors = FALSE
  )
}

# ---- the numbers ---------------------------------------------------------------

test_that("the row percentages are those of prop.table(table()) for each item", {
  d <- .bat_sat()
  df <- .bat_tbl(output = "data.frame")
  expect_identical(df$variable, .BAT_ITEMS)
  for (i in seq_along(.BAT_ITEMS)) {
    x <- d[[.BAT_ITEMS[[i]]]]
    oracle <- 100 * as.vector(prop.table(table(x)))
    expect_equal(unname(unlist(df[i, .BAT_SL])), oracle)
    expect_identical(df$n[[i]], as.numeric(sum(!is.na(x))))
  }
})

test_that("one item agrees with freq()", {
  skip_on_cran()
  d <- .bat_sat()
  fr <- freq(d, life_sat_work, output = "data.frame")
  fr <- fr[!is.na(fr$value), ]
  df <- table_battery(d, life_sat_work, output = "data.frame")
  expect_equal(unname(unlist(df[1L, fr$value])), 100 * fr$valid_prop)
})

test_that("weights give the percentages of xtabs()", {
  d <- .bat_sat()
  df <- .bat_tbl(weights = weight, output = "data.frame")
  for (i in seq_along(.BAT_ITEMS)) {
    tab <- stats::xtabs(
      stats::as.formula(paste("weight ~", .BAT_ITEMS[[i]])),
      data = d
    )
    expect_equal(
      unname(unlist(df[i, .BAT_SL])),
      100 * as.vector(prop.table(tab))
    )
    expect_equal(df$n[[i]], sum(tab))
  }
  expect_match(attr(df, "note"), "Statistics weighted by weight.", fixed = TRUE)
})

test_that("a group whose rows all weigh zero holds no row", {
  skip_on_cran()
  # A row of zero weight is in no count, so such a group is a declared
  # group without rows: it said "No data for q1 in C." and, beside one
  # other group, kept a column of p-values with nothing to compare.
  d <- data.frame(
    g = factor(rep(c("A", "B", "C"), each = 4L)),
    q1 = factor(c(
      "yes",
      "no",
      "yes",
      "no",
      "yes",
      "yes",
      "no",
      "no",
      "yes",
      "no",
      "yes",
      "yes"
    )),
    w = c(1, 2, 1, 2, 2, 1, 1, 2, 0, 0, 0, 0)
  )
  kept <- d[d$w > 0, ]
  expect_identical(
    table_battery(d, q1, by = g, weights = w, output = "data.frame"),
    table_battery(kept, q1, by = g, weights = w, output = "data.frame")
  )
  two <- d[d$g != "A", ]
  expect_warning(
    df <- table_battery(
      two,
      q1,
      by = g,
      weights = w,
      p_value = TRUE,
      output = "data.frame"
    ),
    class = "spicy_ignored_arg"
  )
  expect_false("p" %in% names(df))
  expect_identical(
    df,
    suppressWarnings(table_battery(
      two[two$w > 0, ],
      q1,
      by = g,
      weights = w,
      p_value = TRUE,
      output = "data.frame"
    ))
  )
})

test_that("by: the percentages of each group, a chi-squared per item, Holm by hand", {
  d <- .bat_sat()
  df <- .bat_tbl(by = sex, output = "data.frame")
  long <- .bat_tbl(by = sex, output = "long")
  raw <- vapply(
    .BAT_ITEMS,
    function(v) {
      suppressWarnings(
        stats::chisq.test(table(d[[v]], d$sex), correct = FALSE)$p.value
      )
    },
    numeric(1)
  )
  expect_equal(df$p, unname(.bat_holm(raw)))
  expect_equal(df$p, unname(stats::p.adjust(raw, "holm")))
  first <- long[!duplicated(long$variable), ]
  expect_equal(first$p_unadjusted, unname(raw))
  expect_identical(unique(long$test_type), "chi_squared")
  stat <- vapply(
    .BAT_ITEMS,
    function(v) {
      unname(stats::chisq.test(table(d[[v]], d$sex), correct = FALSE)$statistic)
    },
    numeric(1)
  )
  expect_equal(first$statistic, unname(stat))
  expect_identical(first$df, rep(4, 4L))
  for (g in c("Female", "Male")) {
    x <- d$life_sat_health[d$sex == g]
    expect_equal(
      unname(unlist(df[1L, paste(g, .BAT_SL)])),
      100 * as.vector(prop.table(table(x)))
    )
    expect_identical(df[[paste(g, "n")]][[1L]], as.numeric(sum(!is.na(x))))
  }
  expect_match(
    attr(df, "note"),
    "Adjusted for 4 tests (Holm method).",
    fixed = TRUE
  )
})

test_that("p_adjust = \"none\" leaves the p-values raw", {
  skip_on_cran()
  d <- .bat_sat()
  df <- .bat_tbl(by = sex, p_adjust = "none", output = "data.frame")
  raw <- vapply(
    .BAT_ITEMS,
    function(v) {
      stats::chisq.test(table(d[[v]], d$sex), correct = FALSE)$p.value
    },
    numeric(1)
  )
  expect_equal(df$p, unname(raw))
  expect_false(grepl("Adjusted", attr(df, "note"), fixed = TRUE))
})

test_that("top adds up its levels, and with by keeps only itself and n", {
  skip_on_cran()
  df <- .bat_tbl(top = c("Very satisfied", "Satisfied"), output = "data.frame")
  top_col <- "Very satisfied + Satisfied"
  expect_identical(
    names(df),
    c("variable", "label", .BAT_SL, top_col, "n")
  )
  expect_equal(df[[top_col]], df[["Very satisfied"]] + df[["Satisfied"]])
  by_df <- .bat_tbl(
    by = sex,
    top = c("Very satisfied", "Satisfied"),
    output = "data.frame"
  )
  expect_identical(
    names(by_df),
    c(
      "variable",
      "label",
      paste("Female", c(top_col, "n")),
      paste("Male", c(top_col, "n")),
      "p"
    )
  )
  full <- .bat_tbl(by = sex, output = "data.frame")
  expect_equal(
    by_df[[paste("Female", top_col)]],
    full[["Female Very satisfied"]] + full[["Female Satisfied"]]
  )
  expect_equal(by_df$p, full$p)
})

test_that("percent_base = \"total\" adds the column of missing answers to the base", {
  d <- .bat_sat()
  df <- .bat_tbl(drop_na = FALSE, percent_base = "total", output = "data.frame")
  expect_identical(names(df), c("variable", "label", .BAT_SL, "(Missing)", "n"))
  for (i in seq_along(.BAT_ITEMS)) {
    x <- d[[.BAT_ITEMS[[i]]]]
    oracle <- 100 * as.vector(prop.table(table(x, useNA = "always")))
    expect_equal(unname(unlist(df[i, c(.BAT_SL, "(Missing)")])), oracle)
    expect_identical(df$n[[i]], as.numeric(nrow(d)))
  }
  expect_match(attr(df, "note"), "all respondents", fixed = TRUE)
})

test_that("levels leaves a level out of the percentages and the base", {
  skip_on_cran()
  d <- .bat_sat()
  shown <- .BAT_SL[-3L]
  df <- .bat_tbl(levels = shown, output = "data.frame")
  expect_identical(names(df), c("variable", "label", shown, "n"))
  x <- d$life_sat_health
  x <- droplevels(x[!is.na(x) & x != "Neutral"])
  expect_equal(
    unname(unlist(df[1L, shown])),
    100 * as.vector(prop.table(table(x)))
  )
  expect_identical(df$n[[1L]], as.numeric(length(x)))
  expect_match(
    attr(df, "note"),
    "Answers left out of the percentages and the base: Neutral.",
    fixed = TRUE
  )
  # The order of `levels` is the order of the columns.
  rev_df <- .bat_tbl(levels = rev(shown), output = "data.frame")
  expect_identical(names(rev_df)[3:6], rev(shown))
})

test_that("a level nobody chose keeps its column, at 0", {
  skip_on_cran()
  df <- table_battery(.bat_small(), c(q1, q2), output = "data.frame")
  expect_identical(df$Unused, c(0, 0))
  long <- table_battery(.bat_small(), c(q1, q2), output = "long")
  expect_identical(long$n[long$level == "Unused"], c(0, 0))
  printed <- attr(table_battery(.bat_small(), c(q1, q2)), "display_df")
  expect_identical(printed$Unused, c("0.0", "0.0"))
})

test_that("the machine outputs: data.frame, long, as.data.frame()", {
  tbl <- .bat_tbl(by = sex)
  df <- .bat_tbl(by = sex, output = "data.frame")
  expect_identical(as.data.frame(tbl), df)
  expect_identical(class(df), "data.frame")
  long <- .bat_tbl(by = sex, output = "long")
  expect_identical(
    names(long),
    c(
      "variable",
      "label",
      "group",
      "level",
      ".row_role",
      "n",
      "pct",
      "test_type",
      "statistic",
      "df",
      "p.value",
      "p_unadjusted"
    )
  )
  expect_identical(nrow(long), 4L * 2L * 5L)
  expect_identical(unique(long$.row_role), "level")
  # Without `by` and tests, the long output has no group and no test.
  plain <- .bat_tbl(output = "long", drop_na = FALSE)
  expect_identical(
    names(plain),
    c("variable", "label", "level", ".row_role", "n", "pct")
  )
  expect_identical(
    unique(plain$.row_role[plain$level == "(Missing)"]),
    "missing"
  )
  expect_s3_class(tbl, "spicy_battery_table")
  s <- as_structured(tbl)
  expect_identical(s$body$.row_role, rep("summary", 4L))
  expect_identical(s$body$.variable, .BAT_ITEMS)
  expect_named(s$spanners, c("Female", "Male"))
  expect_identical(s$col_meta[["Female Neutral"]]$scale_level, "Neutral")
  expect_identical(s$col_meta$p$p_adjust, "holm")
})

test_that("tidy() and glance() read the long output, with and without by", {
  skip_on_cran()
  skip_if_not_installed("broom")
  cols_tidy <- c(
    "variable",
    "label",
    "level",
    ".row_role",
    "group",
    "n",
    "proportion",
    "test_type",
    "statistic",
    "df",
    "p.value",
    "p_unadjusted"
  )
  cols_glance <- c(
    "variable",
    "label",
    "test_type",
    "statistic",
    "df",
    "p.value",
    "p_unadjusted",
    "nobs",
    "nobs_valid",
    "weighted_nobs",
    "weighted_nobs_valid"
  )
  tbl <- .bat_tbl(by = sex)
  long <- .bat_tbl(by = sex, output = "long")
  td <- broom::tidy(tbl)
  expect_s3_class(td, "tbl_df")
  expect_identical(names(td), cols_tidy)
  expect_identical(td$n, as.integer(long$n))
  expect_equal(td$proportion, long$pct / 100)
  expect_identical(td$group, long$group)
  expect_identical(td$p.value, long$p.value)
  gl <- broom::glance(tbl)
  expect_identical(names(gl), cols_glance)
  expect_identical(gl$variable, .BAT_ITEMS)
  expect_identical(gl$p.value, long$p.value[match(.BAT_ITEMS, long$variable)])
  # nobs: the base of each item, summed over the groups.
  df <- as.data.frame(tbl)
  expect_identical(gl$nobs, as.integer(df[["Female n"]] + df[["Male n"]]))
  # Without `by`: no group, no test; the column sets are fixed, but for
  # `p_unadjusted`, which comes only with an adjustment.
  plain <- .bat_tbl(drop_na = FALSE, percent_base = "total")
  td0 <- broom::tidy(plain)
  expect_identical(names(td0), setdiff(cols_tidy, "p_unadjusted"))
  expect_true(all(is.na(td0$group)) && all(is.na(td0$p.value)))
  expect_identical(
    unique(td0$.row_role[td0$level == "(Missing)"]),
    "missing"
  )
  expect_equal(
    as.vector(tapply(td0$proportion, td0$variable, sum)[.BAT_ITEMS]),
    rep(1, 4L)
  )
  expect_identical(
    names(broom::glance(plain)),
    setdiff(cols_glance, "p_unadjusted")
  )
  # `top` and `show_n = FALSE` change the display, not the long reading.
  top <- .bat_tbl(
    by = sex,
    top = c("Very satisfied", "Satisfied"),
    show_n = FALSE
  )
  expect_identical(broom::tidy(top), td)
  expect_identical(broom::glance(top), gl)
  # Weighted counts keep their fractions.
  w <- broom::tidy(.bat_tbl(weights = weight))
  expect_type(w$n, "double")
  # A table stripped of its attributes is refused, with the reason.
  expect_error(
    broom::tidy(structure(data.frame(), class = "spicy_battery_table")),
    class = "spicy_invalid_data"
  )
})

test_that("glance() counts rows under weights, and sums their weights apart", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .bat_sat()
  d$life_sat_work[1:7] <- NA
  d$weight[c(2, 10, 11)] <- 0
  d$weight[12] <- NA
  tbl <- table_battery(d, tidyselect::all_of(.BAT_ITEMS), weights = weight)
  gl <- broom::glance(tbl)
  # The rows of each item's base: an answer, a weight neither 0 nor NA.
  rows <- !is.na(d$weight) & d$weight > 0
  expect_identical(
    gl$nobs,
    vapply(
      .BAT_ITEMS,
      function(v) sum(rows & !is.na(d[[v]])),
      1L,
      USE.NAMES = FALSE
    )
  )
  expect_equal(
    gl$weighted_nobs,
    vapply(
      .BAT_ITEMS,
      function(v) sum(d$weight[rows & !is.na(d[[v]])]),
      1,
      USE.NAMES = FALSE
    )
  )
  # The rows of the unweighted table of the rows of positive weight.
  expect_identical(
    gl$nobs,
    broom::glance(table_battery(d[rows, ], tidyselect::all_of(.BAT_ITEMS)))$nobs
  )
  # Under `by` and `drop_na = FALSE`, the groups and the missing answers.
  by_tbl <- table_battery(
    d,
    tidyselect::all_of(.BAT_ITEMS),
    by = sex,
    drop_na = FALSE,
    weights = weight
  )
  expect_identical(broom::glance(by_tbl)$nobs, rep(sum(rows), 4L))
  # Without weights, no weighted count.
  expect_true(all(is.na(broom::glance(.bat_tbl())$weighted_nobs)))
})

test_that("glance() of a table without its recorded sizes counts the rows", {
  skip_on_cran()
  skip_if_not_installed("broom")
  # Item a has a missing answer, kept in the table by drop_na = FALSE.
  d <- data.frame(a = factor(c("x", "y", NA)), b = factor(c("y", "y", "x")))
  tbl <- table_battery(d, c(a, b), drop_na = FALSE)
  recorded <- broom::glance(tbl)
  attr(tbl, "nobs") <- NULL
  counted <- broom::glance(tbl)
  expect_identical(counted$nobs, c(3L, 3L))
  expect_identical(counted$nobs_valid, c(2L, 3L))
  expect_true(all(is.na(counted$weighted_nobs)))
  expect_true(all(is.na(counted$weighted_nobs_valid)))
  # Without weights the counts of the long output are the rows recorded.
  expect_identical(counted, recorded)
})

test_that("the default note says what the percentages and the base are", {
  skip_on_cran()
  tbl <- .bat_tbl()
  expect_identical(
    attr(tbl, "note"),
    "Note. Percentages are row percentages. Base: respondents who answered the item."
  )
  expect_identical(attr(tbl, "title"), "Item battery")
  expect_identical(attr(.bat_tbl(by = sex), "title"), "Item battery by sex")
})

test_that("the French table translates its title, the missing column and the note", {
  withr::local_options(spicy.language = "fr")
  tbl <- .bat_tbl(by = sex, drop_na = FALSE, percent_base = "total")
  expect_identical(attr(tbl, "title"), "Batterie d'items selon sex")
  expect_true("Female (Manquant)" %in% names(attr(tbl, "display_df")))
  expect_match(attr(tbl, "note"), "Pourcentages en ligne.", fixed = TRUE)
  expect_match(
    attr(tbl, "note"),
    "y compris celles qui n'ont pas",
    fixed = TRUE
  )
  expect_match(
    attr(tbl, "note"),
    "de chaque item selon le groupe",
    fixed = TRUE
  )
})

# ---- the refusals ----------------------------------------------------------------

test_that("items whose levels differ are refused, the item named", {
  d <- .bat_sat()
  d$life_sat_work <- factor(d$life_sat_work, levels = c(.BAT_SL, "Other"))
  expect_error(
    table_battery(d, tidyselect::all_of(.BAT_ITEMS)),
    "`life_sat_work` does not have the levels of `life_sat_health`",
    class = "spicy_invalid_input"
  )
  # The same set in another order is accepted, in the order of the first.
  d2 <- .bat_sat()
  d2$life_sat_work <- factor(d2$life_sat_work, levels = rev(.BAT_SL))
  df <- table_battery(d2, tidyselect::all_of(.BAT_ITEMS), output = "data.frame")
  expect_identical(names(df)[3:7], .BAT_SL)
})

test_that("a top level outside the levels shown, or a bad sort, is refused", {
  skip_on_cran()
  expect_error(
    .bat_tbl(top = "Nope"),
    "`top` names",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(levels = .BAT_SL[-5L], top = c("Very satisfied", "Satisfied")),
    "not among the levels shown",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(sort = "bad"),
    "is not a way to sort",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(sort = "-Neutral"),
    "is not a way to sort",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(sort = "top+"),
    "needs `top`",
    class = "spicy_invalid_input"
  )
  # A level or a keyword without its direction has two readings.
  expect_error(
    .bat_tbl(sort = "Neutral"),
    "two readings: \"Neutral+\" (increasing) or \"Neutral-\" (decreasing)",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(sort = "name"),
    "two readings",
    class = "spicy_invalid_input"
  )
  expect_error(.bat_tbl(sort = c("a", "b")), class = "spicy_invalid_input")
})

test_that("a level named like a column the table keeps for itself is refused", {
  skip_on_cran()
  for (nm in c(
    "Variable",
    "variable",
    "label",
    ".variable",
    ".row_role",
    "n"
  )) {
    d <- data.frame(
      a = factor(c(nm, "other")),
      b = factor(c("other", nm))
    )
    expect_error(
      table_battery(d, c(a, b)),
      "has the name of a column the table adds",
      class = "spicy_label_collision"
    )
  }
  # `n` is free once the table shows no `n` column.
  d <- data.frame(a = factor(c("n", "y")), b = factor(c("y", "n")))
  expect_identical(
    names(table_battery(d, c(a, b), show_n = FALSE, output = "data.frame")),
    c("variable", "label", "n", "y")
  )
})

# ---- the scale -----------------------------------------------------------------

test_that("items without declared levels take the union of their values", {
  skip_on_cran()
  # Numbers sorted: the value 4, which item a never holds, is a column at 0.
  d <- data.frame(a = c(1L, 2L, 5L, 3L), b = c(5L, 4L, 4L, 1L))
  df <- table_battery(d, c(a, b), output = "data.frame")
  expect_identical(names(df)[3:7], as.character(1:5))
  expect_equal(
    unname(unlist(df[1L, 3:7])),
    100 * as.vector(prop.table(table(factor(d$a, levels = 1:5))))
  )
  # Text in the order of first appearance: nobody answered "SD" to b.
  ch <- data.frame(a = c("A", "SA", "D", "SD"), b = c("A", "A", "SA", NA))
  df <- table_battery(ch, c(a, b), output = "data.frame")
  expect_identical(names(df)[3:6], c("A", "SA", "D", "SD"))
  expect_identical(df$SD, c(25, 0))
  expect_identical(df$n, c(4, 3))
})

test_that("levels is the scale: a level nobody holds at 0, other answers left out", {
  skip_on_cran()
  # A numeric item with a value nobody chose.
  d <- data.frame(a = c(1, 2, 2, 7), b = c(2, 2, 1, 1))
  # 3, 4 and 5 lie within the values held (1 to 7): points of the scale
  # nobody chose, kept at 0 without a warning.
  expect_no_warning(
    df <- table_battery(d, c(a, b), levels = 1:5, output = "data.frame")
  )
  expect_identical(names(df)[3:7], as.character(1:5))
  expect_equal(df[["1"]], c(100 / 3, 50))
  expect_identical(df[["5"]], c(0, 0))
  expect_identical(df$n, c(3, 4))
  expect_match(
    attr(df, "note"),
    "Answers left out of the percentages and the base: 7.",
    fixed = TRUE
  )
  # A factor's declared levels outside `levels` are left out the same way.
  f <- data.frame(
    a = factor(c("x", "y", "z"), levels = c("x", "y", "z", "w")),
    b = factor(c("x", "x", "y"), levels = c("x", "y"))
  )
  df <- table_battery(f, c(a, b), levels = c("x", "y"), output = "data.frame")
  expect_identical(df$n, c(2, 3))
  expect_match(attr(df, "note"), "the base: z, w.", fixed = TRUE)
})

test_that("a levels entry no item declares or holds warns; a declared one does not", {
  skip_on_cran()
  d <- data.frame(a = c("A", "B", "A"), b = c("B", "B", "A"))
  expect_warning(
    df <- table_battery(
      d,
      c(a, b),
      levels = c("A", "B", "Bee"),
      output = "data.frame"
    ),
    "`levels` has an entry that no item declares or holds: \"Bee\"",
    class = "spicy_unknown_name"
  )
  expect_identical(df$Bee, c(0, 0))
  # A number outside the values the numeric items hold warns.
  n <- data.frame(a = c(1, 2, 5), b = c(2, 3, 3))
  expect_warning(
    df <- table_battery(n, c(a, b), levels = 0:5, output = "data.frame"),
    "no item declares or holds: \"0\".",
    fixed = TRUE,
    class = "spicy_unknown_name"
  )
  expect_identical(df[["0"]], c(0, 0))
  expect_no_warning(table_battery(n, c(a, b), levels = 1:5))
  # Declared by a factor, chosen by nobody: a modality offered, no warning.
  f <- data.frame(
    a = factor(c("A", "B"), levels = c("A", "B", "C")),
    b = factor(c("B", "B"), levels = c("A", "B", "C"))
  )
  expect_no_warning(
    df <- table_battery(
      f,
      c(a, b),
      levels = c("A", "B", "C"),
      output = "data.frame"
    )
  )
  expect_identical(df$C, c(0, 0))
})

test_that("factor and non-factor items are refused together, unless levels says the scale", {
  skip_on_cran()
  d <- data.frame(a = factor(c("x", "y")), b = c("x", "y"))
  expect_error(
    table_battery(d, c(a, b)),
    "`b` declares no levels, but `a` does",
    class = "spicy_invalid_input"
  )
  df <- table_battery(d, c(a, b), levels = c("x", "y"), output = "data.frame")
  expect_identical(df$x, c(50, 50))
})

# ---- beyond the contract -------------------------------------------------------------

test_that("sort orders the rows on top, a level or the labels", {
  skip_on_cran()
  df <- .bat_tbl(output = "data.frame")
  top <- df[["Very satisfied"]] + df[["Satisfied"]]
  sorted <- function(...) {
    .bat_tbl(
      top = c("Very satisfied", "Satisfied"),
      ...,
      output = "data.frame"
    )$variable
  }
  expect_identical(sorted(sort = "top-"), df$variable[order(-top)])
  expect_identical(sorted(sort = "top+"), df$variable[order(top)])
  # "+" and "-" alone sort on the summary column, or on the first level.
  expect_identical(sorted(sort = "-"), df$variable[order(-top)])
  expect_identical(sorted(sort = "+"), df$variable[order(top)])
  first <- df[["Very dissatisfied"]]
  expect_identical(
    .bat_tbl(sort = "-", output = "data.frame")$variable,
    df$variable[order(-first)]
  )
  expect_identical(
    .bat_tbl(sort = "Neutral-", output = "data.frame")$variable,
    df$variable[order(-df$Neutral)]
  )
  expect_identical(
    .bat_tbl(sort = "Very dissatisfied+", output = "data.frame")$variable,
    df$variable[order(first)]
  )
  expect_identical(
    .bat_tbl(sort = "name-", output = "data.frame")$variable,
    sort(.BAT_ITEMS, decreasing = TRUE, method = "radix")
  )
})

test_that("name+ sorts on the labels shown, and the keywords win over a level", {
  skip_on_cran()
  d <- .bat_sat()
  labs <- c(
    life_sat_health = "D health",
    life_sat_work = "A work",
    life_sat_relationships = "C relationships",
    life_sat_standard = "B standard"
  )
  df <- table_battery(
    d,
    tidyselect::all_of(.BAT_ITEMS),
    labels = labs,
    sort = "name+",
    output = "data.frame"
  )
  expect_identical(df$label, sort(unname(labs)))
  expect_identical(df$variable, names(sort(labs)))
  printed <- attr(
    table_battery(d, tidyselect::all_of(.BAT_ITEMS), labels = labs),
    "display_df"
  )
  expect_identical(printed$Variable, unname(labs))
  # A level called "name": "name+" is the keyword, the labels.
  k <- data.frame(
    b = factor(c("name", "x", "x"), levels = c("name", "x")),
    a = factor(c("name", "name", "x"), levels = c("name", "x"))
  )
  expect_identical(
    table_battery(k, c(b, a), sort = "name+", output = "data.frame")$variable,
    c("a", "b")
  )
})

test_that("a level sorts on all the groups together under by", {
  skip_on_cran()
  # Group A puts q1 first, the groups together put q2 first; the bases of
  # the items in group A differ, so only the pooled bases give the order.
  d <- data.frame(
    g = c(rep("A", 50), rep("B", 100)),
    q1 = c("Yes", "Yes", rep(NA, 48), rep(c("Yes", "No"), c(10, 90))),
    q2 = c(rep("No", 50), rep(c("Yes", "No"), c(50, 50)))
  )
  df <- table_battery(
    d,
    c(q1, q2),
    by = g,
    sort = "Yes-",
    output = "data.frame"
  )
  pooled <- c(
    q1 = mean(d$q1 == "Yes", na.rm = TRUE),
    q2 = mean(d$q2 == "Yes", na.rm = TRUE)
  )
  expect_identical(df$variable, names(sort(pooled, decreasing = TRUE)))
  expect_identical(df$variable, c("q2", "q1"))
})

test_that("auto takes Fisher's exact test where an expected count is below 5", {
  skip_on_cran()
  d <- .bat_small()
  df <- table_battery(
    d,
    c(q1, q2),
    by = g,
    p_adjust = "none",
    output = "data.frame"
  )
  tab <- table(d$q1, d$g)
  tab <- tab[rowSums(tab) > 0, ]
  expect_equal(df$p[[1L]], stats::fisher.test(tab)$p.value)
  long <- table_battery(d, c(q1, q2), by = g, output = "long")
  expect_identical(long$test_type[long$variable == "q1"][[1L]], "fisher_exact")
  # q2 has no answer in group B: its p cell is blank, it is not adjusted.
  expect_true(is.na(df$p[[2L]]))
  printed <- attr(table_battery(d, c(q1, q2), by = g), "display_df")
  expect_identical(printed$p[[2L]], "")
  note <- attr(df, "note")
  expect_match(note, "Missing values removed: 1 for g.", fixed = TRUE)
  expect_match(note, "No data for q2 in B.", fixed = TRUE)
  # One p-value shown: the sentence of one item.
  expect_match(note, "Item p-value: Fisher exact test by group.", fixed = TRUE)
})

test_that("test = \"chisq\", \"midp\" and \"n1\" on a two-level item", {
  skip_on_cran()
  d <- .bat_sat()
  d$yes <- factor(
    d$life_sat_health %in% .BAT_SL[4:5],
    c(FALSE, TRUE),
    c("No", "Yes")
  )
  d$yes2 <- factor(
    d$life_sat_work %in% .BAT_SL[4:5],
    c(FALSE, TRUE),
    c("No", "Yes")
  )
  tab <- table(d$yes, d$sex)
  n1 <- table_battery(
    d,
    c(yes, yes2),
    by = sex,
    test = "n1",
    p_adjust = "none",
    output = "long"
  )
  x2 <- unname(stats::chisq.test(tab, correct = FALSE)$statistic)
  n <- sum(tab)
  expect_equal(n1$statistic[[1L]], x2 * (n - 1) / n)
  expect_identical(n1$test_type[[1L]], "n1_chi_squared")
  midp <- table_battery(
    d,
    c(yes, yes2),
    by = sex,
    test = "midp",
    p_adjust = "none",
    output = "long"
  )
  expect_identical(midp$test_type[[1L]], "fisher_midp")
  expect_true(is.na(midp$statistic[[1L]]))
  fisher <- table_battery(
    d,
    c(yes, yes2),
    by = sex,
    test = "fisher",
    p_adjust = "none",
    output = "long"
  )
  expect_equal(fisher$p.value[[1L]], stats::fisher.test(tab)$p.value)
})

test_that("fractional weights refuse the exact test asked for and fall back otherwise", {
  skip_on_cran()
  d <- .bat_small()
  d$w <- c(1.25, 0.5, 1, 2, 1, 1, 0.5, 1, 1, 2, 1.5, 1, 1)
  expect_error(
    table_battery(d, c(q1, q2), by = g, weights = w, test = "fisher"),
    "needs counts",
    class = "spicy_unsupported"
  )
  expect_warning(
    long <- table_battery(d, q1, by = g, weights = w, output = "long"),
    class = "spicy_fallback"
  )
  expect_identical(long$test_type[[1L]], "chi_squared")
  tab <- stats::xtabs(w ~ q1 + g, data = d)
  tab <- tab[rowSums(tab) > 0, ]
  expect_equal(
    long$statistic[[1L]],
    unname(suppressWarnings(stats::chisq.test(tab, correct = FALSE)$statistic))
  )
})

test_that("an item without variation shows a dash and is named in the note", {
  skip_on_cran()
  d <- .bat_small()
  d$q3 <- factor(ifelse(is.na(d$g), "Neutral", "Agree"), levels = levels(d$q1))
  tbl <- table_battery(d, c(q1, q3), by = g)
  expect_identical(attr(tbl, "display_df")$p[[2L]], spicy_str("cell_undefined"))
  expect_match(attr(tbl, "note"), "Not tested (no variation", fixed = TRUE)
})

test_that("an item with no data shows the dash, and the note says so", {
  skip_on_cran()
  d <- .bat_small()
  d$q3 <- factor(NA, levels = levels(d$q1))
  tbl <- table_battery(d, c(q1, q3))
  dash <- spicy_str("cell_undefined")
  expect_identical(attr(tbl, "display_df")$Agree[[2L]], dash)
  expect_identical(attr(tbl, "display_df")$n[[2L]], "0")
  expect_match(attr(tbl, "note"), "No data for q3.", fixed = TRUE)
  expect_identical(
    as_structured(tbl)$cell_status$Agree,
    c("", "undefined")
  )
})

test_that("labelled and character items take the levels freq() gives them", {
  skip_on_cran()
  lab <- data.frame(
    a = labelled::labelled(c(1, 2, 2, 1, 9), c(Yes = 1, No = 2, DK = 9)),
    b = labelled::labelled(c(2, 2, 1, NA, 1), c(Yes = 1, No = 2, DK = 9))
  )
  df <- table_battery(lab, c(a, b), output = "data.frame")
  expect_identical(names(df)[3:5], c("[1] Yes", "[2] No", "[9] DK"))
  expect_equal(df[["[9] DK"]], c(20, 0))
  df <- table_battery(
    lab,
    c(a, b),
    levels = c("[1] Yes", "[2] No"),
    output = "data.frame"
  )
  expect_equal(df[["[1] Yes"]], c(50, 50))
  expect_identical(df$n, c(4, 4))
  ch <- data.frame(a = c("x", "y", "x"), b = c("x", "x", "x"))
  expect_identical(
    table_battery(ch, c(a, b), output = "data.frame")$y,
    c(100 / 3, 0)
  )
  ch$b <- c("y", "x", "x")
  expect_identical(
    names(table_battery(ch, c(a, b), output = "data.frame"))[3:4],
    c("x", "y")
  )
})

test_that("show_n = FALSE, p_value = FALSE and the ignored arguments", {
  skip_on_cran()
  expect_false("n" %in% names(.bat_tbl(show_n = FALSE, output = "data.frame")))
  df <- .bat_tbl(by = sex, p_value = FALSE, output = "data.frame")
  expect_false("p" %in% names(df))
  expect_false(any(
    c("test_type", "p.value") %in%
      names(.bat_tbl(by = sex, p_value = FALSE, output = "long"))
  ))
  expect_warning(.bat_tbl(p_value = TRUE), class = "spicy_ignored_arg")
  expect_warning(.bat_tbl(test = "fisher"), class = "spicy_ignored_arg")
  expect_error(.bat_tbl(p_adjust = "BH"), class = "spicy_invalid_input")
  expect_error(
    .bat_tbl(by = sex, p_value = FALSE, p_adjust = "BH"),
    class = "spicy_invalid_input"
  )
  expect_error(.bat_tbl(drop_na = NA), class = "spicy_invalid_input")
  expect_error(
    .bat_tbl(levels = c("Neutral", "Neutral")),
    class = "spicy_invalid_input"
  )
  expect_error(table_battery(.bat_sat()), class = "spicy_invalid_input")
  expect_error(
    .bat_tbl(top = "Neutral"),
    "one level",
    class = "spicy_invalid_input"
  )
})

test_that("the checks of the call name what they refuse", {
  skip_on_cran()
  d <- data.frame(a = factor(c("x", "y")), b = factor(c("y", "x")))
  expect_error(
    table_battery(d, tidyselect::starts_with("zzz")),
    "`select` selects no column.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_battery(d, c(a, b), p_value = "yes"),
    "`p_value` must be TRUE, FALSE, or NULL.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  for (bad in list(c("x", NA), character(0), c("x", ""))) {
    expect_error(
      table_battery(d, c(a, b), levels = bad),
      "`levels` must be NULL or a vector of levels",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  # A factor gives its values, in their order, not its levels.
  df <- table_battery(
    d,
    c(a, b),
    levels = factor(c("y", "x"), levels = c("x", "y")),
    output = "data.frame"
  )
  expect_identical(names(df)[3:4], c("y", "x"))
})

test_that("the messages about the scale agree in number with what they name", {
  skip_on_cran()
  ch <- data.frame(a = c("A", "B"), b = c("B", "A"))
  cnd <- expect_warning(
    table_battery(ch, c(a, b), levels = c("A", "B", "Bee", "Wasp")),
    "`levels` has entries that no item declares or holds: \"Bee\", \"Wasp\".",
    fixed = TRUE,
    class = "spicy_unknown_name"
  )
  expect_match(
    conditionMessage(cnd),
    "Their columns show at 0.",
    fixed = TRUE
  )
  # The first item declares no levels and a later one does.
  expect_error(
    table_battery(
      data.frame(a = c("x", "y"), b = factor(c("x", "y"))),
      c(a, b)
    ),
    "`b` declares its levels, but `a` does not",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # A long scale is cut after eight levels.
  f9 <- data.frame(
    a = factor(letters[1:9]),
    b = factor(letters[1:9], levels = letters[2:10])
  )
  expect_error(
    table_battery(f9, c(a, b)),
    "Levels of `b`: \"b\", \"c\", \"d\", \"e\", \"f\", \"g\", \"h\", \"i\" and 1 more.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_battery(data.frame(a = c(NA, NA), b = c(NA, NA)), c(a, b)),
    "there is no scale to tabulate",
    fixed = TRUE,
    class = "spicy_invalid_data"
  )
  expect_error(
    table_battery(
      data.frame(a = factor(c("x", "y", "z")), b = factor(c("y", "x", "z"))),
      c(a, b),
      top = c("p", "q")
    ),
    "`top` names \"p\", \"q\", which are not among the levels shown.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("title and note can be replaced, and the note removed", {
  skip_on_cran()
  tbl <- .bat_tbl(
    title = "Satisfaction",
    note = "Source: sochealth.",
    note_add = "Second."
  )
  expect_identical(attr(tbl, "title"), "Satisfaction")
  expect_identical(attr(tbl, "note"), "Note. Source: sochealth. Second.")
  expect_null(attr(.bat_tbl(note = FALSE), "note"))
  expect_null(attr(.bat_tbl(title = FALSE), "title"))
})

test_that("the console splits a wide table into panels", {
  skip_on_cran()
  withr::local_options(width = 70)
  out <- capture.output(print(.bat_tbl(by = sex)))
  expect_gt(sum(grepl("Variable", out, fixed = TRUE)), 1L)
  expect_true(all(
    nchar(out[grepl(.bat_bar, out, fixed = TRUE)], type = "width") <= 70L
  ))
  withr::local_options(width = 200)
  expect_identical(
    sum(grepl(
      "Variable",
      capture.output(print(.bat_tbl())),
      fixed = TRUE
    )),
    1L
  )
})

test_that("gt, tinytable and flextable receive the cells of the typed view", {
  skip_on_cran()
  skip_if_not_installed("gt")
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable", "0.9.10")
  shown <- attr(.bat_tbl(by = sex), "display_df")
  g <- .bat_tbl(by = sex, output = "gt")
  expect_identical(names(g[["_data"]]), names(shown))
  expect_identical(
    trimws(gsub(.bat_fig, "", g[["_data"]][["Female Neutral"]])),
    shown[["Female Neutral"]]
  )
  expect_true(all(
    c("Female", "Male") %in% unlist(g[["_spanners"]]$spanner_label)
  ))
  expect_match(attr(g, "spicy_note"), "Holm method", fixed = TRUE)
  tt <- .bat_tbl(
    by = sex,
    top = c("Very satisfied", "Satisfied"),
    output = "tinytable"
  )
  expect_identical(dim(tt@data), c(4L, 6L))
  ft <- .bat_tbl(output = "flextable")
  expect_identical(ft$col_keys, c("Variable", .BAT_SL, "n"))
})

test_that("Excel and Word read back the table", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable", "0.9.10")
  xlsx <- tempfile(fileext = ".xlsx")
  docx <- tempfile(fileext = ".docx")
  on.exit(unlink(c(xlsx, docx)), add = TRUE)
  shown <- attr(.bat_tbl(by = sex), "display_df")
  .bat_tbl(by = sex, output = "excel", excel_path = xlsx)
  grid <- as.matrix(openxlsx2::wb_to_df(
    openxlsx2::wb_load(xlsx),
    col_names = FALSE
  ))
  expect_identical(unname(grid[1L, 1L]), "Item battery by sex")
  expect_identical(unname(grid[3L, 2L]), "Female")
  expect_identical(unname(grid[4L, 2:6]), .BAT_SL)
  expect_identical(unname(grid[5L, 1L]), "life_sat_health")
  # Numbers at full precision, shown at the console's precision.
  expect_equal(
    round(as.numeric(grid[5L, 2:6]), 1),
    as.numeric(shown[1L, 2:6])
  )
  sheets <- openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(xlsx))
  expect_identical(unname(sheets), "Item battery")

  .bat_tbl(
    top = c("Very satisfied", "Satisfied"),
    output = "word",
    word_path = docx
  )
  cells <- officer::docx_summary(officer::read_docx(docx))
  cells <- cells[cells$content_type == "table cell", ]
  head_row <- trimws(cells$text[cells$row_id == min(cells$row_id)])
  expect_identical(
    head_row,
    c("Variable", .BAT_SL, "Very satisfied +\u00A0Satisfied", "n")
  )
  body1 <- trimws(gsub(
    .bat_fig,
    "",
    cells$text[cells$row_id == min(cells$row_id) + 1L]
  ))
  shown_top <- attr(
    .bat_tbl(top = c("Very satisfied", "Satisfied")),
    "display_df"
  )
  expect_identical(body1, unname(unlist(shown_top[1L, ])))
  expect_true(any(grepl(
    "Percentages are row percentages",
    officer::docx_summary(officer::read_docx(docx))$text,
    fixed = TRUE
  )))
})

test_that("the clipboard carries the displayed table", {
  skip_on_cran()
  skip_if_not_installed("clipr")
  clip <- NULL
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(x, ...) {
      clip <<- x
      invisible(NULL)
    },
    .package = "clipr"
  )
  suppressMessages(.bat_tbl(output = "clipboard"))
  lines <- strsplit(clip, "\n", fixed = TRUE)[[1L]]
  expect_true(any(grepl("Very satisfied", lines, fixed = TRUE)))
  expect_true(any(startsWith(lines, "life_sat_health")))
})

test_that("a survey design is refused, with the reason", {
  skip_on_cran()
  skip_if_not_installed("survey")
  des <- survey::svydesign(ids = ~1, weights = ~weight, data = .bat_sat())
  expect_error(
    table_battery(des, tidyselect::all_of(.BAT_ITEMS)),
    class = "spicy_wrong_regime"
  )
})

test_that("a subset of the table prints as the data frame it is", {
  skip_on_cran()
  tbl <- .bat_tbl()
  expect_no_error(capture.output(print(tbl[1:2, ])))
})

# ---- the remaining contract -------------------------------------------------------

test_that("the long pct is the share of the base, as prop.table() gives it", {
  skip_on_cran()
  d <- .bat_sat()
  long <- .bat_tbl(output = "long")
  for (v in .BAT_ITEMS) {
    expect_equal(
      long$pct[long$variable == v],
      100 * as.vector(prop.table(table(d[[v]])))
    )
  }
})

test_that("decimal_mark writes the percentages with its mark", {
  skip_on_cran()
  df <- .bat_tbl(output = "data.frame")
  shown <- attr(.bat_tbl(decimal_mark = ","), "display_df")
  expect_identical(
    shown$Neutral,
    sub(".", ",", formatC(df$Neutral, format = "f", digits = 1), fixed = TRUE)
  )
})

test_that("note_labels names an item in the note, labels in the rows", {
  d <- .bat_small()
  tbl <- table_battery(
    d,
    c(q1, q2),
    by = g,
    note_labels = c(q2 = "the second question", g = "the group")
  )
  expect_match(
    attr(tbl, "note"),
    "No data for the second question in B.",
    fixed = TRUE
  )
  expect_identical(attr(tbl, "title"), "Item battery by the group")
  expect_identical(attr(tbl, "display_df")$Variable, c("q1", "q2"))
})

test_that("drop_na = FALSE says an item has no data in a group, and the base it keeps", {
  skip_on_cran()
  d <- .bat_small()
  tbl <- table_battery(d, c(q1, q2), by = g, drop_na = FALSE)
  expect_match(attr(tbl, "note"), "No data for q2 in B.", fixed = TRUE)
  left <- table_battery(
    .bat_sat(),
    tidyselect::all_of(.BAT_ITEMS),
    levels = .BAT_SL[-3L],
    drop_na = FALSE,
    percent_base = "total"
  )
  note <- attr(left, "note")
  expect_match(
    note,
    "Base: all respondents but those whose answer is left out, including those who did not answer the item.",
    fixed = TRUE
  )
  expect_false(grepl("Base: all respondents, including", note, fixed = TRUE))
  withr::local_options(spicy.language = "fr")
  fr <- table_battery(
    .bat_sat(),
    tidyselect::all_of(.BAT_ITEMS),
    levels = .BAT_SL[-3L],
    drop_na = FALSE,
    percent_base = "total"
  )
  expect_match(
    attr(fr, "note"),
    "toutes les personnes sauf celles dont la",
    fixed = TRUE
  )
})

# ---- the base of the percentages (`percent_base`) ---------------------------

# 40 respondents, two items: q1 12 Disagree, 15 Neutral, 10 Agree and 3
# missing; q2 8, 20, 11 and 1 missing.
.bat_pb_40 <- function() {
  lv <- c("Disagree", "Neutral", "Agree")
  data.frame(
    q1 = factor(rep(c(lv, NA), c(12, 15, 10, 3)), levels = lv),
    q2 = factor(rep(c(lv, NA), c(8, 20, 11, 1)), levels = lv)
  )
}

test_that("percent_base: the numbers of PSPP on the valid and the total base", {
  skip_on_cran()
  # PSPP 2.0.0 on the same 40 cases: FREQUENCIES (its Valid Percent and
  # Percent columns) and CTABLES (ROWPCT.VALIDN; ROWPCT.COUNT with
  # MISSING=INCLUDE on a user-missing code), pinned to one decimal.
  d <- .bat_pb_40()
  lv <- c("Disagree", "Neutral", "Agree")
  valid <- table_battery(d, c(q1, q2), drop_na = FALSE, output = "data.frame")
  expect_equal(
    unname(round(as.matrix(valid[lv]), 1)),
    rbind(c(32.4, 40.5, 27.0), c(20.5, 51.3, 28.2))
  )
  expect_identical(valid$n, c(37, 39))
  expect_identical(valid[["(Missing)"]], c(3, 1))
  total <- table_battery(
    d,
    c(q1, q2),
    drop_na = FALSE,
    percent_base = "total",
    output = "data.frame"
  )
  expect_equal(
    unname(round(as.matrix(total[c(lv, "(Missing)")]), 1)),
    rbind(c(30.0, 37.5, 25.0, 7.5), c(20.0, 50.0, 27.5, 2.5))
  )
  expect_identical(total$n, c(40, 40))
  dropped <- table_battery(d, c(q1, q2), output = "data.frame")
  expect_equal(
    unname(round(as.matrix(dropped[lv]), 1)),
    rbind(c(32.4, 40.5, 27.0), c(20.5, 51.3, 28.2))
  )
  expect_identical(dropped$n, c(37, 39))
})

test_that("percent_base = \"valid\": the percentages of the answers, the missing ones counted", {
  skip_on_cran()
  d <- .bat_sat()
  d$life_sat_work[1:30] <- NA
  valid <- .bat_tbl(drop_na = FALSE, output = "data.frame")
  dropped <- .bat_tbl(output = "data.frame")
  expect_identical(
    names(valid),
    c("variable", "label", .BAT_SL, "(Missing)", "n")
  )
  expect_equal(valid[c(.BAT_SL, "n")], dropped[c(.BAT_SL, "n")])
  d0 <- .bat_sat()
  n_miss <- vapply(
    .BAT_ITEMS,
    function(v) sum(is.na(d0[[v]])),
    1,
    USE.NAMES = FALSE
  )
  expect_identical(valid[["(Missing)"]], n_miss)
  # The missing answers and the base add up to every respondent.
  expect_identical(
    valid[["(Missing)"]] + valid$n,
    rep(as.numeric(nrow(d0)), 4L)
  )
  expect_identical(attr(valid, "percent_base"), "valid")
  # In the unit of `n` under weights: the weights of the missing answers.
  w <- table_battery(
    d,
    tidyselect::all_of(.BAT_ITEMS),
    drop_na = FALSE,
    weights = weight,
    output = "data.frame"
  )
  expect_equal(
    w[["(Missing)"]],
    vapply(
      .BAT_ITEMS,
      function(v) sum(d$weight[is.na(d[[v]])]),
      1,
      USE.NAMES = FALSE
    )
  )
  expect_equal(
    w[["(Missing)"]] + w$n,
    rep(sum(d$weight), 4L)
  )
  # Under `by`, each group counts its own.
  by_df <- .bat_tbl(by = sex, drop_na = FALSE, output = "data.frame")
  for (s in c("Female", "Male")) {
    expect_identical(
      by_df[[paste(s, "(Missing)")]],
      vapply(
        .BAT_ITEMS,
        function(v) sum(is.na(d0[[v]]) & d0$sex == s),
        1,
        USE.NAMES = FALSE
      )
    )
  }
  # `show_n = FALSE` drops the base, the count of missing answers stays.
  no_n <- .bat_tbl(drop_na = FALSE, show_n = FALSE, output = "data.frame")
  expect_identical(names(no_n), c("variable", "label", .BAT_SL, "(Missing)"))
  expect_identical(no_n[["(Missing)"]], n_miss)
  # `top` reads the percentages of the answers.
  top <- c("Very satisfied", "Satisfied")
  expect_equal(
    .bat_tbl(drop_na = FALSE, top = top, output = "data.frame")[[
      "Very satisfied + Satisfied"
    ]],
    .bat_tbl(top = top, output = "data.frame")[["Very satisfied + Satisfied"]]
  )
  # Under `drop_na = TRUE` the two bases give the same table, in silence.
  expect_no_warning(t1 <- .bat_tbl(percent_base = "total"))
  expect_identical(attr(t1, "display_df"), attr(.bat_tbl(), "display_df"))
  expect_equal(as.data.frame(t1), dropped, ignore_attr = TRUE)
})

test_that("sort and the edges follow the base of the percentages", {
  skip_on_cran()
  d <- data.frame(
    a = factor(
      c(rep("Yes", 6), rep("No", 2), rep(NA, 12)),
      levels = c("Yes", "No")
    ),
    b = factor(c(rep("Yes", 10), rep("No", 10)), levels = c("Yes", "No")),
    z = factor(rep(NA, 20), levels = c("Yes", "No"))
  )
  q <- function(...) suppressWarnings(table_battery(d, c(a, b, z), ...))
  # On the answers a comes first (75 against 50), on every row b (50
  # against 30).
  expect_identical(q(drop_na = FALSE, sort = "Yes-")$Variable, c("a", "b", "z"))
  expect_identical(
    q(drop_na = FALSE, sort = "Yes-", percent_base = "total")$Variable,
    c("b", "a", "z")
  )
  x <- q(drop_na = FALSE)
  shown <- attr(x, "display_df")
  # An item without missing answers counts none; one without an answer has
  # no percentage, a count of missing answers and a base of 0.
  expect_identical(shown[["(Missing)"]], c("12", "0", "20"))
  expect_identical(shown$Yes[[3L]], spicy_str("cell_undefined"))
  expect_identical(shown$n, c("8", "20", "0"))
})

test_that("percent_base = \"valid\": the machine outputs, the note and inline()", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .bat_pb_40()
  x <- table_battery(d, c(q1, q2), drop_na = FALSE)
  # The long reading keeps the count and has no proportion.
  long <- table_battery(d, c(q1, q2), drop_na = FALSE, output = "long")
  miss <- long[long$.row_role == "missing", ]
  expect_identical(miss$n, c(3, 1))
  expect_true(all(is.na(miss$pct)))
  expect_identical(attr(long, "percent_base"), "valid")
  td <- broom::tidy(x)
  expect_true(all(is.na(td$proportion[td$.row_role == "missing"])))
  expect_identical(td$n[td$.row_role == "missing"], c(3L, 1L))
  gl <- broom::glance(x)
  expect_identical(gl$nobs, c(40L, 40L))
  expect_identical(gl$nobs_valid, c(37L, 39L))
  # A count, written without decimals.
  meta <- as_structured(x)$col_meta[["(Missing)"]]
  expect_identical(meta$token, "n")
  expect_identical(meta$precision, 0L)
  expect_true(meta$missing)
  expect_identical(attr(x, "display_df")[["(Missing)"]], c("3", "1"))
  expect_identical(
    attr(x, "note"),
    paste(
      "Note. Percentages are row percentages.",
      "Base: respondents who answered the item.",
      "The (Missing) column counts the respondents who did not answer the item."
    )
  )
  # inline(): the count of the missing answers, as the row of missing values
  # of table_categorical() gives it; `n` without a level is the base.
  expect_identical(inline(x, q1, "(Missing)"), "3")
  expect_identical(inline(x, q1, column = "n"), "37")
  expect_error(
    inline(x, q1, "(Missing)", "pct"),
    class = "spicy_invalid_input"
  )
  expect_identical(
    inline(
      table_battery(d, c(q1, q2), drop_na = FALSE, percent_base = "t"),
      q1,
      "(Missing)"
    ),
    "7.5"
  )
  expect_error(
    table_battery(d, c(q1, q2), percent_base = "observed"),
    class = "spicy_invalid_input"
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_battery(d, c(q1, q2), drop_na = FALSE), "note"),
    "Base\u00A0: personnes ayant répondu à l'item. La colonne «\u00A0(Manquant)\u00A0» compte les personnes qui n'ont pas répondu à l'item.",
    fixed = TRUE
  )
})

test_that("percent_base = \"valid\": the rich outputs write the count as a whole number", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  d <- .bat_pb_40()
  tt <- table_battery(d, c(q1, q2), drop_na = FALSE, output = "tinytable")
  expect_identical(
    trimws(gsub(.bat_fig, "", tt@data[["(Missing)"]])),
    c("3", "1")
  )
  ft <- table_battery(d, c(q1, q2), drop_na = FALSE, output = "flextable")
  expect_identical(
    trimws(gsub(.bat_fig, "", ft$body$dataset[["(Missing)"]])),
    c("3", "1")
  )
  xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(xlsx), add = TRUE)
  table_battery(
    d,
    c(q1, q2),
    drop_na = FALSE,
    output = "excel",
    excel_path = xlsx
  )
  # The sheet writes the cells as the table shows them, the count as `n`.
  grid <- openxlsx2::wb_to_df(openxlsx2::wb_load(xlsx), col_names = FALSE)
  at <- which(grid[[1L]] == "q1")
  expect_identical(unlist(grid[at, 5:6], use.names = FALSE), c("3", "37"))
})

# ---- the groups of `by` in the console header ------------------------------

test_that("the console heads the groups of `by` above their columns", {
  skip_on_cran()
  x <- .bat_tbl(by = sex)
  out <- withr::with_options(list(width = 200), capture.output(print(x)))
  at <- grep("^ Variable ", out)
  expect_match(out[[at - 2L]], "^ +Female +Male +$")
  expect_match(out[[at]], "\u2502 +Very dissatisfied +Dissatisfied ")
  expect_false(any(grepl("Female n", out, fixed = TRUE)))
  expect_true(all(c("Female n", "Male n") %in% names(as.data.frame(x))))
  # One column per group: the group above, the statistic under it, as with
  # two columns and as in the rich engines; the title and the note do not
  # name the statistic.
  one <- .bat_tbl(
    by = sex,
    top = c("Very satisfied", "Satisfied"),
    show_n = FALSE
  )
  out <- withr::with_options(list(width = 200), capture.output(print(one)))
  at <- grep("^ Variable ", out)
  expect_match(out[[at - 2L]], "^ +Female +Male +$")
  expect_match(
    out[[at]],
    "\u2502 +Very satisfied \\+\u00A0Satisfied +Very satisfied \\+\u00A0Satisfied +p +$"
  )
  # A group wider than a narrow console splits by its columns, its label
  # over each part.
  narrow <- withr::with_options(list(width = 60), capture.output(print(x)))
  at <- grep("^ Variable ", narrow)
  expect_gt(length(at), 2L)
  expect_true(all(trimws(narrow[at - 2L]) %in% c("Female", "Male")))
  expect_true(all(
    nchar(narrow[!startsWith(narrow, "Note")], type = "width") <= 60L
  ))
})

test_that("every engine keeps the statistic under a group of one column", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("gt")
  skip_if_not_installed("tinytable")
  skip_if_not_installed("openxlsx2")
  # The header: a no-break space after the "+".
  stat <- "Very satisfied +\u00A0Satisfied"
  one <- function(output, ...) {
    .bat_tbl(
      by = sex,
      top = c("Very satisfied", "Satisfied"),
      show_n = FALSE,
      output = output,
      ...
    )
  }
  hd <- one("flextable")$header$dataset
  expect_identical(unname(unlist(hd[1L, 2:3])), c("Female", "Male"))
  expect_identical(unname(unlist(hd[2L, 2:3])), c(stat, stat))
  g <- one("gt")
  # The groups are the only spanners: the label column has none.
  expect_identical(g[["_spanners"]]$spanner_label, list("Female", "Male"))
  expect_identical(unlist(g[["_boxhead"]]$column_label)[2:3], c(stat, stat))
  expect_identical(one("tinytable")@names[2:3], c(stat, stat))
  path <- withr::local_tempfile(fileext = ".xlsx")
  one("excel", excel_path = path)
  sheet <- openxlsx2::read_xlsx(
    path,
    col_names = FALSE,
    skip_empty_rows = FALSE
  )
  expect_identical(unname(unlist(sheet[3L, 2:3])), c("Female", "Male"))
  expect_identical(unname(unlist(sheet[4L, 2:3])), c(stat, stat))
})

test_that("the header of the summary column breaks before its +, never after", {
  skip_on_cran()
  # The space after each "+" is a no-break space in the header only: a
  # narrow column broke after the "+" ("5 +" over "6"). The key keeps its
  # ordinary spaces: the column name, `sort` and `inline()` address it.
  top <- c("Very satisfied", "Satisfied")
  key <- "Very satisfied + Satisfied"
  hdr <- "Very satisfied +\u00A0Satisfied"
  x <- .bat_tbl(top = top)
  out <- capture.output(print(x))
  expect_true(any(grepl(hdr, out, fixed = TRUE)))
  expect_false(any(grepl(key, out, fixed = TRUE)))
  expect_true(key %in% names(as.data.frame(x)))
  expect_false(hdr %in% names(as.data.frame(x)))
  df <- .bat_tbl(top = top, output = "data.frame")
  expect_identical(
    inline(x, life_sat_health, key),
    formatC(df[[key]][[1L]], format = "f", digits = 1L)
  )
  skip_if_not_installed("tinytable")
  typ <- paste(
    tinytable::save_tt(.bat_tbl(top = top, output = "tinytable"), "typst"),
    collapse = "\n"
  )
  # Typst escapes the "+"; the no-break space follows it.
  expect_match(typ, "+\u00A0Satisfied", fixed = TRUE)
  by_typ <- paste(
    tinytable::save_tt(
      .bat_tbl(by = sex, top = top, output = "tinytable"),
      "typst"
    ),
    collapse = "\n"
  )
  expect_match(by_typ, "+\u00A0Satisfied", fixed = TRUE)
})

# ---- short headers (`level_headers`) ----------------------------------------

# The headers the table displays over its columns, from the typed view.
.bat_headers <- function(x) {
  unname(vapply(
    as_structured(x)$col_meta,
    function(m) m$display_label,
    ""
  ))
}

# The four items as labelled columns whose values are not the ranks of
# the levels (0 to 4), so that a code cannot be mistaken for a rank.
.bat_sat_labelled <- function(values = 0:4) {
  d <- .bat_sat()
  for (v in .BAT_ITEMS) {
    d[[v]] <- labelled::labelled(
      values[sochealth[[v]]],
      labels = stats::setNames(values, .BAT_SL)
    )
  }
  d
}

.bat_key <- function(codes, terms = .BAT_SL) {
  paste0(nb(paste(paste(codes, "=", terms), collapse = "; ")), ".")
}

test_that("level_headers = \"codes\" heads factor levels with their rank", {
  skip_on_cran()
  x <- .bat_tbl(level_headers = "codes")
  expect_identical(.bat_headers(x), c(as.character(1:5), "n"))
  expect_true(endsWith(attr(x, "note"), .bat_key(1:5)))
  out <- withr::with_options(list(width = 200), capture.output(print(x)))
  at <- grep("^ Variable ", out)
  expect_match(out[[at]], "\u2502 +1 +2 +3 +4 +5 +n +$")
  expect_false(any(grepl("Very dissatisfied ", out[at], fixed = TRUE)))
  # Only the headers change: the names, the long output, tidy(), inline()
  # and the typed view keep the levels.
  plain <- .bat_tbl()
  expect_identical(names(as.data.frame(x)), names(as.data.frame(plain)))
  # The long output carries the note, the key included: the rest is equal.
  long <- .bat_tbl(level_headers = "codes", output = "long")
  attr(long, "note") <- NULL
  long0 <- .bat_tbl(output = "long")
  attr(long0, "note") <- NULL
  expect_equal(long, long0, tolerance = 1e-12)
  expect_equal(broom::tidy(x), broom::tidy(plain), tolerance = 1e-12)
  expect_identical(
    inline(x, life_sat_health, "Satisfied", "pct"),
    inline(plain, life_sat_health, "Satisfied", "pct")
  )
  expect_identical(
    unname(vapply(
      as_structured(x)$col_meta[1:5],
      function(m) m$scale_level,
      ""
    )),
    .BAT_SL
  )
  expect_identical(attr(x, "display_df"), attr(plain, "display_df"))
})

test_that("level_headers = \"codes\" heads labelled levels with their values", {
  skip_on_cran()
  x <- table_battery(
    .bat_sat_labelled(),
    tidyselect::all_of(.BAT_ITEMS),
    level_headers = "codes"
  )
  expect_identical(.bat_headers(x), c(as.character(0:4), "n"))
  # The key gives the label, not the "[code] label" the table shows.
  expect_true(endsWith(attr(x, "note"), .bat_key(0:4)))
  expect_identical(
    names(as.data.frame(x))[3:7],
    paste0("[", 0:4, "] ", .BAT_SL)
  )
  # Numeric items are their own codes: the headers and the note are those
  # of the table without `level_headers`.
  num <- .bat_sat()
  for (v in .BAT_ITEMS) {
    num[[v]] <- sochealth[[v]] - 1L
  }
  y <- table_battery(
    num,
    tidyselect::all_of(.BAT_ITEMS),
    level_headers = "codes"
  )
  expect_identical(.bat_headers(y), c(as.character(0:4), "n"))
  expect_identical(
    attr(y, "note"),
    attr(table_battery(num, tidyselect::all_of(.BAT_ITEMS)), "note")
  )
  # A value without a label is its own code: no "9 = 9" in the key.
  d <- data.frame(
    a = labelled::labelled(c(1, 2, 9), labels = c(Yes = 1, No = 2)),
    b = labelled::labelled(c(2, 1, 1), labels = c(Yes = 1, No = 2))
  )
  z <- table_battery(
    d,
    c(a, b),
    levels = c("[1] Yes", "[2] No", "[9] 9"),
    level_headers = "codes"
  )
  expect_identical(.bat_headers(z), c("1", "2", "9", "n"))
  expect_true(endsWith(attr(z, "note"), nb("1 = Yes; 2 = No.")))
})

test_that("a named level_headers abbreviates the levels it names", {
  skip_on_cran()
  x <- .bat_tbl(
    level_headers = c("Very satisfied" = "VS", "Very dissatisfied" = "VD")
  )
  expect_identical(
    .bat_headers(x),
    c("VD", "Dissatisfied", "Neutral", "Satisfied", "VS", "n")
  )
  # The key in the order of the scale, the levels it names only.
  expect_true(endsWith(
    attr(x, "note"),
    .bat_key(c("VD", "VS"), c("Very dissatisfied", "Very satisfied"))
  ))
  expect_false(grepl("Neutral", attr(x, "note"), fixed = TRUE))
  # A header equal to its level needs no key.
  same <- .bat_tbl(level_headers = c(Neutral = "Neutral"))
  expect_identical(attr(same, "note"), attr(.bat_tbl(), "note"))
  # A labelled level is keyed by its label.
  y <- table_battery(
    .bat_sat_labelled(),
    tidyselect::all_of(.BAT_ITEMS),
    level_headers = c("[4] Very satisfied" = "VS")
  )
  expect_true(endsWith(attr(y, "note"), .bat_key("VS", "Very satisfied")))
})

test_that("the summary column of top joins the short headers", {
  skip_on_cran()
  top <- c("Very satisfied", "Satisfied")
  x <- .bat_tbl(level_headers = "codes", top = top, sort = "Satisfied-")
  expect_identical(.bat_headers(x)[[6L]], "5 +\u00A04")
  expect_true("Very satisfied + Satisfied" %in% names(as.data.frame(x)))
  # `sort` reads the levels: the same rows as without the headers.
  expect_identical(
    attr(x, "items"),
    attr(.bat_tbl(top = top, sort = "Satisfied-"), "items")
  )
  # Under `by` with `top`, the levels of `top` alone are displayed, and
  # keyed.
  y <- .bat_tbl(by = sex, level_headers = "codes", top = top)
  expect_identical(
    .bat_headers(y),
    c("Female 5 +\u00A04", "Female n", "Male 5 +\u00A04", "Male n", "p")
  )
  expect_true(grepl(
    .bat_key(4:5, c("Satisfied", "Very satisfied")),
    attr(y, "note"),
    fixed = TRUE
  ))
  expect_false(grepl("Neutral", attr(y, "note"), fixed = TRUE))
})

test_that("level_headers heads the levels of every group under by", {
  skip_on_cran()
  x <- .bat_tbl(by = sex, level_headers = "codes")
  hd <- .bat_headers(x)
  expect_identical(
    hd[seq_len(6L)],
    paste0("Female ", c(as.character(1:5), "n"))
  )
  out <- withr::with_options(list(width = 200), capture.output(print(x)))
  at <- grep("^ Variable ", out)
  expect_match(out[[at - 2L]], "^ +Female +Male +$")
  expect_match(out[[at]], "\u2502 +1 +2 +3 +4 +5 +n +1 +2 +3 +4 +5 +n +p +$")
  expect_true(all(
    c("Female Very satisfied", "Male n") %in% names(as.data.frame(x))
  ))
})

test_that("the key stays under every abbreviations rule, and in French", {
  skip_on_cran()
  none <- .bat_tbl(
    level_headers = "codes",
    style = spicy_style(abbreviations = "none")
  )
  expect_true(endsWith(attr(none, "note"), .bat_key(1:5)))
  # JAMA: the pair of its definitions, without their lead-in, on the
  # first line; The Lancet: one sentence a level. The order of the columns
  # in both, never the alphabetical order of their abbreviations.
  jama <- .bat_tbl(
    level_headers = c("Very dissatisfied" = "VD", "Satisfied" = "S"),
    style = "jama"
  )
  expect_true(startsWith(
    attr(jama, "note"),
    "VD, Very dissatisfied; S, Satisfied.\n"
  ))
  expect_false(grepl("Abbreviation", attr(jama, "note"), fixed = TRUE))
  lancet <- .bat_tbl(
    level_headers = c("Very dissatisfied" = "VD", "Satisfied" = "S"),
    style = "lancet"
  )
  expect_true(endsWith(
    attr(lancet, "note"),
    "VD=Very dissatisfied. S=Satisfied."
  ))
  # Ten levels: "10" after "9".
  ten <- data.frame(q1 = factor(1:10, labels = paste0("L", 1:10)))
  ten$q2 <- ten$q1
  key <- attr(
    table_battery(ten, c(q1, q2), level_headers = "codes", style = "jama"),
    "note"
  )
  expect_true(startsWith(key, "1, L1; 2, L2; 3, L3;"))
  expect_match(key, "9, L9; 10, L10.\n", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  fr <- .bat_tbl(level_headers = c("Very satisfied" = "TS", Neutral = "N"))
  expect_true(endsWith(
    attr(fr, "note"),
    "N\u00A0=\u00A0Neutral\u00A0; TS\u00A0=\u00A0Very satisfied."
  ))
})

test_that("level_headers refuses what it cannot display", {
  skip_on_cran()
  expect_error(.bat_tbl(level_headers = "code"), class = "spicy_invalid_input")
  expect_error(
    .bat_tbl(level_headers = c("VS", "S")),
    "named character vector",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(level_headers = c(Neutral = NA_character_)),
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(level_headers = c(Neutral = "N", Neutral = "M")),
    "names \"Neutral\" more than once",
    class = "spicy_invalid_input"
  )
  # A name that is not a level shown, as `top` refuses it.
  expect_error(
    .bat_tbl(level_headers = c(Neutre = "N")),
    "\"Neutre\", which is not among the levels shown",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(level_headers = c(Neutre = "N", Autre = "A")),
    "\"Neutre\", \"Autre\", which are not among the levels shown",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(levels = .BAT_SL[-3], level_headers = c(Neutral = "N")),
    "not among the levels shown",
    class = "spicy_invalid_input"
  )
  # Two columns under one header.
  expect_error(
    .bat_tbl(level_headers = c(Satisfied = "S", "Very satisfied" = "S")),
    "header \"S\" to \"Satisfied\" and \"Very satisfied\"",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(level_headers = c(Neutral = "n")),
    "a column the table adds",
    class = "spicy_invalid_input"
  )
  expect_error(
    .bat_tbl(level_headers = c(Neutral = "Satisfied")),
    "header \"Satisfied\"",
    class = "spicy_invalid_input"
  )
})

test_that("codes that read two ways are an error that names the items", {
  skip_on_cran()
  # One code, two labels.
  d <- data.frame(
    a = labelled::labelled(c(1, 2, 1), labels = c(Yes = 1, No = 2)),
    b = labelled::labelled(c(1, 2, 2), labels = c(Oui = 1, Non = 2))
  )
  expect_error(
    table_battery(
      d,
      c(a, b),
      levels = c("[1] Yes", "[2] No", "[1] Oui", "[2] Non"),
      level_headers = "codes"
    ),
    "code \"1\" to two levels: \"\\[1\\] Yes\" and \"\\[1\\] Oui\"(.|\n)*declared by `a`(.|\n)*declared by `b`",
    class = "spicy_invalid_input"
  )
  # One label, two codes.
  d <- data.frame(
    a = labelled::labelled(c(1, 2, 1), labels = c(Yes = 1, No = 2)),
    b = labelled::labelled(c(2, 3, 2), labels = c(Yes = 2, No = 3))
  )
  expect_error(
    table_battery(
      d,
      c(a, b),
      levels = c("[1] Yes", "[2] No", "[2] Yes", "[3] No"),
      level_headers = "codes"
    ),
    "label \"Yes\" two codes: \"1\" and \"2\"(.|\n)*declared by `a`(.|\n)*declared by `b`",
    class = "spicy_invalid_input"
  )
  # The same codes by name are accepted.
  x <- table_battery(
    d,
    c(a, b),
    levels = c("[1] Yes", "[2] No", "[2] Yes", "[3] No"),
    level_headers = c("[1] Yes" = "Y1", "[2] Yes" = "Y2")
  )
  expect_identical(.bat_headers(x), c("Y1", "[2] No", "Y2", "[3] No", "n"))
})

test_that("every engine shows the short headers", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("gt")
  skip_if_not_installed("tinytable")
  skip_if_not_installed("openxlsx2")
  top <- c("Very satisfied", "Satisfied")
  hdr <- c(as.character(1:5), "5 +\u00A04", "n")
  one <- function(output, ...) {
    .bat_tbl(level_headers = "codes", top = top, output = output, ...)
  }
  expect_identical(
    unname(unlist(one("flextable")$header$dataset[1L, 2:8])),
    hdr
  )
  expect_identical(
    unname(unlist(one("gt")[["_boxhead"]]$column_label)[2:8]),
    hdr
  )
  expect_identical(one("tinytable")@names[2:8], hdr)
  path <- withr::local_tempfile(fileext = ".xlsx")
  one("excel", excel_path = path)
  sheet <- openxlsx2::read_xlsx(
    path,
    col_names = FALSE,
    skip_empty_rows = FALSE
  )
  expect_identical(unname(unlist(sheet[3L, 2:8])), hdr)
  expect_true(any(grepl(.bat_key(1:5), unlist(sheet), fixed = TRUE)))
  skip_if_not_installed("officer")
  docx <- withr::local_tempfile(fileext = ".docx")
  one("word", word_path = docx)
  cells <- officer::docx_summary(officer::read_docx(docx))
  cells <- cells[cells$content_type == "table cell", ]
  expect_identical(
    trimws(cells$text[cells$row_id == min(cells$row_id)]),
    c("Variable", hdr)
  )
  skip_if_not_installed("clipr")
  clip <- NULL
  testthat::local_mocked_bindings(
    clipr_available = function(...) TRUE,
    write_clip = function(x, ...) {
      clip <<- x
      invisible(NULL)
    },
    .package = "clipr"
  )
  suppressMessages(one("clipboard"))
  expect_match(clip, "5 +\u00A04", fixed = TRUE)
  expect_false(grepl("Very dissatisfied\t", clip, fixed = TRUE))
})

test_that("short headers print in the console and in Typst", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  top <- c("Very satisfied", "Satisfied")
  expect_snapshot(
    print(.bat_tbl(by = sex, level_headers = "codes", top = top))
  )
  expect_snapshot(
    print(.bat_tbl(
      level_headers = c("Very satisfied" = "VS", "Very dissatisfied" = "VD")
    ))
  )
  tt <- .bat_tbl(level_headers = "codes", top = top, output = "tinytable")
  expect_snapshot(cat(tinytable::save_tt(tt, output = "typst"), sep = "\n"))
})
