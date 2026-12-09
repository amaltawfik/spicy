# ---------------------------------------------------------------------------
# `smd = TRUE` in the design twins, table_continuous_svy() and
# table_categorical_svy().
#
# The ORACLE is tableone 0.13.2, `svyCreateTableOne(smd = TRUE)`, whose
# values are pinned below with the call that gives them (tableone is not
# a dependency of spicy). tableone publishes the magnitude, spicy the
# signed value, group 1 minus group 2. survey itself (a Suggests) gives
# the continuous value a second time, by hand, from `svymean()` and
# `svyvar()` on each domain.
#
# The fixture is a stratified cluster design on `sochealth`: six strata
# (`region`), eight invented clusters in each, the survey weights.
# ---------------------------------------------------------------------------

.smd_svy_data <- function() {
  d <- as.data.frame(sochealth)
  d$psu <- (seq_len(nrow(d)) - 1L) %% 8L + 1L
  # Three missing answers, so that the binary arm has a `(Missing)` row.
  d$smoking[c(3L, 10L, 40L)] <- NA
  d
}

.smd_svy_design <- function(d = .smd_svy_data()) {
  survey::svydesign(
    ids = ~psu,
    strata = ~region,
    weights = ~weight,
    data = d,
    nest = TRUE
  )
}

# The values of tableone 0.13.2, from
#   des <- .smd_svy_design()
#   t1 <- tableone::svyCreateTableOne(
#     vars = c("bmi", "education", "smoking"), strata = "sex",
#     data = des, test = FALSE, smd = TRUE
#   )
#   print(tableone::ExtractSmd(t1), digits = 15)
# Unsigned there; the signs below are spicy's (Female - Male).
.smd_svy_oracle <- c(
  bmi = -0.126975324115852,
  education = 0.107780991508028,
  smoking = -0.0199383251611745
)

test_that("the continuous SMD is the design's, and tableone's", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  des <- .smd_svy_design()
  long <- table_continuous_svy(
    des,
    select = bmi,
    by = sex,
    smd = TRUE,
    output = "long"
  )
  expect_identical(long$group, c("Female", "Male"))
  expect_identical(long$smd_type, c("continuous", NA))
  expect_equal(
    long$smd_value[[1L]],
    .smd_svy_oracle[["bmi"]],
    tolerance = 1e-12
  )
  expect_true(is.na(long$smd_value[[2L]]))

  # By hand from survey: svymean() and svyvar() on each domain.
  mom <- lapply(c("Female", "Male"), function(g) {
    dom <- subset(des, sex == g)
    c(
      as.numeric(stats::coef(survey::svymean(~bmi, dom, na.rm = TRUE))),
      as.numeric(stats::coef(survey::svyvar(~bmi, dom, na.rm = TRUE)))
    )
  })
  expect_equal(
    long$smd_value[[1L]],
    (mom[[1L]][[1L]] - mom[[2L]][[1L]]) /
      sqrt((mom[[1L]][[2L]] + mom[[2L]][[2L]]) / 2),
    tolerance = 1e-12
  )
  # The variance is the square of the SD the table displays.
  expect_equal(
    long$sd^2,
    c(mom[[1L]][[2L]], mom[[2L]][[2L]]),
    tolerance = 1e-12
  )

  # Austin and Stuart (2015, p. 3666) weight the variance with another
  # small-sample factor. cobalt 5.1.0 follows them:
  #   de <- d[!is.na(d$bmi), ]
  #   cobalt::col_w_smd(de["bmi"], treat = as.numeric(de$sex == "Female"),
  #     s.weights = de$weight, s.d.denom = "pooled", std = TRUE)
  # gives -0.126957833439516, apart from the fifth significant digit. A
  # different convention, not a defect: no equality is tested.

  # A point estimate: strata and clusters do not move it, the weights do.
  flat <- survey::svydesign(ids = ~1, weights = ~weight, data = des$variables)
  expect_equal(
    table_continuous_svy(
      flat,
      bmi,
      by = sex,
      smd = TRUE,
      output = "long"
    )$smd_value[[1L]],
    long$smd_value[[1L]],
    tolerance = 1e-12
  )
})

test_that("the continuous SMD column, note and abbreviation are the sibling's", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  des <- .smd_svy_design()
  tab <- table_continuous_svy(des, select = c(bmi, age), by = sex, smd = TRUE)
  df <- as.data.frame(tab)
  expect_equal(df$SMD[[1L]], .smd_svy_oracle[["bmi"]], tolerance = 1e-12)
  expect_true(is.na(df$SMD[[2L]]))
  expect_identical(attr(tab, "display_df")$SMD[[1L]], "-0.13")
  expect_identical(attr(tab, "display_df")$SMD[[2L]], "")
  note <- attr(tab, "note")
  expect_match(note, build_smd_note(TRUE, c("Female", "Male")), fixed = TRUE)
  expect_match(note, nb("SMD = standardized mean difference"), fixed = TRUE)
  # The column is last, after the p-value, as in the sibling.
  expect_identical(
    utils::tail(names(attr(tab, "display_df")), 2L),
    c("p", "SMD")
  )
  expect_output(print(tab), "SMD", fixed = TRUE)

  # Off by default: no column, no sentence.
  off <- table_continuous_svy(des, select = bmi, by = sex)
  expect_false("SMD" %in% names(attr(off, "display_df")))
  expect_no_match(attr(off, "note"), "SMD", fixed = TRUE)
  # The grouped long frame keeps the two columns, NA, as the sibling's.
  off_long <- table_continuous_svy(des, bmi, by = sex, output = "long")
  expect_identical(
    utils::tail(names(off_long), 2L),
    utils::tail(
      names(table_continuous(sochealth, bmi, by = sex, output = "long")),
      2L
    )
  )
  expect_true(all(is.na(off_long$smd_type)) && all(is.na(off_long$smd_value)))
  # Without `by`, none.
  expect_false(
    "smd_value" %in% names(table_continuous_svy(des, bmi, output = "long"))
  )

  # `effect_size_digits`, as in the sibling: the SMD follows it.
  three <- table_continuous_svy(
    des,
    bmi,
    by = sex,
    smd = TRUE,
    effect_size_digits = 3
  )
  expect_identical(attr(three, "display_df")$SMD[[1L]], "-0.127")
  expect_identical(attr(three, "effect_size_digits"), 3L)
  expect_error(
    table_continuous_svy(
      des,
      bmi,
      by = sex,
      smd = TRUE,
      effect_size_digits = 1.5
    ),
    class = "spicy_invalid_input"
  )
})

test_that("the categorical SMD is the design's, and tableone's", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  d <- .smd_svy_data()
  des <- .smd_svy_design(d)
  long <- table_categorical_svy(
    des,
    select = c(education, smoking),
    by = sex,
    smd = TRUE,
    output = "long"
  )
  expect_gt(nrow(long), 0L)
  first <- long[!duplicated(long$variable), ]
  expect_identical(first$variable, c("education", "smoking"))
  expect_identical(first$smd_type, c("multinomial", "binary"))
  expect_equal(
    first$smd_value,
    unname(.smd_svy_oracle[c("education", "smoking")]),
    tolerance = 1e-12
  )
  # The value of a variable sits on every row of its block, as the p does.
  expect_true(all(
    tapply(long$smd_value, long$variable, function(v) length(unique(v))) == 1L
  ))
  # A profile of proportions does not depend on the scale of the
  # weights: the sibling with the same weights gives the same value.
  base <- table_categorical(
    d,
    select = c(education, smoking),
    by = sex,
    weights = weight,
    smd = TRUE,
    output = "long"
  )
  expect_equal(
    first$smd_value,
    base$smd_value[!duplicated(base$variable)],
    tolerance = 1e-12
  )
  # Off, the grouped long frame keeps the two columns, NA, as the
  # sibling's; a one-way table has none.
  off <- table_categorical_svy(des, select = smoking, by = sex, output = "long")
  expect_gt(nrow(off), 0L)
  expect_true(all(c("smd_type", "smd_value") %in% names(off)))
  expect_true(all(is.na(off$smd_type)) && all(is.na(off$smd_value)))
  expect_false(
    "smd_value" %in%
      names(table_categorical_svy(des, select = smoking, output = "long"))
  )
})

test_that("the categorical SMD sits on the variable row, with the sibling's note", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  des <- .smd_svy_design()
  tab <- table_categorical_svy(
    des,
    select = c(education, smoking),
    by = sex,
    smd = TRUE
  )
  disp <- attr(tab, "display_df")
  expect_identical(utils::tail(names(disp), 2L), c("p", "SMD"))
  # The header rows carry it, the level rows and the `(Missing)` row not.
  expect_identical(disp$SMD, c("0.11", "", "", "", "-0.02", "", "", ""))
  df <- as.data.frame(tab)
  expect_equal(
    df$SMD[df$.row_role == "factor_header"],
    unname(.smd_svy_oracle[c("education", "smoking")]),
    tolerance = 1e-12
  )
  note <- attr(tab, "note")
  expect_match(note, build_smd_note(TRUE, c("Female", "Male")), fixed = TRUE)
  expect_match(
    note,
    spicy_fmt("note_gloss_smd_multinomial", spicy_str("header_smd")),
    fixed = TRUE
  )
  expect_match(note, nb("SMD = standardized mean difference"), fixed = TRUE)
  # Typed view: no p style, two decimals.
  meta <- as_structured(tab)$col_meta$SMD
  expect_identical(meta$token, "smd")
  expect_identical(meta$precision, 2L)
  expect_null(meta$p_style)
  expect_output(print(tab), "SMD", fixed = TRUE)
  # Two categories only: the unsigned sentence is not said.
  bin <- table_categorical_svy(des, select = smoking, by = sex, smd = TRUE)
  expect_no_match(attr(bin, "note"), "Mahalanobis", fixed = TRUE)
  # The rendered engines take the extra column (the label row spans the
  # domains only).
  skip_if_not_installed("tinytable")
  expect_no_error(table_categorical_svy(
    des,
    select = education,
    by = sex,
    smd = TRUE,
    output = "tinytable"
  ))
})

test_that("the categorical SMD follows `effect_size_digits`", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  des <- .smd_svy_design()
  value <- table_categorical_svy(
    des,
    select = education,
    by = sex,
    smd = TRUE,
    output = "long"
  )$smd_value[[1L]]
  expect_false(is.na(value))
  cell <- function(digits = NULL, output = "default") {
    args <- list(des, select = quote(education), by = quote(sex), smd = TRUE)
    if (!is.null(digits)) {
      args$effect_size_digits <- digits
    }
    args$output <- output
    do.call(table_categorical_svy, args)
  }
  # Default: two decimals.
  expect_identical(
    attr(cell(), "display_df")$SMD[[1L]],
    formatC(value, format = "f", digits = 2L)
  )
  three <- cell(3)
  expect_identical(
    attr(three, "display_df")$SMD[[1L]],
    formatC(value, format = "f", digits = 3L)
  )
  expect_identical(as_structured(three)$col_meta$SMD$precision, 3L)
  expect_output(
    print(three),
    formatC(value, format = "f", digits = 3L),
    fixed = TRUE
  )
  expect_error(cell(1.5), class = "spicy_invalid_input")
  # A rendered engine prints the same cell.
  skip_if_not_installed("tinytable")
  tt <- cell(3, "tinytable")
  expect_match(
    paste(capture.output(print(tt, output = "markdown")), collapse = "\n"),
    formatC(value, format = "f", digits = 3L),
    fixed = TRUE
  )
})

test_that("the design twins refuse what the siblings refuse at three groups", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  d <- .smd_svy_data()
  des <- .smd_svy_design(d)
  # The siblings: `by` with three groups is refused, not averaged.
  expect_error(
    table_continuous(d, select = bmi, by = education, smd = TRUE),
    class = "spicy_not_implemented"
  )
  expect_error(
    table_categorical(d, select = smoking, by = education, smd = TRUE),
    class = "spicy_not_implemented"
  )
  # The twins do the same, with the same first line.
  expect_error(
    table_continuous_svy(des, select = bmi, by = education, smd = TRUE),
    "requires exactly two groups in `by` (found 3)",
    fixed = TRUE,
    class = "spicy_not_implemented"
  )
  expect_error(
    table_categorical_svy(des, select = smoking, by = education, smd = TRUE),
    "requires exactly two groups in `by` (found 3)",
    fixed = TRUE,
    class = "spicy_not_implemented"
  )
  # Without `by`, ignored with the sibling's warning.
  expect_warning(
    out <- table_continuous_svy(des, select = bmi, smd = TRUE),
    "standardized mean difference compares two groups",
    class = "spicy_ignored_arg"
  )
  expect_false("SMD" %in% names(attr(out, "display_df")))
  expect_warning(
    out <- table_categorical_svy(des, select = smoking, smd = TRUE),
    "standardized mean difference compares two groups",
    class = "spicy_ignored_arg"
  )
  expect_false("SMD" %in% names(attr(out, "display_df")))
  expect_error(
    table_continuous_svy(des, select = bmi, by = sex, smd = NA),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_categorical_svy(des, select = smoking, by = sex, smd = "yes"),
    class = "spicy_invalid_input"
  )
})

test_that("a missing `by` is a displayed domain that the SMD leaves out", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  d <- .smd_svy_data()
  d$sex[1:5] <- NA
  des <- .smd_svy_design(d)
  smd_of <- function(f, ...) {
    long <- f(des, by = sex, smd = TRUE, output = "long", ...)
    long$smd_value[!is.na(long$smd_value)][[1L]]
  }
  # `drop_na = FALSE` shows a `(Missing)` group; the value is the one of
  # the two observed groups, as under `drop_na = TRUE`.
  expect_equal(
    smd_of(table_continuous_svy, select = bmi, drop_na = FALSE),
    smd_of(table_continuous_svy, select = bmi, drop_na = TRUE),
    tolerance = 1e-12
  )
  expect_equal(
    smd_of(table_categorical_svy, select = education, drop_na = FALSE),
    smd_of(table_categorical_svy, select = education, drop_na = TRUE),
    tolerance = 1e-12
  )
  tab <- table_continuous_svy(
    des,
    select = bmi,
    by = sex,
    drop_na = FALSE,
    smd = TRUE
  )
  expect_match(
    attr(tab, "note"),
    build_smd_note(TRUE, c("Female", "Male")),
    fixed = TRUE
  )
})

test_that("a group with no data leaves the SMD undefined, in silence", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  d <- .smd_svy_data()
  d$bmi[d$sex == "Male"] <- NA
  d$smoking[d$sex == "Male"] <- NA
  des <- .smd_svy_design(d)
  expect_no_warning(
    con <- table_continuous_svy(
      des,
      select = bmi,
      by = sex,
      smd = TRUE,
      p_value = FALSE
    )
  )
  expect_true(is.na(as.data.frame(con)$SMD[[1L]]))
  expect_identical(
    attr(con, "display_df")$SMD[[1L]],
    spicy_str("cell_undefined")
  )
  cat_long <- table_categorical_svy(
    des,
    select = smoking,
    by = sex,
    smd = TRUE,
    p_value = FALSE,
    output = "long"
  )
  expect_gt(nrow(cat_long), 0L)
  expect_true(all(is.na(cat_long$smd_value)))
  expect_identical(unique(cat_long$smd_type), "binary")
})

test_that("an infinite standardized distance is undefined, with a warning", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  d <- data.frame(
    g = rep(c("a", "b"), each = 4L),
    x = rep(c(1, 2), each = 4L),
    # Each group constant on a different category of three.
    f3 = factor(rep(c("u", "v"), each = 4L), levels = c("u", "v", "w")),
    # Two profiles with no category in common, of four.
    f4 = factor(c("p", "q", "p", "q", "r", "s", "r", "s")),
    w = c(1, 2, 1, 2, 2, 1, 2, 1)
  )
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  expect_warning(
    con <- table_continuous_svy(
      des,
      select = x,
      by = g,
      smd = TRUE,
      p_value = FALSE
    ),
    "neither group varies",
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(as.data.frame(con)$SMD[[1L]]))
  expect_warning(
    table_categorical_svy(
      des,
      select = f3,
      by = g,
      smd = TRUE,
      p_value = FALSE
    ),
    "each group is constant on a different category",
    class = "spicy_undefined_stat"
  )
  expect_warning(
    cat4 <- table_categorical_svy(
      des,
      select = f4,
      by = g,
      smd = TRUE,
      p_value = FALSE
    ),
    "no overlapping categories",
    class = "spicy_undefined_stat"
  )
  expect_identical(
    attr(cat4, "display_df")$SMD[[1L]],
    spicy_str("cell_undefined")
  )
})

test_that("a domain that does not vary has an exact mean and a zero SD", {
  skip_on_cran()
  skip_if_not_installed("survey", "4.5")
  # survey's weighted mean of 5.3 under weights 2, 1, 2 is 5.3 plus one
  # unit in the last place, and `svyvar()` then gives 1.2e-30, which the
  # kernel read as a group that varies.
  d <- data.frame(
    g = rep(c("a", "b"), each = 3L),
    x = rep(c(5.3, 7.25), each = 3L),
    same = 5.3,
    w = c(2, 1, 2, 1.65, 2.84, 4.88)
  )
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  expect_warning(
    con <- table_continuous_svy(
      des,
      select = x,
      by = g,
      smd = TRUE,
      p_value = FALSE
    ),
    "neither group varies",
    class = "spicy_undefined_stat"
  )
  df <- as.data.frame(con)
  expect_identical(df$M, c(5.3, 7.25))
  expect_identical(df$SD, c(0, 0))
  expect_true(is.na(df$SMD[[1L]]))
  expect_no_warning(
    con0 <- table_continuous_svy(
      des,
      select = same,
      by = g,
      smd = TRUE,
      p_value = FALSE
    )
  )
  expect_identical(as.data.frame(con0)$SMD[[1L]], 0)
})
