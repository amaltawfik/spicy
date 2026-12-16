# Coverage of table_categorical(), its survey twin, cross_tab(),
# table_multiresponse() and the helpers they share (selection, codebook
# identifiers): the branches the rest of the suite leaves unexercised,
# each tested on what it does for the user.

.cov15_cat <- function() as.data.frame(sochealth)

# The horizontal alignment of a cell of the first sheet of a workbook.
.cov15_cat_halign <- function(path, ref) {
  wb <- openxlsx2::wb_load(path)
  cc <- wb$worksheets[[1L]]$sheet_data$cc
  s <- cc$c_s[cc$r == ref]
  xf <- wb$styles_mgr$styles$cellXfs[[as.integer(s[1L]) + 1L]]
  if (!grepl("horizontal=", xf, fixed = TRUE)) {
    return(NA_character_)
  }
  sub(".*horizontal=\"([a-z]+)\".*", "\\1", xf)
}

# A variable with no observed value, two declared levels, beside one
# with data, in two groups and an empty third.
.cov15_nodata <- function() {
  data.frame(
    x = factor(rep(NA, 6), levels = c("p", "q")),
    y = factor(c("a", "b", "a", "b", "a", "b")),
    g = factor(rep(c("G1", "G2"), 3), levels = c("G1", "G2", "G3"))
  )
}

test_that("an unnamed `assoc_measure` of the wrong length counts one variable", {
  skip_on_cran()
  d <- .cov15_cat()
  expect_error(
    table_categorical(
      d,
      smoking,
      by = sex,
      assoc_measure = c("phi", "cramer_v")
    ),
    "has length 2 but `select` chose 1 variable.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("measures of variables without a value are not defined by variable", {
  skip_on_cran()
  # Two measures (phi for two levels, Cramer's V for three), on two
  # variables with data in G1 only: nothing is compared, no value, and
  # the note names neither measure by variable.
  dd <- data.frame(
    x = factor(c("p", NA, "q", NA, "p", NA)),
    y = factor(c("a", NA, "b", NA, "c", NA)),
    g = factor(rep(c("G1", "G2"), 3))
  )
  note <- attr(table_categorical(dd, c(x, y), by = g), "note")
  expect_no_match(note, "Phi: ", fixed = TRUE)
  expect_no_match(note, "r's V: ", fixed = TRUE)
})

test_that("grouped: a variable with no data reads its SMD kind off its declared levels", {
  skip_on_cran()
  dd <- data.frame(
    x = factor(rep(NA, 6), levels = c("p", "q", "r")),
    g = factor(rep(c("G1", "G2"), 3))
  )
  lg <- table_categorical(dd, x, by = g, smd = TRUE, output = "long")
  expect_identical(unique(lg$smd_type), "multinomial")
  expect_true(all(is.na(lg$smd_value)))
})

test_that("one-way: a variable with no data keeps the levels `levels_keep` names", {
  skip_on_cran()
  dd <- .cov15_nodata()
  # `x` declares p and q, neither is "a": it leaves the table, said.
  expect_warning(
    tb <- table_categorical(dd, c(x, y), levels_keep = "a"),
    "`levels_keep` matches no levels of `x`",
    fixed = TRUE,
    class = "spicy_no_selection"
  )
  expect_false("x" %in% attr(tb, "long_data")$variable)
  # Kept by a per-variable entry that matches, with the Total row: the
  # row of the level and the Total row, no count in either.
  lk <- suppressWarnings(table_categorical(
    dd,
    c(x, y),
    levels_keep = list(x = "p", y = c("a", "b")),
    total_row = TRUE,
    output = "long"
  ))
  xr <- lk[lk$variable == "x", ]
  expect_identical(xr$level, c("p", "Total"))
  expect_identical(xr$.row_role, c("level", "total"))
  expect_true(all(is.na(xr$n)))
})

test_that("one-way: missing values removed under `user_na = FALSE` are all regular", {
  skip_on_cran()
  d <- data.frame(x = c("a", "b", "a", NA, NA, NA, "a", "b"))
  tb <- table_categorical(d, x, drop_na = TRUE, user_na = FALSE)
  expect_match(
    attr(tb, "note"),
    "Missing values removed: 3 for x.",
    fixed = TRUE
  )
  expect_no_match(attr(tb, "note"), "Declared missing", fixed = TRUE)
})

test_that("one-way tinytable aligns the counts as `align` asks", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  d <- .cov15_cat()
  body_align <- function(a) {
    tt <- table_categorical(d, smoking, align = a, output = "tinytable")
    # The calls to style_tt() the table records: the body columns (rows
    # unset, `j` the two count and percentage columns).
    hit <- Filter(
      function(cl) {
        j <- tryCatch(as.integer(eval(cl$j)), error = function(e) NULL)
        is.null(cl$i) && identical(j, 2:3)
      },
      tt@lazy_style
    )
    vapply(hit, function(cl) cl$align, character(1))
  }
  expect_identical(body_align("center"), "c")
  expect_identical(body_align("right"), "r")
})

test_that("one-way Excel centers the counts under `align = \"center\"`", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  d <- .cov15_cat()
  pc <- withr::local_tempfile(fileext = ".xlsx")
  table_categorical(
    d,
    smoking,
    align = "center",
    output = "excel",
    excel_path = pc
  )
  pr <- withr::local_tempfile(fileext = ".xlsx")
  table_categorical(
    d,
    smoking,
    align = "right",
    output = "excel",
    excel_path = pr
  )
  # B4: the count of the first level, under the title and the header.
  expect_identical(.cov15_cat_halign(pc, "B4"), "center")
  expect_identical(.cov15_cat_halign(pr, "B4"), "right")
})

test_that("grouped: a variable with no data keeps its declared levels and its Total row", {
  skip_on_cran()
  dd <- .cov15_nodata()
  lg <- table_categorical(
    dd,
    x,
    by = g,
    total_row = TRUE,
    factor_levels = "all",
    output = "long"
  )
  expect_identical(unique(lg$level), c("p", "q", "Total"))
  # The empty group G3 keeps its zero; the groups with rows and no data,
  # and the margin, have no count.
  g3 <- lg[lg$group == "G3", ]
  expect_identical(g3$n, c(0, 0, 0))
  expect_identical(g3$pct, c(0, 0, 0))
  expect_true(all(is.na(lg$n[lg$group %in% c("G1", "G2", "Total")])))
  expect_identical(lg$total[lg$level == "Total"], rep(TRUE, 4L))
})

test_that("grouped: `levels_keep` filters the declared levels of a variable with no data", {
  skip_on_cran()
  dd <- .cov15_nodata()
  lg <- table_categorical(
    dd,
    c(x, y),
    by = g,
    levels_keep = list(x = "q", y = "a"),
    output = "long"
  )
  expect_identical(unique(lg$level[lg$variable == "x"]), "q")
  expect_warning(
    tb <- table_categorical(dd, c(x, y), by = g, levels_keep = "a"),
    "`levels_keep` matches no levels of `x`",
    fixed = TRUE,
    class = "spicy_no_selection"
  )
  expect_false("x" %in% attr(tb, "long_data")$variable)
  # The variable left the table, and the note no longer names it.
  expect_no_match(attr(tb, "assoc_note"), "\\bx\\b")
})

test_that("grouped: a variable `levels_keep` drops is not named in the note", {
  skip_on_cran()
  d <- data.frame(
    x = factor(c("p", "q", "p", "q", "p", "q")),
    y = factor(c("a", "b", "a", "b", "a", "b")),
    z = factor(c("u", "v", "w", "u", "v", "w")),
    g = factor(rep(c("G1", "G2"), 3))
  )
  expect_warning(
    tb <- table_categorical(
      d,
      c(x, y, z),
      by = g,
      levels_keep = c("a", "u", "w")
    ),
    "`levels_keep` matches no levels of `x`",
    fixed = TRUE,
    class = "spicy_no_selection"
  )
  note <- attr(tb, "assoc_note")
  expect_match(note, "Phi: y.", fixed = TRUE)
  expect_no_match(note, "\\bx\\b")
})

test_that("the Total row has no count in a group where the variable has no data", {
  skip_on_cran()
  d <- data.frame(
    x = c("a", "b", "a", NA, NA, NA, "a", "b"),
    g = c("G1", "G1", "G1", "G2", "G2", "G2", "G3", "G3")
  )
  lg <- table_categorical(
    d,
    x,
    by = g,
    total_row = TRUE,
    percent = "row",
    output = "long"
  )
  tot <- lg[lg$level == "Total", ]
  expect_true(is.na(tot$n[tot$group == "G2"]))
  expect_true(is.na(tot$pct[tot$group == "G2"]))
  expect_equal(tot$pct[tot$group == "G1"], 60)
})

test_that("row percentages of a Total row weighted to nothing are zero", {
  skip_on_cran()
  d <- data.frame(
    x = c("a", "b", "a", "b"),
    g = c("G1", "G1", "G2", "G2"),
    w = 0
  )
  lg <- table_categorical(
    d,
    x,
    by = g,
    weights = w,
    total_row = TRUE,
    percent = "row",
    output = "long"
  )
  tot <- lg[lg$level == "Total", ]
  expect_identical(tot$pct, c(0, 0, 0))
})

test_that("survey: a variable with no level and no data has empty cells in each block", {
  skip_on_cran()
  skip_if_not_installed("survey")
  data(api, package = "survey", envir = environment())
  ap <- apistrat
  ap$empty <- NA_character_
  des <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = ap,
    fpc = ~fpc
  )
  tb <- table_categorical_svy(
    des,
    c(empty, awards),
    by = sch.wide,
    proportion_ci = TRUE,
    deff = TRUE
  )
  st <- as_structured(tb)
  row <- which(st$body$.variable == "empty")
  expect_length(row, 1L)
  cols <- setdiff(names(st$col_meta), "p")
  expect_true(all(vapply(
    cols,
    function(k) is.na(st$body[[k]][row]),
    logical(1)
  )))
  expect_true(any(grepl("DEff", cols, fixed = TRUE)))
  expect_true(any(grepl("% CI lower", cols, fixed = TRUE)))
})

test_that("survey glance() of a table without its counts reads its blocks", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("broom")
  data(api, package = "survey", envir = environment())
  des <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = apistrat,
    fpc = ~fpc
  )
  one <- table_categorical_svy(des, awards)
  ref <- broom::glance(one)
  attr(one, "glance_counts") <- NULL
  expect_identical(broom::glance(one)$nobs, ref$nobs)
  # Without a margin the groups partition the sample: their counts add up.
  grp <- table_categorical_svy(
    des,
    awards,
    by = sch.wide,
    include_total = FALSE
  )
  ref <- broom::glance(grp)
  attr(grp, "glance_counts") <- NULL
  expect_identical(broom::glance(grp)$nobs, ref$nobs)
  expect_identical(ref$nobs, 200)
})

test_that("glance() of a grouped table without its counts leaves the margin out", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .cov15_cat()
  tb <- table_categorical(d, smoking, by = sex)
  ref <- broom::glance(tb)
  attr(tb, "glance_counts") <- NULL
  old <- broom::glance(tb)
  expect_identical(old$nobs, ref$nobs)
  expect_identical(old$nobs_valid, ref$nobs_valid)
})

test_that("cross_tab() names vectors indexed by position without failing", {
  skip_on_cran()
  d <- .cov15_cat()
  # `d[, 10]` holds an empty argument, which used to reach the name
  # finder as a missing argument and stop it.
  ct <- cross_tab(d[, 10], d[, 1])
  ref <- cross_tab(d, smoking, sex)
  expect_identical(unname(as.matrix(ct)), unname(as.matrix(ref)))
  expect_type(attr(ct, "title"), "character")
})

test_that("a design column with a non-syntactic name is quoted in the hint", {
  skip_on_cran()
  skip_if_not_installed("survey")
  set.seed(15)
  sd <- data.frame(
    y = stats::rnorm(40),
    `my psu` = rep(1:10, each = 4),
    f = sample(c("a", "b"), 40, TRUE),
    check.names = FALSE
  )
  des <- survey::svydesign(ids = ~`my psu`, weights = ~1, data = sd)
  expect_error(
    table_categorical_svy(des, select = c(f, `my psu`)),
    "To describe it, use `table_categorical(<data>, select = \"my psu\")`.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a POSIXlt identifier is compared as times", {
  skip_on_cran()
  cb <- data.frame(v = 1:3)
  cb$t <- as.POSIXlt(
    c("2024-01-01 10:00:00", "2024-01-01 10:00:00", "2024-01-02 10:00:00"),
    tz = "UTC"
  )
  expect_error(
    code_book(cb, id = t),
    "1 row repeats the `t` of an earlier row.",
    fixed = TRUE,
    class = "spicy_id_duplicated"
  )
  cb$t <- as.POSIXlt(
    c("2024-01-01 10:00:00", "2024-01-03 10:00:00", "2024-01-02 10:00:00"),
    tz = "UTC"
  )
  expect_s3_class(code_book(cb, id = t), "spicy_codebook")
})

test_that("a `counted` that matches nothing lists six values found, then stops", {
  skip_on_cran()
  mr <- data.frame(a = 1:10, b = 10:1)
  expect_error(
    table_multiresponse(mr, c(a, b), counted = 99),
    "Values found: \"1\", \"2\", \"3\", \"4\", \"5\", \"6\", ....",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a one-way multiple-response table has no blank test cell", {
  skip_on_cran()
  mr <- data.frame(a = c(1, 0, 1, 1, 0), b = c(0, 0, 1, 1, 1))
  tb <- table_multiresponse(mr, c(a, b))
  df <- as.data.frame(tb)
  expect_false("p" %in% names(df))
  expect_equal(df$n[1:2], c(3, 3))
})
