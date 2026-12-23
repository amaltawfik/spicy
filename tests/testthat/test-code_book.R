cb_data <- function() {
  d <- data.frame(
    sex = factor(c("F", "M", "F", NA, "M", "F"), levels = c("F", "M", "X")),
    grade = factor(
      c("low", "high", "mid", "mid", NA, "low"),
      levels = c("low", "mid", "high"),
      ordered = TRUE
    ),
    score = c(10, 12, 10, NA, 15, 12),
    id = 1:6,
    ok = c(TRUE, FALSE, TRUE, TRUE, NA, FALSE),
    comment = letters[1:6],
    day = as.Date("2024-05-01") + c(0, 3, 1, NA, 2, 9)
  )
  attr(d$sex, "label") <- "Sex"
  attr(d$score, "label") <- "Score (0-20)"
  d
}

# Two variables share the declared code 8, and q3 carries tagged NAs, one
# of them without a label.
cb_labelled <- function() {
  data.frame(
    q1 = haven::labelled_spss(
      c(1, 2, 8, 9, 1, NA, 2, 8),
      labels = c(Agree = 1, Disagree = 2, Neutral = 3, DK = 8, Refused = 9),
      na_values = c(8, 9)
    ),
    q2 = haven::labelled_spss(
      c(1, 1, 2, 8, NA, 2, 2, 1),
      labels = c(Yes = 1, No = 2, DK = 8),
      na_values = 8
    ),
    q3 = haven::labelled(
      c(1, 2, haven::tagged_na("a"), NA, 1, 2, 2, haven::tagged_na("b")),
      labels = c(Yes = 1, No = 2, Refused = haven::tagged_na("a"))
    )
  )
}

# The rows of one variable against freq(), matched on the code: freq()
# gives the codes with `labelled_levels = "values"`, and NA for the system
# missing row. Every row of one must be a row of the other.
expect_freq_rows <- function(rows, x, ...) {
  ref <- freq(x, labelled_levels = "values", output = "data.frame", ...)
  code <- ref$value
  code[is.na(code)] <- "NA"
  m <- match(rows$code, code)
  expect_identical(sort(m), seq_along(code))
  expect_equal(rows$n, ref$n[m])
  expect_equal(rows$pct_total, 100 * ref$prop[m])
  expect_equal(rows$pct_valid, 100 * ref$valid_prop[m])
}


test_that("code_book() returns the codebook, which prints as the list of variables", {
  res <- withVisible(code_book(cb_data()))
  expect_true(res$visible)
  cb <- res$value
  expect_output(print(cb), "Observations: 6")
  expect_s3_class(cb, "spicy_codebook")
  expect_named(cb, c("header", "variables", "values"))
  expect_identical(attr(cb, "language"), "en")
  expect_identical(attr(cb, "decimal_mark"), ".")
  expect_named(
    cb$variables,
    c(
      "position",
      "name",
      "label",
      "group",
      "type",
      "class",
      "source",
      "n_valid",
      "n_missing",
      "n_declared_missing",
      "declared_codes",
      "n_distinct",
      "n_categories",
      "min",
      "max",
      "mean",
      "sd",
      "median",
      "earliest",
      "latest"
    )
  )
  expect_named(
    cb$values,
    c(
      "position",
      "variable",
      "code",
      "label",
      "declared_missing",
      "n",
      "pct_total",
      "pct_valid"
    )
  )
  expect_identical(
    cb$values$position,
    cb$variables$position[match(cb$values$variable, cb$variables$name)]
  )
  expect_identical(cb$header$n_obs, 6L)
  expect_identical(cb$header$n_vars, 7L)
  expect_identical(cb$header$title, "Codebook")
  expect_s3_class(cb$header$date, "Date")
})

test_that("variables follow the selection, with positions in the data", {
  cb <- code_book(cb_data(), score, sex)
  expect_identical(cb$variables$name, c("score", "sex"))
  expect_identical(cb$variables$position, c(3L, 1L))
  expect_identical(cb$variables$label, c("Score (0-20)", "Sex"))
  expect_identical(cb$variables$class, c("numeric", "factor"))
  expect_identical(cb$variables$n_valid, c(5L, 5L))
  expect_identical(cb$variables$n_missing, c(1L, 1L))
  expect_identical(cb$variables$n_distinct, c(3L, 2L))
})

test_that("counts match freq() and table()", {
  d <- cb_data()
  cb <- code_book(d)
  sex <- cb$values[cb$values$variable == "sex", ]
  expect_identical(sex$code, c("F", "M", "X", "NA"))
  expect_freq_rows(sex, d$sex, factor_levels = "all")
  expect_equal(
    sex$n,
    as.vector(table(d$sex, useNA = "ifany"))
  )

  # Levels in level order, not in alphabetical order.
  grade <- cb$values[cb$values$variable == "grade", ]
  expect_identical(grade$code, c("low", "mid", "high", "NA"))
  expect_freq_rows(grade, d$grade, factor_levels = "all")

  ok <- cb$values[cb$values$variable == "ok", ]
  expect_identical(ok$code, c("FALSE", "TRUE", "NA"))
  expect_freq_rows(ok, d$ok)
  expect_equal(ok$n, as.vector(table(d$ok, useNA = "ifany")))
  expect_true(all(!cb$values$declared_missing))
})

test_that("declared missing values follow user_na", {
  skip_if_not_installed("haven")
  d <- cb_labelled()
  cb <- code_book(d)
  q1 <- cb$values[cb$values$variable == "q1", ]
  expect_identical(q1$code, c("1", "2", "3", "8", "9", "NA"))
  expect_identical(
    q1$label,
    c("Agree", "Disagree", "Neutral", "DK", "Refused", NA)
  )
  expect_identical(
    q1$declared_missing,
    c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE)
  )
  expect_freq_rows(q1, d$q1, factor_levels = "all")
  expect_identical(cb$variables$n_declared_missing, c(3L, 1L, 2L))
  expect_identical(cb$variables$n_missing, c(4L, 2L, 3L))
  expect_identical(cb$variables$n_valid, c(4L, 6L, 5L))

  q3 <- cb$values[cb$values$variable == "q3", ]
  expect_identical(q3$code, c("1", "2", "NA(a)", "NA(b)", "NA"))
  expect_identical(q3$label, c("Yes", "No", "Refused", NA, NA))
  expect_freq_rows(q3, d$q3, factor_levels = "all")

  dm <- cb$header$declared_missing
  expect_identical(dm$code, c("8", "9", "NA(a)", "NA(b)"))
  expect_identical(dm$label, c("DK", "Refused", "Refused", NA))
  expect_identical(dm$variables, c("q1, q2", "q1", "q3", "q3"))
  expect_identical(dm$n_variables, c(2L, 1L, 1L, 1L))
  # By code, then label: a code declared under two labels gives two
  # adjacent rows, and 99 comes after 9.
  two <- data.frame(
    a = haven::labelled_spss(
      c(1, 99, 8),
      labels = c(Refused = 99, DK = 8),
      na_values = c(8, 99)
    ),
    b = haven::labelled_spss(
      c(1, 8, 9),
      labels = c("Don't know" = 8, X = 9),
      na_values = c(8, 9)
    )
  )
  dm <- code_book(two)$header$declared_missing
  expect_identical(dm$code, c("8", "8", "9", "99"))
  expect_identical(dm$label, c("DK", "Don't know", "X", "Refused"))
  expect_identical(dm$variables, c("a", "b", "b", "a"))

  off <- code_book(d, user_na = FALSE)
  q1_off <- off$values[off$values$variable == "q1", ]
  expect_identical(q1_off$code, c("1", "2", "3", "8", "9", "NA"))
  expect_false(any(off$values$declared_missing))
  expect_freq_rows(q1_off, d$q1, factor_levels = "all", user_na = FALSE)
  # Tagged NAs stay missing, in the single NA row.
  q3_off <- off$values[off$values$variable == "q3", ]
  expect_identical(q3_off$code, c("1", "2", "NA"))
  expect_identical(q3_off$n, c(2L, 3L, 3L))
  expect_freq_rows(q3_off, d$q3, factor_levels = "all", user_na = FALSE)
  expect_identical(off$variables$n_declared_missing, c(0L, 0L, 0L))
  expect_identical(nrow(off$header$declared_missing), 0L)
})

test_that("a declared range flags every code inside it", {
  skip_if_not_installed("haven")
  r <- haven::labelled_spss(
    c(1, 2, 97, 98, 99, 1, NA),
    labels = c(A = 1, B = 2, DK = 98),
    na_range = c(97, 99)
  )
  cb <- code_book(data.frame(r = r))
  expect_identical(cb$values$code, c("1", "2", "97", "98", "99", "NA"))
  expect_identical(
    cb$values$declared_missing,
    c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE)
  )
  expect_identical(cb$values$label[[4]], "DK")
  expect_freq_rows(cb$values, r, factor_levels = "all")
  expect_identical(cb$variables$n_declared_missing, 3L)
})

test_that("declared_codes writes how each variable declares its missing values", {
  skip_if_not_installed("haven")
  spss <- function(...) haven::labelled_spss(c(1, 2, 9000, 9998), ...)
  d <- data.frame(
    values = spss(na_values = c(9998, 9999)),
    range = spss(na_range = c(9000, 9999)),
    both = spss(na_values = 9998, na_range = c(1e5, 1e6)),
    none = spss(labels = c(A = 1)),
    tagged = haven::labelled(c(1, 2, 3, haven::tagged_na("a")), c(A = 1)),
    plain = c(1, 2, 9000, 9998)
  )
  expect_identical(
    code_book(d)$variables$declared_codes,
    c("9998, 9999", "9000\u20139999", "9998; 100000\u20131000000", NA, NA, NA)
  )
  # user_na = FALSE sets the declaration aside, as it does the counts.
  off <- code_book(d, user_na = FALSE)$variables
  expect_true(all(is.na(off$declared_codes)))
  # An open range (SPSS "9000 THRU HI", "LO THRU 9") reads as a bound.
  open <- data.frame(
    hi = spss(na_range = c(9000, Inf)),
    lo = haven::labelled_spss(c(1, 2, 9000, 9998), na_range = c(-Inf, 1))
  )
  expect_identical(
    code_book(open)$variables$declared_codes,
    c("≥ 9000", "≤ 1")
  )
  # The separator of the values and the range follows the language.
  withr::local_options(spicy.language = "fr")
  expect_identical(
    code_book(d)$variables$declared_codes[[3]],
    "9998\u00A0; 100000\u20131000000"
  )
})

test_that("factor_levels = 'observed' lists only the values present", {
  cb <- code_book(cb_data(), sex, factor_levels = "observed")
  expect_identical(cb$values$code, c("F", "M", "NA"))
  skip_if_not_installed("haven")
  cb <- code_book(cb_labelled(), q1, factor_levels = "observed")
  expect_identical(cb$values$code, c("1", "2", "8", "9", "NA"))
})

test_that("numeric, text and date variables have no category rows", {
  cb <- code_book(cb_data())
  expect_identical(unique(cb$values$variable), c("sex", "grade", "ok"))
  # Character codes of a labelled vector.
  d <- data.frame(
    g = labelled::labelled(
      c("M", "F", "M"),
      labels = c(Male = "M", Female = "F")
    )
  )
  cb <- code_book(d)
  expect_identical(cb$values$code, c("F", "M"))
  expect_identical(cb$values$label, c("Female", "Male"))
})

test_that("values caps the categories listed per variable", {
  cb <- code_book(cb_data(), values = 2)
  # The first two categories of each variable stay, in their order, with
  # their percentages of the whole variable; the NA rows stay too.
  sex <- cb$values[cb$values$variable == "sex", ]
  expect_identical(sex$code, c("F", "M", "NA"))
  full <- code_book(cb_data())$values
  expect_equal(sex$pct_valid[1:2], full$pct_valid[full$variable == "sex"][1:2])
  expect_identical(cb$variables$n_distinct[cb$variables$name == "grade"], 3L)
  expect_identical(cb$variables$n_categories[cb$variables$name == "grade"], 3L)
  expect_true(is.na(cb$variables$n_categories[cb$variables$name == "score"]))
  cb <- code_book(cb_data(), values = 0)
  expect_true(all(cb$values$code == "NA" | cb$values$declared_missing))
  expect_named(cb$values, names(code_book(cb_data())$values))
  expect_identical(nrow(code_book(cb_data(), values = Inf)$values), 11L)

  # Past the cap, a variable that declares missing codes keeps the rows of
  # its declared and system missing values, as a numeric variable does.
  skip_if_not_installed("haven")
  q <- haven::labelled_spss(
    c(1, 2, 8, NA),
    labels = c(A = 1, B = 2, DK = 8),
    na_values = 8
  )
  cb <- code_book(
    data.frame(q = q, f = factor(c("a", "b", "a", NA))),
    values = 1
  )
  # One category each, then the declared and system missing values; the
  # valid percentage of the category listed is still of all valid values.
  expect_identical(cb$values$variable, c("q", "q", "q", "f", "f"))
  expect_identical(cb$values$code, c("1", "8", "NA", "a", "NA"))
  expect_identical(
    cb$values$declared_missing,
    c(FALSE, TRUE, FALSE, FALSE, FALSE)
  )
  expect_identical(cb$values$n, c(1L, 1L, 1L, 2L, 1L))
  expect_equal(cb$values$pct_valid, c(50, NA, NA, 200 / 3, NA))
  expect_identical(cb$variables$n_categories, c(2L, 2L))
})

test_that("labels that only name declared missing codes leave the stored type", {
  skip_on_cran()
  skip_if_not_installed("haven")
  inc <- c(1500, 2300, 2300, 4100)
  d <- data.frame(
    inc = haven::labelled_spss(
      c(inc, 99998, 99999),
      labels = c(Refused = 99999, "Don't know" = 99998),
      na_values = c(99998, 99999)
    ),
    txt = haven::labelled_spss(
      c("a", "b", "Z", "a", NA, "b"),
      labels = c(Refused = "Z"),
      na_values = "Z"
    ),
    bare = haven::labelled(c(1.5, 2.5, 2.5, 4, 5, 6))
  )
  cb <- code_book(d)
  expect_identical(cb$variables$type, c("numeric", "text", "numeric"))
  # The summaries of the valid values alone.
  stats <- c("min", "max", "mean", "sd", "median")
  plain <- code_book(data.frame(inc = inc))$variables
  expect_equal(cb$variables[1, stats], plain[stats], ignore_attr = TRUE)
  expect_identical(cb$values$variable, c("inc", "inc", "txt", "txt"))
  expect_identical(cb$values$code, c("99998", "99999", "Z", "NA"))
  expect_identical(cb$values$declared_missing, c(TRUE, TRUE, TRUE, FALSE))
  # Without the declaration, the labels are categories again; a labelled
  # vector without labels stays numeric.
  expect_identical(
    code_book(d, user_na = FALSE)$variables$type,
    c("categorical (labelled codes)", "categorical (labelled codes)", "numeric")
  )
  empty <- haven::labelled(
    c("a", "b"),
    labels = stats::setNames(character(), character())
  )
  expect_identical(
    code_book(data.frame(empty = empty), user_na = FALSE)$variables$type,
    "text"
  )
})

test_that("factor_levels = 'all' lists a declared code that nobody gave", {
  skip_if_not_installed("haven")
  d <- data.frame(
    y = haven::labelled_spss(
      c(1, 2, 1, NA),
      labels = c(Agree = 1, Disagree = 2, Refused = 9),
      na_values = 9
    )
  )
  cb <- code_book(d)
  expect_identical(cb$values$code, c("1", "2", "9", "NA"))
  expect_identical(cb$values$n, c(2L, 1L, 0L, 1L))
  expect_identical(cb$values$declared_missing, c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(cb$values$label[[3]], "Refused")
  expect_identical(cb$header$declared_missing$code, "9")
  expect_identical(cb$header$declared_missing$n_variables, 1L)
  observed <- code_book(d, factor_levels = "observed")
  expect_identical(observed$values$code, c("1", "2", "NA"))
  expect_identical(nrow(observed$header$declared_missing), 0L)

  # A code of `na_values` with no label is listed too: the band of the
  # PDF says "8, 9", and so does the table.
  z <- haven::labelled_spss(
    c(1, 2, 8, NA),
    labels = c(A = 1, B = 2, DK = 8),
    na_values = c(8, 9)
  )
  cb <- code_book(data.frame(z = z))
  expect_identical(cb$variables$declared_codes, "8, 9")
  expect_identical(cb$values$code, c("1", "2", "8", "9", "NA"))
  expect_identical(cb$values$n, c(1L, 1L, 1L, 0L, 1L))
  expect_identical(cb$values$label[[4]], NA_character_)
  expect_identical(
    code_book(data.frame(z = z), factor_levels = "observed")$values$code,
    c("1", "2", "8", "NA")
  )
})

test_that("an NA level is system missing, as in freq()", {
  skip_on_cran()
  f <- addNA(factor(c("a", NA, "a")))
  cb <- code_book(data.frame(f = f))
  expect_identical(cb$values$code, c("a", "NA"))
  expect_identical(cb$values$n, c(2L, 1L))
  expect_equal(cb$values$pct_valid, c(100, NA))
  expect_freq_rows(cb$values, f)
  expect_identical(cb$variables$n_valid, 2L)
  expect_identical(cb$variables$n_missing, 1L)
  expect_identical(cb$variables$n_distinct, 1L)
  o <- addNA(factor(c("lo", NA), levels = c("lo", "hi"), ordered = TRUE))
  cb <- code_book(data.frame(o = o))
  expect_identical(cb$variables$type, "categorical (ordinal)")
  expect_identical(cb$values$code, c("lo", "hi", "NA"))
})

test_that("a level spelled NA is quoted, apart from the missing values", {
  d <- data.frame(g = factor(c("NA", "b", NA), levels = c("NA", "b")))
  expect_identical(code_book(d)$values$code, c("\"NA\"", "b", "NA"))
})

test_that("declared codes are written in full", {
  skip_if_not_installed("haven")
  z <- haven::labelled_spss(
    c(1, 2, 1e5, 1e6, 1e5),
    labels = c(A = 1, B = 2),
    na_values = c(1e5, 1e6)
  )
  cb <- code_book(data.frame(z = z))
  expect_identical(cb$values$code, c("1", "2", "100000", "1000000"))
  expect_identical(cb$header$declared_missing$code, c("100000", "1000000"))
})

test_that("a logical lists FALSE and TRUE under factor_levels = 'all'", {
  d <- data.frame(b = c(TRUE, TRUE, NA))
  cb <- code_book(d)
  expect_identical(cb$values$code, c("FALSE", "TRUE", "NA"))
  expect_identical(cb$values$n, c(0L, 2L, 1L))
  expect_identical(
    code_book(d, factor_levels = "observed")$values$code,
    c("TRUE", "NA")
  )
})

test_that("the type vocabulary is read off the R class, in English and French", {
  d <- data.frame(
    f = factor("a"),
    o = factor("a", ordered = TRUE),
    l = labelled::labelled(1, labels = c(A = 1)),
    i = 1L,
    n = 1.5,
    b = TRUE,
    s = "a",
    d = as.Date("2024-01-01"),
    t = as.POSIXct("2024-01-01 10:00:00", tz = "UTC"),
    h = as.difftime(1, units = "hours")
  )
  en <- c(
    "categorical (nominal)",
    "categorical (ordinal)",
    "categorical (labelled codes)",
    "numeric",
    "numeric",
    "logical",
    "text",
    "date",
    "date-time",
    "difftime"
  )
  expect_identical(code_book(d)$variables$type, en)
  withr::local_options(spicy.language = "fr")
  fr <- c(
    "catégorielle (nominale)",
    "catégorielle (ordinale)",
    "catégorielle (codes étiquetés)",
    "numérique",
    "numérique",
    "logique",
    "texte",
    "date",
    "date-heure",
    "difftime"
  )
  cb <- code_book(d)
  expect_identical(cb$variables$type, fr)
  expect_identical(attr(cb, "language"), "fr")
})

test_that("an hms column is a time, with its earliest and latest values", {
  skip_if_not_installed("hms")
  d <- data.frame(
    t = hms::as_hms(c("09:15:00", NA, "08:30:00")),
    e = hms::hms(c(NA_real_, NA, NA))
  )
  cb <- code_book(d)
  expect_identical(cb$variables$type, c("time", "time"))
  expect_identical(cb$variables$class, rep("hms, difftime", 2L))
  expect_identical(cb$variables$earliest, c("08:30:00", NA))
  expect_identical(cb$variables$latest, c("09:15:00", NA))
  expect_true(all(is.na(cb$variables$min)))
  # No category rows, as for a date.
  expect_identical(nrow(cb$values), 0L)
  withr::local_options(spicy.language = "fr")
  expect_identical(code_book(d)$variables$type, c("heure", "heure"))
})

test_that("the markup of a note is kept in the object and dropped elsewhere", {
  notes <- c("See *this* and **that** in `q`.", "- 5 * 3 * 2 stays")
  cb <- code_book(data.frame(q = 1), notes = notes)
  expect_identical(cb$header$notes, notes)
  info <- code_book_info(cb$header)
  expect_identical(
    info$value[info$key == "note"],
    c(
      spicy_str("note_codebook_unweighted"),
      "See this and that in q.",
      "- 5 * 3 * 2 stays"
    )
  )
  out <- paste(capture.output(print(cb)), collapse = " ")
  expect_match(out, "See this and that in q.", fixed = TRUE)
  expect_false(grepl("*this*", out, fixed = TRUE))
})

test_that("a data frame whose `[` keeps a column keeps only the selected ones", {
  # The `[` of an sf object keeps its geometry column whatever the
  # selection, which listed it unasked and made code_book() fail on a
  # subset without columns. A class of the test with the same `[`.
  s <- cb_sticky()
  expect_identical(code_book(s, a)$variables$name, "a")
  cb <- code_book(s)
  expect_identical(cb$variables$name, c("a", "geometry"))
  expect_identical(cb$variables$type, c("numeric", "list"))
})

test_that("numeric summaries, and range = FALSE", {
  d <- cb_data()
  v <- code_book(d)$variables
  s <- v[v$name == "score", ]
  x <- d$score[!is.na(d$score)]
  expect_equal(
    unlist(s[c("min", "max", "mean", "sd", "median")], use.names = FALSE),
    c(min(x), max(x), mean(x), stats::sd(x), stats::median(x))
  )
  expect_true(all(is.na(v$mean[v$name %in% c("sex", "comment", "day")])))
  narrow <- code_book(d, range = FALSE)$variables
  expect_false(any(c("min", "max", "earliest", "latest") %in% names(narrow)))
  expect_true(all(c("mean", "sd", "median") %in% names(narrow)))
  allna <- code_book(data.frame(x = c(NA_real_, NA_real_)))
  expect_true(is.na(allna$variables$mean))
  expect_identical(nrow(allna$values), 0L)
})

test_that("dates are ISO text, date-times in their zone or in UTC", {
  instant <- 1717236000 # 2024-06-01 10:00:00 UTC
  d <- data.frame(day = as.Date(c("2024-06-01", NA, "2023-12-31")))
  d$tokyo <- .POSIXct(instant + c(0, 3600, NA), tz = "Asia/Tokyo")
  d$bare <- structure(instant + c(0, 60, 120), class = c("POSIXct", "POSIXt"))
  d$local <- .POSIXct(instant + c(0, 60, 120), tz = "")
  d$none <- as.Date(c(NA, NA, NA))
  v <- code_book(d)$variables
  expect_identical(
    v$earliest[1:4],
    c(
      "2023-12-31",
      "2024-06-01 19:00:00 Asia/Tokyo",
      "2024-06-01 10:00:00 UTC",
      "2024-06-01 10:00:00 UTC"
    )
  )
  expect_identical(
    v$latest[1:4],
    c(
      "2024-06-01",
      "2024-06-01 20:00:00 Asia/Tokyo",
      "2024-06-01 10:02:00 UTC",
      "2024-06-01 10:02:00 UTC"
    )
  )
  expect_true(is.na(v$earliest[[5]]))

  # A POSIXlt column is a date-time too, in its own zone.
  lt <- data.frame(id = 1:3)
  lt$t <- as.POSIXlt(.POSIXct(instant + c(0, NA, 120), tz = "Asia/Tokyo"))
  v <- code_book(lt)$variables
  expect_identical(v$type[[2]], "date-time")
  expect_identical(v$class[[2]], "POSIXlt, POSIXt")
  expect_identical(
    c(v$earliest[[2]], v$latest[[2]]),
    c("2024-06-01 19:00:00 Asia/Tokyo", "2024-06-01 19:02:00 Asia/Tokyo")
  )
  expect_identical(c(v$n_valid[[2]], v$n_missing[[2]]), c(2L, 1L))
})

test_that("source maps current names to their codes in the source file", {
  cb <- code_book(cb_data(), sex, score, source = c(score = "Q3", sex = "Q1"))
  expect_identical(cb$variables$source, c("Q1", "Q3"))
  expect_identical(code_book(cb_data(), sex)$variables$source, NA_character_)
  expect_error(
    code_book(cb_data(), source = c("Q1", "Q3")),
    class = "spicy_invalid_input"
  )
  expect_error(
    code_book(cb_data(), source = c(sex = "Q1", sex = "Q2")),
    class = "spicy_invalid_input"
  )
  expect_error(
    code_book(cb_data(), sex, source = c(score = "Q3")),
    class = "spicy_invalid_input"
  )
  # A code must say something.
  for (blank in c("", "  ")) {
    expect_error(
      code_book(cb_data(), sex, score, source = c(score = "Q3", sex = blank)),
      class = "spicy_invalid_input"
    )
  }
})

test_that("authors take the three shapes of lssdoc's argument", {
  none <- code_book(cb_data(), sex)$header$authors
  expect_named(none, c("name", "affiliation", "orcid"))
  expect_identical(nrow(none), 0L)
  expect_type(none$name, "character")

  a <- code_book_authors(c("Jane Doe" = "HESAV", "Bob"))
  expect_identical(a$name, c("Jane Doe", "Bob"))
  expect_identical(a$affiliation, c("HESAV", ""))
  expect_identical(a$orcid, c("", ""))

  a <- code_book_authors(list(
    list(
      name = "Jane Doe",
      affiliation = "HESAV",
      orcid = "0000-0002-1825-0097"
    ),
    list(name = "Bob")
  ))
  expect_identical(a$affiliation, c("HESAV", ""))
  expect_identical(a$orcid, c("0000-0002-1825-0097", ""))
  expect_identical(code_book_authors(list(j = list(name = "J")))$name, "J")
  # A blank field is an empty one; a padded one is trimmed.
  a <- code_book_authors(list(
    list(name = " Jane ", affiliation = "  ", orcid = " 0000-0002-1825-0097 "),
    list(name = "Bob", orcid = " ")
  ))
  expect_identical(a$name, c("Jane", "Bob"))
  expect_identical(
    c(a$affiliation, a$orcid),
    c("", "", "0000-0002-1825-0097", "")
  )
  # An ORCID given as its address keeps the identifier alone.
  urls <- c(
    "https://orcid.org/0000-0002-1825-0097",
    "http://www.orcid.org/0000-0002-1825-0097",
    "https://WWW.ORCID.ORG/0000-0002-1825-0097"
  )
  a <- code_book_authors(lapply(urls, \(u) list(name = "J", orcid = u)))
  expect_identical(a$orcid, rep("0000-0002-1825-0097", 3L))

  cb <- code_book(cb_data(), sex, authors = c("Jane Doe" = "HESAV"))
  expect_identical(cb$header$authors$name, "Jane Doe")

  bad <- list(
    1,
    NA_character_,
    "",
    list("Jane"),
    list(list(affiliation = "HESAV")),
    list(list(name = "Jane", orcid = c("a", "b"))),
    list(list(name = NA))
  )
  for (b in bad) {
    expect_error(
      code_book(cb_data(), authors = b),
      class = "spicy_bad_authors"
    )
  }
  expect_error(code_book(cb_data(), authors = 1), class = "spicy_invalid_input")
})

test_that("notes and title reach the header", {
  cb <- code_book(
    cb_data(),
    sex,
    notes = c("First.", "", "Second.", "  "),
    title = NULL
  )
  expect_identical(cb$header$notes, c("First.", "Second."))
  expect_identical(cb$header$title, NA_character_)
  expect_identical(cb$header$subtitle, NA_character_)
  out <- capture.output(res <- withVisible(print(cb)))
  expect_false(res$visible)
  expect_identical(res$value, cb)
  expect_match(out[[1]], "^Generated on: [0-9]{4}-[0-9]{2}-[0-9]{2}$")
  expect_false(any(grepl("Codebook", out, fixed = TRUE)))
  expect_true("Note: Second." %in% out)
  expect_error(code_book(cb_data(), notes = 1), class = "spicy_invalid_input")
  expect_error(
    code_book(cb_data(), notes = NA_character_),
    class = "spicy_invalid_input"
  )
  expect_error(code_book(cb_data(), title = ""), class = "spicy_invalid_input")
  for (s in list(NA_character_, c("a", "b"), 1, " ")) {
    expect_error(
      code_book(cb_data(), subtitle = s),
      class = "spicy_invalid_input"
    )
  }
})

test_that("the print is pinned", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cbind(cb_data()[c("sex", "score", "day")], cb_labelled()[1:6, ])
  cb <- code_book(
    d,
    subtitle = "Wave 1",
    authors = c("Jane Doe" = "HESAV", "Bob"),
    notes = c("Fictitious data.", "- Marked note.")
  )
  cb$header$date <- as.Date("2026-10-07")
  expect_snapshot(print(cb))

  withr::local_options(spicy.language = "fr")
  cb <- code_book(d, sex, q1, authors = c("Jane Doe" = "HESAV"))
  cb$header$date <- as.Date("2026-10-07")
  expect_snapshot(print(cb))
})

test_that("the print keeps the language the codebook was built in", {
  cb <- withr::with_options(
    list(spicy.language = "fr"),
    code_book(cb_data(), sex)
  )
  out <- capture.output(print(cb))
  expect_true(any(grepl("Libellé", out, fixed = TRUE)))
  expect_true(any(grepl("Observations\u00A0: 6", out, fixed = TRUE)))
  expect_null(getOption("spicy.language"))
})

test_that("the print fits the console width by cutting long labels", {
  skip_on_cran()
  label <- "A label long enough to push the list past a narrow console"
  d <- data.frame(id = 1:3, x = c(2.5, 3, NA))
  attr(d$x, "label") <- label
  cb <- code_book(d)
  ellipsis <- spicy_str("marker_truncation_ellipsis")

  # The table closes the print: header, rule and two rows. At 60 columns
  # even a 12-character label would leave the table wider than the
  # console (names and types are never cut), so the label stays whole.
  withr::local_options(width = 60)
  tbl <- utils::tail(capture.output(print(cb)), 4L)
  expect_true(any(grepl(label, tbl, fixed = TRUE)))
  expect_false(any(grepl(ellipsis, tbl, fixed = TRUE)))
  expect_true(any(grepl("numeric", tbl, fixed = TRUE)))

  # At 70 columns the cut makes the table fit exactly.
  withr::local_options(width = 70)
  tbl <- utils::tail(capture.output(print(cb)), 4L)
  expect_identical(max(nchar(tbl)), 70L)
  expect_true(any(grepl(ellipsis, tbl, fixed = TRUE)))
  expect_identical(cb$variables$label[[2]], label)

  withr::local_options(width = 200)
  out <- capture.output(print(cb))
  expect_true(any(grepl(label, out, fixed = TRUE)))
  expect_false(any(grepl(ellipsis, out, fixed = TRUE)))
})

test_that("the print keeps a label on its row, and counts columns, not characters", {
  d <- data.frame(id = 1:3, x = c(2.5, 3, NA))
  attr(d$x, "label") <- "a\nb\tc"
  last <- utils::tail(capture.output(print(code_book(d))), 1L)
  expect_match(last, "a b c", fixed = TRUE)
  expect_match(last, "numeric", fixed = TRUE)

  # Twenty-four CJK characters take 48 columns of the console: cut to
  # fit 70 columns, the table does not exceed them.
  skip_if_not(l10n_info()[["UTF-8"]], "needs a UTF-8 locale")
  attr(d$x, "label") <- strrep("\u6f22", 24)
  withr::local_options(width = 70)
  tbl <- utils::tail(capture.output(print(code_book(d))), 4L)
  expect_lte(max(nchar(tbl, type = "width")), 70L)
  expect_true(any(grepl(
    spicy_str("marker_truncation_ellipsis"),
    tbl,
    fixed = TRUE
  )))
})

test_that("decimal_mark: argument > style > language", {
  skip_on_cran()
  expect_identical(attr(code_book(cb_data(), sex), "decimal_mark"), ".")
  withr::local_options(spicy.language = "fr")
  expect_identical(attr(code_book(cb_data(), sex), "decimal_mark"), ",")
  withr::local_options(spicy.style = "lancet")
  expect_identical(attr(code_book(cb_data(), sex), "decimal_mark"), "·")
  expect_identical(
    attr(code_book(cb_data(), sex, decimal_mark = "."), "decimal_mark"),
    "."
  )
  # The mark of a style is one the argument accepts.
  expect_identical(
    attr(code_book(cb_data(), sex, decimal_mark = "·"), "decimal_mark"),
    "·"
  )
  expect_error(
    code_book(cb_data(), decimal_mark = ".."),
    class = "spicy_invalid_input"
  )
})

test_that("removed and malformed arguments are classed errors", {
  d <- cb_data()
  for (arg in list(list(filename = "x"), list(include_na = TRUE))) {
    err <- expect_error(
      do.call(code_book, c(list(d), arg)),
      class = "spicy_invalid_input"
    )
    expect_s3_class(err, "spicy_defunct")
  }
  expect_error(code_book(1:3), class = "spicy_invalid_data")
  # The released logical `values` is now a count.
  for (v in list(TRUE, FALSE)) {
    err <- expect_error(code_book(d, values = v), class = "spicy_defunct")
    expect_s3_class(err, "spicy_invalid_input")
  }
  for (v in list(-1, 1.5, NA_real_, c(1, 2), "10")) {
    expect_error(code_book(d, values = v), class = "spicy_invalid_input")
  }
  expect_error(code_book(d, range = "yes"), class = "spicy_invalid_input")
  expect_error(code_book(d, user_na = NA), class = "spicy_invalid_input")
  expect_error(code_book(d, factor_levels = "x"), class = "spicy_invalid_input")
  expect_error(code_book(d, output = "cb.csv"), class = "spicy_invalid_input")
  expect_error(code_book(d, output = "xlsx"), class = "spicy_invalid_input")
  for (ext in c("xlsx", "pdf", "typ")) {
    expect_error(
      code_book(
        d,
        output = file.path(tempdir(), "no-such-dir", paste0("cb.", ext))
      ),
      class = "spicy_invalid_input"
    )
    # A directory is not a file, whatever its extension.
    dir <- withr::local_tempdir(fileext = paste0(".", ext))
    expect_error(code_book(d, output = dir), class = "spicy_invalid_input")
  }
  expect_error(code_book(d, output = NA), class = "spicy_invalid_input")
  expect_error(code_book(d, output = ""), class = "spicy_invalid_input")
  expect_error(code_book(d, value = 5), class = "spicy_invalid_input")
  expect_error(code_book(d, out = "cb.xlsx"), class = "spicy_invalid_input")
  expect_error(code_book(d, picked = sex), class = "spicy_invalid_input")
})

test_that("errors name code_book(), not the helpers that raise them", {
  skip_on_cran()
  d <- cb_data()
  called <- function(err) rlang::call_name(conditionCall(err))
  err <- expect_error(code_book(d, paper = "A3"), class = "spicy_invalid_input")
  expect_identical(called(err), "code_book")
  err <- expect_error(
    code_book(d, factor_levels = "x"),
    class = "spicy_invalid_input"
  )
  expect_identical(called(err), "code_book")
  # A renamed selection says so in the message, and an unknown column is
  # tidyselect's error.
  err <- expect_error(
    code_book(d, gender = sex),
    "cannot rename them in code_book().",
    fixed = TRUE
  )
  expect_identical(called(err), "code_book")
  expect_identical(called(expect_error(code_book(d, nope))), "code_book")
})

test_that("a raw or complex column is listed without a warning", {
  d <- data.frame(r = as.raw(1:3), z = complex(real = 1:3, imaginary = 1))
  expect_no_warning(cb <- code_book(d))
  expect_identical(cb$variables$type, c("raw", "complex"))
  expect_identical(cb$variables$n_valid, c(3L, 3L))
})

test_that("an empty selection gives empty tables", {
  skip_on_cran()
  expect_warning(
    cb <- code_book(cb_data(), starts_with("zzz")),
    class = "spicy_no_selection"
  )
  expect_identical(nrow(cb$variables), 0L)
  expect_identical(nrow(cb$values), 0L)
  expect_identical(cb$header$n_vars, 0L)
  expect_output(print(cb), "Variables: 0")
})

test_that("all-missing factors list their levels with no valid base", {
  cb <- code_book(data.frame(f = factor(c(NA, NA), levels = c("a", "b"))))
  expect_identical(cb$values$code, c("a", "b", "NA"))
  expect_true(all(is.na(cb$values$pct_valid)))
  expect_equal(cb$values$pct_total, c(0, 0, 100))
})

test_that("writing an Excel file needs openxlsx2", {
  local_mocked_bindings(spicy_pkg_available = function(pkg) FALSE)
  expect_error(
    code_book(cb_data(), output = "cb.xlsx"),
    class = "spicy_missing_pkg"
  )
})

test_that("the Excel codebook reads back", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  skip_if_not_installed("haven")
  path <- withr::local_tempfile(fileext = ".xlsx")
  authors <- list(
    list(
      name = "Jane Doe",
      affiliation = "HESAV",
      orcid = "0000-0002-1825-0097"
    ),
    list(name = "Bob")
  )
  # One declared code (8 in q2), so that its row and the notes come after
  # the two counts.
  d <- cbind(cb_data(), cb_labelled()[1:6, "q2", drop = FALSE])
  expect_silent(
    cb <- code_book(
      d,
      subtitle = "Wave 1",
      authors = authors,
      notes = c("Fictitious.", "- Second note."),
      output = path
    )
  )
  wb <- openxlsx2::wb_load(path)
  expect_identical(
    unname(openxlsx2::wb_get_sheet_names(wb)),
    c("codebook", "variables", "values")
  )

  info <- openxlsx2::read_xlsx(path, sheet = 1)
  expect_named(info, c("Field", "Value"))
  expect_identical(
    info$Field,
    c(
      "Title",
      "Subtitle",
      "Author",
      "Author",
      "Generated on",
      "Observations",
      "Variables",
      "Declared missing value",
      "Note",
      "Note",
      "Note",
      "Generated with"
    )
  )
  expect_identical(
    info$Value[2:4],
    c("Wave 1", "Jane Doe – HESAV – ORCID 0000-0002-1825-0097", "Bob")
  )
  # The caution on the counts, then the notes as typed, list marker included.
  expect_identical(
    info$Value[8:11],
    c(
      "8 = DK (1 variable)",
      spicy_str("note_codebook_unweighted"),
      "Fictitious.",
      "- Second note."
    )
  )
  expect_match(info$Value[[12]], "^spicy ")
  # Rows 7 and 8 of the sheet (the header is row 1) hold the two counts,
  # as numbers: written a row off, a text cell would turn the column to
  # character.
  counts <- openxlsx2::read_xlsx(
    path,
    sheet = 1,
    dims = "B7:B8",
    col_names = FALSE
  )
  expect_identical(counts[[1]], c(6, 8))

  vars <- openxlsx2::read_xlsx(path, sheet = 2)
  expect_identical(
    names(vars)[1:5],
    c("Pos.", "Variable", "Label", "Group", "Type")
  )
  expect_identical(vars[["Declared missing codes"]], c(rep(NA, 7), "8"))
  expect_equal(vars$Valid, cb$variables$n_valid)
  expect_equal(vars$Mean, cb$variables$mean)
  expect_identical(vars[["Earliest date"]][[7]], "2024-05-01")

  vals <- openxlsx2::read_xlsx(path, sheet = 3)
  expect_identical(names(vals)[1:2], c("Pos.", "Variable"))
  expect_equal(vals[["Pos."]], cb$values$position)
  expect_equal(vals$n, cb$values$n)
  expect_equal(vals[["Valid %"]], cb$values$pct_valid)
  # The first three columns of `variables` stay in view, and every sheet
  # prints in landscape with its header row on every page.
  con <- unz(path, "xl/worksheets/sheet2.xml")
  pane <- paste(readLines(con, warn = FALSE), collapse = "")
  close(con)
  expect_match(pane, "xSplit=\"3\"")
  expect_match(pane, "ySplit=\"1\"")
  for (i in 1:3) {
    expect_match(wb$worksheets[[i]]$pageSetup, "orientation=\"landscape\"")
  }
  # The mean, SD and median of each variable carry a number format at the
  # precision of the PDF, next to the "0.0" of the percentages.
  con <- unz(path, "xl/styles.xml")
  styles <- paste(readLines(con, warn = FALSE), collapse = "")
  close(con)
  formats <- regmatches(styles, gregexpr("formatCode=\"0\\.0+\"", styles))[[1]]
  expect_gte(length(unique(formats)), 2L)
  expect_identical(
    xl_decimals(c(NA, 0, 14.7, 0.0034, 1234)),
    c(2L, 2L, 1L, 5L, 0L)
  )
  expect_type(vals[["Declared missing"]], "logical")
  # A missing value leaves its cell empty, never an empty text.
  for (i in 2:3) {
    expect_false(any(wb$worksheets[[i]]$sheet_data$cc$is == "<is><t/></is>"))
  }

  props <- wb$get_properties()
  # The title of the PDF: the word, the title (here the word itself) and
  # the subtitle.
  expect_identical(unname(props[["title"]]), "Codebook – Wave 1")
  expect_identical(unname(props[["creator"]]), "Jane Doe; Bob")
})

test_that("the Excel file leaves non-finite statistics empty, and means as they are", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  d <- data.frame(
    x = c(1, Inf, -Inf, NaN, 2),
    small = c(0.001, 0.002, 0.0025, 0.003, NA),
    f = factor(c("a", "b", "a", "a", "b"))
  )
  code_book(d, output = path)
  vars <- openxlsx2::read_xlsx(path, sheet = 2)
  # Min, max, mean and sd of x are -Inf, Inf, NaN and NaN: empty cells,
  # not error cells, in columns that stay numeric.
  expect_true(all(is.na(unlist(vars[1, c("Min", "Max", "Mean", "SD")]))))
  expect_type(vars$Mean, "double")
  expect_equal(vars$Median[[1]], 1.5)
  wb <- openxlsx2::wb_load(path)
  # No error cell ("#N/A") on any sheet.
  for (i in 1:3) {
    expect_false(any(wb$worksheets[[i]]$sheet_data$cc$c_t == "e"))
  }
  # Only the percentages carry a number format: one of "0.00" would show
  # the mean of `small`, 0.0021, as 0.00.
  fmts <- wb$styles_mgr$styles$numFmts
  expect_true(any(grepl("formatCode=\"0.0\"", fmts, fixed = TRUE)))
  expect_false(any(grepl("formatCode=\"0.00\"", fmts, fixed = TRUE)))
})

test_that("without an SD, the Excel file shows the decimals of the PDF", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  d <- data.frame(
    constant = rep(1.5, 4),
    whole = rep(5, 4),
    single = c(2.25, NA, NA, NA)
  )
  typ <- withr::local_tempfile(fileext = ".typ")
  path <- withr::local_tempfile(fileext = ".xlsx")
  code_book(d, output = typ)
  code_book(d, output = path)
  # The PDF writes a constant at the decimals of its min and max.
  src <- readLines(typ, encoding = "UTF-8")
  expect_true(any(grepl(
    'mean: "1.5", sd: "0.0", median: "1.5"',
    src,
    fixed = TRUE
  )))
  expect_true(any(grepl('mean: "5", sd: "0", median: "5"', src, fixed = TRUE)))
  expect_true(any(grepl('mean: "2.25", median: "2.25"', src, fixed = TRUE)))
  # So does the workbook, through the number formats of these cells.
  wb <- openxlsx2::wb_load(path)
  cc <- wb$worksheets[[2]]$sheet_data$cc
  fmt <- function(ref) {
    xf <- wb$styles_mgr$styles$cellXfs[[as.integer(cc$c_s[cc$r == ref]) + 1L]]
    id <- sub('.*numFmtId="([0-9]+)".*', "\\1", xf)
    hit <- grep(
      paste0('numFmtId="', id, '"'),
      wb$styles_mgr$styles$numFmts,
      value = TRUE
    )
    sub('.*formatCode="([^"]*)".*', "\\1", hit)
  }
  head <- gsub("<[^>]+>", "", cc$is[cc$row_r == "1"])
  col <- cc$c_r[cc$row_r == "1"][match(c("Mean", "SD", "Median"), head)]
  expect_identical(
    vapply(paste0(col, 2L), fmt, ""),
    rep("0.0", 3L),
    ignore_attr = TRUE
  )
  expect_identical(
    vapply(paste0(col, 3L), fmt, ""),
    rep("0", 3L),
    ignore_attr = TRUE
  )
  expect_identical(fmt(paste0(col[[1L]], 4L)), "0.00")
})

test_that("the Excel file holds a value half way between two displays as the PDF shows it", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  # 1/16 = 6.25 % at one decimal, a mean of 2.675 at two: the PDF prints
  # 6.2 and 2.67, Excel would round the full values to 6.3 and 2.68.
  d <- data.frame(
    f = factor(c("a", rep("b", 15L))),
    x = rep(c(1.175, 4.175), 8L)
  )
  code_book(d, output = path)
  values <- openxlsx2::read_xlsx(path, sheet = 3)
  expect_identical(values[values$Value == "a", "%"][[1L]], 6.2)
  vars <- openxlsx2::read_xlsx(path, sheet = 2)
  expect_identical(vars$Mean[vars$Variable == "x"], 2.67)
  expect_equal(vars$SD[vars$Variable == "x"], sd(d$x))
})

test_that("the Excel header takes the PDF colors, and the font when given", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  colors <- c(band = "#112233", primary = "#FFEEDD")
  code_book(cb_data(), colors = colors, output = path)
  wb <- openxlsx2::wb_load(path)
  # The style cell A1 of `variables` carries: a light text on a dark band.
  styles <- wb$styles_mgr$styles
  a1 <- as.integer(openxlsx2::wb_get_cell_style(wb, 2, "A1"))
  xf <- openxlsx2::xml_attr(styles$cellXfs[[a1 + 1]], "xf")[[1]]
  fill <- styles$fills[[as.integer(xf[["fillId"]]) + 1]]
  font <- styles$fonts[[as.integer(xf[["fontId"]]) + 1]]
  expect_match(fill, "<fgColor rgb=\"FF112233\"/>", fixed = TRUE)
  expect_match(font, "<color rgb=\"FFFFEEDD\"/>", fixed = TRUE)
  default <- openxlsx2::wb_get_base_font(openxlsx2::wb_workbook())
  expect_identical(openxlsx2::wb_get_base_font(wb)$name, default$name)

  code_book(cb_data(), font = "Arial", output = path)
  wb <- openxlsx2::wb_load(path)
  expect_identical(openxlsx2::wb_get_base_font(wb)$name$val, "Arial")
  fonts <- wb$styles_mgr$styles$fonts
  expect_true(any(grepl("<b val=\"1\"/>", fonts) & grepl("Arial", fonts)))
})

test_that("the Excel codebook follows the language, with or without a title", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  withr::with_options(
    list(spicy.language = "fr"),
    code_book(data.frame(txt = c("a", "b")), title = NULL, output = path)
  )
  wb <- openxlsx2::wb_load(path)
  expect_identical(
    unname(openxlsx2::wb_get_sheet_names(wb)),
    c("codebook", "variables", "valeurs")
  )
  # No authors: no creator either, rather than the login of the session.
  props <- wb$get_properties()
  expect_identical(unname(props[c("creator", "modifier")]), c("", ""))
  info <- openxlsx2::read_xlsx(path, sheet = 1)
  expect_named(info, c("Champ", "Valeur"))
  expect_identical(info$Champ[[1]], "Généré le")
  expect_identical(info$Valeur[[1]], format(Sys.Date()))
  # Without a title, the workbook still has the one of the PDF.
  expect_identical(unname(props[["title"]]), "Codebook")
  vals <- openxlsx2::read_xlsx(path, sheet = 3)
  expect_identical(nrow(vals), 0L)
})

test_that("unweighted_note shows, drops or replaces the sentence everywhere", {
  skip_on_cran()
  notes <- function(cb) {
    info <- code_book_info(cb$header)
    info$value[info$key == "note"]
  }
  d <- data.frame(q = 1:3)
  default <- spicy_str("note_codebook_unweighted")
  cb <- code_book(d, notes = "Wave 1.")
  expect_identical(cb$header$unweighted_note, default)
  expect_identical(notes(cb), c(default, "Wave 1."))

  # FALSE: no sentence in the console, the Excel file, or the PDF.
  off <- code_book(d, notes = "Wave 1.", unweighted_note = FALSE)
  expect_identical(off$header$unweighted_note, NA_character_)
  expect_identical(notes(off), "Wave 1.")
  expect_false(any(grepl(default, capture.output(print(off)), fixed = TRUE)))
  expect_true(is.na(code_book_typst_data(off)$strings$unweighted))
  typ <- withr::local_tempfile(fileext = ".typ")
  code_book(d, unweighted_note = FALSE, output = typ)
  src <- readLines(typ, encoding = "UTF-8")
  expect_true(any(src == "  unweighted: none,"))
  expect_true(any(grepl("if s.unweighted != none {", src, fixed = TRUE)))
  # Without notes either, the console has no Note line at all.
  expect_false(any(grepl(
    "^Note:",
    capture.output(print(code_book(
      d,
      unweighted_note = FALSE
    )))
  )))

  # A string replaces it, with the markup of the notes: kept for the PDF,
  # dropped in the console and the Excel file.
  own <- "Register data: **all** residents, no sampling."
  mine <- code_book(d, unweighted_note = own)
  expect_identical(mine$header$unweighted_note, own)
  expect_identical(
    notes(mine),
    "Register data: all residents, no sampling."
  )
  expect_identical(code_book_typst_data(mine)$strings$unweighted, own)

  # A codebook built before the argument existed keeps the sentence.
  old <- cb
  old$header$unweighted_note <- NULL
  expect_identical(notes(old), c(default, "Wave 1."))
  expect_identical(code_book_typst_data(old)$strings$unweighted, default)

  for (bad in list(NA, NA_character_, "", "  ", c("a", "b"), 1, list("a"))) {
    expect_error(
      code_book(d, unweighted_note = bad),
      "`unweighted_note` must be TRUE, FALSE",
      class = "spicy_invalid_input"
    )
  }
})

test_that("unweighted_note reaches the Excel file", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  code_book(data.frame(q = 1:3), unweighted_note = FALSE, output = path)
  info <- openxlsx2::read_xlsx(path, sheet = 1)
  expect_false("Note" %in% info$Field)
  code_book(data.frame(q = 1:3), unweighted_note = "*Own* text.", output = path)
  info <- openxlsx2::read_xlsx(path, sheet = 1)
  expect_identical(info$Value[info$Field == "Note"], "Own text.")
})

test_that("the codebook says the date it was generated on", {
  skip_on_cran()
  cb <- code_book(data.frame(q = 1:3))
  cb$header$date <- as.Date("2026-10-01")
  info <- code_book_info(cb$header)
  expect_identical(info$field[info$key == "date"], "Generated on")
  expect_identical(info$value[info$key == "date"], "2026-10-01")
  expect_true("Generated on: 2026-10-01" %in% capture.output(print(cb)))
  withr::local_options(spicy.language = "fr")
  fr <- code_book(data.frame(q = 1:3))
  fr$header$date <- as.Date("2026-10-01")
  expect_true(
    "Généré le\u00A0: 2026-10-01" %in% capture.output(print(fr))
  )
})

# Three data files in a directory of the test: three bytes "abc", 1234567
# bytes, and ten bytes of an unknown format.
cb_files <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  paths <- file.path(dir, c("abc.csv", "survey.sav", "notes.bin"))
  writeBin(charToRaw("abc"), paths[[1]])
  writeBin(as.raw(rep(1L, 1234567L)), paths[[2]])
  writeBin(as.raw(1:10), paths[[3]])
  paths
}

test_that("data_files names each file, its format and its size", {
  skip_on_cran()
  paths <- cb_files()
  cb <- code_book(data.frame(q = 1:3), data_files = paths)
  f <- cb$header$data_files
  expect_s3_class(f, "tbl_df")
  expect_identical(f$name, c("abc.csv", "survey.sav", "notes.bin"))
  expect_identical(f$format, c("CSV", "SPSS", NA))
  expect_identical(f$size, c(3, 1234567, 10))
  expect_true(all(is.na(f$checksum)) && all(is.na(f$algorithm)))
  # The directory never shows.
  out <- capture.output(print(cb))
  expect_false(any(grepl(dirname(paths[[1]]), out, fixed = TRUE)))
  rows <- c(
    "Data file: abc.csv (CSV, 3\u00A0B)",
    "Data file: survey.sav (SPSS, 1.2\u00A0MB)",
    "Data file: notes.bin (10\u00A0B)"
  )
  expect_identical(out[6:8], rows)
  expect_identical(out[[5]], "Variables: 1")

  # In French, the units and the decimal mark of the language.
  withr::local_options(spicy.language = "fr")
  fr <- code_book(data.frame(q = 1:3), data_files = paths[[2]])
  expect_true(
    "Fichier de données\u00A0: survey.sav (SPSS, 1,2\u00A0Mo)" %in%
      capture.output(print(fr))
  )
  # Without data_files, an empty table and no row.
  none <- code_book(data.frame(q = 1:3))$header$data_files
  expect_identical(nrow(none), 0L)
  expect_named(none, c("name", "format", "size", "algorithm", "checksum"))
})

test_that("a file size goes by 1000 bytes, with one decimal past the byte", {
  skip_on_cran()
  size <- function(x, mark = ".") code_book_file_size(x, mark)
  expect_identical(size(0), "0\u00A0B")
  expect_identical(size(999), "999\u00A0B")
  expect_identical(size(1000), "1.0\u00A0kB")
  expect_identical(size(999949), "999.9\u00A0kB")
  # Rounded to 1000.0 kB, it is 1.0 MB.
  expect_identical(size(999950), "1.0\u00A0MB")
  expect_identical(size(2.5e9, ","), "2,5\u00A0GB")
  expect_identical(size(2e15), "2000.0\u00A0TB")
  withr::local_options(spicy.language = "fr")
  expect_identical(size(1234567, ","), "1,2\u00A0Mo")
  expect_identical(size(12), "12\u00A0o")
})

test_that("the format of a data file is read off its extension", {
  skip_on_cran()
  expect_identical(
    code_book_file_format(c(
      "a.RDS",
      "b.rda",
      "c.RData",
      "d.csv",
      "e.CSV.GZ",
      "f.tsv",
      "g.sav",
      "h.zsav",
      "i.por",
      "j.dta",
      "k.sas7bdat",
      "l.xpt",
      "m.xlsx",
      "n.xls",
      "o.ods",
      "p.parquet",
      "q.feather"
    )),
    c(
      rep("R", 3),
      rep("CSV", 2),
      "TSV",
      rep("SPSS", 3),
      "Stata",
      rep("SAS", 2),
      rep("Excel", 2),
      "ODS",
      "Parquet",
      "Feather"
    )
  )
  # Unknown, or none: the name alone.
  expect_identical(
    code_book_file_format(c("a.tar.gz", "b.txt", "README")),
    rep(NA_character_, 3)
  )
})

test_that("data_files must name files that exist, under distinct names", {
  skip_on_cran()
  paths <- cb_files()
  d <- data.frame(q = 1:3)
  err <- expect_error(
    code_book(
      d,
      data_files = c(paths[[1]], file.path(dirname(paths[[1]]), "x.csv"))
    ),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "x.csv", fixed = TRUE)
  expect_match(conditionMessage(err), "write them before the codebook")
  # A directory is not a file.
  expect_error(
    code_book(d, data_files = dirname(paths[[1]])),
    "No such file",
    class = "spicy_invalid_input"
  )
  # Two files of one name, in two directories.
  other <- file.path(withr::local_tempdir(), "abc.csv")
  file.copy(paths[[1]], other)
  expect_error(
    code_book(d, data_files = c(paths[[1]], other)),
    "Named twice: \"abc.csv\"",
    class = "spicy_invalid_input"
  )
  for (bad in list(1, character(), NA_character_, "", c(paths[[1]], NA))) {
    expect_error(
      code_book(d, data_files = bad),
      "`data_files` must be NULL or a character vector",
      class = "spicy_invalid_input"
    )
  }
})

test_that("checksum gives the SHA-256 checksum of each file", {
  skip_on_cran()
  skip_if(getRversion() < "4.5.0", "tools::sha256sum() needs R 4.5.0")
  paths <- cb_files()
  cb <- code_book(data.frame(q = 1:3), data_files = paths, checksum = TRUE)
  f <- cb$header$data_files
  expect_identical(f$algorithm, rep("SHA-256", 3))
  expect_identical(
    f$checksum[[1]],
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  )
  expect_true(all(nchar(f$checksum) == 64L))
  # Each file, then its checksum, on a row of its own.
  info <- code_book_info(cb$header)
  files <- info[info$key %in% c("data_file", "checksum"), ]
  expect_identical(nrow(files), 6L)
  expect_identical(files$key, rep(c("data_file", "checksum"), 3))
  expect_identical(files$field[[2]], "SHA-256 checksum")
  expect_identical(files$value[[2]], f$checksum[[1]])
  # The rows sit between the counts and the notes.
  expect_identical(
    info$key,
    c(
      "title",
      "date",
      "observations",
      "variables",
      rep(c("data_file", "checksum"), 3),
      "note"
    )
  )
  withr::local_options(spicy.language = "fr")
  fr <- code_book_info(
    code_book(
      data.frame(q = 1),
      data_files = paths[[1]],
      checksum = TRUE
    )$header
  )
  expect_identical(fr$field[fr$key == "checksum"], "Empreinte SHA-256")
})

test_that("before R 4.5.0, checksum falls back on MD5 and says so", {
  skip_on_cran()
  local_mocked_bindings(code_book_has_sha256 = function() FALSE)
  paths <- cb_files()
  cb <- code_book(data.frame(q = 1:3), data_files = paths[[1]], checksum = TRUE)
  f <- cb$header$data_files
  expect_identical(f$algorithm, "MD5")
  expect_identical(f$checksum, "900150983cd24fb0d6963f7d28e17f72")
  out <- capture.output(print(cb))
  expect_true("MD5 checksum: 900150983cd24fb0d6963f7d28e17f72" %in% out)
})

test_that("checksum is TRUE or FALSE, and TRUE needs data_files", {
  skip_on_cran()
  d <- data.frame(q = 1:3)
  expect_error(
    code_book(d, checksum = TRUE),
    "`checksum = TRUE` needs `data_files`",
    class = "spicy_invalid_input"
  )
  paths <- cb_files()
  for (bad in list(NA, "yes", c(TRUE, FALSE), 1)) {
    expect_error(
      code_book(d, data_files = paths, checksum = bad),
      "`checksum` must be TRUE or FALSE",
      class = "spicy_invalid_input"
    )
  }
})

test_that("the data files and their checksums reach the Excel file", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  skip_if(getRversion() < "4.5.0", "tools::sha256sum() needs R 4.5.0")
  paths <- cb_files()
  path <- withr::local_tempfile(fileext = ".xlsx")
  code_book(
    data.frame(q = 1:3),
    data_files = paths[1:2],
    checksum = TRUE,
    output = path
  )
  info <- openxlsx2::read_xlsx(path, sheet = 1)
  expect_identical(
    info$Field[5:8],
    c("Data file", "SHA-256 checksum", "Data file", "SHA-256 checksum")
  )
  expect_identical(info$Value[[5]], "abc.csv (CSV, 3\u00A0B)")
  expect_identical(
    info$Value[[6]],
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  )
  # The two counts stay numbers in their rows, above the files.
  counts <- openxlsx2::read_xlsx(
    path,
    sheet = 1,
    dims = "B4:B5",
    col_names = FALSE
  )
  expect_identical(counts[[1]], c(3, 1))
})

# Two households of two persons and one of one: `pid` repeats across
# households, `hhid` + `pid` identifies a row.
cb_households <- function() {
  data.frame(
    hhid = c(1, 1, 2, 2, 3),
    pid = c(1, 2, 1, 2, 1),
    age = c(30, 40, 25, 50, 61)
  )
}

# Whether a cell of a workbook is set in bold, read through the style chain
# the file stores: cell -> cellXfs -> fonts.
cb_xl_bold <- function(wb, sheet, cell) {
  s <- openxlsx2::wb_get_cell_style(wb, sheet, cell)
  if (!nzchar(s)) {
    return(FALSE)
  }
  styles <- wb$styles_mgr$styles
  xf <- openxlsx2::xml_attr(styles$cellXfs[[as.integer(s) + 1L]], "xf")[[1]]
  font <- styles$fonts[[as.integer(xf[["fontId"]]) + 1L]]
  grepl("<b val=\"1\"/>", font, fixed = TRUE)
}

test_that("id names the identifier in the header and the facts", {
  skip_on_cran()
  d <- cb_households()
  cb <- code_book(d, id = c(hhid, pid))
  expect_identical(cb$header$id, c("hhid", "pid"))
  info <- code_book_info(cb$header)
  # After the counts, before the files and the notes, one row: a composite
  # key reads as one key.
  expect_identical(
    info$key,
    c("title", "date", "observations", "variables", "identifier", "note")
  )
  expect_identical(info$value[info$key == "identifier"], "hhid + pid")
  out <- capture.output(print(cb))
  expect_true("Identifier: hhid + pid" %in% out)
  # One column, given as text or by a helper; and in French.
  one <- code_book(data.frame(k = 1:3, y = 4:6), id = "k")
  expect_identical(one$header$id, "k")
  expect_identical(
    code_book(data.frame(k = 1:3, y = 4:6), id = starts_with("k"))$header$id,
    "k"
  )
  expect_true("Identifier: k" %in% capture.output(print(one)))
  # Without id: no row, and an empty field.
  none <- code_book(d)
  expect_identical(none$header$id, character())
  expect_false("identifier" %in% code_book_info(none$header)$key)
  # A codebook built before the argument existed has no identifier.
  old <- none
  old$header$id <- NULL
  expect_false("identifier" %in% code_book_info(old$header)$key)
  withr::local_options(spicy.language = "fr")
  fr <- code_book(d, id = c(hhid, pid))
  expect_true("Identifiant\u00A0: hhid + pid" %in% capture.output(print(fr)))
})

test_that("id is checked on x, not on the columns the codebook describes", {
  skip_on_cran()
  d <- cb_households()
  cb <- code_book(d, age, id = c(hhid, pid))
  expect_identical(cb$variables$name, "age")
  expect_identical(cb$header$id, c("hhid", "pid"))
  expect_true("Identifier: hhid + pid" %in% capture.output(print(cb)))
  # The check reads every row of x, whichever columns are described.
  expect_error(code_book(d, age, id = pid), class = "spicy_id_duplicated")
})

test_that("the console sets the names of the identifier in bold", {
  skip_on_cran()
  withr::local_options(crayon.enabled = TRUE, cli.num_colors = 8)
  skip_if_not(crayon::has_color(), "crayon cannot be forced to color")
  out <- capture.output(print(code_book(cb_households(), id = c(hhid, pid))))
  rows <- out[grepl("│", out)][-1]
  expect_length(rows, 3L)
  expect_true(grepl(crayon::bold("hhid"), rows[[1]], fixed = TRUE))
  expect_true(grepl(crayon::bold("pid"), rows[[2]], fixed = TRUE))
  expect_false(grepl("\033[1m", rows[[3]], fixed = TRUE))
  # Without colors, the names as they are.
  withr::local_options(crayon.enabled = FALSE, cli.num_colors = 1)
  plain <- capture.output(print(
    code_book(cb_households(), hhid, id = c(hhid, pid))
  ))
  expect_true(any(grepl("hhid", plain, fixed = TRUE)))
  expect_false(any(grepl("\033[", plain, fixed = TRUE)))
})

test_that("id refuses a column that is not in x, and a selection it cannot read", {
  skip_on_cran()
  d <- cb_households()
  expect_error(
    code_book(d, id = hhidd),
    "`id` names \"hhidd\", which is not a column of `x`",
    class = "spicy_missing_column"
  )
  expect_error(
    code_book(d, id = c("hhid", "nope")),
    "\"nope\"",
    class = "spicy_missing_column"
  )
  for (bad in list(TRUE, 1.5i, list("hhid"))) {
    expect_error(code_book(d, id = !!bad), class = "spicy_invalid_input")
  }
  expect_error(
    code_book(d, id = starts_with("zz")),
    "`id` selects no column",
    class = "spicy_invalid_input"
  )
})

test_that("id refuses a missing value, and names the rows", {
  skip_on_cran()
  d <- cb_households()
  d$pid[c(2, 4)] <- NA
  err <- expect_error(
    code_book(d, id = c(hhid, pid)),
    class = "spicy_id_missing"
  )
  expect_s3_class(err, "spicy_invalid_data")
  msg <- conditionMessage(err)
  expect_match(msg, "2 rows lack one", fixed = TRUE)
  expect_match(msg, "`pid`: rows 2, 4.", fixed = TRUE)
  expect_false(grepl("`hhid`:", msg, fixed = TRUE))
  # Past five rows, the first five.
  many <- data.frame(k = c(1, rep(NA, 7)))
  msg <- conditionMessage(expect_error(
    code_book(many, id = k),
    class = "spicy_id_missing"
  ))
  expect_match(msg, "7 rows lack one", fixed = TRUE)
  expect_match(msg, "`k`: rows 2, 3, 4, 5, 6, ...", fixed = TRUE)
  one <- data.frame(k = c(1, NA))
  expect_error(code_book(one, id = k), "`k`: row 2.", fixed = TRUE)
})

test_that("id refuses a declared missing value, whatever user_na", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- data.frame(
    k = haven::labelled_spss(c(1, 2, 99, 3), na_values = 99),
    r = haven::labelled_spss(c(1, 2, 3, 900), na_range = c(900, 999))
  )
  for (user_na in c(TRUE, FALSE)) {
    expect_error(
      code_book(d, id = k, user_na = user_na),
      "`k`: row 3.",
      fixed = TRUE,
      class = "spicy_id_missing"
    )
    expect_error(
      code_book(d, id = r, user_na = user_na),
      "`r`: row 4.",
      fixed = TRUE,
      class = "spicy_id_missing"
    )
  }
  # Valid codes of a labelled vector identify rows.
  ok <- data.frame(k = haven::labelled_spss(c(1, 2, 3), labels = c(a = 1)))
  expect_identical(code_book(ok, id = k)$header$id, "k")
})

test_that("id refuses a repeated value, simple or composite", {
  skip_on_cran()
  d <- cb_households()
  err <- expect_error(code_book(d, id = pid), class = "spicy_id_duplicated")
  expect_s3_class(err, "spicy_invalid_data")
  msg <- conditionMessage(err)
  expect_match(msg, "3 rows repeat the `pid` of an earlier row", fixed = TRUE)
  expect_match(msg, "Repeated: 1; 2.", fixed = TRUE)
  # A composite key: each combination as "a = 1, b = 2".
  d$pid[[4]] <- 1
  msg <- conditionMessage(expect_error(
    code_book(d, id = c(hhid, pid)),
    class = "spicy_id_duplicated"
  ))
  expect_match(msg, "1 row repeats the `hhid` + `pid`", fixed = TRUE)
  expect_match(msg, "Repeated: hhid = 2, pid = 1.", fixed = TRUE)
  # Text in quotes, dates as dates, five values at most.
  k <- data.frame(k = rep(letters[1:7], each = 2))
  msg <- conditionMessage(expect_error(
    code_book(k, id = k),
    class = "spicy_id_duplicated"
  ))
  expect_match(
    msg,
    "Repeated: \"a\"; \"b\"; \"c\"; \"d\"; \"e\"; and 2 more.",
    fixed = TRUE
  )
  day <- data.frame(day = as.Date("2024-01-01") + c(0, 0, 1))
  expect_error(
    code_book(day, id = day),
    "Repeated: 2024-01-01.",
    fixed = TRUE,
    class = "spicy_id_duplicated"
  )
  # A factor by its levels; a key unique on its own columns passes.
  f <- data.frame(g = factor(c("x", "y", "x")), n = c(1, 1, 2))
  expect_identical(code_book(f, id = c(g, n))$header$id, c("g", "n"))
  expect_error(code_book(f, id = g), "Repeated: \"x\".", fixed = TRUE)
})

test_that("the identifier reaches the Excel file, its names in bold", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  code_book(cb_households(), id = c(hhid, pid), output = path)
  info <- openxlsx2::read_xlsx(path, sheet = 1)
  expect_identical(info$Value[info$Field == "Identifier"], "hhid + pid")
  expect_identical(which(info$Field == "Identifier"), 5L)
  wb <- openxlsx2::wb_load(path)
  # Rows 2 and 3 of `variables` hold hhid and pid, row 4 age.
  expect_true(cb_xl_bold(wb, 2, "B2"))
  expect_true(cb_xl_bold(wb, 2, "B3"))
  expect_false(cb_xl_bold(wb, 2, "B4"))
  vars <- openxlsx2::read_xlsx(path, sheet = 2)
  expect_identical(vars$Variable, c("hhid", "pid", "age"))
})

test_that("a note typed '### ' is a heading, in the console and the facts", {
  skip_on_cran()
  notes <- c("### Sampling", "Random **draw**.", "### Coding", "- Age: years.")
  cb <- code_book(data.frame(q = 1), notes = notes)
  # The object keeps the notes as typed.
  expect_identical(cb$header$notes, notes)
  info <- code_book_info(cb$header)
  n <- info[info$key %in% c("note", "note_heading"), ]
  expect_identical(
    n$key,
    c("note", "note_heading", "note", "note_heading", "note")
  )
  expect_identical(
    n$value[-1],
    c("Sampling", "Random draw.", "Coding", "- Age: years.")
  )
  expect_identical(unique(n$field), "Note")
  out <- capture.output(print(cb))
  expect_true(all(c("Note: Sampling", "Note: Coding") %in% out))
  # Two headings in a row, and a heading last, are headings.
  last <- code_book_info(
    code_book(
      data.frame(q = 1),
      notes = c("### A", "### B", "Text", "### C")
    )$header
  )
  expect_identical(
    last$key[last$key %in% c("note", "note_heading")],
    c("note", "note_heading", "note_heading", "note", "note_heading")
  )
  # The marker needs its space, and three hashes exactly.
  edge <- code_book_info(
    code_book(
      data.frame(q = 1),
      notes = c("###No", "#### Four", " ### Lead")
    )$header
  )
  expect_false("note_heading" %in% edge$key)
  expect_true(all(c("###No", "#### Four", " ### Lead") %in% edge$value))
  # The sentence on unweighted counts never is a heading.
  own <- code_book(data.frame(q = 1), unweighted_note = "### Mine")
  expect_false("note_heading" %in% code_book_info(own$header)$key)
})

test_that("a heading of the notes is bold in the console that shows colors", {
  skip_on_cran()
  withr::local_options(crayon.enabled = TRUE, cli.num_colors = 8)
  skip_if_not(crayon::has_color(), "crayon cannot be forced to color")
  out <- capture.output(print(
    code_book(data.frame(q = 1), notes = c("### Sampling", "Text."))
  ))
  expect_true(paste0("Note: ", crayon::bold("Sampling")) %in% out)
  expect_true("Note: Text." %in% out)
})

test_that("a heading without words is an error", {
  skip_on_cran()
  d <- data.frame(q = 1)
  for (bad in c("### ", "###    ")) {
    expect_error(
      code_book(d, notes = c("Text.", bad)),
      "Empty heading at element 2",
      class = "spicy_invalid_input"
    )
  }
  # "###" alone is a paragraph, as "#" or "##" are.
  expect_identical(code_book(d, notes = "###")$header$notes, "###")
})

test_that("a heading of the notes is bold in the Excel file", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  code_book(
    data.frame(q = 1),
    notes = c("### *Sampling*", "Random."),
    output = path
  )
  info <- openxlsx2::read_xlsx(path, sheet = 1)
  at <- which(info$Value == "Sampling")
  expect_length(at, 1L)
  expect_identical(info$Field[[at]], "Note")
  wb <- openxlsx2::wb_load(path)
  # Data row `at` of the sheet is row at + 1, under the header.
  expect_true(cb_xl_bold(wb, 1, paste0("B", at + 1L)))
  expect_false(cb_xl_bold(wb, 1, paste0("B", at + 2L)))
})

# Seven columns: an identifier, a health block, a work block, and age.
cb_blocks <- function() {
  data.frame(
    id = 1:4,
    bmi = c(20, 22, 25, 30),
    h_a = 1:4,
    h_b = 4:1,
    job = c(1, 2, 1, 2),
    income = c(10, 20, 30, 40),
    age = c(30, 40, 50, 60)
  )
}

test_that("groups order the variables and give each its group", {
  skip_on_cran()
  cb <- code_book(
    cb_blocks(),
    groups = list("Health" = c(h_b, bmi, starts_with("h_")), Work = job:income)
  )
  # The groups in turn, each in the order of its selection, then the
  # variables in no group, in their order; positions stay those of x.
  expect_identical(
    cb$variables$name,
    c("h_b", "bmi", "h_a", "job", "income", "id", "age")
  )
  expect_identical(cb$variables$position, c(4L, 2L, 3L, 5L, 6L, 1L, 7L))
  expect_identical(
    cb$variables$group,
    c(rep("Health", 3), "Work", "Work", NA, NA)
  )
  # The values follow the same order.
  f <- data.frame(a = factor("x"), b = factor("y"))
  fv <- code_book(f, groups = list(G = b))$values
  expect_identical(unique(fv$variable), c("b", "a"))
  # Without groups: the order of the selection, and a column of NA.
  none <- code_book(cb_blocks(), age, bmi)
  expect_identical(none$variables$name, c("age", "bmi"))
  expect_identical(none$variables$group, c(NA_character_, NA_character_))
  # A list built beforehand holds names of columns; the identifier may
  # belong to a group.
  g <- list(Keys = c("id", "age"))
  by_name <- code_book(cb_blocks(), id = id, groups = g)
  expect_identical(by_name$variables$name[1:2], c("id", "age"))
  expect_identical(by_name$variables$group[1:2], c("Keys", "Keys"))
})

test_that("the console heads each group, and the variables in no group", {
  skip_on_cran()
  out <- capture.output(print(
    code_book(
      cb_blocks(),
      bmi,
      job,
      age,
      groups = list(Health = bmi, Work = job)
    )
  ))
  at <- match(c("Health", "Work", "Other variables"), out)
  expect_false(anyNA(at))
  expect_true(all(diff(at) == 2L))
  expect_match(out[[at[[1]] + 1L]], "bmi", fixed = TRUE)
  expect_match(out[[at[[3]] + 1L]], "age", fixed = TRUE)
  # Every variable in a group: no heading for the others.
  all_in <- capture.output(print(
    code_book(cb_blocks(), bmi, groups = list(Health = bmi))
  ))
  expect_false("Other variables" %in% all_in)
  # Without groups, no heading at all.
  plain <- capture.output(print(code_book(cb_blocks(), bmi, age)))
  expect_false("Other variables" %in% plain)
  withr::local_options(spicy.language = "fr")
  fr <- capture.output(print(
    code_book(cb_blocks(), bmi, age, groups = list("Santé" = bmi))
  ))
  expect_true(all(c("Santé", "Autres variables") %in% fr))
})

test_that("the console sets the headings of the groups in bold", {
  skip_on_cran()
  withr::local_options(crayon.enabled = TRUE, cli.num_colors = 8)
  skip_if_not(crayon::has_color(), "crayon cannot be forced to color")
  out <- capture.output(print(
    code_book(cb_blocks(), bmi, age, groups = list(Health = bmi))
  ))
  expect_true(crayon::bold("Health") %in% out)
  expect_true(crayon::bold("Other variables") %in% out)
})

test_that("groups refuses what is not a named list of groups", {
  skip_on_cran()
  d <- cb_blocks()
  bad <- function(..., pattern) {
    err <- expect_error(code_book(d, ...), class = "spicy_bad_groups")
    expect_s3_class(err, "spicy_invalid_input")
    expect_match(conditionMessage(err), pattern, fixed = TRUE)
  }
  bad(groups = c(a = "bmi"), pattern = "must be a named list")
  bad(groups = "bmi", pattern = "must be a named list")
  bad(groups = data.frame(a = 1), pattern = "must be a named list")
  bad(groups = list(), pattern = "at least one group")
  bad(groups = list(bmi), pattern = "No name for group 1")
  bad(groups = list(A = bmi, age), pattern = "No name for group 2")
  bad(groups = list(A = bmi, " " = age), pattern = "No name for group 2")
  bad(groups = list(A = bmi, A = age), pattern = "Named twice: \"A\"")
  bad(
    groups = list(A = starts_with("zz")),
    pattern = "Group \"A\" of `groups` selects no variable"
  )
  bad(
    groups = list(A = c(bmi, age), B = c(age, job)),
    pattern = "`age` is in \"A\" and \"B\""
  )
  bad(
    groups = list("other Variables" = bmi),
    pattern = "cannot name a group \"other Variables\""
  )
  withr::with_options(
    list(spicy.language = "fr"),
    bad(
      groups = list("Autres variables" = bmi),
      pattern = "cannot name a group \"Autres variables\""
    )
  )
})

test_that("groups select among the variables the codebook describes", {
  skip_on_cran()
  d <- cb_blocks()
  expect_error(
    code_book(d, groups = list(A = zz)),
    "`groups$A` names \"zz\", which is not a column of the codebook",
    fixed = TRUE,
    class = "spicy_missing_column"
  )
  # A column of x left out of the codebook cannot be grouped.
  expect_error(
    code_book(d, age, groups = list(A = bmi)),
    "`groups$A` names \"bmi\"",
    fixed = TRUE,
    class = "spicy_missing_column"
  )
  expect_error(
    code_book(d, groups = list("Santé publique" = zz)),
    "`groups$`Santé publique`` names \"zz\"",
    fixed = TRUE,
    class = "spicy_missing_column"
  )
})

test_that("the group of each variable reaches the Excel file", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  code_book(
    cb_blocks(),
    bmi,
    age,
    job,
    groups = list(Health = bmi, Work = job),
    output = path
  )
  vars <- openxlsx2::read_xlsx(path, sheet = 2)
  expect_identical(vars$Variable, c("bmi", "job", "age"))
  # No heading row, which would break the filter: an empty cell for a
  # variable in no group.
  expect_identical(vars$Group, c("Health", "Work", NA))
  withr::local_options(spicy.language = "fr")
  code_book(cb_blocks(), bmi, groups = list(G = bmi), output = path)
  expect_true("Groupe" %in% names(openxlsx2::read_xlsx(path, sheet = 2)))
})
