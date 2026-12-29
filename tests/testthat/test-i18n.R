# Guards for the display-string registry (R/i18n.R).
#
# The registry is the single source of every string a reader of a spicy table
# sees. These tests protect three properties: the defaults do not drift
# unnoticed, the keys stay unique and alive, and every template is a valid
# `sprintf` format.

test_that("the registry itself is under snapshot", {
  skip_on_cran()
  # One key per line: the default print of a named character vector reflows
  # with `getOption("width")` and with the longest value, so a snapshot of it
  # would churn on every addition instead of showing the addition.
  expect_snapshot(cat(
    sprintf(
      "%s = %s",
      names(.spicy_strings),
      encodeString(unname(.spicy_strings), quote = '"')
    ),
    sep = "\n"
  ))
})

test_that("registry keys are unique and non-empty", {
  ks <- names(.spicy_strings)
  expect_false(anyDuplicated(ks) > 0L)
  expect_true(all(nzchar(ks)))
  expect_type(unname(.spicy_strings), "character")
})

test_that("no dead keys: every registry key is consumed in R/", {
  skip_on_cran()
  # Only meaningful against the sources; skipped for an installed
  # package. `dir.exists()` is NOT the right guard: an installed
  # package also has an R/ directory two levels up under covr's
  # layout, holding the lazy-load database and no .R source -- every
  # key then looks dead (2026-08-15 test-coverage CI failure). Probe
  # for a known source file instead.
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(
    file.exists(file.path(r_dir, "i18n.R")),
    "package sources not available"
  )
  files <- list.files(r_dir, pattern = "[.][Rr]$", full.names = TRUE)
  files <- files[basename(files) != "i18n.R"]
  # The helpers defined in i18n.R itself consume keys too (the note
  # prefix recognizer reads `note_prefix_emphasis` there and nowhere
  # else); its comments and roxygen, which quote keys in examples, do
  # not count, and the registry names its keys unquoted.
  i18n_code <- grep(
    "^\\s*#",
    readLines(file.path(r_dir, "i18n.R"), warn = FALSE),
    value = TRUE,
    invert = TRUE
  )
  src <- paste(
    c(unlist(lapply(files, readLines, warn = FALSE)), i18n_code),
    collapse = "\n"
  )
  ks <- names(.spicy_strings)
  dead <- ks[
    !vapply(
      ks,
      function(k) grepl(paste0('"', k, '"'), src, fixed = TRUE),
      logical(1)
    )
  ]
  expect_identical(dead, character(0))
})

test_that("the emphasized note prefix really is a prefix of the note prefix", {
  # The rich engines italicize `note_prefix_emphasis` and print the rest in
  # regular type. If the two ever stop agreeing, every Word / HTML note
  # silently loses (or duplicates) its opening.
  expect_true(startsWith(
    spicy_str("note_prefix"),
    spicy_str("note_prefix_emphasis")
  ))
  split <- .note_prefix_split(paste0(spicy_str("note_prefix"), "body."))
  expect_identical(split$marker, spicy_str("note_prefix_emphasis"))
  expect_identical(
    paste0(split$marker, split$rest),
    paste0(spicy_str("note_prefix"), "body.")
  )
  expect_null(.note_prefix_split("no prefix here"))
})

test_that("each engine's note markup follows the prefix, or its absence", {
  html <- function(x) .note_markup(x, .spicy_html_escape, .spicy_html_em)
  expect_identical(html("Note. a < b"), "<em>Note.</em> a &lt; b")
  expect_identical(html("Source: a < b"), "Source: a &lt; b")
  expect_identical(.note_markdown("Note. a"), "*Note.* a")
  # CommonMark closes `*...*` only before a space or the end: a prefix
  # glued to the next word is left unmarked, not wrapped in stars.
  withr::local_options(
    spicy.labels = list(note_prefix = "Note.", note_prefix_emphasis = "Note.")
  )
  expect_identical(.note_markdown("Note.a"), "Note.a")
  # A removed prefix is no prefix: nothing to emphasize, anywhere.
  withr::local_options(
    spicy.labels = list(note_prefix = "", note_prefix_emphasis = "")
  )
  expect_null(.note_prefix_split("Linear regression."))
  expect_identical(html("Linear regression."), "Linear regression.")
  expect_identical(.note_markdown("Linear regression."), "Linear regression.")
})

test_that("each lead-in of the note has its two keys, in each language", {
  # `spicy_style(note_label = )` picks one pair of keys: what a note
  # builder prepends, and the part the rich engines set in italics, which
  # must open it. French spells Chicago's colon with a no-break space.
  for (lang in c("en", "fr")) {
    lab <- spicy_labels(lang)
    for (k in c("note_prefix", "note_prefix_colon")) {
      expect_true(
        startsWith(lab[[k]], lab[[paste0(k, "_emphasis")]]),
        info = paste(lang, k)
      )
    }
  }
  expect_identical(spicy_labels("en")[["note_prefix_colon"]], "Note: ")
  expect_identical(spicy_labels("fr")[["note_prefix_colon"]], "Note\u00a0: ")
  expect_identical(spicy_labels("fr")[["note_prefix"]], "Note. ")
})

test_that("the lead-in in force follows note_label, as the language spells it", {
  under <- function(label) {
    .style_push(list(note_label = label))
    on.exit(.style_pop())
    c(.note_prefix_text(), .note_lead(), .note_with_prefix("Body."))
  }
  expect_identical(under("Note."), c("Note. ", "Note.", "Note. Body."))
  expect_identical(under("Note:"), c("Note: ", "Note:", "Note: Body."))
  expect_identical(under(""), c("", "", "Body."))
  # No style: the APA default, read from the registry's own keys.
  expect_identical(.note_lead(), spicy_str("note_prefix_emphasis"))
  expect_identical(
    .note_with_prefix("Body."),
    paste0(spicy_str("note_prefix"), "Body.")
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(under("Note:")[[3L]], "Note\u00a0: Body.")
  # The recognizer reads the lead-in it is handed, not the registry.
  expect_identical(
    .note_prefix_split("Note: Body.", lead = "Note:"),
    list(marker = "Note:", rest = " Body.")
  )
  expect_null(.note_prefix_split("Note: Body.", lead = ""))
  expect_identical(
    .note_markdown("Note\u00a0: a", lead = "Note\u00a0:"),
    "*Note\u00a0:* a"
  )
})

test_that("every frozen categorical key equals its English display label", {
  skip_on_cran()
  # The column NAME and the header are two layers that hold the same
  # string in English and are free to diverge at stage 2. Nothing else
  # can catch a key that stops matching its label -- the key is pinned by
  # `%in% names(...)` tests, the label by the console snapshots, and both
  # sets of pins would stay green past a drift.
  couples <- list(
    list(.CAT_KEY_VARIABLE, "header_variable"),
    list(.CAT_KEY_P, "header_p"),
    list(.CAT_MARGIN_KEY, "header_margin_total"),
    list(.CAT_KEY_EFFECT_SIZE, "header_effect_size"),
    # The first effect column of this family with a FIXED name: the
    # measure column beside it is named after the measure and only
    # collapses to `.CAT_KEY_EFFECT_SIZE` on mixed measures.
    list(.CAT_KEY_SMD, "header_smd"),
    list("n", "header_n_lower"),
    list("%", "header_percent_symbol")
  )
  for (cp in couples) {
    expect_identical(cp[[1L]], spicy_str(cp[[2L]]), info = cp[[2L]])
  }
  # The bounds of the association interval keep frozen keys, as the
  # "% CI lower" of the survey twin, and are headed with the level they
  # state ("95% CI LL"): the one couple whose key and label differ.
  expect_identical(
    c(.CAT_KEY_CI_LL, .CAT_KEY_CI_UL),
    c("CI lower", "CI upper")
  )
  # One string, one role, both families: the SMD header is the single
  # registry key the continuous and the categorical table share.
  expect_identical(.CAT_KEY_SMD, .CON_KEY_SMD)
  # The tenth couple is a composition rule, not a constant: `paste0()` on
  # the key side, the registry template on the label side.
  expect_identical(.cat_key_n("G"), .cat_label_n("G"))
  expect_identical(.cat_key_pct("G"), .cat_label_pct("G"))

  # `.assoc_key()` names the public column of `table_categorical()`, the
  # header a reader sees names it on screen: the symbol of the measure
  # when it has one, its name (`.assoc_label()`) otherwise. Two tables
  # that must stay equal at the English default.
  for (k in .assoc_measure_keys) {
    sym <- .assoc_symbol_key(k)
    expect_identical(
      .assoc_key(k),
      if (is.null(sym)) .assoc_label(k) else spicy_str(sym),
      info = k
    )
  }
  # Both pass an unknown measure through unchanged.
  expect_identical(.assoc_key("no_such_measure"), "no_such_measure")
})

test_that("every frozen continuous key equals its English display label", {
  skip_on_cran()
  # Same contract as the categorical test above, for lot B. The column
  # NAME is a rendering key (flextable col_keys, gt ids, the gt CSS
  # selector) and an `as_structured()` key; the header is a separate
  # layer. They hold the same string in English, and only this test can
  # see them part company -- `expect_named()` pins the keys, the console
  # snapshots pin the headers, and both stay green through a drift.
  couples <- list(
    list(.CON_KEY_VARIABLE, "header_variable"),
    list(.CON_KEY_GROUP, "header_group"),
    list(.CON_KEY_TEST, "header_test"),
    list(.CON_KEY_P, "header_p"),
    list(.CON_KEY_ES, "header_effect_size_short"),
    # Added BY HAND, and it has to be: the derived half of this test
    # below walks `.continuous_token_columns()`, which covers every
    # token column automatically -- and `smd` is deliberately not a
    # token but an argument (a two-group comparison has no business
    # among the per-group descriptives). The manual entry is the direct
    # corollary of that API decision.
    list(.CON_KEY_SMD, "header_smd"),
    list(.CON_KEY_N, "header_n_lower"),
    list(.CON_KEY_WEIGHTED_N, "header_weighted_n"),
    list(.CON_KEY_CI_LL, "header_ci_ll"),
    list(.CON_KEY_CI_UL, "header_ci_ul"),
    # The interval word INSIDE a column key ("95% CI LL"). It is not the
    # header key: a translated "CI" must never move a public key.
    list(.CON_KEY_CI, "header_ci_label_confidence")
  )
  for (cp in couples) {
    expect_identical(cp[[1L]], spicy_str(cp[[2L]]), info = cp[[2L]])
  }
  # The median too, without exception: its header is "Mdn" since 0.14.0,
  # the symbol of the APA Publication Manual (ADR of 2026-10-20, decision
  # 5), and its keys follow it (0.13.0 published them as "Med").
  expect_identical(spicy_str("header_median"), "Mdn")
  expect_identical(.CON_KEY_MED_PREFIX, "Mdn ")

  # The vocabulary itself: fifteen columns, each of which must carry a
  # label equal to its key, and each interval bound a spanner header
  # equal to the interval key it belongs to.
  entries <- unlist(
    .continuous_token_columns(0.95),
    recursive = FALSE,
    use.names = FALSE
  )
  keys <- vapply(entries, function(e) e$name, character(1))
  expect_identical(
    sum(startsWith(keys, .CON_KEY_MED_PREFIX) | keys == "Mdn"),
    4L
  )
  expect_identical(
    keys,
    vapply(entries, function(e) e$label, character(1))
  )
  bounds <- Filter(function(e) !is.null(e$ci_role), entries)
  expect_length(bounds, 4L)
  expect_identical(
    vapply(bounds, function(e) e$ci_key, character(1)),
    vapply(bounds, function(e) e$ci_label, character(1))
  )
  expect_identical(
    vapply(bounds, function(e) e$ci_role, character(1)),
    vapply(bounds, function(e) e$short_label, character(1))
  )
  # `.continuous_labels()` is a total function of its input: an unknown
  # key comes back unchanged, so a degraded object still prints.
  expect_identical(.continuous_labels("no such column", 0.95), "no such column")
})

test_that("every frozen linear-model key equals its English display label", {
  skip_on_cran()
  # Same contract as the two tests above, for lot C. Here the key layer
  # is unusually load-bearing: it names the public `data.frame` columns,
  # the flextable `col_keys`, the gt spanner ids and the `th[id="%s"]`
  # CSS selector. Only this test can see a key part company with its
  # header -- `%in% names(...)` pins the keys, the console snapshots pin
  # the headers, and both stay green through a drift.
  couples <- list(
    list(.LM_KEY_VARIABLE, "header_variable"),
    list(.LM_KEY_B, "header_b"),
    list(.LM_KEY_P, "header_p"),
    list(.LM_KEY_N, "header_n_lower"),
    list(.LM_KEY_WEIGHTED_N, "header_weighted_n"),
    list(.LM_KEY_CI_LL, "header_ci_ll"),
    list(.LM_KEY_CI_UL, "header_ci_ul"),
    list(.LM_KEY_MEAN, "header_mean"),
    list(.LM_KEY_DELTA, "symbol_delta"),
    # The interval word INSIDE a column key ("95% CI LL"), not the
    # header key: a translated "CI" must never move a public key.
    list(.LM_KEY_CI, "header_ci_label_confidence")
  )
  for (cp in couples) {
    expect_identical(cp[[1L]], spicy_str(cp[[2L]]), info = cp[[2L]])
  }

  # The composition rules, `paste0()` on the key side. A mean's key spells
  # the two levels of its decked header, the spanner then the head, as a
  # bound's key spells its interval then the bound; the contrast's key is
  # its header, the increment glyph alone (`couples` above).
  expect_identical(
    .lm_key_emmean("Female"),
    paste0(spicy_str("header_mean"), " (Female)")
  )
  expect_identical(.lm_key_ci_ll("95%"), "95% CI LL")
  expect_identical(.lm_key_ci_ul("95%"), "95% CI UL")
  expect_identical(.lm_ci_label(0.95), "95% CI")

  # The two glyph tables of `.lm_test_render()`: one frozen, one from
  # the registry, equal at the English default and named alike.
  expect_identical(.LM_TEST_GLYPHS, .lm_test_glyph_labels())

  # Every branch of the test header, through BOTH twins. The shared
  # format body makes the punctuation impossible to drift; this covers
  # the glyphs and the pass-through default.
  mk <- function(tt, df1 = 1, df2 = 10) {
    data.frame(
      test_type = tt,
      df1 = df1,
      df2 = df2,
      statistic = 2,
      predictor_type = "categorical",
      estimate = c(NA, 1),
      level = c("A", "B"),
      stringsAsFactors = FALSE
    )
  }
  blocks <- list(
    mk("z"),
    mk("chi2"),
    mk("t"),
    mk("t", df2 = 45.34),
    mk("t", df2 = Inf),
    mk("F", df1 = 2, df2 = 30),
    mk("wald_custom")
  )
  for (b in blocks) {
    for (ex in c(TRUE, FALSE)) {
      expect_identical(
        get_test_header_lm(b, TRUE, ex),
        .lm_test_label(b, TRUE, ex),
        info = paste(b$test_type[[1L]], ex)
      )
    }
  }
  # Both twins pass an unknown token through unchanged.
  for (tok in c("r2", "adj_r2", "no_such_r2")) {
    expect_identical(format_r2_header_lm(tok), .lm_r2_label(tok), info = tok)
  }
  for (tok in c("f2", "cohens_d", "hedges_g", "omega2", "no_such_es")) {
    expect_identical(
      format_effect_size_header_lm(tok),
      .lm_es_label(tok),
      info = tok
    )
  }

  # The spec IS the column set: its keys and their order must equal the
  # display frame's, which is the invariant the typed view's abort used
  # to protect by matching strings one branch at a time.
  d <- data.frame(
    a = c(1, 2, 3, 10, 11, 12),
    b = c(2, 4, 6, 8, 10, 13),
    g = factor(c("x", "x", "x", "y", "y", "y")),
    w = c(1, 1, 2, 1, 3, 0.5)
  )
  # The printed object: the builders read its internal names.
  lg <- table_continuous_lm(
    d,
    select = c(a, b),
    by = g,
    weights = w,
    statistic = TRUE,
    effect_size = "f2",
    r2 = "adj_r2",
    show_weighted_n = TRUE
  )
  spec <- .lm_column_spec(
    lg,
    show_statistic = TRUE,
    effect_size = "f2",
    effect_size_ci = TRUE,
    r2_type = "adj_r2",
    show_weighted_n = TRUE
  )
  wide <- build_wide_display_df_continuous_lm(
    lg,
    show_statistic = TRUE,
    effect_size = "f2",
    effect_size_ci = TRUE,
    r2_type = "adj_r2",
    show_weighted_n = TRUE,
    spec = spec
  )
  raw <- build_wide_raw_continuous_lm(
    lg,
    show_statistic = TRUE,
    effect_size = "f2",
    effect_size_ci = TRUE,
    r2_type = "adj_r2",
    show_weighted_n = TRUE,
    spec = spec
  )
  keys <- .lm_spec_keys(spec)
  # The absolute order too: the spec is now the ONE place that decides
  # it, for the public frame, the typed view and every engine.
  expect_identical(
    keys,
    c(
      "Variable",
      "M (x)",
      "M (y)",
      "\u0394",
      "95% CI LL",
      "95% CI UL",
      "t(4)",
      "p",
      "Adj. R²",
      "f²",
      "es_ci_lower",
      "es_ci_upper",
      "n",
      "Weighted n"
    )
  )
  expect_identical(keys, names(raw))
  expect_identical(
    keys[!vapply(spec, function(e) isTRUE(e$raw_only), logical(1))],
    names(wide)
  )
  # Every displayed column carries a header equal to its key in English,
  # but two kinds. A mean is headed by its level under the mean's spanner,
  # and its key spells both. The effect size printed with its interval is
  # headed with the level ("f2 [95% CI]") while its key, the data frame's
  # name, stays the measure's.
  shown <- Filter(function(e) !isTRUE(e$raw_only), spec)
  shown_keys <- vapply(shown, function(e) e$key, character(1))
  shown_labels <- vapply(shown, function(e) e$label, character(1))
  is_es <- vapply(shown, function(e) identical(e$token, "es"), logical(1))
  is_mean <- vapply(shown, function(e) identical(e$token, "emmean"), logical(1))
  plain <- !is_es & !is_mean
  expect_identical(shown_labels[plain], shown_keys[plain])
  expect_identical(shown_labels[is_es], paste0(shown_keys[is_es], " [95% CI]"))
  expect_identical(shown_labels[is_mean], c("x", "y"))
  expect_identical(
    shown_keys[is_mean],
    paste0(.LM_KEY_MEAN, " (", shown_labels[is_mean], ")")
  )
  expect_identical(.lm_spec_labels(spec)[[.LM_KEY_MEAN]], "M")
  expect_identical(.lm_spec_mean_keys(spec), c("M (x)", "M (y)"))
  # `.lm_labels()` is a total function of its input: an unknown key and
  # a NULL label map both come back unchanged, so a hand-built frame
  # still exports.
  labs <- .lm_spec_labels(spec)
  expect_identical(.lm_labels("Estimate", labs), "Estimate")
  expect_identical(.lm_labels(c("Estimate", "p"), NULL), c("Estimate", "p"))
})

test_that("a label that states a subtraction writes the minus sign", {
  # Chicago and APA set a subtraction with the minus sign, U+2212, not a
  # hyphen: the order of the difference column, which the note states,
  # and the width of the IQR, in every language.
  set.seed(42)
  d <- data.frame(
    g = factor(rep(c("A", "B"), each = 10)),
    y = round(stats::rnorm(20, 50, 10))
  )
  for (lang in c("en", "fr")) {
    withr::local_options(spicy.language = lang)
    note <- attr(table_continuous_lm(d, y, by = g), "note")
    expect_match(note, nb("\u0394 = B \u2212 A."), fixed = TRUE, info = lang)
    expect_no_match(note, "B - A", fixed = TRUE, info = lang)
    note <- attr(table_continuous(d, y, show_columns = c("med", "iqr")), "note")
    expect_match(note, "(Q3 \u2212 Q1)", fixed = TRUE, info = lang)
    expect_no_match(note, "Q3 - Q1", fixed = TRUE, info = lang)
  }
})

test_that("every frozen block identity equals its English caption", {
  skip_on_cran()
  # Same contract as the three descriptive blocks above, for lot D. Here
  # the key layer is a ROW identity rather than a column name: it is
  # `coefs$parent_var`, the `factor_term` column of `broom::tidy()` and
  # the `.variable` of the typed view, and nine sites match on it. Only
  # this test can see an identity part company with its caption -- the
  # identity is pinned by `expect_identical(tr$parent_var, ...)` tests,
  # the caption by the console goldens, and both stay green through a
  # drift.
  expect_setequal(
    c(.REG_BLOCK_TERMS, .REG_SECTION_ALT_INVARIANT),
    names(.REG_BLOCK_STR_KEYS)
  )
  expect_false(.reg_is_block(.REG_SECTION_ALT_INVARIANT))
  # One deliberate exception: the pscl zero hurdle keeps the identity it
  # was published under, "Zero hurdle", while its caption names the event
  # it models, as the glmmTMB zero hurdle's does.
  # A second: the caption of the smooth terms of a GAM says what its B
  # column carries, the edf. And a caption takes the no-break spaces
  # around "=" and ">" that the identity, a key, does not. A third: the
  # section of an mlogit table is headed as its neighbours "boat:", "pier:".
  renamed <- c(
    "Zero hurdle" = "Zero hurdle, Pr(y > 0)",
    "Smooth terms" = "Smooth terms (edf)",
    "Alternative-invariant" = "All alternatives"
  )
  for (blk in names(.REG_BLOCK_STR_KEYS)) {
    expect_identical(
      .reg_block_label(blk),
      spicy_str(.REG_BLOCK_STR_KEYS[[blk]]),
      info = blk
    )
    expect_identical(
      .reg_block_label(blk),
      nb(if (blk %in% names(renamed)) renamed[[blk]] else blk),
      info = blk
    )
  }
  # A total function of its input: a real factor variable is its own
  # caption, and so is a vector or a missing value, so every header can
  # be sent through it unguarded.
  expect_identical(.reg_block_label("education"), "education")
  expect_identical(.reg_block_label(NA_character_), NA_character_)
  expect_identical(
    .reg_block_label(c("Thresholds", "x")),
    c("Thresholds", "x")
  )

  # The two annotation templates hold their punctuation, and a `%` in
  # the DATA travels as an argument.
  expect_identical(
    .reg_factor_header_text("100%", NULL, "annotation", "a%sb"),
    "100%: [ref: a%sb]"
  )
  expect_identical(
    spicy_fmt("label_vs_annotation", "100%", "a%sb"),
    "100% [vs a%sb]"
  )
})

test_that("every frozen regression column key equals its display label", {
  # The label column is the one body column with no `col_meta` entry, so
  # its header cannot come from the display_label layer the other columns
  # use: six sites resolve it from the registry instead, and only this
  # test can see the key and the header part company.
  expect_identical(.REG_KEY_VARIABLE, spicy_str("header_variable"))
  # The interval bound is a TOKEN (`col_meta$ci_role`, read back by the
  # pair builder and by `inline()`) as well as the suffix of a public
  # sub-column name; its header is a separate layer that happens to be
  # the same two letters today. Lot D consumes lot B's keys rather than
  # posing a second pair.
  expect_identical(.REG_CI_ROLE_LL, spicy_str("header_ci_ll"))
  expect_identical(.REG_CI_ROLE_UL, spicy_str("header_ci_ul"))
  # The sub-column name is a composition rule, frozen on both sides.
  expect_identical(.reg_ci_sub_name("95% CI", .REG_CI_ROLE_LL), "95% CI: LL")
  expect_identical(
    .reg_ci_sub_name("M1: 95% CI", .REG_CI_ROLE_UL),
    "M1: 95% CI: UL"
  )

  # `.lookup_display_label()` is a total function of its input: an
  # unknown column comes back as its own key, so a hand-built body still
  # exports.
  expect_identical(
    .lookup_display_label("no such column", list()),
    "no such column"
  )
  expect_identical(.lookup_display_label(.REG_KEY_VARIABLE, list()), "Variable")
  expect_identical(
    .lookup_display_label("B", list(B = list(display_label = "Beta"))),
    "Beta"
  )
})

test_that("spicy_str() errors hard on an unknown key", {
  expect_error(spicy_str("no_such_key_exists"))
})

test_that("spicy_str() returns the raw default", {
  ks <- names(.spicy_strings)
  skip_if(length(ks) == 0L, "registry is empty")
  expect_identical(spicy_str(ks[[1L]]), unname(.spicy_strings[[1L]]))
})

test_that("every registry template is a well-formed sprintf format", {
  skip_on_cran()
  # A value carrying at least one conversion is a TEMPLATE: it must survive
  # `sprintf()` with the counted number of dummy arguments, and it must not
  # leave an unescaped literal `%` behind. Values with no conversion at all
  # (the bare `%` header, " (Row %)") are display literals read through
  # `spicy_str()` only and are left alone.
  # Deliberately strict: no space flag, and only the conversion letters the
  # registry actually uses. A loose pattern would read the "% C" of
  # ", 95% CI [" as a conversion and call a display literal a template.
  spec_rx <- "%(\\d+[$])?[-+#0]*[0-9]*([.][0-9]+)?[sdifeEgGxX]"
  dummy_for <- function(spec) {
    if (grepl("[dioxX]$", spec)) {
      1L
    } else if (grepl("[feEgG]$", spec)) {
      1
    } else {
      "x"
    }
  }
  for (k in names(.spicy_strings)) {
    v <- unname(.spicy_strings[[k]])
    if (!grepl("%", v, fixed = TRUE)) {
      next
    }
    all_m <- regmatches(v, gregexpr(spec_rx, v, perl = TRUE))[[1L]]
    m <- all_m[all_m != "%%"]
    if (!length(m)) {
      next
    }
    stripped <- v
    for (piece in unique(c(m, "%%"))) {
      stripped <- gsub(piece, "", stripped, fixed = TRUE)
    }
    expect_false(
      grepl("%", stripped, fixed = TRUE),
      label = sprintf("key '%s' carries an unescaped literal %%", k)
    )
    idx <- sub("^%(\\d+)[$].*$", "\\1", m)
    if (all(grepl("^[0-9]+$", idx))) {
      idx <- as.integer(idx)
      n_args <- max(idx)
      args <- lapply(seq_len(n_args), function(i) {
        hit <- which(idx == i)
        if (length(hit)) dummy_for(m[[hit[[1L]]]]) else "x"
      })
    } else {
      args <- lapply(m, dummy_for)
    }
    expect_no_error(do.call(sprintf, c(list(v), args)))
  }
})


# ---- The two structural locks the wiring fixed, pinned -------------------
# Both were latent bugs the census called out (section 4.1): display text
# was being re-read as a mechanism, and adversarial-but-legitimate inputs
# flipped the mechanism. No test covered either before the extraction.

test_that("a '%' in a variable name no longer buys cross_tab() a decimal", {
  d <- data.frame(
    `taux %` = c("a", "b", "a", "b"),
    g = c("x", "x", "y", "y"),
    check.names = FALSE
  )
  out <- suppressWarnings(cross_tab(d[["taux %"]], d$g, percent = "none"))
  # percent = 'none' means raw counts: zero decimals, whatever the
  # title happens to contain ("Crosstable: taux % x g"). The digits
  # decision reads the percent_mode KEY, never the rendered title.
  expect_identical(attr(out, "percent_mode"), "none")
  lines <- capture.output(suppressWarnings(print(out)))
  row_a <- grep("^[[:space:]]*a[[:space:]]", lines, value = TRUE)
  expect_length(row_a, 1L)
  # Counts render bare -- "1", "2" -- never "1.0" as the old
  # title-grep decision produced for a title containing "%".
  expect_false(grepl("[0-9][.][0-9]", row_a))
})

test_that("a level named 'Total' no longer erases freq()'s total rule", {
  x <- factor(c("Total", "Partial", "Total", "None"))
  lines <- capture.output(print(freq(x)))
  # The decoy: a LEVEL literally named "Total", shown in the Values
  # column (after the box-drawing bar).
  expect_true(any(grepl("│ Total", lines, fixed = TRUE)))
  # The summary row starts the line; it is unique, carries n = 4, and
  # the light rule is drawn on the line right above it -- from the
  # POSED row index, which the decoy cannot erase (the old \\bTotal\\b
  # grep found two matches and drew no rule at all).
  summary_i <- grep("^[[:space:]]*Total[[:space:]]*│", lines)
  expect_length(summary_i, 1L)
  expect_match(lines[summary_i], "4")
  expect_match(lines[summary_i - 1L], "┼", fixed = TRUE)
})
