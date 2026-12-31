# Frame-aware sibling of build_regression_title(). Reads from each
# frame's info$dv (DV name) and info$extras$title_prefix (family-aware
# label) instead of the legacy extract's $outcome and $title_prefix
# fields. Logic is identical -- byte-equivalence is tested in
# tests/testthat/test-renderer_migration_title.R.
#
# The title was the first renderer migrated to consume frames directly
# (Phase 0c sub-step C1); the rest followed. Every renderer -- footer
# blocks, body builder, alignment, nested LRT -- now reads frames, and
# the legacy extract shape and its .frame_to_legacy_extract() adapter
# no longer exist.
# Decision 42: the translated display form of an engine's title_prefix,
# or NULL when the current language is English or has no bridge entry --
# in which case the caller keeps the WHOLE English title (coherent or
# nothing, never a half-translated head). A title names the method,
# never the engine that fitted it (the engine belongs in the methods
# section), so the prefix is looked up whole -- the quantile title alone
# by its pattern, as it carries its tau. This helper and the bridge it
# reads disappear together when 251-C makes the prefix a registry key.
.title_prefix_display <- function(prefix, decimal_mark = NULL) {
  # Defensive: no engine is known to emit a non-string prefix, but an
  # NA here must answer "no entry" under a translating language, as
  # English renders it -- the fallback must never be LESS robust than
  # the path it falls back from.
  if (!is.character(prefix) || length(prefix) != 1L || is.na(prefix)) {
    return(NULL)
  }
  lang <- .spicy_language_option(getOption("spicy.language", "en"))
  bridge <- .spicy_title_prefix_table(lang)
  if (is.null(bridge)) {
    return(NULL)
  }
  # The one prefix with a number in it: the quantile regression carries
  # its tau, so no fixed key can match it. The bridge translates
  # "Quantile regression", and the tau, read back from the English key
  # (pinned at the point), is written with the decimals it needs
  # (.rq_tau_num()) in the table's decimal mark, the language's when the
  # caller passes none.
  tau <- .rq_prefix_tau(prefix)
  if (!is.null(tau)) {
    rq_head <- unname(bridge["Quantile regression"])
    if (is.na(rq_head)) {
      return(NULL)
    }
    mark <- decimal_mark %||% .spicy_locale_table(lang)$decimal_mark %||% "."
    return(paste0(
      rq_head,
      " (\u03C4\u00A0=\u00A0",
      .rq_tau_num(tau, 4L, mark),
      ")"
    ))
  }
  # The GAM of a family the titles do not know carries the family's own
  # name ("Generalized additive model (GAM, myfam)"), so no fixed key can
  # match it either: the head is translated and the name kept.
  gam <- .gam_prefix_family(prefix)
  if (!is.null(gam)) {
    gam_head <- unname(bridge["Generalized additive model (GAM)"])
    if (is.na(gam_head)) {
      return(NULL)
    }
    return(paste0(sub("\\)$", "", gam_head), ", ", gam, ")"))
  }
  # Single-bracket on purpose: `[[` on a named vector ERRORS on a
  # missing name, `[` answers NA -- and NA here means "no entry".
  hit <- unname(bridge[prefix])
  if (is.na(hit)) {
    return(NULL)
  }
  hit
}

# A title family as a note writes it mid-sentence, in the table language:
# the English head lowercased as a title is ("negative-binomial",
# "Poisson"), or the word the language's titles compose with (French
# "binomiale negative", "de Poisson": .FR_TITLE_FAMILIES). A head the
# language has no word for keeps its English word. `lang` defaults to the
# table language.
.title_family_word <- function(head, lang = NULL) {
  head <- unclass(head)
  lang <- lang %||% .spicy_language_option(getOption("spicy.language", "en"))
  words <- .spicy_title_family_table(lang)
  hit <- if (is.null(words)) NA_character_ else unname(words[head])
  if (is.na(hit)) lowercase_first(head) else hit
}

# The family name of a GAM title that names its family
# (.gam_title_prefix()), NULL for any other prefix.
.gam_prefix_family <- function(prefix) {
  pattern <- "^Generalized additive model \\(GAM, (.+)\\)$"
  if (!grepl(pattern, prefix)) {
    return(NULL)
  }
  sub(pattern, "\\1", prefix)
}

# The plural of a GAM title, which a type note writes for several models
# of that title: "<title> models." would name the model twice ("Poisson
# GAM models."). English pluralizes the model, "Generalized additive
# models (GAM)", "Poisson GAMs". French keeps the acronym invariable and
# makes the words that qualify it agree ("Modeles additifs generalises
# (GAM)", "GAM binomiaux negatifs", "GAM de Poisson censures"). The word
# after "de" (the complement noun), the words after "a" and those inside
# parentheses qualify something else and stay.
.gam_title_plural <- function(title, lang) {
  if (!identical(lang, "fr")) {
    if (grepl("model (GAM", title, fixed = TRUE)) {
      return(sub("model (GAM", "models (GAM", title, fixed = TRUE))
    }
    return(sub("\\bGAM\\b(?![),])", "GAMs", title, perl = TRUE))
  }
  cut <- regexpr(" (\\(|\u00e0 )", title)
  head <- if (cut > 0L) substr(title, 1L, cut - 1L) else title
  tail <- if (cut > 0L) substring(title, cut) else ""
  words <- strsplit(head, " ", fixed = TRUE)[[1L]]
  skip <- FALSE
  for (i in seq_along(words)) {
    w <- words[i]
    if (skip) {
      skip <- FALSE
    } else if (identical(w, "de")) {
      skip <- TRUE
    } else if (identical(w, "Mod\u00e8le")) {
      words[i] <- "Mod\u00e8les"
    } else if (grepl("al$", w)) {
      words[i] <- sub("al$", "aux", w)
    } else if (grepl("(\u00e9|if|ique|ien|aire|erse)$", w)) {
      words[i] <- paste0(w, "s")
    }
  }
  paste0(paste(words, collapse = " "), tail)
}

# The tau of a quantile-regression prefix, NULL for any other prefix.
# quantreg's frame pins it at the point ("Quantile regression (tau =
# 0.50)"), so the prefix stays one key whatever the decimal mark.
.rq_prefix_tau <- function(prefix) {
  pattern <- "^Quantile regression \\(\u03C4 = ([0-9.]+)\\)$"
  if (!grepl(pattern, prefix)) {
    return(NULL)
  }
  as.numeric(sub(pattern, "\\1", prefix))
}

# The tau of a quantile regression as a number: two decimals, and as
# many more as it needs to be exact, up to `digits` -- 0.50, 0.975,
# 0.125. A title writes it with four at most (1/3 reads 0.3333); the
# prefix key, with fifteen, so two quantiles never share a key.
.rq_tau_num <- function(tau, digits = 4L, decimal_mark = ".") {
  out <- formatC(tau, digits = digits, format = "f", decimal.mark = ".")
  out <- sub("0+$", "", out)
  pad <- 2L - nchar(sub("^[^.]*[.]?", "", out))
  out <- paste0(out, strrep("0", max(0L, pad)))
  if (!identical(decimal_mark, ".")) {
    out <- chartr(".", decimal_mark, out)
  }
  out
}

# An English prefix as the table writes it: the tau of a quantile
# regression with the decimals it needs (.rq_tau_num()), in the table's
# decimal mark, as every number is.
.prefix_with_mark <- function(prefix, decimal_mark = NULL) {
  tau <- .rq_prefix_tau(prefix)
  if (is.null(tau)) {
    return(prefix)
  }
  # The prefix keeps its plain spaces as a key; the title takes no-break
  # spaces around the "=", as every symbol and its value.
  sub(
    " = [0-9.]+\\)$",
    paste0(
      "\u00A0=\u00A0",
      .rq_tau_num(tau, 4L, decimal_mark %||% "."),
      ")"
    ),
    prefix
  )
}

# The title prefix of each model of a table, as the title and the type
# note compare them. Prefixes that differ only by the fixed-effects
# qualifier name one family -- the pooled and fixed-effects fits of one
# model, the classic panel table -- so the table takes the family's
# title, and its "Fixed effects" block says which model absorbs what.
# When every model has fixed effects, the prefixes agree and keep it.
.table_title_prefixes <- function(frames) {
  prefixes <- vapply(
    frames,
    function(f) {
      f$info$extras$title_prefix %||% "Regression"
    },
    character(1)
  )
  # The fixed-effects fits of one model by estimatr and by fixest, whose
  # titles differ only by estimatr's SE qualifier: the SE is in the note.
  family <- sub(
    " \\((robust|classical|no) SE( computed)?, fixed effects\\)$",
    " (fixed effects)",
    prefixes
  )
  if (length(unique(prefixes)) > 1L && length(unique(family)) == 1L) {
    return(family)
  }
  family <- sub(" \\(fixed effects\\)$", "", prefixes)
  family <- sub(", fixed effects\\)$", ")", family)
  if (length(unique(prefixes)) > 1L && length(unique(family)) == 1L) {
    return(family)
  }
  prefixes
}

# The title of the family of a fit whose title names its link: a beta
# regression, a binomial glm. NA for the other fits.
.family_title <- function(frame) {
  cls <- frame$info$class %||% ""
  if (identical(cls, "betareg")) {
    extended <- identical(frame$info$family$family, .BETAREG_EXTENDED)
    return(.betareg_title_prefix("logit", extended))
  }
  if (
    identical(cls, "glm") && identical(frame$info$family$family, "binomial")
  ) {
    return("Binomial regression")
  }
  NA_character_
}

# `stacked = TRUE`: the title of a stacked table (`layout = "stacked"`),
# whose note gives the type of each panel in the sentence of its panel,
# in the language of the table: a mixed-family stack translates its
# title like a single-family one.
build_regression_title_from_frames <- function(
  frames,
  nested = FALSE,
  decimal_mark = NULL,
  stacked = FALSE
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(spicy_str("title_regression_fallback"))
  }
  # A table of outcomes from fitted models titles itself
  # (.outcomes_fitted_title()).
  if (length(frames) == 1L) {
    own <- frames[[1L]]$info$extras$outcomes_title
    if (is.character(own)) {
      return(own)
    }
  }
  # The outcome's NAME tells whether the models share it; the title
  # prints its DISPLAY, the name or the label `labels` gives it (decision
  # 54), which table_regression() stores as `info$dv_display`, or the
  # label `note_labels` gives it there, `info$dv_note`.
  outcomes <- vapply(
    frames,
    function(f) {
      f$info$dv %||% NA_character_
    },
    character(1)
  )
  shown <- vapply(
    frames,
    function(f) {
      f$info$dv_note %||% f$info$dv_display %||% f$info$dv %||% NA_character_
    },
    character(1)
  )
  # A model whose outcome cannot be read (a fit read by its tidier) leaves
  # the title without one: no outcome is shared.
  shown <- shown[!anyNA(outcomes)]
  outcomes <- outcomes[!anyNA(outcomes)]
  n <- length(frames)

  prefixes <- .table_title_prefixes(frames)
  mixed <- length(unique(prefixes)) > 1L
  # Fits of one family with different links (a logit and a probit beta
  # regression) take the title of the family; the note names the link of
  # each model.
  if (mixed) {
    fam <- vapply(frames, .family_title, character(1))
    if (!anyNA(fam) && length(unique(fam)) == 1L) {
      prefixes <- fam
      mixed <- FALSE
    }
  }
  prefix <- if (mixed) "Regression" else prefixes[1L]

  # Decision 42: a translatable prefix routes through the registry
  # templates; an untranslatable one falls through to the English arm
  # below (coherent or nothing). A MIXED-family table translates when
  # every type has a translation, as its type footer then does
  # (amended 2026-11-14); one type without leaves both English. The note
  # of a stack is worded in the language of the table, so its title is
  # too.
  all_translated <- all(vapply(
    prefixes,
    function(p) !is.null(.title_prefix_display(p, decimal_mark)),
    logical(1)
  ))
  disp <- if (mixed && !isTRUE(stacked) && !all_translated) {
    NULL
  } else {
    .title_prefix_display(prefix, decimal_mark)
  }
  if (!is.null(disp)) {
    if (n == 1L) {
      if (length(outcomes) == 0L) {
        return(disp)
      }
      return(spicy_fmt("title_regression_single", disp, shown[1]))
    }
    if (isTRUE(nested)) {
      # The French template carries its own qualifier ("%s -- modeles
      # emboites"), so the prefix keeps its capital -- no
      # lowercase_first() on this branch.
      return(spicy_fmt("title_regression_hierarchical", disp, shown[1]))
    }
    if (length(unique(outcomes)) == 1L) {
      return(spicy_fmt("title_regression_comparison_dv", disp, shown[1]))
    }
    return(spicy_fmt("title_regression_comparison", disp))
  }

  # The English arm resolves through `.spicy_fmt_en()`: the language
  # layer is bypassed (these templates must never come out half-French)
  # but a `spicy.labels` override still reaches them -- the registry
  # advertises the keys, so they cannot be dead letters in English.
  prefix <- .prefix_with_mark(prefix, decimal_mark)
  if (n == 1L) {
    if (length(outcomes) == 0L) {
      return(prefix)
    }
    return(.spicy_fmt_en("title_regression_single", prefix, shown[1]))
  }

  identical_dv <- length(unique(outcomes)) == 1L

  if (isTRUE(nested)) {
    # lowercase_first() keeps proper-noun titles intact ("Hierarchical
    # Cox proportional hazards regression", not "Hierarchical cox ...").
    return(.spicy_fmt_en(
      "title_regression_hierarchical",
      lowercase_first(prefix),
      shown[1]
    ))
  }
  if (identical_dv) {
    return(.spicy_fmt_en("title_regression_comparison_dv", prefix, shown[1]))
  }
  .spicy_fmt_en("title_regression_comparison", prefix)
}


# The footer dispatcher: reads frames and calls each builder's
# _from_frames sibling. build_stars_footer_block() and
# build_nested_footer_block() never took an extracts arg -- they are
# reused unchanged.
#
# This replaced a legacy build_regression_footer() that consumed the
# extract shape; both that dispatcher and the shape are gone, and the
# orchestrator calls this one.
build_regression_footer_from_frames <- function(
  frames,
  standardized = "none",
  p_adjust = "none",
  stars = FALSE,
  nested = FALSE,
  show_columns = character(0),
  show_fit_stats = character(0),
  reference_style = "row",
  show_re = TRUE,
  re_scale = "sd",
  re_columns = c("est", "se", "ci"),
  re_test = "none",
  displayed_parent_vars = NULL,
  coded = character(0),
  frames_display = frames,
  decimal_mark = ".",
  model_labels = NULL,
  note_add = NULL,
  note_source = NULL,
  parts = FALSE,
  show_intercept = TRUE,
  intercept_label = "(Intercept)",
  term_labels = NULL,
  factor_layout = "grouped",
  fit_only = FALSE,
  column_labels = NULL,
  note_labels = NULL
) {
  # Before the labels of the frames: the codings are found by the names. By
  # model, those of a table of outcomes included.
  named <- .reg_expand_blocks(.reg_dekey_frames(frames))
  summed <- .reg_sum_coded(named, coded)
  contrasted <- .reg_contrast_coded(named, coded)
  # The variables a sentence names, by the label `note_labels` gives them,
  # else by the one they have in the rows.
  labs <- c(.reg_ticked(unclass(note_labels)), term_labels)
  if (length(labs) && is.list(frames)) {
    show <- function(v) .reg_group_label(v, labs)
    # A flat table names a level "gb": no header has the label of `g`.
    frames <- lapply(frames, function(f) {
      .reg_map_note_vars(
        f,
        show,
        coef = if (identical(factor_layout, "grouped")) {
          function(v) .reg_coef_label(v, labs, attr(f, "fit"))
        } else {
          show
        }
      )
    })
  }
  # `fit_only` (`show_columns = "none"`): the table shows fit statistics
  # alone, so the note keeps what describes the models and their fit and
  # leaves out what glosses coefficients (cut-points, reference
  # categories, intervals, random-effects rows, the definitions of the
  # columns). The standard errors are named only for the Wald change
  # tests, the one fit statistic they reach.
  coef_note <- !fit_only
  # The notes that explain the SE and CI cells of the random-effect rows
  # (why they are missing, how they were computed) speak only of cells the
  # table shows: the rows are drawn (`show_re`) and the SE or CI column is
  # both shown and kept for them (`re_columns`, see .vc_cell_undefined).
  re_se_ci_shown <- coef_note &&
    isTRUE(show_re) &&
    any(c("se", "ci") %in% intersect(re_columns, show_columns))
  # Per-model footer lines cite the label the column spanners display,
  # so a table headed "Baseline / Adjusted" is not footnoted "Model 1 /
  # Model 2" -- names that appear nowhere in what the reader sees. The
  # label is stamped on each frame once, here, and every theme builder
  # reads it back through .model_line(); without user labels the stamp
  # is absent and .model_line() falls back to the historical
  # "Model %d", byte for byte.
  if (!is.null(model_labels) && is.list(frames)) {
    for (i in seq_len(min(length(frames), length(model_labels)))) {
      frames[[i]]$info$model_label <- model_labels[[i]]
    }
    if (is.list(frames_display)) {
      for (i in seq_len(min(length(frames_display), length(model_labels)))) {
        frames_display[[i]]$info$model_label <- model_labels[[i]]
      }
    }
  }
  # The labels of the columns and of the rows a sentence of the note may
  # open with ("Model 1: Global p: ..."), stamped like the model label:
  # `.note_label_heads()` reads them back, so the case after a label is
  # the same in the table alone and in a stack.
  heads <- unique(c(
    unlist(column_labels, use.names = FALSE),
    unlist(term_labels, use.names = FALSE)
  ))
  if (length(heads) && is.list(frames)) {
    for (i in seq_along(frames)) {
      frames[[i]]$info$note_heads <- heads
    }
    if (is.list(frames_display)) {
      for (i in seq_along(frames_display)) {
        frames_display[[i]]$info$note_heads <- heads
      }
    }
  }
  # The headers the user typed (`column_labels`) open a sentence even when
  # a space follows them (`.note_label_headers()`).
  headers <- unique(unlist(column_labels, use.names = FALSE))
  if (length(headers) && is.list(frames)) {
    for (i in seq_along(frames)) {
      frames[[i]]$info$note_headers <- headers
    }
    if (is.list(frames_display)) {
      for (i in seq_along(frames_display)) {
        frames_display[[i]]$info$note_headers <- headers
      }
    }
  }
  # `frames_display`: the frames whose coefficient labels match the
  # DISPLAYED body. Only the multinomial columns layout passes a
  # different set (the exploded per-category pseudo-frames): the two
  # themes that read coefficient labels -- reference categories and
  # polynomial trends -- must see the bare display labels, or they
  # print category-prefixed pseudo-levels ("sex = Student: Female")
  # once per equation. Every model-facing theme keeps reading
  # `frames` (one entry per MODEL), so counts and dedupes stay
  # single-model ("Multinomial logistic regression.", not "models.").
  #
  # The cut-points are listed in the note (values of the model) unless
  # the table shows them as rows, which the note then glosses.
  thresholds <- build_ordinal_thresholds_footer_block_from_frames(
    frames,
    decimal_mark = decimal_mark
  )
  # The themes that speak of each model read a table of outcomes as its
  # models, one per outcome, named by it (.reg_expand_blocks()): its type,
  # the scale of its coefficients, the state of its fit, its standard
  # errors and intervals, the abbreviations of its measures. The others
  # (the design, the cases, the adjustment, the references) read the one
  # table.
  model_frames <- .reg_expand_blocks(frames)
  # A table of outcomes from models the user fitted: each model has its
  # own design, weights and inference, so those themes read each model
  # too. The table of models the function fits reads the one table.
  each_frames <- if (
    any(vapply(
      frames,
      function(f) isTRUE(f$info$extras$outcomes_fitted),
      logical(1)
    ))
  ) {
    model_frames
  } else {
    frames
  }
  thresholds_as_rows <- any(vapply(
    frames,
    function(f) isTRUE(any(f$coefs$is_threshold)),
    logical(1)
  ))
  # The note of every table of the family (`.compose_note()`): the
  # general note, one paragraph whose themes come in four kinds -- each
  # kind keeping the order its themes had -- then the stars legend, the
  # probability note, on its own line. `parts = TRUE` returns the parts
  # the note is composed of (`.compose_note_parts()`), the abbreviations
  # as the items their block is written from: `table_stack()` merges the
  # notes of its panels from them. The two themes that speak of each
  # model -- its type, which opens (a), and its standard errors, which
  # open (c) -- are kept apart, with the item of each model (`models`),
  # so that the merge words them as the side-by-side table does.
  stars_on <- !is.null(resolve_stars_thresholds(stars))
  p <- list(
    # (a) What the numbers are: the model, its design, its working
    # correlation, its distribution, the scale of its coefficients, the
    # state of the fit, a statistic it does not report, and what its
    # coefficients are read against.
    type = .footer_paragraph(
      build_regression_type_footer_block_from_frames(
        model_frames,
        decimal_mark = decimal_mark
      )
    ),
    what = .footer_paragraph(
      # A table of outcomes: its models are separate, and adjusted alike.
      build_outcomes_design_footer_block_from_frames(frames),
      # Before the variance label (c), so a design table reads "what the
      # design is" then "where the standard errors come from" -- the
      # order the descriptive twins use.
      build_design_footer_block_from_frames(each_frames),
      build_weights_offset_footer_block_from_frames(
        each_frames,
        show_fit_stats
      ),
      build_design_aic_footer_block_from_frames(frames, show_fit_stats),
      build_gee_footer_block_from_frames(
        each_frames,
        decimal_mark = decimal_mark
      ),
      build_robust_estimator_footer_block_from_frames(
        each_frames,
        decimal_mark = decimal_mark
      ),
      build_link_parameter_footer_block_from_frames(
        each_frames,
        decimal_mark = decimal_mark
      ),
      if (coef_note && any(c("b", "ci", "t") %in% show_columns)) {
        build_npo_direction_footer_block_from_frames(each_frames)
      },
      build_extended_support_footer_block_from_frames(
        each_frames,
        coefs_shown = coef_note && any(c("b", "ci", "t") %in% show_columns),
        decimal_mark = decimal_mark
      ),
      build_survival_footer_block_from_frames(
        frames,
        decimal_mark = decimal_mark,
        show_fit_stats = show_fit_stats
      ),
      if (coef_note && !thresholds_as_rows) thresholds,
      # Said only when a column shows an exponentiated value.
      if (coef_note && any(c("b", "beta", "se", "ci") %in% show_columns)) {
        build_exponentiate_footer_block_from_frames(
          model_frames,
          show_columns,
          column_labels = column_labels
        )
      },
      build_exp_intercept_footer_block_from_frames(
        model_frames,
        show_columns,
        show_intercept,
        intercept_label
      ),
      build_penalized_footer_block_from_frames(
        each_frames,
        decimal_mark,
        show_fit_stats,
        coef_note
      ),
      build_singular_footer_block_from_frames(
        model_frames,
        fit_only = fit_only,
        re_se_ci_shown = re_se_ci_shown
      ),
      if (coef_note) build_rank_kept_footer_block_from_frames(model_frames),
      build_icc_omitted_footer_block_from_frames(each_frames, show_fit_stats),
      build_panel_footer_block_from_frames(each_frames),
      if (coef_note) {
        build_reference_outcome_footer_block_from_frames(each_frames)
      },
      if (coef_note) {
        build_reference_alternative_footer_block_from_frames(frames)
      },
      build_convergence_footer_block_from_frames(
        model_frames,
        decimal_mark = decimal_mark,
        show_fit_stats = show_fit_stats
      ),
      build_reference_categories_footer_block_from_frames(
        frames_display,
        reference_style,
        term_labels,
        grouped = identical(factor_layout, "grouped"),
        summed = unlist(lapply(summed, names))
      )
    ),
    # (b) The missing data: the cases the univariable models are fit on,
    # the rows the models removed for a missing value.
    missing = .footer_paragraph(
      build_pooled_footer_block_from_frames(each_frames, show_fit_stats),
      build_uv_disclosure_footer_block_from_frames(frames),
      build_selection_outcome_n_footer_block_from_frames(frames, decimal_mark),
      build_missing_rows_footer_block_from_frames(frames)
    ),
    # (c) The inference: the standard errors, the intervals, the tests,
    # the adjustment, the predictive accuracy.
    vcov = .footer_paragraph(
      if (coef_note || any(.NESTED_WALD_CHANGE_TOKENS %in% show_fit_stats)) {
        build_vcov_footer_block_from_frames(model_frames)
      },
      if (coef_note) build_glmer_vcov_footer_block_from_frames(model_frames)
    ),
    inference = .footer_paragraph(
      build_ci_method_footer_block_from_frames(
        model_frames,
        show_columns,
        decimal_mark = decimal_mark
      ),
      if (coef_note) {
        build_logistf_inference_footer_block_from_frames(
          model_frames,
          show_columns,
          decimal_mark = decimal_mark
        )
      },
      if (coef_note) {
        build_mixed_inference_footer_block_from_frames(
          each_frames,
          decimal_mark,
          show_columns = show_columns,
          stars = stars_on
        )
      },
      build_nested_pairwise_footer_block_from_frames(
        frames,
        nested,
        show_fit_stats
      ),
      build_nested_ml_refit_footer_block_from_frames(
        frames,
        nested,
        show_fit_stats
      ),
      build_nested_gam_footer_block_from_frames(frames, nested, show_fit_stats),
      build_random_effects_footer_block_from_frames(
        frames,
        show_re = show_re,
        re_scale = re_scale,
        re_columns = re_columns,
        re_test = re_test,
        decimal_mark = decimal_mark
      ),
      build_ame_satterthwaite_footer_block_from_frames(
        frames,
        show_columns,
        stars_on
      ),
      build_ame_min_df_footer_block_from_frames(frames, show_columns, stars_on),
      build_p_adjust_footer_block_from_frames(
        frames,
        p_adjust,
        show_columns,
        column_labels,
        starred = stars_on
      ),
      build_term_p_adjust_footer_block_from_frames(
        frames,
        p_adjust,
        show_columns,
        column_labels
      ),
      if (re_se_ci_shown) build_re_apvar_footer_block_from_frames(frames),
      if (re_se_ci_shown) {
        build_re_se_unavailable_footer_block_from_frames(frames)
      },
      if (re_se_ci_shown) build_re_profile_footer_block_from_frames(frames),
      build_loo_footer_block_from_frames(frames, decimal_mark = decimal_mark),
      build_nested_footer_block(nested)
    ),
    # (d) The definitions: the glosses of the estimand columns and of the
    # subordinate blocks, the scope of a standardized coefficient, the
    # labels of polynomial trends.
    definitions = if (coef_note) {
      .footer_paragraph(
        build_ame_quantity_footer_block_from_frames(frames, show_columns),
        build_survival_estimand_footer_block_from_frames(
          frames,
          column_labels,
          decimal_mark
        ),
        build_vif_footer_block_from_frames(
          frames,
          show_columns,
          column_labels,
          displayed_parent_vars
        ),
        if (thresholds_as_rows) thresholds,
        build_scale_effects_footer_block_from_frames(frames),
        build_selection_error_terms_footer_block_from_frames(Filter(
          function(f) identical(f$info$class, "selection"),
          frames
        )),
        build_mlogit_aux_footer_block_from_frames(frames, decimal_mark),
        build_component_blocks_footer_block_from_frames(frames, term_labels),
        build_smooth_terms_footer_block_from_frames(
          frames,
          displayed_parent_vars
        ),
        build_standardized_caveat_footer_block_from_frames(
          frames,
          standardized
        ),
        build_polynomial_contrasts_footer_block_from_frames(
          frames_display,
          displayed_parent_vars = displayed_parent_vars,
          labels = if (identical(factor_layout, "grouped")) term_labels
        ),
        build_sum_coding_footer_block_from_frames(
          model_frames,
          summed,
          show_columns,
          labels = term_labels,
          grouped = identical(factor_layout, "grouped"),
          column_labels = column_labels
        ),
        .coding_notes(
          model_frames,
          contrasted,
          .note_contrast_coding,
          labels = if (identical(factor_layout, "grouped")) term_labels
        )
      )
    },
    # The abbreviations of the headers and of the stub, where the rule in
    # force puts them.
    abbreviation_items = build_abbreviations_footer_block_from_frames(
      show_columns,
      model_frames,
      standardized,
      show_fit_stats = show_fit_stats,
      re_scale = re_scale,
      as_items = TRUE,
      relabeled = names(column_labels),
      labels = column_labels
    ),
    # The same, with the bounds "LL" and "UL" of the intervals: the note
    # of the outputs that head them so (`.reg_bounds_note()`).
    abbreviation_items_bounds = build_abbreviations_footer_block_from_frames(
      show_columns,
      model_frames,
      standardized,
      show_fit_stats = show_fit_stats,
      re_scale = re_scale,
      as_items = TRUE,
      bounds = TRUE,
      relabeled = names(column_labels),
      labels = column_labels
    ),
    # The legend of the stars, under a table that shows a column they mark
    # (B, beta, AME: `format_cell_value()`, regression_render.R).
    probability = if (any(c("b", "beta", "ame") %in% show_columns)) {
      build_stars_footer_block(stars, decimal_mark)
    },
    # The sentences of `note_add`, before the abbreviations
    # (`.compose_note()`).
    add = note_add,
    source = note_source,
    # The item of each model in the two themes kept apart: the prefix of
    # its type (the key the title and the type sentence are worded
    # from) and the label of its standard errors.
    models = list(
      type = vapply(
        model_frames,
        function(f) f$info$extras$title_prefix %||% "Regression",
        character(1)
      ),
      # NA for a model read by its tidier: it has no estimator to name, its
      # own sentence stays in the `vcov` paragraph (`.fallback_note()`).
      vcov = vapply(
        model_frames,
        function(f) {
          if (is.null(f$info$extras$fallback)) {
            format_vcov_label_from_frame(f)
          } else {
            NA_character_
          }
        },
        character(1)
      ),
      # The method and the family sizes of each model, when the p-values
      # are adjusted.
      p_adjust = if (!is.null(p_adjust) && !identical(p_adjust, "none")) {
        c(
          list(method = p_adjust),
          .p_adjust_families(frames, show_columns, starred = stars_on),
          # The headers `column_labels` gives the p columns, which the
          # sentence names.
          list(
            labels = column_labels[
              names(column_labels) %in%
                c("p", "p_adj", "ame_p", "rmst_p", "risk_diff_p")
            ],
            # The families of `p_adjust_tables()`, which span the tables:
            # a stack of them says them once (`.stack_note()`).
            family = .p_family_current()
          )
        )
      }
    )
  )
  # A header `column_labels` renames no longer defines its abbreviation,
  # but a sentence of the note that still employs it ("AME of a continuous
  # predictor") keeps it defined.
  if (length(column_labels)) {
    text <- unlist(
      p[setdiff(
        names(p),
        c("abbreviation_items", "abbreviation_items_bounds", "models")
      )],
      use.names = FALSE
    )
    # The measures a table of outcomes of mixed scales names in its block
    # labels ("Visits (IRR)") stay defined when the header is renamed.
    text <- c(
      text,
      unlist(lapply(frames, function(f) {
        ob <- f$info$extras$outcome_blocks
        if (isTRUE(ob$mixed_scale[1L])) ob$measure
      }))
    )
    for (nm in c("abbreviation_items", "abbreviation_items_bounds")) {
      full <- build_abbreviations_footer_block_from_frames(
        show_columns,
        model_frames,
        standardized,
        show_fit_stats = show_fit_stats,
        re_scale = re_scale,
        as_items = TRUE,
        bounds = identical(nm, "abbreviation_items_bounds"),
        # A renamed term test is defined under its label in its place.
        relabeled = intersect(
          names(column_labels),
          c(.TERM_TEST_TYPES, "partial_p")
        ),
        labels = column_labels
      )
      p[[nm]] <- .reg_abbrevs_in_use(full, p[[nm]], text)
    }
  }
  if (isTRUE(parts)) {
    return(p)
  }
  .compose_note_parts(p)
}

# The items of `full` that `kept` holds, or whose symbol a sentence of
# `text` employs (as a word, or with a plural "s": "SEs").
.reg_abbrevs_in_use <- function(full, kept, text) {
  text <- paste(text, collapse = " ")
  used <- function(it) {
    id <- if (is.list(it)) it$id else it
    sym <- if (is.list(it)) it$symbol
    sym <- sym %||% .style_header(.abbrev_registry()[[id]]$symbol)
    if (!length(sym) || !nzchar(sym)) {
      return(FALSE)
    }
    rx <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", sym)
    grepl(paste0("(^|[^[:alnum:]])", rx, "s?([^[:alnum:]]|$)"), text)
  }
  keep <- vapply(
    full,
    function(it) {
      any(vapply(kept, identical, logical(1), it)) || used(it)
    },
    logical(1)
  )
  full[keep]
}

# The quantity the AME of a continuous predictor is (`ame_type`): the
# average slope, or the average change in the prediction for one unit or
# one standard deviation more. Named under every value, the default
# included, whenever an AME column shows such a predictor: a numeric AME
# row, the one row of its variable, as categorical AME rows carry the
# position of their level, or the row of a column of a matrix term
# (`cbind(x1, x2)`), read in the fit (.spicy_matrix_terms()).
build_ame_quantity_footer_block_from_frames <- function(
  frames,
  show_columns = character(0)
) {
  if (
    !is.list(frames) ||
      !any(.AME_COLUMN_TOKENS %in% show_columns)
  ) {
    return(NULL)
  }
  types <- unlist(lapply(frames, function(f) {
    cf <- f$coefs
    if (is.null(cf) || is.null(cf$factor_level_pos)) {
      return(NULL)
    }
    shown <- which(
      cf$estimate_type == "ame" &
        !(cf$is_ref %in% TRUE) &
        !is.na(cf$estimate)
    )
    # The rows of an mlogit fit keep the order of their section, and have no
    # position: its frame says whether one of them is that of a number.
    numeric_ame <- f$info$extras$ame_numeric %||%
      (anyNA(cf$factor_level_pos[shown]) ||
        any(
          cf$parent_var[shown] %in% names(.spicy_matrix_terms(attr(f, "fit")))
        ))
    if (numeric_ame) f$info$extras$ame_type %||% "slope"
  }))
  # A transformed predictor whose AME shares the row of its coefficient.
  log_types <- unlist(lapply(frames, function(f) {
    if (.ame_beside_transform(f$coefs, attr(f, "fit"))) {
      f$info$extras$ame_type %||% "slope"
    }
  }))
  # A tobit AME is on the latent outcome (the prediction of a tobit fit
  # is its linear predictor), that of a survreg fit on the median of its
  # distribution (.survreg_ame_fit()), that of a zero-truncated count on the
  # mean of its positive counts, that of a selection model on the quantity of
  # each equation, for every predictor and every `ame_type`.
  # The AME of an nls fit depends on the values it is averaged over. That of
  # an extended-support beta regression is on the outcome, its coefficients on
  # the latent variable behind it.
  # A truncated family with a `Zero hurdle` block is a hurdle model, whose
  # prediction is the mean of all the counts.
  quantity <- unlist(lapply(frames, function(f) {
    if (any(f$coefs$estimate_type == "ame" & !is.na(f$coefs$estimate))) {
      if (identical(f$info$class, "tobit")) {
        # The median of a symmetric distribution is its mean.
        symmetric <- c("gaussian", "logistic", "t")
        law <- f$info$extras$distribution %||% "gaussian"
        if (law %in% symmetric) "tobit" else "median"
      } else if (identical(f$info$class, "nls")) {
        "nls"
      } else if (identical(f$info$class, "selection")) {
        # The equations with an AME.
        has <- f$coefs$estimate_type == "ame" & !is.na(f$coefs$estimate)
        paste(unique(f$coefs$outcome_level[has]), "equation")
      } else if (identical(f$info$class, "survreg")) {
        # A distribution fitted on log T has a survival time; the others
        # model the response itself.
        if (identical(f$info$family$link, "log")) "median_time" else "median"
      } else if (
        !.REG_BLOCK_HURDLE_ZERO %in%
          vapply(f$info$extras$component_blocks, `[[`, "", "label")
      ) {
        f$info$family$family
      }
    }
  }))
  out <- vapply(
    unique(types),
    function(t) {
      spicy_str(switch(
        t,
        unit = "note_ame_unit",
        sd = "note_ame_sd",
        "note_ame_slope"
      ))
    },
    character(1),
    USE.NAMES = FALSE
  )
  if (any(log_types != "sd")) {
    out <- c(out, spicy_str("note_ame_transform"))
  }
  if (any(log_types == "sd")) {
    out <- c(out, spicy_str("note_ame_transform_sd"))
  }
  # The AME of `price` in an mlogit fit is its own effect alone.
  if (any(vapply(frames, function(f) isTRUE(f$info$extras$ame_own), NA))) {
    out <- c(out, spicy_str("note_ame_own_alternative"))
  }
  if ("tobit" %in% quantity) {
    out <- c(out, spicy_str("note_ame_tobit"))
  }
  if ("median_time" %in% quantity) {
    out <- c(out, spicy_str("note_ame_median_time"))
  }
  if ("median" %in% quantity) {
    out <- c(out, spicy_str("note_ame_median"))
  }
  if ("outcome equation" %in% quantity) {
    out <- c(out, spicy_str("note_ame_outcome_equation"))
  }
  if ("selection equation" %in% quantity) {
    out <- c(out, spicy_str("note_ame_selection_equation"))
  }
  if (any(startsWith(as.character(quantity), "truncated_"))) {
    out <- c(out, spicy_str("note_ame_truncated"))
  }
  if (.BETAREG_EXTENDED %in% quantity) {
    out <- c(out, spicy_str("note_ame_extended_support"))
  }
  if ("nls" %in% quantity) {
    out <- c(out, spicy_str("note_ame_nls"))
  }
  # A predictor whose prediction jumps has its AME cells empty
  # (.ame_step_check()).
  if (
    any(vapply(
      frames,
      function(f) length(f$info$extras$ame_step) > 0L,
      logical(1)
    ))
  ) {
    out <- c(out, spicy_str("note_ame_step"))
  }
  # So has one without a good step (.ame_step_for()).
  why <- unique(unlist(lapply(frames, function(f) {
    f$info$extras$ame_undefined
  })))
  for (reason in intersect(
    c("domain", "gap", "unsettled", "stratum", "matrix"),
    why
  )) {
    out <- c(
      out,
      spicy_str(switch(
        reason,
        domain = "note_ame_domain",
        gap = "note_ame_gap",
        unsettled = "note_ame_unsettled",
        stratum = "note_ame_stratum",
        matrix = "note_ame_matrix"
      ))
    )
  }
  # The quantity the AME of a mixed model is (`ame_re`, .ame_mixed_kind()):
  # said once for the table when its mixed models agree, by model
  # otherwise, and by model as well when a mixed model of the table has
  # no sentence ("": its AME does not depend on the random effects).
  mixed <- vapply(frames, .ame_mixed_kind, character(1))
  idx <- which(!is.na(mixed) & nzchar(mixed))
  if (length(idx) > 0L) {
    texts <- vapply(mixed[idx], spicy_str, character(1), USE.NAMES = FALSE)
    silent <- any(!is.na(mixed) & !nzchar(mixed))
    out <- c(
      out,
      if (length(unique(texts)) == 1L && !silent) {
        texts[[1L]]
      } else {
        .note_lines_by_model(frames, idx, texts)
      }
    )
  }
  # The predicted probabilities of a Firth fit are pulled toward 0.5, and
  # its AME with them; FLIC and FLAC correct them (Puhr et al. 2017). The
  # variance of the AME of a FLIC fit rests on a covariance its fit does
  # not give (.flic_ame_vcov()).
  ame_of <- function(extra) {
    any(vapply(
      frames,
      function(f) {
        isTRUE(f$info$extras[[extra]]) &&
          any(f$coefs$estimate_type == "ame" & !is.na(f$coefs$estimate))
      },
      logical(1)
    ))
  }
  if (ame_of("firth_predictions")) {
    out <- c(out, spicy_str("note_ame_firth"))
  }
  if (ame_of("flic_ame")) {
    out <- c(out, spicy_str("note_ame_flic"))
  }
  if (length(out) == 0L) {
    return(NULL)
  }
  out
}

# Whether an AME of the coefficient rows `cf` stands on the row of the
# coefficient of a transformed predictor: `log(x)`, `scale(x)`, `I(x / 10)`.
# The coefficient is per unit of the transform, the AME per unit of `x`. A
# term whose AME has its own row (`x` under `log(x + 1) * z`, the header of a
# `poly()`) shows no second number to read it against. A multinom term
# starts with its outcome, "b: log(x)". `cbind(x)` transforms nothing: its
# one column carries the name of its one argument, and its values.
# `types`: the contrasts read, the AME or the survival estimands.
.ame_beside_transform <- function(cf, fit = NULL, types = "ame") {
  if (is.null(cf) || is.null(cf$factor_level_pos)) {
    return(FALSE)
  }
  ame <- cf$estimate_type %in%
    types &
    !is.na(cf$estimate) &
    is.na(cf$factor_level_pos)
  # A row of an alternative of mlogit ends with it, "log(income):boat".
  term <- ifelse(
    cf$term == paste0(cf$label, ":", cf$parent_var),
    cf$label,
    cf$term
  )
  mf <- tryCatch(
    .engine_warnings_once(stats::model.frame(fit)),
    error = function(e) NULL
  )
  untouched <- function(term) {
    column <- if (is.data.frame(mf)) colnames(mf[[term]])
    if (length(column) != 1L || !endsWith(term, paste0("(", column, ")"))) {
      return(FALSE)
    }
    x <- c(2, 3, 5)
    y <- tryCatch(
      eval(
        str2lang(term),
        stats::setNames(list(x), column),
        .ame_formula_env(fit)
      ),
      error = function(e) x
    )
    isTRUE(all.equal(as.numeric(y), x))
  }
  any(
    grepl("(^|: )[[:alpha:].][[:alnum:]._:]*\\(.*\\)$", term[ame]) &
      cf$term[ame] %in% cf$term[!cf$estimate_type %in% .CONTRAST_TYPES] &
      !vapply(sub("^.*?: ", "", term[ame]), untouched, NA)
  )
}

# The note key of the AME of a mixed model whose AME the table shows,
# after the value of `ame_re` it was computed under: conditional on the
# estimated random effects (held fixed in the delta method, but for those
# of the zero-inflation of a glmmTMB fit, which marginaleffects predicts
# again), integrated over them, or at zero; conditional on the draws of the
# group-level effects for a multilevel stanreg or brmsfit. NA otherwise.
# Under an identity link, and without a zero-inflation, the marginal AME is
# the AME at zero and says nothing, and the conditional one says nothing
# with random intercepts only: neither depends on the random effects ("", a
# mixed model without a sentence).
# A link that cannot be read keeps the sentence, but for an lme, linear
# by class.
.ame_mixed_kind <- function(frame) {
  fit <- attr(frame, "fit")
  has_ame <- any(
    frame$coefs$estimate_type == "ame" & !is.na(frame$coefs$estimate)
  )
  # insight calls a geeglm and an mmrm fit mixed; the registry says they
  # have no random effect.
  cls <- .reg_registry_class(fit)
  if (
    !has_ame ||
      is.null(fit) ||
      (!is.na(cls) && length(.reg_ame_re_values(cls)) == 0L) ||
      !.spicy_optional("insight", "The AME column") ||
      !isTRUE(insight::is_mixed_model(fit))
  ) {
    return(NA_character_)
  }
  link <- if (inherits(fit, "lme")) {
    "identity"
  } else {
    tryCatch(stats::family(fit)$link, error = function(e) NA_character_)
  }
  bayes <- inherits(fit, c("stanreg", "brmsfit"))
  # Random effects of the dispersion of a glmmTMB fit give NA: the
  # conditional AME.
  re <- if (!bayes) {
    frame$info$extras$ame_re
  } else {
    "conditional" # nocov -- Stan tests are local
  }
  re <- re %||% .ame_re_effective(fit, .ame_re_resolve(fit))
  if (is.na(re)) {
    re <- "conditional"
  }
  tmb <- inherits(fit, "glmmTMB")
  linear <- identical(link, "identity") && !(tmb && .glmmTMB_has_zi(fit))
  if (
    linear &&
      (re == "zero" ||
        is.null(tryCatch(
          insight::find_random_slopes(fit),
          error = function(e) NULL
        )))
  ) {
    return("")
  }
  if (bayes) {
    return("note_ame_mixed_bayes") # nocov -- Stan tests are local
  }
  others <- if (tmb) {
    lapply(.glmmTMB_mean_parts(fit)[-1L], .glmmTMB_flist, fit = fit)
  }
  switch(
    re,
    marginal = "note_ame_mixed_marginal",
    zero = "note_ame_mixed_zero",
    if (any(lengths(others) > 0L)) "note_ame_mixed_zi" else "note_ame_mixed"
  )
}

# The method that computed the betas of a frame, as the computation
# recorded it (a refit can fall back, and a mixed model is always refitted);
# the method asked for when the frame records none.
.beta_method <- function(f, standardized) {
  used <- f$info$extras$standardized_used %||% NA_character_
  if (is.na(used)) standardized else used
}

# The sentences of footer themes, ready for the paragraph of the general
# note: the empty themes dropped, and a theme that gives one sentence per
# model ("Model 1: ...." on a line of its own) run into the paragraph,
# its sentences joined by a space.
.footer_paragraph <- function(...) {
  themes <- unlist(list(...), use.names = FALSE)
  themes <- themes[!is.na(themes) & nzchar(themes)]
  gsub("\n[ ]*", " ", themes)
}

capitalize_first <- function(s) {
  if (!length(s) || !nzchar(s)) {
    return(s)
  }
  paste0(toupper(substr(s, 1L, 1L)), substring(s, 2L))
}

# The reference a footer prints for model `idx`: the spanner label when
# the dispatcher stamped one (user-supplied `model_labels` / list
# names), the default name of the language otherwise ("Model <idx>",
# "Modele <idx>"), which the spanner shows too. `fmt` resolves that
# default: `.spicy_fmt_en()` for a sentence that stays English.
.model_ref <- function(frames, idx, fmt = spicy_fmt) {
  frames[[idx]]$info$model_label %||% fmt("label_model_name", idx)
}

# One per-model footer sentence: "<label>: <text>". The default label IS
# "Model <idx>", so tables without custom labels render byte-identical
# to the historical "Model %d: %s" template.
.model_line <- function(frames, idx, text) {
  spicy_fmt(
    "note_model_line",
    .model_ref(frames, idx),
    .after_label_case(frames, text)
  )
}

# The sentence of the one model of a table that says it. In a table of
# outcomes from fitted models it names its outcome ("G: GEE working
# correlation: ..."), as every sentence of one model of several does; any
# other table keeps it bare, as before.
.lone_model_text <- function(frames, idx, text) {
  if (length(frames) > 1L && isTRUE(frames[[idx]]$info$extras$outcome_line)) {
    .model_line(frames, idx, text)
  } else {
    text
  }
}

# A sentence after the name of a model or of an outcome, "Model 1:
# p-values ...", "Death: adjusted for age.", takes a lower-case initial
# (`.case_after_label()`), unless it opens with a label of the table.
.after_label_case <- function(frames, text) {
  .case_after_label(
    text,
    .note_label_heads(frames),
    headers = .note_label_headers(frames)
  )
}

# A sentence of the inference or of the description of the models, said by
# the models `idx` (`texts[k]` by model `idx[k]`). Bare when every model of
# the table says the same thing; otherwise each distinct sentence opens
# with the models it holds for ("Model 1, Model 3: P-values: ..."), the
# convention of the AME and selection notes. A sentence that holds for one
# model of two must say which: printed bare beside an lm, the Wald z line
# of an lmer read as the test of the lm column too.
.note_lines_by_model <- function(frames, idx, texts) {
  if (length(idx) == length(frames) && length(unique(texts)) == 1L) {
    return(texts[[1L]])
  }
  lines <- vapply(
    unique(texts),
    function(t) {
      refs <- vapply(
        idx[texts == t],
        function(i) .model_ref(frames, i),
        character(1)
      )
      # Names that hold a comma ("LSDV, CR1") are joined by a semicolon,
      # as the items of the standard-errors sentence are.
      spicy_fmt(
        "note_model_line",
        .join_note_vars(refs),
        .after_label_case(frames, t)
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
  paste(lines, collapse = "\n")
}

# `fit_stats_layout = "note"`: the fit statistics of each model as one
# sentence at the head of the paragraph of the sample, "N = 200, R^2 =
# 0.42, AIC = 512.3.", opened by the name of the model when the table has
# several (`refs`). Read from the aligned fit statistics as the rows of
# the body would be (`build_fit_stats_rows()`): a statistic a model does
# not have is left out of its sentence, and a model with none has no
# sentence. The items take a comma, and a semicolon in every sentence as
# soon as one item of one model holds a comma (a decimal comma, the df of
# a change test). `several`: the call has several models, so each
# sentence is opened by its model's name even when only one has fit
# statistics (a single multinomial model has one sentence, unnamed).
.reg_fit_stats_note <- function(
  aligned,
  show_fit_stats,
  model_ids,
  refs,
  digits,
  fit_digits,
  ic_digits,
  p_digits,
  decimal_mark,
  several = length(model_ids) > 1L,
  labels = NULL
) {
  fs <- aligned$fit_stats_aligned
  if (!length(show_fit_stats)) {
    return(NULL)
  }
  item <- function(label, value) spicy_fmt("note_fit_stat_item", label, value)
  blank <- aligned$blank_fit_stats_models %||% character(0)
  per_model <- list()
  owner <- integer(0)
  for (k in seq_along(model_ids)) {
    m_id <- model_ids[[k]]
    if (m_id %in% blank) {
      next
    }
    sub <- if (is.data.frame(fs)) {
      fs[fs$model_id == m_id, , drop = FALSE]
    } else {
      data.frame()
    }
    items <- character(0)
    for (tk in show_fit_stats) {
      if (identical(tk, "fixed_effects")) {
        fv <- (aligned$fixef_by_model %||% list())[[m_id]]
        fv <- vapply(fv, .reg_group_label, character(1), labels = labels)
        if (length(fv)) {
          items <- c(
            items,
            spicy_fmt("note_fit_fixed_effects", paste(fv, collapse = ", "))
          )
        }
        next
      }
      if (identical(tk, "n_groups")) {
        ng <- (aligned$n_groups_by_model %||% list())[[m_id]]
        for (fct in names(ng)) {
          items <- c(
            items,
            item(
              spicy_fmt("fitstat_n_groups", .reg_group_label(fct, labels)),
              .fmt_count(ng[[fct]])
            )
          )
        }
        next
      }
      if (!nrow(sub) || !tk %in% names(sub) || is.na(sub[[tk]][1L])) {
        next
      }
      txt <- paste0(
        format_fit_stat_value(
          tk,
          sub[[tk]][1L],
          digits = digits,
          fit_digits = fit_digits,
          ic_digits = ic_digits,
          p_digits = p_digits,
          decimal_mark = decimal_mark
        ),
        .format_df_suffix(.nested_test_df(tk, sub), decimal_mark)
      )
      lab <- if (identical(tk, "nobs")) {
        spicy_str("note_fit_nobs")
      } else {
        fit_stat_label(tk, sub, decimal_mark)
      }
      items <- c(items, item(lab, trimws(txt)))
    }
    if (!length(items)) {
      next
    }
    per_model <- c(per_model, list(items))
    owner <- c(owner, k)
  }
  if (!length(per_model)) {
    return(NULL)
  }
  sep <- spicy_str(
    if (any(grepl(",", unlist(per_model), fixed = TRUE))) {
      "note_list_sep_semicolon"
    } else {
      "note_list_sep_comma"
    }
  )
  named <- several || length(per_model) > 1L
  out <- vapply(
    seq_along(per_model),
    function(j) {
      body <- capitalize_first(paste(per_model[[j]], collapse = sep))
      if (named) {
        body <- spicy_fmt(
          "note_model_line",
          refs[[owner[[j]]]],
          .case_after_label(body, refs)
        )
      }
      paste0(body, ".")
    },
    character(1)
  )
  paste(out, collapse = " ")
}

# "Rows with missing values removed: 5.": the rows each model left out
# for a missing value, as its fit records them (`.n_rows_missing()`).
# One sentence when the models agree, else one per model that removed
# rows. Silent when no model removed any or the fit does not say.
build_missing_rows_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  n <- vapply(
    frames,
    function(f) {
      if (!is.null(f$info$extras$mi)) {
        return(f$info$extras$mi$n_missing)
      }
      .n_rows_missing(attr(f, "fit", exact = TRUE))
    },
    numeric(1)
  )
  idx <- which(n > 0)
  if (length(idx) == 0L) {
    return(NULL)
  }
  texts <- vapply(
    idx,
    function(i) spicy_fmt("note_rows_missing_removed", n[[i]]),
    character(1)
  )
  .note_lines_by_model(frames, idx, texts)
}

# The rows a fit removed for a missing value, read from its own record:
# `na.action()`, else the attribute of its model frame (betareg, pscl,
# flexsurv, glmmTMB), rms's "delete" list read for its rows. 0 when the
# fit records none, NA when the record mixes in other removals
# (.fixest_rows_missing()). Never the rows of the data minus nobs():
# weights of zero, the events of a Cox model and the weighted size of a
# survey fit would count as missing.
.n_rows_missing <- function(fit) {
  if (is.null(fit)) {
    return(0)
  }
  if (inherits(fit, "fixest")) {
    return(.fixest_rows_missing(fit))
  }
  na <- tryCatch(stats::na.action(fit), error = function(e) NULL)
  if (is.null(na)) {
    mf <- tryCatch(
      suppressWarnings(stats::model.frame(fit)),
      error = function(e) NULL
    )
    na <- if (is.data.frame(mf)) attr(mf, "na.action")
  }
  if (inherits(na, "delete")) {
    na <- na[["omit"]]
  }
  length(na)
}


# Frame-aware sibling of build_regression_type_footer_block().
# Reads from frame$info$extras$title_prefix instead of extract$title_prefix.
# Logic and output are identical; byte-equivalence is tested in
# tests/testthat/test-renderer_migration_footer_simple.R.
#
# The footer-block builders were migrated one at a time, each with its
# own byte-equivalence gate; every one now has a _from_frames sibling
# and the dispatcher that consumed legacy extracts is gone.
build_regression_type_footer_block_from_frames <- function(
  frames,
  decimal_mark = NULL
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # Phase 7b: preserve the engine-supplied acronym casing. The legacy
  # tolower() clobbered "(GAM)" / "(M-estimator)" / "(OLS)" that
  # per-class methods set deliberately. For sentence-leading positions
  # we apply capitalize_first(); for mid-sentence positions (after
  # "Model 1:") we only lowercase the FIRST character so the title
  # reads naturally without losing acronyms further in.
  types <- .table_title_prefixes(frames)
  # Decision 42: the single-model and same-family arms translate (the
  # prefix through the bridge, the plural through its whole-sentence
  # key), and so does the mixed-family arm when every type has a
  # translation. Otherwise the mixed-family arm at the end stays English
  # wholesale -- coherent or nothing -- including its default model
  # names, its line TEMPLATE and its separator: `.spicy_fmt_en()` and
  # `.spicy_str_en()` bypass the language so a French name, NBSP colon or
  # semicolon never lands inside the English fallback sentence. The
  # plural English arm routes through the registry too, so a
  # `spicy.labels` override of `note_type_models` works in English, as
  # `spicy_labels()` advertises.
  disp <- .title_prefix_display(types[1], decimal_mark)
  # The English arms write the tau of a quantile regression with the
  # table's decimal mark; `types` keeps the keys for the comparisons.
  types_en <- vapply(
    types,
    .prefix_with_mark,
    character(1),
    decimal_mark = decimal_mark,
    USE.NAMES = FALSE
  )
  if (length(types) == 1L) {
    if (!is.null(disp)) {
      return(paste0(capitalize_first(disp), "."))
    }
    return(paste0(capitalize_first(types_en[1]), "."))
  }
  if (length(unique(types)) == 1L) {
    # A title that already names a model has a plural of its own
    # (.spicy_title_plural_table()): "Generalized additive model (GAM)
    # models." would name the model twice.
    lang <- if (is.null(disp)) {
      "en"
    } else {
      .spicy_language_option(getOption("spicy.language", "en"))
    }
    if (grepl("GAM", types[1], fixed = TRUE)) {
      gam_title <- if (identical(lang, "en")) types_en[1] else disp
      return(paste0(capitalize_first(.gam_title_plural(gam_title, lang)), "."))
    }
    plural <- .spicy_title_plural_table(lang)[types[1]]
    if (length(plural) == 1L && !is.na(plural)) {
      return(paste0(unname(plural), "."))
    }
    if (!is.null(disp)) {
      return(spicy_fmt("note_type_models", lowercase_first(disp)))
    }
    return(.spicy_fmt_en("note_type_models", capitalize_first(types_en[1])))
  }
  # Decision 42, amended 2026-11-14: the rest of the note is in the
  # language of the table, so a mixed list is too when every type has a
  # translation ("Modele 1 : regression lineaire ; ..."). One type
  # without keeps the list English wholesale, below. Models of one type
  # share an item, after their names, in the order of the first column of
  # each ("A, B, C: linear mixed-effects regression; D: linear
  # regression."), as the standard-errors sentence groups them.
  by_type <- function(texts, fmt, str) {
    refs <- vapply(
      seq_along(texts),
      function(i) .model_ref(frames, i, fmt),
      character(1)
    )
    per <- vapply(
      unique(texts),
      function(t) {
        fmt("note_model_line", .join_note_vars(refs[texts == t], str), t)
      },
      character(1),
      USE.NAMES = FALSE
    )
    paste0(paste(per, collapse = str("note_type_models_sep")), ".")
  }
  disps <- lapply(types, .title_prefix_display, decimal_mark = decimal_mark)
  if (!any(vapply(disps, is.null, logical(1)))) {
    return(by_type(
      vapply(disps, lowercase_first, character(1)),
      spicy_fmt,
      spicy_str
    ))
  }
  by_type(
    vapply(types_en, lowercase_first, character(1), USE.NAMES = FALSE),
    .spicy_fmt_en,
    .spicy_str_en
  )
}


# Lowercase only the first character of a string (the inverse of
# capitalize_first()). Used to make a title read naturally in
# mid-sentence position ("Model 1: linear regression") while
# preserving any acronyms further in the string. Titles that START
# with a proper noun (Cox, Poisson, Weibull, ...) keep their capital:
# "Hierarchical Cox proportional hazards regression", "Model 1:
# Poisson regression" -- lowercasing a surname is a typo, not style.
# So does a title that starts with an acronym ("IV regression (2SLS)").
# "Gamma" is the name of a distribution, not of a person: mid-title it
# is "gamma regression". The standard-error labels do not go through it:
# they are stored in their final case (`.note_std_errors()`).
#
# The same function gives a sentence of a note its case after a label
# ("Model 1: p-values ..."): `.case_after_label()`. The first word is read
# without what follows it, a hyphen, an apostrophe or a punctuation mark
# ("ICC:", "AIC,", "SE(ELPD)", "Cram\u00E9r's V"). A word of one capital is a
# symbol ("N = 1200", "R\u00B2", "F-test", "C-index"), unless it is a word
# of the language (`lang`): "A" and "I" in English, "A", "\u00C0" and "Y"
# in French, or an elided article ("L'effectif"). The p, t, z and g of
# "p-values", "t-test", "z-test" and "g-computation" are lowercase symbols,
# as spicy writes them inside a sentence.
lowercase_first <- function(s, lang = .spicy_language_code()) {
  if (!length(s) || is.na(s) || !nzchar(s)) {
    return(s)
  }
  proper <- c(
    "Cox",
    "Poisson",
    "Weibull",
    "Bayesian",
    "Tweedie",
    "Gaussian",
    "Gompertz",
    "Rayleigh",
    "Student",
    "Conway",
    "Bell",
    "Royston",
    "Heckman",
    "Tobit",
    "Firth",
    # The names that open a sentence of a note: a method, a test, a
    # correction, an estimator or a measure.
    "Wald",
    "Satterthwaite",
    "Kenward",
    "Huber",
    "Newey",
    "Driscoll",
    "Conley",
    "Kaplan",
    "Efron",
    "Breslow",
    "Fisher",
    "Pearson",
    "Welch",
    "Wilson",
    "Yates",
    "Holm",
    "Hochberg",
    "Hommel",
    "Bonferroni",
    "Benjamini",
    "Korn",
    "Shah",
    "Hyndman",
    "Cram\u00E9r",
    "Kendall",
    "Stuart",
    "Somers",
    "Goodman",
    "Spearman",
    "Wilcoxon",
    "Mann",
    "Kruskal",
    "Tukey",
    "Nakagawa",
    "Tjur",
    "McFadden",
    "Nagelkerke",
    # A covariance structure that bears a name.
    "Toeplitz"
  )
  word <- regmatches(
    s,
    regexpr("^[\\p{L}\\p{N}\u00B2\u00B3\u00B9\u2070-\u209F]+", s, perl = TRUE)
  )
  if (!length(word)) {
    return(s)
  }
  rest <- substr(s, nchar(word) + 1L, nchar(s))
  lower <- function() paste0(tolower(substr(s, 1L, 1L)), substring(s, 2L))
  # An acronym, its plural included ("CIs").
  if (
    word %in%
      proper ||
      grepl("^\\p{Lu}{2,}[\\p{Lu}\\p{N}]*s?$", word, perl = TRUE)
  ) {
    return(s)
  }
  if (
    !grepl(
      "^\\p{Lu}[\\p{N}\u00B2\u00B3\u00B9\u2070-\u209F]*$",
      word,
      perl = TRUE
    )
  ) {
    return(lower())
  }
  words <- if (identical(lang, "fr")) c("A", "\u00C0", "Y") else c("A", "I")
  lowercase_symbol <- (word %in%
    c("P", "T", "Z") &&
    grepl("^(-|[[:space:]]\\p{Ll})", rest, perl = TRUE) &&
    !startsWith(rest, "-squared")) ||
    (word == "G" && startsWith(rest, "-computation"))
  if (word %in% words || lowercase_symbol || grepl("^['\u2019]", rest)) {
    return(lower())
  }
  s
}

# A sentence of a note after a label ("Model 1: p-values ..."): its first
# word in lower case (`lowercase_first()`), unless the sentence opens with
# a label itself (`heads`: the names of the models, of the outcomes, the
# headers and the labels the table shows), which keeps the case it was
# given ("Panel 1: Death: logistic regression"). A label opens the sentence
# when a punctuation mark follows it, or nothing, or the word that joins
# two labels and another label ("Death and Stroke: ..."). A header the
# user typed (`headers`, from `column_labels`) also opens it when a space
# follows ("Robust SE in parentheses."); a model name followed by a space
# does not ("Adjusted: adjusted for age."). The labels are compared as
# text, never read as patterns.
.case_after_label <- function(
  text,
  heads = character(0),
  headers = character(0)
) {
  if (!length(text) || is.na(text) || !nzchar(text)) {
    return(text)
  }
  headers <- as.character(headers)
  headers <- unique(headers[!is.na(headers) & nzchar(headers)])
  heads <- as.character(c(heads, headers))
  heads <- unique(heads[!is.na(heads) & nzchar(heads)])
  joins <- unique(vapply(
    c(
      "note_list_and_pair",
      "note_list_and_last",
      "note_list_and_last_semicolon"
    ),
    spicy_str,
    character(1)
  ))
  opens <- function(x) {
    for (h in heads[startsWith(x, heads)]) {
      rest <- substr(x, nchar(h) + 1L, nchar(x))
      if (!nzchar(rest) || grepl("^[[:space:]\u00A0]*[:;,.=(]", rest)) {
        return(TRUE)
      }
      if (h %in% headers && grepl("^[[:space:]\u00A0]", rest)) {
        return(TRUE)
      }
      for (j in joins[startsWith(rest, joins)]) {
        if (opens(substr(rest, nchar(j) + 1L, nchar(rest)))) {
          return(TRUE)
        }
      }
    }
    FALSE
  }
  if (opens(text) || .complete_sentence(text)) {
    return(text)
  }
  lowercase_first(text)
}

# The keys of the catalog whose English sentence is complete: a subject
# and a conjugated verb. After a label it keeps its capital in English, as
# Chicago (18th ed., 6.67), APA 7 (6.13) and AMA (11th ed.) write a
# complete sentence after a colon; a fragment takes a lower case. French
# lowers both (Lexique de l'Imprimerie nationale). A sentence whose first
# part is a fragment ("Singular fit: the random-effect structure ...") is
# a fragment.
.COMPLETE_SENTENCE_KEYS <- c(
  "note_battery_missing_count",
  "note_ci_posterior_mixed",
  "note_codebook_unweighted",
  "note_component_not_exp",
  "note_deff_replace",
  "note_design_degf_resid_only",
  "note_design_df_supplied",
  "note_design_df_test_differs",
  "note_design_df_used",
  "note_design_not_estimated",
  "note_design_not_estimated_lonely_psu",
  "note_error_two_step",
  "note_exp_intercept",
  "note_extended_support",
  "note_fallback_re_dropped",
  "note_gloss_smd_multinomial",
  "note_icc_multi_group",
  "note_logistf_wald_z2",
  "note_negative_weights",
  "note_negative_weights_battery",
  "note_negative_weights_no_ci",
  "note_negative_weights_no_test",
  "note_negative_weights_no_test_some",
  "note_nested_ml_refit",
  "note_nested_pairwise",
  "note_outcome_blocks",
  "note_outcomes_fitted_varying_n",
  "note_outcomes_varying_n",
  "note_percent_column",
  "note_percent_row",
  "note_percent_row_svy",
  "note_re_profile_reml",
  "note_smooth_terms_robust",
  "note_uv_common_complete_cases",
  "note_uv_varying_n"
)

# Whether `text` opens with the sentence of a key of
# `.COMPLETE_SENTENCE_KEYS`, in English. The sentence is recognized by the
# template of its key as the catalog gives it now (a `spicy.labels`
# override included), its holes read as any text: the many sites that
# build a note need not carry a mark through to the label.
.complete_sentence <- function(text, lang = .spicy_language_code()) {
  if (!identical(lang, "en") || is.na(text)) {
    return(FALSE)
  }
  for (key in .COMPLETE_SENTENCE_KEYS) {
    # The text between the holes of the template, in order.
    tpl <- strsplit(spicy_str(key), .SPICY_FORMAT_SPEC_RX, perl = TRUE)
    rx <- paste0(
      "^",
      paste(
        .escape_regex(gsub("%%", "%", tpl[[1L]], fixed = TRUE)),
        collapse = ".*?"
      )
    )
    if (grepl(rx, text, perl = TRUE)) {
      return(TRUE)
    }
  }
  FALSE
}

# The labels a sentence of a note may open with in a table of `frames`:
# the name of each model, the outcomes of a table of outcomes, the labels
# of its columns and rows (stamped by build_regression_footer_from_frames()).
.note_label_heads <- function(frames) {
  unlist(lapply(seq_along(frames), function(i) {
    ob <- frames[[i]]$info$extras$outcome_blocks
    c(
      .model_ref(frames, i),
      ob$display,
      ob$outcome,
      frames[[i]]$info$note_heads
    )
  }))
}

# The headers the user typed (`column_labels`), stamped on `frames` by
# build_regression_footer_from_frames(): a sentence that opens with one
# keeps its case even when a space follows it (`.case_after_label()`).
.note_label_headers <- function(frames) {
  unlist(lapply(frames, function(f) f$info$note_headers))
}


# Frame-aware sibling of format_vcov_label(). Reads from
#   frame$info$vcov_label          (Phase 1+: the engine-/class-specific
#                                   already-formatted label, e.g.
#                                   "classical (model-based)",
#                                   "heteroskedasticity-robust (HC2)",
#                                   "Bayesian (posterior covariance)", ...)
#   frame$info$vcov_kind           (the estimator token, read through
#                                   .frame_vcov_kind(): "model" / "HC*"
#                                   / "CR*" / "bootstrap" / etc.)
#   frame$info$extras$cluster_name (was extract$cluster_name)
#   frame$info$class               (was extract$is_glm; derived)
#
# Routing: lm / glm go through the legacy classical/HC*/CR* derivation
# below (so historical snapshots stay byte-stable). All other classes
# use the engine-supplied `vcov_label` verbatim (which the Phase 1+
# methods set thoughtfully -- e.g. `note_vcov_classical_glm` for coxph,
# "heteroskedasticity-robust (HC2)" for estimatr). Every label names the
# estimator under the name the lm and glm arms below give it
# (dev/decisions/2026-11-19-note-inference-labels.md).
format_vcov_label_from_frame <- function(frame) {
  cls <- frame$info$class %||% ""

  # For non-lm/glm classes, the engine-supplied label is authoritative.
  if (!cls %in% c("lm", "glm")) {
    custom_label <- frame$info$vcov_label
    if (
      !is.null(custom_label) &&
        is.character(custom_label) &&
        length(custom_label) == 1L &&
        nzchar(custom_label)
    ) {
      return(custom_label)
    }
  }

  vt <- .frame_vcov_kind(frame)
  cn <- frame$info$extras$cluster_name %||% NA_character_
  is_glm <- identical(cls, "glm")
  # The model-based default, under its canonical name. Guarded by the
  # CLASS as well as the token: this arm names the mechanism that
  # produces an lm / glm standard error. The guard CHANGES what a
  # non-lm/glm frame reaching here without an engine-supplied label
  # renders -- such a frame used to enter this arm and come out
  # "classical (OLS)", so a coxph frame was labeled as ordinary least
  # squares -- and it now falls through to the tail and gets the bare
  # token. No production frame can be in that position (every builder
  # supplies a label and the constructor canonicalizes the kind), so the
  # change is reachable only by hand; it is pinned as such.
  if (.is_model_vcov(vt) && cls %in% c("lm", "glm")) {
    # Phase 7c23 (item c): "Fisher information" is the standard
    # publication-grade name for the glm vcov (the inverse of the
    # expected information matrix; for canonical links equals the
    # inverse Hessian at the MLE). The previous "MLE inverse Hessian"
    # was technically correct but unconventional next to Stata's
    # "OIM" / SAS PROC LOGISTIC's bare "Standard Error" labels.
    # Parallels "classical (OLS)" for lm: both name the underlying
    # mechanism that produces the SE.
    # A weighted lm is weighted least squares (WLS), not OLS.
    return(
      if (is_glm) {
        spicy_str("note_vcov_classical_glm")
      } else if (!identical(frame$info$weights_kind %||% "none", "none")) {
        spicy_str("note_vcov_classical_wls")
      } else {
        spicy_str("note_vcov_classical_lm")
      }
    )
  }
  if (startsWith(vt, "HC")) {
    return(spicy_fmt("note_vcov_hc", vt))
  }
  if (startsWith(vt, "CR")) {
    cluster_part <- if (is.na(cn) || !nzchar(cn)) {
      spicy_str("note_vcov_cluster_vector")
    } else {
      spicy_fmt("note_vcov_cluster_named", cn)
    }
    # CR1S tests on t(G - 1), which its label says. Under `df` and for a
    # pooled model, the sentence on the tests does.
    if (
      identical(vt, "CR1S") &&
        is.null(frame$info$extras$df_set) &&
        is.null(frame$info$extras$mi)
    ) {
      return(spicy_fmt("note_vcov_cr1s", cluster_part))
    }
    return(spicy_fmt("note_vcov_cr", vt, cluster_part))
  }
  # Resampling estimators name the scheme and -- for the bootstrap -- the
  # VALID replicate count (failed replicates are dropped; Stata's
  # bootstrap header reports completed replications). The bare token
  # ("Std. errors: bootstrap.") violated the footer's
  # name-the-estimator-actually-applied principle.
  if (identical(vt, "bootstrap")) {
    n_valid <- frame$info$extras$boot_n_valid %||% NA_integer_
    reps <- if (is.na(n_valid)) {
      ""
    } else {
      spicy_fmt("note_vcov_bootstrap_reps", as.integer(n_valid))
    }
    if (is.na(cn) || !nzchar(cn)) {
      return(spicy_fmt("note_vcov_bootstrap", reps))
    }
    return(spicy_fmt("note_vcov_bootstrap_cluster", reps, cn))
  }
  if (identical(vt, "jackknife")) {
    if (is.na(cn) || !nzchar(cn)) {
      return(spicy_str("note_vcov_jackknife"))
    }
    return(spicy_fmt("note_vcov_jackknife_cluster", cn))
  }
  vt
}


# Frame-aware sibling of build_vcov_footer_block().
build_vcov_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # A model read by its tidier (`fallback`) has no estimator spicy can
  # name: its sentence names the tidier (`.fallback_note()`).
  own <- which(vapply(
    frames,
    function(f) is.null(f$info$extras$fallback),
    logical(1)
  ))
  c(
    if (length(own) > 0L) {
      .note_std_errors(
        vapply(frames[own], format_vcov_label_from_frame, character(1)),
        vapply(own, function(i) .model_ref(frames, i), character(1)),
        bare = length(own) == length(frames)
      )
    },
    .fallback_note(frames)
  )
}

# The standard errors sentence from the label of the estimator of each
# model and the reference that names the model: of the side-by-side
# table, and of the panels of a stacked table (`table_stack()`). `bare =
# FALSE` names the models even when they share one estimator: a panel
# that brings its own note is not among them.
.note_std_errors <- function(labels, refs, bare = TRUE) {
  if (bare && all(labels == labels[1])) {
    return(spicy_fmt("note_std_errors_single", labels[1]))
  }
  # Models with different estimators: one sentence still, each estimator
  # after the models it holds for, in the order of the columns ("Std.
  # errors: Model 1, Model 3: classical (OLS); Model 2:
  # heteroskedasticity-robust (HC3)."), as the p-value sentences group
  # their models (`.note_lines_by_model()`), so the general note stays
  # one paragraph. The names and the items take a semicolon when one of
  # them holds a comma (`.join_note_vars()`). The labels are stored in
  # their final case, a lowercase initial unless they open on a proper
  # name ("Bayesian", "Newey-West"), so they read the same alone and
  # after a model's name.
  per <- vapply(
    unique(labels),
    function(l) {
      spicy_fmt("note_model_line", .join_note_vars(refs[labels == l]), l)
    },
    character(1),
    USE.NAMES = FALSE
  )
  spicy_fmt("note_std_errors_single", .join_note_vars(per))
}


# The sampling design a regression was fitted under, and the degrees of
# freedom its tests actually use.
#
# Before this block, a regression table under a design said neither. Its
# descriptive twin on the same design opens with
#   "N = 200 (weighted 6194). Design: stratified (stype), with finite
#    population correction; degrees of freedom vary by group (49 to 99)."
# while the regression footer said only "Std. errors: Design-based
# (Taylor linearization)." -- so a reader could not tell that the design
# was stratified, nor that the t had 193 degrees of freedom. That is a
# reproducibility gap, not a question of density.
#
# The number is the MODEL's residual df (193), never the design's own
# (197): the second is not what the table tests at, and printing it
# beside a t of the first would make the footer contradict the body.
#
# Two guards, both necessary:
#   * the scheme is described only when `.design_meta_or_null()` could
#     read the design (a two-phase design has no PSU variable to name);
#     otherwise the degrees of freedom are disclosed on their own, since
#     they are the part that makes the table reproducible;
#   * the meta comes from the ANALYTIC design (the frame stashes it),
#     so a fit on 180 of 200 schools is not described by the 200.
build_design_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  parts <- lapply(frames, .design_parts_for_frame)
  idx <- which(!vapply(parts, is.null, logical(1)))
  if (length(idx) == 0L) {
    return(NULL)
  }
  texts <- vapply(parts[idx], .format_design_parts, character(1))
  schemes <- vapply(
    parts[idx],
    function(p) p$scheme %||% NA_character_,
    character(1)
  )
  # Every model of the table on one design, tested at different residual
  # df (two models with different predictors): one sentence, the df of
  # each model after the scheme they share, "...; residual degrees of
  # freedom: 12 (Model 1), 9 (Model 2).".
  if (
    length(idx) == length(frames) &&
      length(idx) > 1L &&
      length(unique(texts)) > 1L &&
      !anyNA(schemes) &&
      length(unique(schemes)) == 1L
  ) {
    items <- vapply(
      idx,
      function(i) {
        spicy_fmt(
          "note_design_degf_resid_item",
          parts[[i]]$df,
          .model_ref(frames, i)
        )
      },
      character(1)
    )
    return(spicy_fmt(
      "note_design_line",
      schemes[[1L]],
      spicy_fmt(
        "note_design_degf_resid_models",
        paste(items, collapse = spicy_str("note_list_sep_comma"))
      )
    ))
  }
  # One bare line when every model says the same thing (one model, or
  # several on one design at the same df); otherwise each line names the
  # models it holds for, so the design of a svyglm is not read as that of
  # the glm beside it.
  .note_lines_by_model(frames, idx, texts)
}


# The prior weights and the offset of each model, one sentence each
# ("Weights: w. Offset: log(t)."), the expressions as the call wrote them.
# The weights of a survey design are said by the design sentence, so a
# design fit gets the offset sentence only. Weights that are all 1, when
# their values can be read, give no sentence. Weights all equal to another
# value do: they leave a linear model's estimates and errors unchanged,
# but they scale the information of a glm or a Cox model. The
# offset is that of the conditional (count, mean) part of the model; for a
# vglm fit, the sentence names the linear predictors it enters
# (.vglm_offset_in()). The offset of another component of the model, the
# scale of a clm, the zero part, the dispersion or the precision, has its
# own sentence. Weights
# or an offset the call holds as values, not as an expression (do.call(),
# rlang::inject()), are said without one ("Weighted fit."), so that a
# model beside a "Weights: w." one is not read as unweighted.
build_weights_offset_footer_block_from_frames <- function(
  frames,
  show_fit_stats = NULL
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # The weights and the offset as `labels` or `note_labels` name their
  # column (.reg_map_note_vars()).
  w <- vapply(
    frames,
    function(f) f$info$weights_note %||% .reg_weights_text(attr(f, "fit")),
    character(1)
  )
  o <- vapply(
    frames,
    function(f) f$info$offset_note %||% .reg_offset_text(attr(f, "fit")),
    character(1)
  )
  # The predictors an offset enters, NA when the sentence need not say it.
  o_in <- vapply(
    frames,
    function(f) .vglm_offset_in(attr(f, "fit")),
    character(1)
  )
  # `keys`: the sentence with the expression, then the one without; with
  # `where`, the same two saying where the offset enters.
  lines <- function(txt, keys, where = rep(NA_character_, length(txt))) {
    idx <- which(!is.na(txt))
    if (length(idx) == 0L) {
      return(NULL)
    }
    texts <- vapply(
      idx,
      function(i) {
        holes <- c(txt[[i]][nzchar(txt[[i]])], where[[i]][!is.na(where[[i]])])
        k <- keys[[1L + (txt[[i]] == "") + 2L * (!is.na(where[[i]]))]]
        if (length(holes)) {
          do.call(spicy_fmt, c(list(k), as.list(holes)))
        } else {
          spicy_str(k)
        }
      },
      character(1)
    )
    .note_lines_by_model(frames, idx, texts)
  }
  offset_keys <- c(
    "note_reg_offset",
    "note_reg_offset_unnamed",
    "note_reg_offset_in",
    "note_reg_offset_unnamed_in"
  )
  c(
    lines(w, c("note_reg_weights", "note_reg_weights_unnamed")),
    lines(o, offset_keys, o_in),
    .offset_parameter_lines(frames, show_fit_stats),
    unlist(lapply(names(.reg_interaction_component_blocks()), function(k) {
      txt <- vapply(
        frames,
        function(f) {
          f$info[[paste0(k, "_offset_note")]] %||%
            .reg_component_offset_text(attr(f, "fit"), k)
        },
        character(1)
      )
      where <- vapply(
        frames,
        function(f) .reg_offset_component(attr(f, "fit"), k),
        character(1)
      )
      lines(txt, offset_keys, where)
    }))
  )
}

# The component `k` of a fit as the sentence of its offset names it: the
# scale of a clm in words, the others by the header of their block. NA for
# a fit without the component.
.reg_offset_component <- function(fit, k) {
  if (k == "scale") {
    return(spicy_str("note_offset_scale"))
  }
  block <- .reg_component_parts(fit)[[k]]$block
  if (is.null(block)) {
    return(NA_character_)
  }
  spicy_fmt("note_offset_component", .reg_block_label(block))
}

# The rows of the second parameter of a vglm fit (theta, alpha, phi, sigma)
# whose linear predictor receives the offset: the parameter then varies with
# the offset, and the row gives its value where the offset is 0.
.offset_parameter_lines <- function(frames, show_fit_stats) {
  texts <- vapply(
    frames,
    function(f) {
      rows <- intersect(
        show_fit_stats,
        .vglm_offset_parameters(attr(f, "fit"))
      )
      if (length(rows) == 0L) {
        return(NA_character_)
      }
      spicy_fmt(
        "note_offset_parameter",
        .join_and(vapply(rows, fit_stat_label, character(1)))
      )
    },
    character(1)
  )
  idx <- which(!is.na(texts))
  if (length(idx)) .note_lines_by_model(frames, idx, texts[idx])
}

# An expression of a call as the note prints it: `d$w` and `d[["w"]]` read
# `w`, a one-sided formula (`~w`, fixest) loses its tilde. NA for a value
# that is not an expression (a vector put in the call by do.call()).
.reg_call_expr_text <- function(e) {
  strip <- function(e) {
    if (!is.call(e)) {
      return(e)
    }
    if (identical(e[[1L]], as.name("$")) && length(e) == 3L) {
      return(as.name(as.character(e[[3L]])))
    }
    if (
      identical(e[[1L]], as.name("[[")) &&
        length(e) == 3L &&
        is.character(e[[3L]])
    ) {
      return(as.name(e[[3L]]))
    }
    for (i in seq_along(e)[-1L]) {
      if (!is.null(e[[i]])) {
        e[[i]] <- strip(e[[i]])
      }
    }
    e
  }
  if (
    inherits(e, "formula") || (is.call(e) && identical(e[[1L]], as.name("~")))
  ) {
    e <- e[[length(e)]]
  }
  if (!is.name(e) && !is.call(e)) {
    return(NA_character_)
  }
  # An expression strip() cannot walk (an empty argument, `x[, 1]`) is
  # printed as written.
  e <- tryCatch(strip(e), error = function(err) e)
  paste(deparse(e, width.cutoff = 500L), collapse = " ")
}

# The weights of a fit outside a survey design, as its call wrote them ("" when
# the call holds their values, not an expression); NA without weights, or
# with weights that are all 1. The `weights` of nlme's lme()
# and gls() is a variance function, not prior weights: no sentence. A brms
# fit writes its weights in the formula, `y | weights(w) ~ x`.
.reg_weights_text <- function(fit) {
  # A bundle of fits (table_regression_uv(), table_regression_outcomes())
  # fits every model with the same weights column, which it keeps. The
  # note names it whatever its values: the user gave it.
  if (inherits(fit, "spicy_screen")) {
    if (is.null(fit$weights)) {
      return(NA_character_)
    }
    return(.reg_call_expr_text(as.name(fit$weights)))
  }
  # The multivariable model of table_regression_uv() carries the column.
  screen_w <- attr(fit, "spicy_weights", exact = TRUE)
  if (!is.null(screen_w)) {
    return(.reg_call_expr_text(as.name(screen_w)))
  }
  if (is.null(fit) || .is_design_fit(fit) || inherits(fit, c("lme", "gls"))) {
    return(NA_character_)
  }
  e <- if (inherits(fit, "brmsfit")) {
    # A formula that cannot be walked: the sentence without a name.
    tryCatch(.brms_weights_expr(fit), error = function(err) "")
  } else {
    cl <- tryCatch(stats::getCall(fit), error = function(e) NULL)
    # `[[` with `exact`: `$` partial-matches, and glmrob's `weights.on.x`
    # read as weights.
    if (is.call(cl)) cl[["weights", exact = TRUE]]
  }
  if (is.null(e)) {
    return(NA_character_)
  }
  vals <- tryCatch(
    stats::model.frame(fit)[["(weights)"]],
    error = function(e) NULL
  )
  if (!is.numeric(vals) && is.numeric(e)) {
    vals <- e
  }
  if (is.numeric(vals) && all(vals == 1, na.rm = TRUE)) {
    return(NA_character_)
  }
  txt <- .reg_call_expr_text(e)
  if (is.na(txt)) "" else txt
}

# The expression of the weights() term of a brms formula's response
# (`y | weights(w) ~ x` gives `w`), NULL without one.
.brms_weights_expr <- function(fit) {
  f <- tryCatch(fit$formula$formula, error = function(e) NULL)
  find <- function(e) {
    if (!is.call(e)) {
      return(NULL)
    }
    if (identical(e[[1L]], as.name("weights"))) {
      return(e[[2L]])
    }
    for (a in as.list(e)[-1L]) {
      if (!is.null(r <- find(a))) return(r)
    }
  }
  if (inherits(f, "formula") && length(f) == 3L) find(f[[2L]])
}

# The offset of a fit: the offset() terms of its conditional formula, then
# the `offset =` argument of its call, joined by " + "; NA without one, ""
# when the call holds its values. plm() and flac() leave it out of the fit, and
# mblogit() that of its formula: their frames say so (.plm_warn_offset(),
# .flac_warn_offset(), .mblogit_warn_offset()).
.reg_offset_text <- function(fit) {
  if (is.null(fit) || inherits(fit, "plm") || .flac_offset_left_out(fit)) {
    return(NA_character_)
  }
  tt <- if (inherits(fit, c("zeroinfl", "hurdle"))) {
    fit$terms$count
  } else if (inherits(fit, "betareg")) {
    .betareg_part(fit, "terms", "mean")
  } else {
    # brms has no terms() method: the formula of the fit is read.
    x <- if (inherits(fit, "brmsfit")) fit$formula$formula else fit
    tryCatch(suppressWarnings(stats::terms(x)), error = function(e) NULL)
  }
  out <- if (!inherits(fit, "mblogit")) .terms_offset_exprs(tt)
  cl <- tryCatch(stats::getCall(fit), error = function(e) NULL)
  if (is.call(cl) && !is.null(cl$offset) && !.rms_offset_left_out(fit)) {
    out <- c(out, .reg_call_expr_text(cl$offset))
  }
  .join_offset_exprs(out)
}

# The offset() terms of the component `k` of a fit (.reg_component_parts()),
# NA without one.
.reg_component_offset_text <- function(fit, k) {
  .join_offset_exprs(.terms_offset_exprs(.reg_component_parts(fit)[[k]]$tt))
}

# The expressions of the offset() terms of `tt`.
.terms_offset_exprs <- function(tt) {
  if (!inherits(tt, "terms") || !length(attr(tt, "offset"))) {
    return(character(0))
  }
  v <- as.list(attr(tt, "variables"))[-1L]
  vapply(
    v[attr(tt, "offset")],
    function(e) .reg_call_expr_text(e[[2L]]),
    character(1)
  )
}

# An offset held as values gives the sentence without an expression ("").
.join_offset_exprs <- function(out) {
  if (length(out) == 0L) {
    return(NA_character_)
  }
  if (anyNA(out)) "" else paste(unique(out), collapse = " + ")
}


# The design of a fit as the note describes it: the scheme (NULL when the
# design cannot be read, as a two-phase design) and the residual df its
# tests use. NULL for a fit without a design.
.design_parts_for_frame <- function(frame) {
  df <- frame$info$extras$design_degf_resid
  if (is.null(df) || length(df) != 1L || !is.finite(df)) {
    return(NULL)
  }
  meta <- frame$info$extras$design_meta
  list(
    scheme = if (!is.null(meta)) .design_scheme_parts(meta),
    df = as.integer(df)
  )
}

.format_design_parts <- function(p) {
  if (is.null(p$scheme)) {
    return(spicy_fmt("note_design_degf_resid_only", p$df))
  }
  spicy_fmt(
    "note_design_line",
    p$scheme,
    spicy_fmt("note_design_degf_resid", p$df)
  )
}


# The AIC row of a design-based fit is survey's design-based AIC (Lumley
# and Scott: the deviance plus twice the sum of the Rao-Scott
# eigenvalues), not a likelihood AIC, while the row and the abbreviation
# both say "AIC". The note says which it is, and, when the table also
# shows the likelihood AIC of a fit without a design, that the two do
# not compare.
build_design_aic_footer_block_from_frames <- function(
  frames,
  show_fit_stats = NULL
) {
  if (!is.list(frames) || !"aic" %in% show_fit_stats) {
    return(NULL)
  }
  has_aic <- vapply(
    frames,
    function(f) isTRUE(is.finite(f$info$fit_stats$aic)),
    logical(1)
  )
  is_design <- vapply(
    frames,
    function(f) {
      (f$info$class %||% "") %in% c("svyglm", "svyolr", "svycoxph")
    },
    logical(1)
  )
  if (!any(has_aic & is_design)) {
    return(NULL)
  }
  spicy_str(
    if (any(has_aic & !is_design)) {
      "note_design_aic_mixed"
    } else {
      "note_design_aic"
    }
  )
}


# CI-method disclosure. Profile-likelihood CIs are a CI-ONLY refinement -- the
# point estimate, SE, statistic and p-value all stay Wald -- and are NOT
# reconstructable as est +/- z * SE, so the method is stated here (APA 7 /
# SAMPL / STROBE all require disclosing how uncertainty was computed; matches
# parameters::model_parameters). The note fires only when a model's CIs are
# ACTUALLY profile: ci_method == "profile" under a model-based vcov -- a robust
# vcov takes precedence (its Wald-robust CIs are used, no note). The validator
# guarantees ci_method == "profile" reaches only glm / polr / clm.
build_ci_method_footer_block_from_frames <- function(
  frames,
  show_columns = character(0),
  decimal_mark = "."
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # The coverage quoted in a note is display text like the header it
  # glosses: its decimal point follows `decimal_mark` (decision 27), and
  # it is produced by the SAME helper the header uses. A local `format()`
  # here read `options(OutDec)` instead, so a session set to a comma
  # printed the header "97.5% CI" over the note "97,5% CIs: profile
  # likelihood." in a table that had asked for a point -- and, under that
  # same session, the Lancet substitution below found no point left to
  # replace. `.ci_pct_display()` is `.ci_pct_str()`'s display twin: the
  # header's pinned digits, then the reader's mark.
  .pct <- function(idx) {
    .ci_pct_display(frames[[idx]]$info$ci_level %||% 0.95, decimal_mark)
  }
  lines <- character(0)
  is_profile <- vapply(
    frames,
    function(f) {
      (identical(f$info$ci_method, "profile") ||
        isTRUE(f$info$extras$profile_failed)) &&
        .is_model_vcov(.frame_vcov_kind(f))
    },
    logical(1)
  )
  # Each sentence names the models it holds for when another model of the
  # table has intervals of another kind (`.note_lines_by_model()`).
  if (any(is_profile)) {
    lines <- c(
      lines,
      .note_lines_by_model(
        frames,
        which(is_profile),
        vapply(
          which(is_profile),
          function(k) .ci_profile_note(frames[[k]], .pct(which(is_profile)[1])),
          character(1)
        )
      )
    )
  }
  # Percentile bootstrap CIs (G5): a CI-only refinement of the bootstrap
  # replicates; the replicate count already sits on the Std. errors line.
  is_bperc <- vapply(
    frames,
    function(f) {
      identical(f$info$ci_method, "boot_percentile") &&
        identical(.frame_vcov_kind(f), "bootstrap")
    },
    logical(1)
  )
  if (any(is_bperc)) {
    lines <- c(
      lines,
      .note_lines_by_model(
        frames,
        which(is_bperc),
        rep(
          spicy_fmt("note_ci_bootstrap_percentile", .pct(which(is_bperc)[1])),
          sum(is_bperc)
        )
      )
    )
  }
  # Bayesian credible intervals in a MIXED table: the shared column
  # header stays "95% CI" (only all-posterior tables relabel to
  # "CrI" / "HDI"), so the Bayesian models' intervals are disclosed
  # per model here -- composing with, not suppressing, the profile /
  # bootstrap lines of the frequentist models above. Gated on the ci
  # column actually being displayed (the compact multi-model default
  # shows none): the publication table stays lean. (posterior_hdi
  # cannot appear in a mixed table: the hdi gate is all-Bayesian.)
  is_post <- vapply(
    frames,
    function(f) {
      (f$info$ci_method %||% "") %in%
        c("posterior_quantile", "posterior_hdi")
    },
    logical(1)
  )
  if (
    any(c("ci", "ame_ci") %in% show_columns) &&
      any(is_post) &&
      !all(is_post)
  ) {
    lines <- c(
      lines,
      vapply(
        which(is_post),
        function(k) {
          .model_line(frames, k, spicy_fmt("note_ci_posterior_mixed", .pct(k)))
        },
        character(1)
      )
    )
  }
  if (length(lines) == 0L) {
    return(NULL)
  }
  paste(lines, collapse = "\n")
}


# The intervals of a model under `ci_method = "profile"`. The rows of an
# ordinal model that no engine profiles keep their Wald interval: its
# thresholds and, in a clm fit, its non-proportional and scale effects (a
# vglm fit profiles the non-proportional ones). All do when the profile
# failed (`.record_profile_failure()`).
.ci_profile_note <- function(frame, pct) {
  cf <- frame$coefs
  v <- cf$parent_var[cf$estimate_type %in% "B" & !is.na(cf$estimate)]
  is_clm <- identical(frame$info$class, "clm")
  blocks <- c(
    .REG_BLOCK_THRESH,
    if (is_clm) c(.REG_BLOCK_NPO, .REG_BLOCK_SCALE)
  )
  failed <- isTRUE(frame$info$extras$profile_failed)
  if (!any(v %in% blocks) && !failed) {
    return(spicy_fmt("note_ci_profile", pct))
  }
  if (all(v %in% blocks) || failed) {
    return(spicy_fmt("note_ci_wald", pct))
  }
  keys <- c(
    "note_ci_wald_thresholds",
    "note_ci_wald_npo",
    "note_ci_wald_scale"
  )[seq_along(blocks)]
  wald <- vapply(
    keys[blocks %in% v],
    spicy_str,
    character(1),
    USE.NAMES = FALSE
  )
  spicy_fmt("note_ci_profile_wald", pct, .join_and(wald))
}


# The inference of the coefficient rows of a logistf, flic or flac fit
# (R/regression_frame_logistf.R): its p-values and intervals are those of
# the fit, the profile (penalized) likelihood unless every row is Wald;
# the rows a profile left out say so; and its AME, Wald by the delta
# method, differs from them. Silent for a fit whose rows are all Wald.
build_logistf_inference_footer_block_from_frames <- function(
  frames,
  show_columns = character(0),
  decimal_mark = "."
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  coef_shown <- any(c("p", "ci", "t") %in% show_columns)
  texts <- vapply(
    frames,
    function(f) {
      li <- f$info$extras$logistf_inference
      if (is.null(li) || isTRUE(li$all_wald)) {
        return(NA_character_)
      }
      pct <- .ci_pct_display(f$info$ci_level %||% 0.95, decimal_mark)
      word <- spicy_str(
        if (identical(li$profile, "penalized")) {
          "note_method_profile_penalized"
        } else {
          "note_method_profile_likelihood"
        }
      )
      out <- character(0)
      if (coef_shown) {
        out <- c(
          out,
          if (length(li$wald_terms)) {
            spicy_fmt(
              "note_logistf_inference_wald",
              pct,
              word,
              .join_note_vars(li$wald_terms)
            )
          } else {
            spicy_fmt("note_logistf_inference", pct, word)
          },
          if (length(li$none_terms)) {
            spicy_fmt(
              "note_logistf_not_computed",
              .join_note_vars(li$none_terms)
            )
          },
          # The statistic column is a likelihood-ratio chi-square on 1
          # df: the one of a Wald row is z^2.
          if (length(li$wald_terms) && "t" %in% show_columns) {
            spicy_fmt(
              "note_logistf_wald_z2",
              .style_header("symbol_chi_sq_lr")
            )
          }
        )
      }
      if (any(f$coefs$estimate_type == "ame" & !is.na(f$coefs$estimate))) {
        out <- c(out, spicy_str("note_ame_delta_wald"))
      }
      if (length(out) == 0L) NA_character_ else paste(out, collapse = " ")
    },
    character(1)
  )
  idx <- which(!is.na(texts))
  if (length(idx) == 0L) {
    return(NULL)
  }
  # Said by model, a sentence follows a colon ("Model 3: p-values ..."),
  # as the other sentences by model do ("ML: logistic regression"): its
  # first word takes a lower-case initial (`.case_after_label()`, which keeps
  # an acronym, "AME", and a complete sentence in English).
  by_model <- length(idx) != length(frames) ||
    length(unique(texts[idx])) > 1L
  if (by_model) {
    texts[idx] <- vapply(
      texts[idx],
      .case_after_label,
      character(1),
      USE.NAMES = FALSE
    )
  }
  .note_lines_by_model(frames, idx, texts[idx])
}


# The generalized VIF of the `vif` column, under its header, when a term of
# several coefficients shows one (`displayed_parent_vars`: the terms `keep`
# and `drop` leave, NULL for all), and what it leaves out: the terms of an
# interaction, the selection equation of a selection model. Sentences
# apart, which `table_stack()` merges each on its own.
build_vif_footer_block_from_frames <- function(
  frames,
  show_columns,
  column_labels = NULL,
  displayed_parent_vars = NULL
) {
  if (!"vif" %in% show_columns) {
    return(NULL)
  }
  header <- c(column_labels, vif = .style_header("header_vif"))[["vif"]]
  any_frame <- function(f) any(vapply(frames, f, logical(1)))
  several <- function(f) {
    cf <- f$coefs[f$coefs$estimate_type == "vif", ]
    v <- cf$parent_var[cf$df > 1]
    any(v %in% (displayed_parent_vars %||% v))
  }
  c(
    if (any_frame(several)) {
      spicy_fmt("note_vif", header)
    },
    if (any_frame(function(f) isTRUE(f$info$extras$vif_interaction))) {
      spicy_fmt("note_vif_interaction", header)
    },
    if (
      any_frame(function(f) {
        identical(f$info$class, "selection") &&
          "vif" %in% f$coefs$estimate_type
      })
    ) {
      spicy_fmt("note_vif_selection", header)
    }
  )
}


# The abbreviations a regression table displays, defined under the rule of
# the style in force (`.note_abbreviations()`, R/table_helpers.R), in the
# order a reader meets them: the headers of the columns -- the tokens of
# `show_columns`, model after model, as `build_column_spec()` lays them
# out -- then the rows of the random-effects block, then the fit-statistic
# rows (`show_fit_stats`, those the table prints). The test statistics are
# never defined. `bounds = TRUE`: the note of the outputs that head the
# bounds of an interval "LL" and "UL" (every one but the console, whose
# cell is "[LL, UL]"), which defines them after the interval.
build_abbreviations_footer_block_from_frames <- function(
  show_columns,
  frames = list(),
  standardized = "none",
  show_fit_stats = character(0),
  re_scale = "sd",
  as_items = FALSE,
  bounds = FALSE,
  relabeled = character(0),
  labels = NULL
) {
  if (!is.list(frames)) {
    frames <- list() # nocov -- every caller passes the list of frames
  }
  # "95% CI", "95% CrI" or "95% HDI": the interval the header names.
  ci_id <- switch(
    .reg_ci_label_key(frames),
    header_ci_label_credible = "cri",
    header_ci_label_hdi = "hdi",
    "ci"
  )
  ci_items <- if (isTRUE(bounds)) {
    as.list(c(ci_id, .abbrev_ci_bounds()[-1L]))
  } else {
    list(ci_id)
  }
  # A per-category AME (ordinal, multinomial) is an effect on the
  # probability of one response category: its definition names that scale
  # and nothing more, when every AME of the table is one. The interpretation
  # guidance -- the sum-to-zero property, the percentage-points reading --
  # lives in the "Ordinal regression tables" article. The two equations of a
  # selection model share the column that carries the response category, and
  # their AME is on no category.
  per_category <- unlist(lapply(frames, function(f) {
    ame <- f$coefs[f$coefs$estimate_type == "ame", ]
    if (nrow(ame) > 0L) {
      !identical(f$info$class, "selection") && any(!is.na(ame$outcome_level))
    }
  }))
  ame <- if (length(per_category) > 0L && all(per_category)) {
    .abbr("ame", term = spicy_str("abbrev_ame_category"))
  } else {
    "ame"
  }
  # The test each model ran for its partial chi-squared: a likelihood-ratio
  # test for glm, coxph, survreg and polr, a Wald test for the mixed models
  # and under a robust variance (regression_partial.R), as the frame
  # records it in `partial_chi2_test`. A mixed model names its test by its
  # class, even when its cells are empty (its data cannot be found); the
  # others by the rows they carry.
  chi2_kind <- vapply(
    frames,
    function(f) {
      if (.is_mixed_frame(f)) {
        return("wald")
      }
      # A model whose cells are all empty names the test it would have
      # run, as its frame records it.
      if (any(f$coefs$estimate_type %in% "partial_chi2")) {
        f$info$extras$partial_chi2_test %||% "lrt"
      } else {
        f$info$extras$partial_chi2_test %||% NA_character_
      }
    },
    character(1)
  )
  # Every partial statistic is defined with the hypothesis of its test,
  # "(Type II)" or "(Type III)": `partial_type`, one per table.
  ptype <- "II"
  for (f in frames) {
    ptype <- f$info$extras$partial_type %||% ptype
  }
  typed <- function(key) spicy_fmt("abbrev_partial_type", spicy_str(key), ptype)
  # The same test as the p-value of a renamed `partial_p` column: one
  # template takes the statistic and the type, so the French can bracket
  # the type inside its parenthesis.
  p_typed <- function(key) {
    spicy_fmt("abbrev_p_of_test", spicy_str(key), ptype)
  }
  # The definitions of a symbol: one, bare, when every model that shows it
  # runs the same test; otherwise one entry of the list per test, its
  # symbol qualified by the models it holds for, "F (Model 2, Model 3) =
  # partial Wald F statistic (Type II)", so that no separator sits inside
  # an entry.
  per_model <- function(id, kind, keys, term = typed) {
    idx <- which(!is.na(kind))
    if (length(unique(kind[idx])) <= 1L) {
      return(list(.abbr(
        id,
        term = term(keys[[if (length(idx)) kind[idx[1L]] else 1L]])
      )))
    }
    refs <- vapply(idx, function(i) .model_ref(frames, i), character(1))
    symbol <- .style_header(.abbrev_registry()[[id]]$symbol)
    lapply(unique(kind[idx]), function(k) {
      .abbr(
        id,
        term = term(keys[[k]]),
        symbol = spicy_fmt(
          "abbrev_symbol_models",
          symbol,
          paste(
            refs[kind[idx] == k],
            collapse = spicy_str("note_list_sep_comma")
          )
        )
      )
    })
  }
  # The method of a standardized beta, and its dummy convention: five
  # methods give visibly different betas (a dummy's refit beta is 0.247
  # where its basic beta is 0.123 on the same fit). A disambiguation, kept
  # under every rule: the gloss names the method by its formula. The
  # four shared methods standardize the outcome of a linear model and leave
  # that of a generalized one on its scale: each has a gloss for both. The
  # method and the scale of the outcome are those the computation recorded
  # in the frame.
  beta_keys <- c(
    refit = "note_beta_refit",
    refit_x = "note_beta_refit_x",
    posthoc = "note_beta_posthoc",
    posthoc_x = "note_beta_posthoc_x",
    basic = "note_beta_basic",
    basic_x = "note_beta_basic_x",
    smart = "note_beta_smart",
    smart_x = "note_beta_smart_x",
    pseudo = "note_beta_pseudo"
  )
  if (!standardized %in% names(beta_keys)) {
    beta_keys <- NULL
  }
  beta_kind <- vapply(
    frames,
    function(f) {
      if (!any(f$coefs$estimate_type %in% "beta")) {
        return(NA_character_)
      }
      method <- .beta_method(f, standardized)
      x_only <- paste0(method, "_x")
      if (
        isFALSE(f$info$extras$standardized_outcome) &&
          x_only %in% names(beta_keys)
      ) {
        x_only
      } else {
        method
      }
    },
    character(1)
  )
  # A method with no gloss of its own keeps the bare definition.
  beta <- per_model("beta", beta_kind, beta_keys, term = function(key) {
    if (is.null(key)) {
      spicy_str("abbrev_beta")
    } else {
      spicy_fmt("abbrev_beta_method", spicy_str(key))
    }
  })
  # An empty column (no model could compute its betas) has none to define.
  if (length(frames) && all(is.na(beta_kind))) {
    beta <- NULL
  }
  chi2_keys <- c(
    lrt = "abbrev_chi2_lrt",
    wald = "abbrev_chi2_wald",
    plrt = "abbrev_chi2_plrt"
  )
  chi2 <- per_model("chi2", chi2_kind, chi2_keys)
  # The partial F cell carries both of its df, "3.45 (2, 28)": the note
  # defines the statistic only, the Wald F of a robust variance
  # (`partial_f_test`, regression_partial.R) by its own name.
  # The HTZ test of an lm or a glm with estimated dispersion under a
  # clubSandwich matrix by its own name too, and the Kenward-Roger test
  # of an lmer fit.
  f_kind <- vapply(
    frames,
    function(f) {
      k <- f$info$extras$partial_f_test
      if (!any(f$coefs$estimate_type %in% "partial_f")) {
        # All its cells empty: the test the frame records, if any.
        return(k %||% NA_character_)
      }
      k <- k %||% "classical"
      if (k %in% c("wald", "htz", "d1", "kr")) k else "classical"
    },
    character(1)
  )
  f_keys <- c(
    classical = "abbrev_f_partial",
    wald = "abbrev_f_partial_wald",
    htz = "abbrev_f_partial_htz",
    d1 = "abbrev_f_partial_d1",
    kr = "abbrev_f_partial_kr"
  )
  partial_f <- per_model("f", f_kind, f_keys)
  # The statistic column of a logistf fit whose rows are profile tests,
  # "LR chi2": the likelihood-ratio chi-square of each coefficient,
  # penalized or not, defined so that it is not read as the partial
  # chi-square of the term.
  lr_kind <- vapply(
    frames,
    function(f) {
      li <- f$info$extras$logistf_inference
      if (is.null(li) || isTRUE(li$all_wald)) NA_character_ else li$profile
    },
    character(1)
  )
  chi2_lr <- if (any(!is.na(lr_kind))) {
    per_model(
      "chi2_lr",
      lr_kind,
      c(penalized = "abbrev_chi2_lr_plrt", likelihood = "abbrev_chi2_lr_lrt"),
      term = spicy_str
    )
  }
  # Whether a model of the table carries rows of the term test `type`.
  has_rows <- function(type) {
    any(vapply(
      frames,
      function(f) any(f$coefs$estimate_type %in% type),
      logical(1)
    ))
  }
  # The definitions of a term-test column renamed `label`: each test it
  # shows, its symbol replaced by the label ("F (Model 2)" becomes
  # "My F (Model 2)"), the p-value of the test for `partial_p`.
  relabel_test <- function(tk, label) {
    # The tests `partial_p` reads in each model.
    p_tests <- lapply(frames, function(f) .partial_p_tests(f$coefs))
    # Two tests under one name have one definition, which names both.
    if (tk == "partial_p" && length(unique(unlist(p_tests))) > 1L) {
      in_p <- function(test) vapply(p_tests, function(x) test %in% x, NA)
      keys <- c(
        f_keys[unique(f_kind[in_p("partial_f")])],
        chi2_keys[unique(chi2_kind[in_p("partial_chi2")])]
      )
      stats <- vapply(keys, spicy_str, character(1))
      stats <- paste(stats, collapse = spicy_str("note_list_or"))
      term <- spicy_fmt("abbrev_p_of_test", stats, ptype)
      return(list(.abbr("f", term = term, symbol = label)))
    }
    its <- switch(
      tk,
      partial_f = partial_f,
      partial_chi2 = chi2,
      c(
        if (has_rows("partial_f")) {
          per_model("f", f_kind, f_keys, term = p_typed)
        },
        if ("partial_chi2" %in% unlist(p_tests)) {
          per_model(
            "chi2",
            ifelse(
              vapply(p_tests, identical, logical(1), "partial_f"),
              NA_character_,
              chi2_kind
            ),
            chi2_keys,
            term = p_typed
          )
        }
      )
    )
    lapply(its, function(it) {
      sym <- .style_header(.abbrev_registry()[[it$id]]$symbol)
      .abbr(
        it$id,
        term = it$term,
        symbol = if (is.null(it$symbol)) {
          label
        } else {
          sub(sym, label, it$symbol, fixed = TRUE)
        }
      )
    })
  }
  f2 <- .abbr("f2", term = typed("abbrev_f2_partial"))
  eta2 <- .abbr("eta2", term = typed("abbrev_eta2_partial"))
  omega2 <- .abbr("omega2", term = typed("abbrev_omega2_partial"))

  items <- list()
  for (f in if (length(frames)) frames else list(NULL)) {
    for (tk in show_columns) {
      # A header the user wrote (`column_labels`) is defined by the user:
      # only the bounds "LL" and "UL" of a relabeled interval remain.
      if (tk %in% relabeled) {
        if (isTRUE(bounds) && (tk == "ci" || endsWith(tk, "_ci"))) {
          items <- c(items, ci_items[-1L])
        }
        # A renamed term test keeps its test and type in the note, under
        # the user's header ("Global p = p-value of the partial F
        # statistic (Type II)").
        if (tk %in% c(.TERM_TEST_TYPES, "partial_p") && tk %in% names(labels)) {
          items <- c(items, relabel_test(tk, labels[[tk]]))
        }
        next
      }
      items <- c(
        items,
        # Its header names the AME when the `ame` column is not shown.
        if (tk %in% .AME_COLUMN_TOKENS && !("ame" %in% show_columns)) {
          list(ame)
        },
        switch(
          tk,
          b = list(.reg_abbrev_b(f)),
          beta = beta,
          se = ,
          rmst_se = ,
          risk_diff_se = ,
          ame_se = list("se"),
          ci = ,
          rmst_ci = ,
          risk_diff_ci = ,
          ame_ci = ci_items,
          pd = list("pd"),
          rhat = list("rhat"),
          ess_bulk = ,
          ess_tail = list("ess"),
          mcse = list("mcse"),
          fmi = list("fmi"),
          vif = list("vif"),
          ame = list(ame),
          # A per-fit R2 is a column of the univariable screen only; the
          # R2 of any other model is a fit-statistic row.
          r2 = if (.reg_frame_has(f, "r2")) list("r2"),
          adj_r2 = if (.reg_frame_has(f, "adj_r2")) {
            list(.abbr("adj_r2", symbol = spicy_str("fitstat_adj_r2")))
          },
          partial_f2 = list(f2),
          partial_f2_ci = c(list(f2), ci_items),
          partial_eta2 = list(eta2),
          partial_eta2_ci = c(list(eta2), ci_items),
          partial_omega2 = list(omega2),
          partial_omega2_ci = c(list(omega2), ci_items),
          partial_chi2 = chi2,
          partial_f = partial_f,
          # Its header names the test, "p (F)", "p (chi2)": the note defines
          # the statistic of each test the table carries, its column shown
          # or not.
          partial_p = c(
            if (has_rows("partial_f")) partial_f,
            if (has_rows("partial_chi2")) chi2
          ),
          t = chi2_lr,
          # n, n_events, p, the t or z statistic and the survival
          # estimands: N, n, p and the test statistics are never defined,
          # and the estimand sentence defines dRMST and dRisk with their
          # horizon.
          NULL
        )
      )
    }
  }
  items <- c(
    items,
    .reg_abbrev_random_effects(frames, re_scale),
    unlist(
      lapply(
        .reg_shown_fit_stats(frames, show_fit_stats),
        .reg_abbrev_fit_stat
      ),
      recursive = FALSE
    )
  )
  # The items themselves for a caller that merges the blocks of several
  # tables (`.compose_note_parts()`, `table_stack()`).
  if (isTRUE(as_items)) {
    return(items)
  }
  .note_abbreviations(items)
}

# The concepts of the random-effects block: the standard deviation of a
# random effect (its variance under `re_scale = "variance"`), the
# residual's included, and a correlation. The block is printed for the
# frames whose coefficients carry its rows.
.reg_abbrev_random_effects <- function(frames, re_scale = "sd") {
  has_sd <- FALSE
  has_cor <- FALSE
  for (f in frames) {
    if (!any(f$coefs$estimate_type %in% "vc")) {
      next
    }
    kind <- .re_row_kind(f$info$random_effects$variance_components)
    has_sd <- has_sd || any(kind == "sd")
    has_cor <- has_cor || any(kind == "cor")
  }
  c(
    if (has_sd) {
      list(if (identical(re_scale, "variance")) "sigma2" else "sigma")
    },
    if (has_cor) list("rho")
  )
}

# The fit-statistic rows the table prints: the tokens of `show_fit_stats`
# a model of the table has a value for, read as `align_frames()` reads
# them (`build_fit_stats_rows()` drops a row no model fills).
.reg_shown_fit_stats <- function(frames, show_fit_stats) {
  if (!length(show_fit_stats) || !length(frames)) {
    return(character(0))
  }
  rows <- lapply(frames, function(f) {
    .compact_fit_stats_for_legacy(
      f$info$fit_stats,
      "model",
      f$info$dv %||% NA_character_,
      icc = f$info$random_effects$icc %||% NA_real_,
      n_groups = f$info$n_groups
    )
  })
  shown <- vapply(
    show_fit_stats,
    function(tk) {
      any(vapply(
        rows,
        function(r) !is.null(r[[tk]]) && any(!is.na(r[[tk]])),
        logical(1)
      ))
    },
    logical(1)
  )
  show_fit_stats[shown]
}

# The concepts of one fit-statistic row, as `fit_stat_label()` heads it.
# A change row ("Delta AIC") shows the change and the statistic it
# changes. Not collected: n and N (n_groups, n_events, weighted_nobs),
# the test statistics (F-change, Wald F-change, Wald chi-squared, the
# Delta chi-squared of a likelihood-ratio change) and the p-value of a
# change; "theta (dispersion)", "alpha (= 1/theta)", "delta (NB1
# dispersion)" and "phi (precision)", which define themselves; and the
# words (Scale, Max
# cluster size, Deviance, Effective parameters, the fixed-effects block).
.reg_abbrev_fit_stat <- function(tk) {
  change <- .abbr(
    "change",
    symbol = sub("%s", "", spicy_str("fitstat_change_prefix"), fixed = TRUE)
  )
  adj_r2 <- .abbr("adj_r2", symbol = spicy_str("fitstat_adj_r2"))
  f2 <- .abbr("f2", symbol = spicy_str("symbol_f2_global"))
  switch(
    tk,
    r2 = ,
    r2_robust = ,
    within_r2 = ,
    between_r2 = ,
    overall_r2 = ,
    r2_deviance = ,
    r2_marginal = ,
    r2_conditional = list("r2"),
    # A pseudo-R2 is no coefficient of determination, and the Bayesian R2
    # is "an alternative definition" of it (Gelman et al. 2019): defined
    # under the label of its row, which names its author.
    pseudo_r2_mcfadden = ,
    pseudo_r2_nagelkerke = ,
    pseudo_r2_tjur = ,
    pseudo_r2_ferrari = ,
    r2_bayes = list(.abbr("pseudo_r2", symbol = fit_stat_label(tk))),
    adj_r2 = ,
    adj_r2_robust = list(adj_r2),
    omega2 = list(.abbr(
      "omega2",
      symbol = spicy_str("symbol_omega_sq_global")
    )),
    f2 = list(f2),
    sigma = list("sigma_hat"),
    rmse = list("rmse"),
    icc = list("icc"),
    aic = list("aic"),
    aicc = list("aicc"),
    bic = list("bic"),
    qic = list("qic"),
    qicu = list("qicu"),
    elpd_loo = list("elpd", "loo"),
    looic = list("looic"),
    waic = list("waic"),
    r2_change = list(change, "r2"),
    adj_r2_change = list(change, adj_r2),
    f2_change = list(change, f2),
    aic_change = list(change, "aic"),
    aicc_change = list(change, "aicc"),
    bic_change = list(change, "bic"),
    lrt_change = ,
    deviance_change = list(change),
    NULL
  )
}

# The concept of the coefficient header of one model: B, or the ratio
# its exponentiated coefficients display (OR, HR, ...). The frame carries
# that header as text, resolved from the registry when the frame was
# built, so it is matched against the same registry entries; a header no
# entry gives is not defined.
# The full name of an exponentiated header ("OR" -> "odds ratios"), from
# the abbreviation it is (`.reg_abbrev_b()`); the header itself when it is
# none. `prefix` picks the form: what the coefficients are displayed as,
# or the noun of the scale of the SE.
.reg_exp_header_term <- function(hdr, prefix = "note_exp_as_") {
  f <- list(info = list(extras = list(exp_applied = TRUE, exp_header = hdr)))
  key <- .reg_abbrev_b(f)
  if (is.null(key)) {
    return(hdr)
  }
  keys <- if (identical(prefix, "note_exp_scale_")) {
    c(
      or = "note_exp_scale_or",
      irr = "note_exp_scale_irr",
      hr = "note_exp_scale_hr",
      rr = "note_exp_scale_rr",
      mr = "note_exp_scale_mr",
      tr = "note_exp_scale_tr",
      exp_b = "note_exp_scale_exp_b"
    )
  } else {
    c(
      or = "note_exp_as_or",
      irr = "note_exp_as_irr",
      hr = "note_exp_as_hr",
      rr = "note_exp_as_rr",
      mr = "note_exp_as_mr",
      tr = "note_exp_as_tr",
      exp_b = "note_exp_as_exp_b"
    )
  }
  spicy_str(keys[[key]])
}

.reg_abbrev_b <- function(f) {
  if (is.null(f) || !isTRUE(f$info$extras$exp_applied)) {
    return("b")
  }
  keys <- c(
    or = "header_exp_or",
    irr = "header_exp_irr",
    hr = "header_exp_hr",
    rr = "header_exp_rr",
    mr = "header_exp_mr",
    tr = "header_exp_tr",
    exp_b = "header_exp_generic"
  )
  hit <- vapply(
    keys,
    function(k) identical(f$info$extras$exp_header, spicy_str(k)),
    logical(1)
  )
  if (any(hit)) names(keys)[hit][[1L]]
}

# Does the frame hold a value in the per-row column `col`?
.reg_frame_has <- function(f, col) {
  !is.null(f$coefs[[col]]) && any(!is.na(f$coefs[[col]]))
}

# The registry key of the interval header of a regression table: "CrI"
# (equal-tailed) or "HDI" when EVERY frame is a posterior interval (the
# design promise in regression_frame_stan.R; the hdi gate guarantees
# posterior_hdi is all-Bayesian), "CI" otherwise -- a mixed frequentist +
# Bayesian table keeps the shared label, with a per-model disclosure from
# the CI-method block of the footer. Read by the renderer and by the
# abbreviations of the note, so the header and its definition agree.
.reg_ci_label_key <- function(frames) {
  methods <- vapply(
    frames,
    function(f) f$info$ci_method %||% "",
    character(1)
  )
  if (length(methods) > 0L && all(methods == "posterior_quantile")) {
    "header_ci_label_credible"
  } else if (length(methods) > 0L && all(methods == "posterior_hdi")) {
    "header_ci_label_hdi"
  } else {
    "header_ci_label_confidence"
  }
}


# The AME test of a model whose coefficients have different df (lme,
# lmerTest, estimatr CR2): each AME takes the smallest df of the
# coefficients it depends on (.ame_rows_min_df()), which no
# coefficient sentence says. A shared df or z needs no sentence.
build_ame_min_df_footer_block_from_frames <- function(
  frames,
  show_columns = "ame_p",
  stars = FALSE
) {
  if (!.ame_inference_shown(show_columns, stars)) {
    return(NULL)
  }
  hit <- vapply(frames, .ame_min_df_applies, logical(1))
  if (!any(hit)) {
    return(NULL)
  }
  idx <- which(hit)
  .note_lines_by_model(
    frames,
    idx,
    rep(spicy_str("note_ame_min_df"), length(idx))
  )
}

.ame_min_df_applies <- function(f) {
  # Rubin's rules give each contrast its own df.
  if (!is.null(f$info$extras$mi)) {
    return(FALSE)
  }
  b_df <- .ame_reference_df(f$coefs)
  a_df <- Filter(is.finite, f$coefs$df[f$coefs$estimate_type %in% "ame"])
  # The df of each AME contrast (.ame_rows_contrast_df()): read from the
  # flag of the frame, never from the values.
  !isTRUE(f$info$extras$use_ame_satterthwaite) &&
    !isTRUE(f$info$extras$ame_contrast_df) &&
    is.null(f$info$extras$df_set) &&
    length(unique(b_df)) > 1L &&
    length(a_df) > 0L &&
    all(a_df %in% b_df)
}

# TRUE when the table shows a test or an interval of an AME: a p-value,
# an interval or a df column, or stars beside the AME. Without one, the
# two AME inference sentences have nothing to speak of.
.ame_inference_shown <- function(show_columns, stars = FALSE) {
  any(c("ame_p", "ame_ci", "ame_df") %in% show_columns) ||
    (isTRUE(stars) && "ame" %in% show_columns)
}

# TRUE when an AME sentence of its own speaks for the model's AME rows
# (Satterthwaite df of the AME contrast, or the smallest df of the
# coefficients), so that the inference sentence of the coefficients does
# not reach them (`.inference_shown()`).
.ame_own_sentence <- function(f) {
  isTRUE(f$info$extras$use_ame_satterthwaite) || .ame_min_df_applies(f)
}

# Frame-aware sibling of build_ame_satterthwaite_footer_block(). Reads
#   frame$info$extras$use_ame_satterthwaite (was extract$use_ame_satterthwaite)
#   frame$info$class                         (was extract$is_glm; derived
#                                             as class == "glm")
build_ame_satterthwaite_footer_block_from_frames <- function(
  frames,
  show_columns = "ame_p",
  stars = FALSE
) {
  if (!.ame_inference_shown(show_columns, stars)) {
    return(NULL)
  }
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # The frames whose AME rows took Satterthwaite df: the flag is set
  # per model from the rows actually computed, so a model under another
  # matrix, or one whose AME fell back, is not named.
  satt <- Filter(
    function(f) isTRUE(f$info$extras$use_ame_satterthwaite),
    frames
  )
  if (length(satt) == 0L) {
    return(NULL)
  }
  # A glm subclass (negbin) takes the glm route, whatever its class
  # label.
  is_glm <- vapply(
    satt,
    function(f) {
      identical(f$info$class, "glm") || inherits(attr(f, "fit"), "glm")
    },
    logical(1)
  )
  any_lm <- any(!is_glm)
  any_glm <- any(is_glm)
  # Phase 7c22: trim the methodological detail. The Pustejovsky &
  # Tipton 2018 reference and the clubSandwich function name belong in
  # the help page (`?table_regression`), not in every table footer
  # (methodological references go in the surrounding text). The footer keeps the
  # actionable summary "t distribution with Satterthwaite df", with a one-word
  # qualifier when the lm / glm paths diverge.
  qualifier <- if (any_lm && any_glm) {
    spicy_str("note_ame_satterthwaite_qual_both")
  } else if (any_glm) {
    spicy_str("note_ame_satterthwaite_qual_glm")
  } else {
    ""
  }
  text <- spicy_fmt("note_ame_satterthwaite", qualifier)
  # Another model of the table has AME rows on another test: the
  # sentence names the models it is about.
  flagged <- vapply(
    frames,
    function(f) isTRUE(f$info$extras$use_ame_satterthwaite),
    logical(1)
  )
  has_ame <- vapply(
    frames,
    function(f) {
      any(f$coefs$estimate_type == "ame" & !is.na(f$coefs$estimate))
    },
    logical(1)
  )
  if (any(has_ame & !flagged)) {
    refs <- vapply(
      which(flagged),
      function(i) .model_ref(frames, i),
      character(1)
    )
    text <- spicy_fmt(
      "note_model_line",
      paste(refs, collapse = spicy_str("note_list_sep_comma")),
      .after_label_case(frames, text)
    )
  }
  text
}


# Frame-aware sibling of build_standardized_caveat_footer_block().
# The fit lives at attr(frame, "fit") per Phase 0b sub-step 3; the
# non_additive metadata is attached by the orchestrator at
# table_regression.R:1234 to both frames[[i]]$info$extras$non_additive
# and extracts[[i]][["non_additive"]].
build_standardized_caveat_footer_block_from_frames <- function(
  frames,
  standardized
) {
  if (identical(standardized, "none")) {
    return(NULL)
  }
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # The method that computed the betas of each model with such terms.
  idx <- integer(0)
  used <- character(0)
  for (i in seq_along(frames)) {
    f <- frames[[i]]
    # A model whose betas could not be computed.
    if (identical(.beta_method(f, standardized), "none")) {
      next
    }
    nonadd <- f$info$extras$non_additive
    if (is.null(nonadd)) {
      fit <- attr(f, "fit")
      if (!is.null(fit)) {
        nonadd <- detect_non_additive_terms(fit)
      }
    }
    if (isTRUE(nonadd$has_problem)) {
      idx <- c(idx, i)
      used <- c(used, .beta_method(f, standardized))
    }
  }
  if (!length(idx)) {
    return(NULL)
  }

  # Table notes state what IS shown, in method terms only. The
  # negative-space contrast ("components are NOT standardized first"),
  # the convention's software genealogy (SPSS / Stata regress,beta /
  # lm.beta), and the literature citations (Friedrich 1982; Cohen et
  # al. 2003 s7.5) are reader pedagogy and live in the *Standardized
  # coefficients* section of ?table_regression -- a publication table
  # note cites no literature and names no other software. The
  # differs-from-"refit" clause stays: it is the interpretive caveat
  # about the displayed numbers themselves.
  # The fallback sentence quotes the algebraic one after its own lead, so
  # the lead and the body are separate keys: no translated sentence is
  # ever cut back by a pattern.
  # The refit path declines on inline-transform formulas and applies
  # posthoc instead: the sentence is then the algebraic one, after the
  # fallback.
  algebraic <- spicy_str("note_standardized_caveat_algebraic")
  texts <- vapply(
    used,
    function(method) {
      spicy_fmt(
        "note_standardized_caveat",
        if (identical(method, "refit")) {
          spicy_str("note_standardized_caveat_refit")
        } else if (identical(standardized, "refit")) {
          spicy_fmt("note_standardized_caveat_fallback", algebraic)
        } else {
          algebraic
        }
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
  if (length(unique(texts)) == 1L) {
    return(texts[[1L]])
  }
  .note_lines_by_model(frames, idx, texts)
}


# ---- Theme: stars mapping (Q12) ------------------------------------------

# stars = FALSE                  -> NULL (no footer note)
# stars = TRUE                   -> APA preset:
#   "*** p < .001, ** p < .01, * p < .05."
# stars = c("+"=.10, "*"=.05)    -> "* p < .05, + p < .10."
# Mapping rendered in increasing-strictness order (smallest p first
# at the lead) mirroring stargazer / modelsummary convention.
build_stars_footer_block <- function(stars, decimal_mark = ".") {
  # Single source: the SAME resolver that computes the body markers
  # (resolve_stars_thresholds, regression_render.R). The legend and
  # the cells cannot disagree on the cutoffs -- the defaults used to
  # be written twice, here and there.
  stars <- resolve_stars_thresholds(stars)
  if (is.null(stars)) {
    return(NULL)
  }
  # Already sorted smallest p first => strictest symbol first.
  sym <- names(stars)
  thr <- stars
  parts <- vapply(
    seq_along(sym),
    function(i) {
      spicy_fmt(
        "note_stars_legend_entry",
        sym[i],
        format_p_threshold(thr[i], decimal_mark)
      )
    },
    character(1)
  )
  paste0(paste(parts, collapse = ", "), ".")
}

# APA-style threshold formatting: leading dot, minimum 2 decimal
# digits, trailing zeros trimmed beyond that. Examples:
#   0.001 -> ".001",  0.01 -> ".01",  0.05 -> ".05",  0.10 -> ".10".
format_p_threshold <- function(p, decimal_mark = ".") {
  if (!is.finite(p) || p <= 0 || p > 1) {
    return(format(p))
  }
  # Always 3 decimals first, and always with a dot: the rest of this
  # function is written against one, and `formatC()` would otherwise
  # read `options(OutDec)` and hand it a comma the table never asked
  # for (the same leak `format_number()` closes).
  s <- formatC(p, format = "f", digits = 3, decimal.mark = ".")
  # ".050" / ".100" / ".001" -- unless the style or the table's mark
  # keeps the leading zero, in which case "0.050" / "0.100" / "0.001".
  s <- .strip_leading_zero(s, ".", .style_p_leading_zero(decimal_mark))
  # Trim trailing zeros but keep at least 2 decimal digits ("." + 2
  # chars). The floor counts the integer part, which is empty under the
  # APA drop (".050" -> 3) and one digit when a style keeps the leading
  # zero ("0.050" -> 4).
  min_len <- nchar(sub("\\..*$", "", s)) + 3L
  while (nchar(s) > min_len && substr(s, nchar(s), nchar(s)) == "0") {
    s <- substr(s, 1L, nchar(s) - 1L)
  }
  # The internal logic stays dot-based; the table's decimal mark is
  # applied on the way out, so a comma table's star legend no longer
  # reads "p < 0.001" under a body printed in commas.
  if (!identical(decimal_mark, ".")) {
    s <- sub(".", decimal_mark, s, fixed = TRUE)
  }
  s
}


# What the rows of a Thresholds block are (`key`), with their scale when a
# model of `frames` is exponentiated: they stay on the link scale, which is
# log-odds for a logit link and the log cumulative hazard for a cumulative
# cloglog.
.thresholds_gloss <- function(key, frames) {
  gloss <- spicy_fmt(key, spicy_str("label_block_thresholds"))
  exp <- Filter(function(f) isTRUE(f$info$extras$exp_applied), frames)
  if (length(exp) > 0L) {
    links <- unique(vapply(
      exp,
      function(f) f$info$family$link %||% "",
      character(1)
    ))
    scale <- if (identical(links, "logit")) {
      "note_scale_log_odds"
    } else if (identical(links, "cloglog")) {
      "note_scale_log_cumhazard"
    } else {
      "note_scale_link"
    }
    gloss <- paste0(
      gloss,
      spicy_fmt("note_thresholds_scale_suffix", spicy_str(scale))
    )
  }
  paste0(gloss, ".")
}

# Frame-aware sibling of build_singular_footer_block().
# Reads frame$info$extras$has_singular instead of extract$has_singular.
# Phase 7c3: ordinal-thresholds footer block for cumulative-link
# proportional-odds fits (polr, clm). Surfaces the (k - 1) cut-points
# from info$extras$thresholds (a data.frame with term / estimate /
# std_error / statistic / p_value).
#
# Single-model output:
#   "Thresholds: 1|2 = -1.34, 2|3 = 1.25, 3|4 = 3.47, 4|5 = 5.01."
#
# Multi-model: "Model k:" prefix only when more than one frame
# contributes content.
#
# With the rows in the table, the gloss of the block instead, one per model
# when the models do not have the same.
build_ordinal_thresholds_footer_block_from_frames <- function(
  frames,
  decimal_mark = "."
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }

  # Rows mode: thresholds were promoted to an in-table "Thresholds" block
  # (show_thresholds = TRUE -- the orchestrator appended is_threshold rows to
  # coefs). The compact per-model line would then double-report them, so emit a
  # single one-line gloss instead. Under exponentiate, flag that the rows stay
  # on the log-odds scale (cut-points are never exponentiated).
  rows_in <- which(vapply(
    frames,
    function(f) any(f$coefs$is_threshold %in% TRUE),
    logical(1)
  ))
  if (length(rows_in) > 0L) {
    # The intercepts of a vglm fit are no cut-points, or their opposite.
    keys <- vapply(
      frames[rows_in],
      function(f) {
        f$info$extras$threshold_gloss %||% "note_thresholds_rows_gloss"
      },
      character(1)
    )
    if (length(unique(keys)) == 1L) {
      return(.thresholds_gloss(keys[[1L]], frames))
    }
    lines <- vapply(
      seq_along(keys),
      function(k) {
        i <- rows_in[[k]]
        .model_line(frames, i, .thresholds_gloss(keys[[k]], frames[i]))
      },
      character(1)
    )
    return(paste(lines, collapse = "\n"))
  }

  # Footer mode (show_thresholds = FALSE): the compact per-model line.
  per_model <- lapply(seq_along(frames), function(i) {
    f <- frames[[i]]
    txt <- .format_ordinal_thresholds_for_frame(f, decimal_mark)
    if (is.null(txt)) NULL else list(idx = i, text = txt)
  })
  per_model <- Filter(Negate(is.null), per_model)
  if (length(per_model) == 0L) {
    return(NULL)
  }

  if (length(per_model) == 1L) {
    return(paste(per_model[[1L]]$text, collapse = " "))
  }
  lines <- unlist(lapply(per_model, function(pm) {
    vapply(pm$text, function(txt) .model_line(frames, pm$idx, txt), "")
  }))
  paste(lines, collapse = "\n")
}


# GEE working-correlation disclosure. The structure is model-defining
# (the RE-block philosophy for mixed models): two GEE fits with the
# same formula but different corstr are different models, so the
# footer states the structure -- with the estimated alpha when the
# structure has one:
#   exchangeable / ar1:  "GEE working correlation: exchangeable
#                         (alpha = 0.77)."
#   independence:        "GEE working correlation: independence."
#   unstructured:        "GEE working correlation: unstructured
#                         (10 correlation parameters)."
build_gee_footer_block_from_frames <- function(frames, decimal_mark = ".") {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }

  per_model <- lapply(seq_along(frames), function(i) {
    f <- frames[[i]]
    txt <- .format_gee_for_frame(f, decimal_mark) %||%
      .format_mmrm_cov_for_frame(f)
    if (is.null(txt)) NULL else list(idx = i, text = txt)
  })
  per_model <- Filter(Negate(is.null), per_model)
  if (length(per_model) == 0L) {
    return(NULL)
  }

  if (length(per_model) == 1L) {
    return(.lone_model_text(
      frames,
      per_model[[1L]]$idx,
      per_model[[1L]]$text
    ))
  }
  lines <- vapply(
    per_model,
    function(pm) {
      .model_line(frames, pm$idx, pm$text)
    },
    character(1)
  )
  paste(lines, collapse = "\n")
}


.format_gee_for_frame <- function(frame, decimal_mark = ".") {
  cls <- frame$info$class %||% ""
  if (!identical(cls, "geeglm")) {
    return(NULL)
  }
  corstr <- frame$info$extras$gee_corstr %||% NA_character_
  if (is.na(corstr) || !nzchar(corstr)) {
    return(NULL) # nocov -- a valid geeglm always carries corstr
  }
  corstr <- .gee_corstr_display(corstr)
  alpha <- frame$info$extras$gee_alpha
  alpha <- alpha[is.finite(alpha)]
  if (length(alpha) == 1L) {
    return(spicy_fmt(
      "note_gee_corstr_alpha",
      corstr,
      # The estimate is a rendered number in a note, so it follows the
      # table's mark like the cells above it -- and, through
      # `.footer_num()`, ignores `options(OutDec)` either way.
      .footer_num(alpha, 2L, decimal_mark)
    ))
  }
  if (length(alpha) > 1L) {
    return(spicy_fmt("note_gee_corstr_params", corstr, length(alpha)))
  }
  spicy_fmt("note_gee_corstr_plain", corstr)
}

# The within-subject covariance of an mmrm fit: its structure in words,
# its parameter count, REML or ML, the subject variable, and the group
# variable of a structure estimated separately for each of its levels.
.format_mmrm_cov_for_frame <- function(frame) {
  cv <- frame$info$extras$mmrm_cov
  if (!identical(frame$info$class, "mmrm") || is.null(cv)) {
    return(NULL)
  }
  # The keys are written out, so that each one is found in the sources; a
  # structure a later mmrm adds keeps its own abbreviation.
  key <- switch(
    cv$type,
    us = "note_gee_structure_unstructured",
    toep = "note_cov_structure_toep",
    toeph = "note_cov_structure_toeph",
    ar1 = "note_cov_structure_ar1",
    ar1h = "note_cov_structure_ar1h",
    ad = "note_cov_structure_ad",
    adh = "note_cov_structure_adh",
    cs = "note_cov_structure_cs",
    csh = "note_cov_structure_csh",
    sp_exp = "note_cov_structure_sp_exp",
    sp_gau = "note_cov_structure_sp_gau",
    NULL
  )
  structure <- if (is.null(key)) cv$type else spicy_str(key)
  params <- if (cv$n_theta == 1L) {
    spicy_str("note_cov_param_one")
  } else {
    spicy_fmt("note_cov_params", cv$n_theta)
  }
  est <- if (isTRUE(cv$reml)) "REML" else "ML"
  if (length(cv$group)) {
    spicy_fmt(
      "note_mmrm_cov_grouped",
      cv$subject,
      structure,
      params,
      est,
      cv$group
    )
  } else {
    spicy_fmt("note_mmrm_cov", cv$subject, structure, params, est)
  }
}

# The estimator of a robust fit (robustbase::lmrob(), the Mqle method of
# robustbase::glmrob(), MASS::rlm()), one sentence per model: its psi
# function, then what the frame knows of it -- the Gaussian efficiency and
# the breakdown point (lmrob), the tuning constant and the weights in the
# space of the covariates (glmrob). `extras$robust_estimator` holds them.
build_robust_estimator_footer_block_from_frames <- function(
  frames,
  decimal_mark = "."
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  per_model <- lapply(seq_along(frames), function(i) {
    txt <- .format_robust_estimator(frames[[i]], decimal_mark)
    if (is.null(txt)) NULL else list(idx = i, text = txt)
  })
  per_model <- Filter(Negate(is.null), per_model)
  if (length(per_model) == 0L) {
    return(NULL)
  }
  # What a vglm fit models: said once, and of its own models only.
  idx <- vapply(per_model, `[[`, integer(1), "idx")
  if (!is.null(frames[[idx[1L]]]$info$extras$vglm_note)) {
    texts <- vapply(per_model, `[[`, character(1), "text")
    return(.note_lines_by_model(frames, idx, texts))
  }
  if (length(per_model) == 1L) {
    return(.lone_model_text(
      frames,
      per_model[[1L]]$idx,
      per_model[[1L]]$text
    ))
  }
  paste(
    vapply(
      per_model,
      function(pm) .model_line(frames, pm$idx, pm$text),
      character(1)
    ),
    collapse = "\n"
  )
}

# The psi functions the note names: robustbase's and MASS's.
.PSI_NAME_KEYS <- c(
  bisquare = "psi_name_bisquare",
  lqq = "psi_name_lqq",
  optimal = "psi_name_optimal",
  hampel = "psi_name_hampel",
  ggw = "psi_name_ggw",
  welsh = "psi_name_welsh",
  huber = "psi_name_huber"
)

.format_robust_estimator <- function(frame, decimal_mark = ".") {
  # What the linear predictors of a vglm fit model.
  if (!is.null(frame$info$extras$vglm_note)) {
    return(frame$info$extras$vglm_note)
  }
  est <- frame$info$extras$robust_estimator
  psi <- tolower(est$psi %||% NA_character_)
  if (is.null(est) || is.na(psi) || !psi %in% names(.PSI_NAME_KEYS)) {
    return(NULL)
  }
  key <- .PSI_NAME_KEYS[[psi]]
  pct <- function(x) {
    spicy_fmt("note_coverage_pct", .footer_num(100 * x, 0L, decimal_mark))
  }
  parts <- c(
    spicy_fmt("note_robust_psi", spicy_str(key)),
    if (isTRUE(is.finite(est$efficiency))) {
      spicy_fmt("note_robust_efficiency", pct(est$efficiency))
    },
    if (isTRUE(is.finite(est$breakdown))) {
      spicy_fmt("note_robust_breakdown", pct(est$breakdown))
    },
    if (isTRUE(is.finite(est$tuning))) {
      spicy_fmt(
        "note_robust_tuning",
        chartr(".", decimal_mark %||% ".", format(signif(est$tuning, 4L)))
      )
    },
    if (isTRUE(est$x_weights)) spicy_str("note_robust_x_weights")
  )
  spicy_fmt("note_robust_estimator", paste(parts, collapse = ", "))
}

# The name a note gives geepack's `corstr` value. geepack completes a
# partial `corstr` to one of these six before it stores it in the fit; a
# value outside them (a later geepack) is printed as the fit holds it.
.gee_corstr_display <- function(corstr) {
  switch(
    corstr,
    independence = spicy_str("note_gee_structure_independence"),
    exchangeable = spicy_str("note_gee_structure_exchangeable"),
    ar1 = spicy_str("note_gee_structure_ar1"),
    unstructured = spicy_str("note_gee_structure_unstructured"),
    fixed = spicy_str("note_gee_structure_fixed"),
    userdefined = spicy_str("note_gee_structure_userdefined"),
    corstr
  )
}


.format_ordinal_thresholds_for_frame <- function(frame, decimal_mark = ".") {
  cls <- frame$info$class %||% ""
  if (
    !cls %in%
      c("polr", "clm", "svyolr", "clmm", "glmmTMB", "lrm", "vglm", "pvgam")
  ) {
    return(NULL)
  }
  th <- frame$info$extras$thresholds
  if (is.null(th) || !is.data.frame(th) || nrow(th) == 0L) {
    return(NULL)
  }
  parts <- vapply(
    seq_len(nrow(th)),
    function(i) {
      # A cut-point is a rendered number in a note, so it follows the
      # table's mark like the coefficient cells above it -- and, through
      # `.footer_num()`, ignores `options(OutDec)` either way. Under a
      # point this is byte-for-byte the `sprintf("%.2f")` it replaces.
      sprintf(
        "%s\u00A0=\u00A0%s",
        th$term[i],
        .footer_num(th$estimate[i], 2L, decimal_mark)
      )
    },
    character(1)
  )
  # Under a decimal comma each item holds one ("Poor|Fair = -0,89"), and
  # `.join_note_vars()` separates the items with a semicolon.
  line <- spicy_fmt(
    "note_thresholds_compact",
    spicy_str("label_block_thresholds"),
    .join_note_vars(parts)
  )
  # The intercepts of a vglm fit are no cut-points, or their opposite.
  key <- frame$info$extras$threshold_gloss
  c(line, if (length(key)) .thresholds_gloss(key, list(frame)))
}


# Phase 7c2: survival-specific footer block for coxph / svycoxph /
# survreg / flexsurvreg. Surfaces the concordance C (Cox) or the
# distribution + scale (parametric AFT).
#
# Single-model output examples:
#   coxph / svycoxph: "Concordance C = 0.60 (SE = 0.03)." (n / events
#                 are fit-stat rows since 2026-07-09; rms::cph carries
#                 no concordance, see the cph cell of .REG_FIT_STATS)
#   survreg:    "Distribution: Weibull; scale = 0.75."
#   flexsurv:   "Distribution: Weibull; shape = 1.33, scale = 531.05."
#
# `show_fit_stats`: when it holds "concordance", the C is a row of the
# table and leaves the note, so the number is printed in one place; when
# it holds "sigma", the survreg scale is the sigma row and leaves the note
# the same way, which then gives the distribution alone.
build_survival_footer_block_from_frames <- function(
  frames,
  decimal_mark = ".",
  show_fit_stats = NULL
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  concordance_row <- "concordance" %in% show_fit_stats
  scale_row <- "sigma" %in% show_fit_stats

  per_model <- lapply(seq_along(frames), function(i) {
    f <- frames[[i]]
    txt <- .format_survival_for_frame(
      f,
      decimal_mark,
      concordance_row,
      scale_row
    )
    if (is.null(txt)) NULL else list(idx = i, text = txt)
  })
  per_model <- Filter(Negate(is.null), per_model)
  if (length(per_model) == 0L) {
    return(NULL)
  }

  # The line is bare when one model has something to say and no other
  # model of the table could: a one-model table, or a Cox fit beside an
  # lm. Beside another survival model that is silent on this block (a cph
  # fit, which carries no concordance), "Concordance C = 0.84" had
  # nothing to say whose it was: the line then names its model.
  n_survival <- sum(vapply(
    frames,
    function(f) {
      (f$info$class %||% "") %in%
        c("coxph", "cph", "svycoxph", "survreg", "flexsurvreg")
    },
    logical(1)
  ))
  if (length(per_model) == 1L && n_survival == 1L) {
    return(per_model[[1L]]$text)
  }
  lines <- vapply(
    per_model,
    function(pm) {
      .model_line(frames, pm$idx, pm$text)
    },
    character(1)
  )
  paste(lines, collapse = "\n")
}


.format_survival_for_frame <- function(
  frame,
  decimal_mark = ".",
  concordance_row = FALSE,
  scale_row = FALSE
) {
  cls <- frame$info$class %||% ""
  if (cls %in% c("coxph", "cph", "svycoxph")) {
    if (concordance_row) {
      return(NULL)
    }
    .format_coxph_survival(frame, decimal_mark)
  } else if (cls == "survreg") {
    .format_survreg_survival(frame, decimal_mark, scale_row)
  } else if (cls == "flexsurvreg") {
    .format_flexsurv_survival(frame, decimal_mark)
  } else {
    NULL
  }
}


.format_coxph_survival <- function(frame, decimal_mark = ".") {
  conc <- frame$info$extras$concordance
  parts <- character(0)
  # n and the number of events moved from this footer prose into
  # fit-stat ROWS ("n" / "Events" tokens, 2026-07-09) -- same
  # migration as the mixed-effects ICC / Groups (<factor>). The footer keeps
  # what has no row: the concordance.
  if (
    !is.null(conc) && is.list(conc) && !is.null(conc$c) && is.finite(conc$c)
  ) {
    # The concordance and its SE are rendered numbers in a note: they
    # follow the table's mark like the cells above them, through the
    # footer twin `.footer_num()`. Under a point the two arms are
    # byte-identical to the `%.2f` they replace.
    if (!is.null(conc$se) && is.finite(conc$se)) {
      parts <- c(
        parts,
        spicy_fmt(
          "note_survival_concordance_se",
          .footer_num(conc$c, 2L, decimal_mark),
          .footer_num(conc$se, 2L, decimal_mark)
        )
      )
    } else {
      parts <- c(
        parts,
        spicy_fmt(
          "note_survival_concordance",
          .footer_num(conc$c, 2L, decimal_mark)
        )
      )
    }
  }
  # Reachable now that the Events prose moved to fit-stat rows: a
  # frame without a concordance block contributes nothing here.
  if (length(parts) == 0L) {
    return(NULL)
  }
  paste0(paste(parts, collapse = spicy_str("note_survival_sep")), ".")
}


.format_survreg_survival <- function(
  frame,
  decimal_mark = ".",
  scale_row = FALSE
) {
  dist <- frame$info$extras$distribution
  scale <- frame$info$extras$scale_parameter
  parts <- character(0)
  if (!is.null(dist) && is.character(dist) && nzchar(dist)) {
    parts <- c(
      parts,
      spicy_fmt("note_survival_distribution", .surv_note_dist(dist))
    )
  }
  if (!scale_row && !is.null(scale) && is.finite(scale)) {
    parts <- c(
      parts,
      spicy_fmt("note_survival_scale", .footer_num(scale, 2L, decimal_mark))
    )
  }
  if (length(parts) == 0L) {
    return(NULL) # nocov
  }
  paste0(paste(parts, collapse = spicy_str("note_survival_sep")), ".")
}


.format_flexsurv_survival <- function(frame, decimal_mark = ".") {
  dist <- frame$info$extras$distribution
  aux <- frame$info$extras$aux_parameters
  parts <- character(0)
  if (!is.null(dist) && is.character(dist) && nzchar(dist)) {
    parts <- c(
      parts,
      spicy_fmt("note_survival_distribution", .surv_note_dist(dist))
    )
  }
  if (!is.null(aux) && is.numeric(aux) && length(aux) > 0L) {
    aux_str <- paste(
      sprintf(
        "%s\u00A0=\u00A0%s",
        names(aux),
        .surv_param_num(unname(aux), decimal_mark)
      ),
      collapse = ", "
    )
    parts <- c(parts, aux_str)
  }
  if (length(parts) == 0L) {
    return(NULL) # nocov
  }
  paste0(paste(parts, collapse = spicy_str("note_survival_sep")), ".")
}


# A parameter of a parametric survival distribution, or of the link of an
# ordinal model, in its note: two decimals, or as many as two significant
# digits need below 0.1, so a rate or a scale on a long time axis ("rate =
# 0.0017") never prints as zero. The mark is the table's.
.surv_param_num <- function(x, decimal_mark = ".") {
  vapply(
    x,
    function(v) {
      digits <- max(2L, .signif_decimals(v, 2L, cap = 50L))
      .footer_num(v, digits, decimal_mark)
    },
    character(1),
    USE.NAMES = FALSE
  )
}


# The distribution a parametric survival note names, in the table
# language: the English name (.surv_title_dist()), or the language's
# word for it (.spicy_surv_dist_table()). A name the language has no
# word for keeps its English form.
.surv_note_dist <- function(dist) {
  en <- .surv_title_dist(dist)
  lang <- .spicy_language_option(getOption("spicy.language", "en"))
  words <- .spicy_surv_dist_table(lang)
  hit <- if (is.null(words)) NA_character_ else unname(words[en])
  if (is.na(hit)) en else hit
}


.surv_title_dist <- function(dist) {
  # Single source for parametric-survival distribution display names:
  # the union of the survreg and flexsurvreg vocabularies.
  # .survreg_dist_title() (regression_frame_survival.R) and
  # .flexsurv_dist_title() delegate here -- they used to be separate,
  # diverging tables. An alias names the distribution it stands for:
  # survreg's "loggaussian" is its "lognormal", and flexsurv's
  # "gengamma.orig" / "genf.orig" are the generalized gamma / F in their
  # original parameterization.
  switch(
    dist,
    weibull = "Weibull",
    weibullPH = "Weibull (PH)",
    lognormal = ,
    loggaussian = ,
    lnorm = "Log-normal",
    gompertz = "Gompertz",
    gamma = "Gamma",
    exponential = "Exponential",
    exp = "Exponential",
    llogis = "Log-logistic",
    loglogistic = "Log-logistic",
    gengamma = ,
    gengamma.orig = "Generalized gamma",
    genf = ,
    genf.orig = "Generalized F",
    survspline = "Royston-Parmar spline",
    gaussian = "Gaussian",
    logistic = "Logistic",
    # Spelled as the censored-regression title spells them ("Censored
    # regression (extreme value)"), capitalized by position only.
    extreme = "Extreme value",
    `t` = "Student t",
    paste0(toupper(substr(dist, 1L, 1L)), substring(dist, 2L))
  )
}


# Phase 7c1: random-effects footer block for mixed-effects fits.
# Reads from frame$info$random_effects$variance_components (data.frame
# with group / term / variance / sd / corr columns) and
# frame$info$random_effects$icc (scalar). Skipped silently when no
# mixed-effects component is present (variance_components is empty).
#
# Single-model output:
#   "Random effects: 18 Subjects; intercept variance = 1296.87,
#    residual variance = 954.53; ICC = 0.58."
# Multi-model: one line per affected model, prefixed "Model k:".
build_random_effects_footer_block_from_frames <- function(
  frames,
  show_re = TRUE,
  re_scale = "sd",
  re_columns = c("est", "se", "ci"),
  re_test = "none",
  decimal_mark = "."
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # Phase 7c7d: user-disabled panel returns NULL early -- the random-
  # effects block is fully suppressed from the footer.
  if (!isTRUE(show_re)) {
    return(NULL)
  }

  per_model <- lapply(seq_along(frames), function(i) {
    f <- frames[[i]]
    txt <- .format_random_effects_for_frame(
      f,
      decimal_mark = decimal_mark,
      re_scale = re_scale,
      re_columns = re_columns
    )
    if (is.null(txt)) NULL else list(idx = i, text = txt)
  })
  per_model <- Filter(Negate(is.null), per_model)

  # The test of the smooths of a glmmTMB fit.
  smooth <- vapply(
    frames,
    function(f) .smooth_lrt_text(f$info$random_effects, decimal_mark),
    character(1)
  )
  idx <- which(nzchar(smooth))
  smooth_line <- if (length(idx) > 0L) {
    .note_lines_by_model(frames, idx, smooth[idx])
  }

  # Per-term test disclosure (re_test = "lrt" / "rlrt"): one sentence for the
  # whole block, naming the test behind the vc rows' p column, when a row has
  # one: the terms of a structured covariance are not tested. Another for the
  # rows of the smooths, whose key ends without an effect.
  # Method names only -- the literature (Self & Liang 1987; Stram & Lee
  # 1994; Crainiceanu & Ruppert 2004) and the computing package (RLRsim)
  # are cited in ?table_regression, not in a publication table note.
  tested <- as.character(unlist(lapply(frames, function(f) {
    f$coefs$term[f$coefs$test_type %in% c("chibar2", "rlrt")]
  })))
  of_smooth <- endsWith(tested, "::")
  test_line <- c(
    if (any(!of_smooth)) {
      switch(
        re_test,
        lrt = spicy_str("note_re_test_lrt"),
        rlrt = spicy_str("note_re_test_rlrt")
      )
    },
    if (any(of_smooth)) spicy_str("note_re_test_smooth")
  )

  # The covariance of the structured blocks, said once for the models that
  # share it.
  covariance <- vapply(
    frames,
    function(f) .re_structures_text(f$info$random_effects$structures),
    character(1)
  )
  idx <- which(nzchar(covariance))
  test_line <- c(
    smooth_line,
    if (length(idx)) .note_lines_by_model(frames, idx, covariance[idx]),
    test_line
  )

  # Prefix with "Model k:" only when more than one frame contributes
  # content.
  lines <- if (length(per_model) == 1L) {
    per_model[[1L]]$text
  } else {
    vapply(
      per_model,
      function(pm) .model_line(frames, pm$idx, pm$text),
      character(1)
    )
  }
  lines <- c(lines, test_line)
  if (length(lines) > 0L) paste(lines, collapse = "\n")
}


# Phase 7c8a: per-frame fixed-effect inference annotation for mixed-
# effects fits. Returns NULL for non-mixed classes; otherwise a single
# line stating the distribution + df strategy (the method, never the
# package), so a publication-quality reader can tell at a glance
# whether the p-values / CIs are Satterthwaite (the recommended default
# for lmer when sample sizes are small), Wald z (large-sample
# approximation), or containment df.
#
# The sentence is the one place where the subject (what the table shows of
# the tests and intervals, `.inference_shown()`), the scope of `df` and the
# distribution are put together:
#   "P-values and CIs: t distribution with Satterthwaite df."
#   "CIs: normal distribution, large-sample approximation."
# A model whose table shows none of them gets no sentence. Multi-model:
# prefixed "Model k: ...".
build_mixed_inference_footer_block_from_frames <- function(
  frames,
  decimal_mark = ".",
  show_columns = c("b", "se", "ci", "p"),
  stars = FALSE
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }

  per_model <- lapply(seq_along(frames), function(i) {
    f <- frames[[i]]
    lab <- .mixed_inference_label_for_frame(f, decimal_mark)
    key <- .inference_subject_key(.inference_shown(f, show_columns, stars))
    if (is.null(lab) || is.null(key)) {
      return(NULL)
    }
    list(
      idx = i,
      key = key,
      lab = lab,
      text = spicy_fmt(key, lab$scope, lab$dist)
    )
  })
  per_model <- Filter(Negate(is.null), per_model)
  if (length(per_model) == 0L) {
    return(NULL)
  }
  # Every model tested on a t whose residual df differ (two selection fits
  # with different predictors), under one subject: one sentence, the df of
  # each model after the distribution they share, as the design sentence
  # gives them.
  dfs <- lapply(per_model, function(pm) pm$lab$t_df)
  keys <- vapply(per_model, function(pm) pm$key, character(1))
  if (
    length(per_model) == length(frames) &&
      length(frames) > 1L &&
      !any(vapply(dfs, is.null, logical(1))) &&
      length(unique(unlist(dfs))) > 1L &&
      length(unique(keys)) == 1L
  ) {
    items <- vapply(
      per_model,
      function(pm) {
        spicy_fmt(
          "note_dist_t_df_item",
          pm$lab$t_df,
          .model_ref(frames, pm$idx)
        )
      },
      character(1)
    )
    return(spicy_fmt(
      keys[1L],
      "",
      spicy_fmt("note_dist_t_df_models", .join_note_vars(items))
    ))
  }

  # One bare line when every model of the table is tested the same way
  # (three lmer fits without lmerTest); otherwise each line names the
  # models it holds for, so the Wald z of an lmer is not read as the test
  # of the lm beside it, nor the t of a selection model as that of the
  # other models.
  .note_lines_by_model(
    frames,
    vapply(per_model, function(pm) pm$idx, integer(1)),
    vapply(per_model, function(pm) pm$text, character(1))
  )
}


# The table says where its change statistics came from when they did not
# come from the fits the other rows describe.
#
# lme4::anova.merMod refits a REML fit by maximum likelihood before it
# compares (a one-line message spicy suppresses), so the change block of
# a REML hierarchy is computed on ML refits while the per-model AIC and
# BIC rows above it are the REML criteria of the fits themselves.
# Measured on sleepstudy: DeltaAIC -114.46 from the refits against
# -115.86 from the displayed rows, DeltaBIC -111.27 against -112.67.
# Recomputing the change on the REML criteria would be the wrong fix: a
# restricted likelihood is built on contrasts that annihilate the
# fixed-effects design, so REML criteria are not comparable across
# fixed-effects structures at all (Pinheiro & Bates 2000, Section 2.4.2
# -- the same ground as the REML refusal in check_nested_reml_pair()).
# The refit is right and the disagreement is real, so the table
# discloses it.
#
# TWO conditions, and both are about what the reader can see.
#
# (1) At least one change token is actually ON the table: selected for
#     display AND carrying a number somewhere. A note describes rows,
#     and `show_fit_stats = "nobs"` renders a table with no change rows
#     at all, while a hierarchy the admissibility rules en-dash renders
#     none either. In both cases the sentence annotated rows that are
#     not there.
# (2) An adjacent pair actually WAS refitted: both members lme4 fits
#     (the only engine in the mixed router that refits -- glmmTMB
#     refuses, nlme warns and is refused by spicy) and at least one of
#     them REML.
build_nested_ml_refit_footer_block_from_frames <- function(
  frames,
  nested,
  show_fit_stats = character(0)
) {
  if (!.nested_change_row_shown(frames, nested, show_fit_stats)) {
    return(NULL)
  }
  # A pooled pair has its Wald test, without a refit.
  is_lme4 <- vapply(
    frames,
    function(f) {
      (f$info$class %||% "") %in%
        c("lmerMod", "glmerMod") &&
        is.null(f$info$extras$mi)
    },
    logical(1)
  )
  is_reml <- vapply(
    frames,
    function(f) identical(f$info$random_effects$method, "REML"),
    logical(1)
  )
  pairs <- seq_len(length(frames) - 1L)
  refitted <- any(
    is_lme4[pairs] &
      is_lme4[pairs + 1L] &
      (is_reml[pairs] | is_reml[pairs + 1L])
  )
  if (!refitted) {
    return(NULL)
  }
  spicy_str("note_nested_ml_refit")
}

# "Each change test compares a model with the previous one.": a nested
# table of three models or more, where anova(m1, m2, m3) would test each
# pair on the residual variance of the largest model. With two models
# there is one pair and nothing to tell apart.
build_nested_pairwise_footer_block_from_frames <- function(
  frames,
  nested,
  show_fit_stats = character(0)
) {
  if (!.nested_change_row_shown(frames, nested, show_fit_stats)) {
    return(NULL)
  }
  # The D1 test of a pair of models fitted on imputed data.
  d1 <- vapply(
    frames,
    function(f) {
      !is.null(f$info$extras$mi) &&
        is.finite(scalar_or_na(f$info$fit_stats$p_change))
    },
    NA
  )
  c(
    if (length(frames) > 2L) spicy_str("note_nested_pairwise"),
    if (any(d1)) spicy_str("note_nested_pooled")
  )
}

# "Change test of an additive model: approximate, ...": a nested
# comparison that holds a GAM. Its change test rests on mgcv's
# approximation (anova.gam(): "p-values ... are approximate"), on a
# difference of effective degrees of freedom, not an integer. Gated on a
# change row shown, as the refit sentence above.
build_nested_gam_footer_block_from_frames <- function(
  frames,
  nested,
  show_fit_stats = character(0)
) {
  if (!.nested_change_row_shown(frames, nested, show_fit_stats)) {
    return(NULL)
  }
  is_gam <- vapply(
    frames,
    function(f) identical(f$info$class, "gam"),
    logical(1)
  )
  if (!any(is_gam)) {
    return(NULL)
  }
  spicy_str("note_nested_gam")
}

# TRUE when a nested table shows a change row carrying a number
# (condition (1) above).
.nested_change_row_shown <- function(frames, nested, show_fit_stats) {
  if (!isTRUE(nested) || !is.list(frames) || length(frames) < 2L) {
    return(FALSE)
  }
  shown_change <- intersect(show_fit_stats, .NESTED_CHANGE_TOKENS)
  length(shown_change) > 0L &&
    any(vapply(
      frames,
      function(f) {
        fs <- f$info$fit_stats
        if (!is.list(fs)) {
          return(FALSE)
        }
        # Subset by NAME, not by [[: a list `[[` on an absent name is an
        # error, and a frame that never went through
        # attach_nested_stats_to_frames() carries none of these keys.
        any(vapply(
          fs[intersect(shown_change, names(fs))],
          function(v) isTRUE(is.finite(scalar_or_na(v))),
          logical(1)
        ))
      },
      logical(1)
    ))
}


# The distribution a single frame's coefficients are tested on, as
# `list(dist, scope, t_df)`: the label of the distribution, the scope of
# `df` ("" otherwise) and, for a t whose df the label carries, those df
# (merged across models by the builder). NULL when the frame is neither a
# mixed-effects fit, nor a selection model, nor a fit tested on
# cluster-robust Satterthwaite df, nor one whose `df` the user set.
#
# Dispatch on (class, ci_method) instead of just class: lmer fits
# are normalized to class == "lmerMod" regardless of whether
# lmerTest decorated the fit, so we read ci_method to tell apart
# Satterthwaite ("satterthwaite") from Wald z fallback ("wald").
.mixed_inference_label_for_frame <- function(frame, decimal_mark = ".") {
  # The distribution the user set in `df` (R/regression_df.R): said
  # always, so that it is not read as the default.
  if (!is.null(frame$info$extras$df_set)) {
    return(.df_note(frame$info$extras$df_set, decimal_mark))
  }
  dist <- function(key) list(dist = spicy_str(key), scope = "")
  # A model fitted on imputed data (R/regression_pool.R): the df of the
  # pooled test, whatever the class.
  mi <- frame$info$extras$mi
  if (!is.null(mi) && any(is.finite(frame$coefs$df))) {
    return(dist(
      if (mi$finite_df) "note_dist_t_barnard_rubin" else "note_dist_t_rubin"
    ))
  }
  t_df <- function(df) {
    df <- format(df, scientific = FALSE)
    list(dist = spicy_fmt("note_dist_t_df", df), scope = "", t_df = df)
  }
  cls <- frame$info$class %||% ""
  ci <- frame$info$ci_method %||% ""
  vk <- .frame_vcov_kind(frame)
  # Under a CR* vcov the whole inference set (SE, Satterthwaite df, p)
  # comes from clubSandwich::coef_test(), NOT from lmerTest / nlme --
  # the footer must name the df the rows carry: the cluster-robust
  # Satterthwaite df. (glmmTMB under CR0 / CR1 keeps its Wald z line: its
  # sandwich SEs are tested against the normal, and the Std. errors line
  # names the estimator.)
  # An lm, a glm (glm.nb included) and an ivreg under CR0 to CR3 are
  # tested the same way: clubSandwich's t with Satterthwaite df, measured
  # fractional on every family (38.29 for an lm under CR2 where the
  # residual df are 238; 42.62 for a logit). Under CR1S they test on
  # t(G - 1), which their Std. errors line names.
  if (
    startsWith(vk, "CR") &&
      !identical(vk, "CR1S") &&
      cls %in% c("lmerMod", "lme", "ivreg", "lm", "glm", "negbin")
  ) {
    return(dist("note_dist_t_satterthwaite_cr"))
  }
  # A least-squares panel model (plm) is tested so too; a random-effects
  # or instrumented one keeps its z (R/regression_frame_plm.R).
  if (cls == "plm" && isTRUE(frame$info$extras$cr_satterthwaite)) {
    return(dist("note_dist_t_satterthwaite_cr"))
  }
  # estimatr computes the same df under its CR2 (Bell-McCaffrey, per
  # coefficient: `fit$df` fractional); under CR0 and "stata" it tests on
  # G - 1, which the sentence of a t gives under CR0 (`t_df`, merged as
  # for selection models) and the CR1S label under "stata".
  if (
    cls %in% c("lm_robust", "iv_robust") && isTRUE(frame$info$extras$clustered)
  ) {
    se_type <- frame$info$extras$se_type
    if (identical(se_type, "CR2")) {
      return(dist("note_dist_t_satterthwaite_cr"))
    }
    df <- unique(frame$coefs$df[is.finite(frame$coefs$df)])
    if (identical(se_type, "CR0") && length(df) == 1L) {
      return(t_df(df))
    }
  }
  if (identical(vk, .KR_VCOV)) {
    return(dist("note_dist_t_kenward_roger"))
  }
  if (cls == "lmerMod" && identical(ci, "satterthwaite")) {
    return(dist("note_dist_t_satterthwaite"))
  }
  # A selection model tests on summary()'s t with the residual df, which
  # the label carries (`t_df`) for the builder to merge.
  if (cls == "selection" && isTRUE(is.finite(frame$info$extras$selection_df))) {
    return(t_df(frame$info$extras$selection_df))
  }
  # An mmrm fit tests on the df of its own `method =`; the residual df
  # (n - rank(X)) are one number, which the label carries.
  if (cls == "mmrm") {
    ex <- frame$info$extras
    b <- frame$coefs[frame$coefs$estimate_type %in% "B", , drop = FALSE]
    return(switch(
      ex$mmrm_method %||% "Satterthwaite",
      "Kenward-Roger" = dist("note_dist_t_kenward_roger"),
      "Between-Within" = dist("note_dist_t_between_within"),
      "Residual" = t_df(unique(b$df[is.finite(b$df)])[1L]),
      if (startsWith(ex$mmrm_vcov %||% "", "Empirical")) {
        dist("note_dist_t_satterthwaite_cr")
      } else {
        dist("note_dist_t_satterthwaite")
      }
    ))
  }
  switch(
    cls,
    "lmerMod" = ,
    "glmerMod" = ,
    "glmmTMB" = dist("note_dist_normal_large"),
    "lme" = dist("note_dist_t_containment"),
    NULL
  )
}

# What a frame's row shows of the tests and intervals its inference
# sentence governs, as `list(p, tests, ci)`. `p`: a p column, or stars on
# a coefficient (the cells of `apply_stars`, R/regression_render.R).
# `tests`: a t or df column. `ci`: an interval column, when the interval
# is a Wald interval on the distribution of the tests (an allow-list: a
# method not classed here stays out, and the sentence says less rather
# than too much). The AME columns count as their coefficient twins when
# the AME are tested on that distribution, i.e. when no AME sentence of
# their own speaks for the model (`.ame_own_sentence()`).
.inference_shown <- function(frame, show_columns, stars = FALSE) {
  cols <- show_columns
  co <- frame$coefs
  if (
    any(co$estimate_type %in% "ame" & !is.na(co$estimate)) &&
      !.ame_own_sentence(frame)
  ) {
    twin <- c(
      ame = "b",
      ame_se = "se",
      ame_ci = "ci",
      ame_p = "p",
      ame_df = "df"
    )
    cols <- c(cols, unname(twin[intersect(names(twin), show_columns)]))
  }
  if (!is.null(frame$info$extras$mi)) {
    # The survival estimands of a pooled model follow the same rule.
    cols <- c(cols, sub("^(rmst|risk_diff)_(p|ci)$", "\\2", show_columns))
  }
  list(
    p = any(c("p", "p_adj") %in% cols) ||
      (isTRUE(stars) && any(c("b", "beta") %in% cols)),
    tests = any(c("t", "df") %in% cols),
    ci = "ci" %in%
      cols &&
      (frame$info$ci_method %||% "") %in% c("wald", "satterthwaite")
  )
}

# The key of the inference sentence for what `.inference_shown()` found:
# five subjects, {P-values, Tests, none} x {CIs, none} less the empty one,
# whose sentence is then not said (NULL).
.inference_subject_key <- function(shown) {
  ci <- isTRUE(shown$ci)
  if (isTRUE(shown$p)) {
    if (ci) "note_inference_p_ci" else "note_inference_p"
  } else if (isTRUE(shown$tests)) {
    if (ci) "note_inference_tests_ci" else "note_inference_tests"
  } else if (ci) {
    "note_inference_ci"
  }
}


# Phase 7c7b: convert a variance_components data.frame between the
# variance scale (canonical storage in info$random_effects, where SE
# and CI live on sigma^2) and the SD scale (the publication-friendly
# default per Gelman, ARM). Returns a NEW data.frame with the requested
# scale applied to the `variance` / `sd` / `std_error` / `ci_lower` /
# `ci_upper` columns.
#
# Delta-method derivations:
#   * SD <- sqrt(variance) (monotonic, fine for boundary at 0)
#   * SE(sigma)  = SE(sigma^2) / (2 * sigma)
#   * CI(sigma)  = sqrt(CI(sigma^2))  -- monotonic on sigma^2 >= 0
#   * For correlation rows (is_correlation == TRUE), no scale change
#     applies: \u03C1 is unitless, so the values pass through unchanged. Nor
#     for the range and the smoothness of a spatial covariance.
.re_components_on_scale <- function(vc_df, target_scale = c("sd", "variance")) {
  target_scale <- match.arg(target_scale)
  if (!is.data.frame(vc_df) || nrow(vc_df) == 0L) {
    return(vc_df)
  }
  if (identical(target_scale, "variance")) {
    return(vc_df)
  }

  out <- vc_df
  # Convert variance -> sd via sqrt + Delta-method.
  for (i in which(.re_row_kind(vc_df) == "sd")) {
    var_est <- vc_df$variance[i]
    if (is.finite(var_est) && var_est >= 0) {
      out$variance[i] <- sqrt(var_est) # column repurposed as "estimate"
      out$sd[i] <- sqrt(var_est)
    } else {
      out$variance[i] <- NA_real_ # nocov
      out$sd[i] <- NA_real_ # nocov
    }

    if ("std_error" %in% colnames(vc_df)) {
      se_var <- vc_df$std_error[i]
      sd_val <- out$sd[i]
      if (is.finite(se_var) && is.finite(sd_val) && sd_val > 0) {
        out$std_error[i] <- se_var / (2 * sd_val)
      } else {
        out$std_error[i] <- NA_real_
      }
    }
    for (col in c("ci_lower", "ci_upper")) {
      if (col %in% colnames(vc_df)) {
        v <- vc_df[[col]][i]
        out[[col]][i] <- if (is.finite(v) && v >= 0) sqrt(v) else NA_real_
      }
    }
  }
  out
}


# Footer glosses for the component blocks: one line per DISTINCT block
# rendered in the table (gated on is_component rows actually present, so
# show_components = FALSE prints nothing), naming what each block models and
# its scale under exponentiate. A robust vcov covers the component rows too
# (pscl: the whole-model vcovCL; glmmTMB: its full cluster sandwich), so the
# Std. errors line speaks for every row and no disclosure is needed here.
build_component_blocks_footer_block_from_frames <- function(
  frames,
  term_labels = NULL
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }

  # One entry per block of each model: the block's IDENTITY, the model,
  # and the gloss as the note prints it.
  keys <- character(0)
  idx <- integer(0)
  texts <- character(0)
  for (i in seq_along(frames)) {
    f <- frames[[i]]
    cf <- f$coefs
    if (is.null(cf$is_component) || !any(cf$is_component %in% TRUE)) {
      next
    }
    for (blk in f$info$extras$component_blocks %||% list()) {
      gl <- blk$gloss
      if (isTRUE(blk$exp_applied)) {
        gl <- paste0(gl, " ", spicy_str("note_component_exp_or"))
        # A block is exponentiated only under a logit link: its
        # intercept is the baseline odds of the event its gloss names. The
        # note names its row as the row shows: "(Intercept)", or the label
        # `labels` gives its term ("Zero-inflation::(Intercept)").
        int_row <- cf$is_component %in%
          TRUE &
          cf$parent_var %in% blk$label &
          cf$label %in% "(Intercept)" &
          !is.na(cf$estimate)
        if (any(int_row)) {
          int_lab <- resolve_label(cf$term[which(int_row)[1L]], term_labels)
          if (
            identical(int_lab, cf$term[which(int_row)[1L]]) ||
              !nzchar(trimws(int_lab))
          ) {
            int_lab <- "(Intercept)"
          }
          gl <- paste0(
            gl,
            " ",
            spicy_fmt(
              "note_exp_intercept",
              int_lab,
              spicy_str("note_exp_intercept_odds")
            )
          )
        }
      } else if (isTRUE(f$info$extras$exp_applied) && !isTRUE(blk$exp_ok)) {
        gl <- paste0(gl, " ", spicy_str("note_component_not_exp"))
      }
      keys <- c(keys, blk$label)
      idx <- c(idx, i)
      texts <- c(texts, gl)
    }
  }
  if (length(keys) == 0L) {
    return(NULL)
  }
  # Grouped on the block's IDENTITY, never on the caption, so the decision
  # survives a translated caption. Models that share a block and its gloss
  # print it once. Models that share a block but not its gloss (a pscl
  # hurdle with a binomial zero part beside one with a Poisson zero part)
  # print each gloss, attributed to its model as the other per-model
  # notes are: keeping only the first gloss read it into every column.
  lines <- character(0)
  for (k in unique(keys)) {
    on <- which(keys == k)
    if (length(unique(texts[on])) == 1L) {
      lines <- c(lines, texts[on[1L]])
    } else {
      lines <- c(
        lines,
        vapply(
          on,
          function(j) .model_line(frames, idx[j], texts[j]),
          character(1)
        )
      )
    }
  }
  paste(lines, collapse = "\n")
}


# Promote the component blocks (zero-inflation / zero hurdle / dispersion,
# from info$extras$component_blocks) into coefs rows for labeled subordinate
# blocks. Called by the table_regression() orchestrator AFTER the central
# exponentiate (each block applies its OWN link-gated exp -- see below) and
# BEFORE p_adjust: component coefficients are substantive hypotheses and JOIN
# the p-adjust family (unlike ordinal thresholds), and their tests carry stars.
#
# Per-block exponentiation (dev/component_blocks_spec.md D3): exp only where
# the result IS an odds ratio -- the logit-link zero components. Probit /
# cauchit / cloglog zero links, count-type hurdle zero parts (log scale), and
# the dispersion model are left on the link scale (Stata's `irr` precedent:
# the inflate equation is never eform'd; parameters mislabels probit as OR --
# we gate instead). The footer gloss names each block's scale.
.append_component_rows <- function(coefs, blocks, exponentiate) {
  if (is.null(blocks) || length(blocks) == 0L) {
    return(coefs)
  }
  if (is.null(coefs$is_component)) {
    coefs$is_component <- FALSE
  }

  for (blk in blocks) {
    rows <- blk$coefs
    if (is.null(rows) || nrow(rows) == 0L) {
      next # nocov
    }

    est <- rows$estimate
    se <- rows$std_error
    cil <- rows$ci_lower
    ciu <- rows$ci_upper
    if (isTRUE(exponentiate) && isTRUE(blk$exp_ok)) {
      keep <- !rows$is_ref & !is.na(est)
      # exp() + Delta-method SE; z / p invariant (H0: B = 0 <-> exp(B) = 1).
      cil[keep] <- exp(cil[keep])
      ciu[keep] <- exp(ciu[keep])
      se[keep] <- exp(est[keep]) * se[keep]
      est[keep] <- exp(est[keep])
    }

    new <- data.frame(
      # A row of the table is keyed by its block and its coefficient
      # ("Zero-inflation::(Intercept)"): each model fills only the rows of
      # its own blocks, and the same coefficient of two engines' zero
      # parts (the frames carry the bare coefficient name, no "zero_" /
      # "zi." prefix) shares one row within a block. Keyed by the term
      # alone, a zero-inflated and a hurdle fit printed each zero part
      # under both blocks.
      term = paste0(blk$label, "::", rows$term),
      # THE relay from the frame layer to the coefs layer: a component
      # block's `label` field (written by the glmmTMB / pscl frames from
      # `.REG_BLOCK_ZI` / `_HURDLE` / `_HURDLE_ZERO` / `_DISP`) becomes
      # the `parent_var` that every downstream site matches on. It is an
      # identity string on both sides, so nothing is resolved here.
      parent_var = blk$label,
      label = rows$label,
      factor_level_pos = seq_len(nrow(rows)),
      is_ref = rows$is_ref,
      estimate_type = "B",
      estimate = est,
      std_error = se,
      # Wald z, unless `df` set the test of the block (blk$df_set,
      # .apply_df_to_frame()): the rows then carry it.
      df = ifelse(
        rows$is_ref,
        NA_real_,
        if (isTRUE(blk$df_set)) rows$df else Inf
      ),
      statistic = rows$statistic,
      p_value = rows$p_value,
      ci_lower = cil,
      ci_upper = ciu,
      test_type = ifelse(
        rows$is_ref,
        NA_character_,
        if (isTRUE(blk$df_set)) rows$test_type else "z"
      ),
      outcome_level = NA_character_,
      is_component = TRUE,
      # The block's coefficients are B rows, its own `exp_ok` their gate.
      exponentiated = (isTRUE(exponentiate) && isTRUE(blk$exp_ok)) &
        !(rows$is_ref %in% TRUE) &
        !is.na(rows$estimate),
      stringsAsFactors = FALSE
    )
    coefs <- .rbind_union(coefs, new)
  }
  coefs
}


# Promote info$random_effects$variance_components into coefs rows for a
# subordinate "Random effects" block, and one for each other part of a glmmTMB
# fit that has random effects. Called by the table_regression()
# orchestrator (NOT the frame methods) AFTER exponentiate + p_adjust, so those
# paths never touch variance components (a variance is never exponentiated or
# p-adjusted). Mirrors .append_threshold_rows().
#
# estimate_type = "vc" (variance component) is a first-class token: a variance
# parameter is NOT a mean-model coefficient, so it is honestly typed and is
# excluded by construction from the exp / standardize / stars filters (which key
# on "B" / "beta"). The renderer aliases "vc" to the B (estimate) columns for
# display.
#
# statistic / df / p_value are carried as NA: no per-row p by default (H0:
# sigma = 0 is on the boundary; a Wald z is invalid -- no reporting guideline
# asks for it). The correct significance signal is the model-level
# chi-bar-squared LRT (footer line, from info$random_effects$null_lrt). The
# columns are kept so a future opt-in per-term LRT/RLRT test can fill them.
.append_random_effects_rows <- function(
  coefs,
  re,
  re_scale = "sd",
  term_tests = NULL,
  re_test = "none"
) {
  if (is.null(re)) {
    return(coefs)
  }
  vc <- re$variance_components
  if (is.null(vc) || !is.data.frame(vc) || nrow(vc) == 0L) {
    return(coefs)
  }

  # Convert SD / variance / SE / CI to the requested display scale (Delta
  # method for the SD scale). `.re_components_on_scale` repurposes the
  # `variance` column as the scaled point estimate; the other rows keep their
  # value in `corr`.
  vc <- .re_components_on_scale(vc, re_scale)
  kind <- .re_row_kind(vc)
  is_resid <- !is.na(vc$group) & vc$group == "Residual"
  param <- vc$param %||% rep(NA_character_, nrow(vc))

  est <- ifelse(kind == "sd", vc$variance, vc$corr)
  se <- if ("std_error" %in% names(vc)) {
    vc$std_error
  } else {
    rep(NA_real_, nrow(vc))
  }
  cil <- if ("ci_lower" %in% names(vc)) vc$ci_lower else rep(NA_real_, nrow(vc))
  ciu <- if ("ci_upper" %in% names(vc)) vc$ci_upper else rep(NA_real_, nrow(vc))
  # NOTE: `re_columns` is a DISPLAY concern -- it is honored at render time
  # (build_body_row en-dashes the deselected cells on vc rows). The data stays
  # complete here so broom::tidy() / as_structured() always carry full SE + CI.

  label <- vapply(
    seq_len(nrow(vc)),
    function(i) {
      .re_panel_label(
        vc$group[i],
        vc$term[i],
        kind[i] == "cor",
        is_resid[i],
        param[i]
      )
    },
    character(1)
  )
  # On the variance scale the sigma glyph would mislabel the value: promote
  # the SD labels to sigma-squared (correlations are unitless, untouched).
  # The two glyphs are the registry's, as the note that defines them.
  if (identical(re_scale, "variance")) {
    label[kind == "sd"] <- sub(
      paste0("^", .escape_regex(spicy_str("symbol_sigma")), " "),
      paste0(spicy_str("symbol_sigma_sq"), " "),
      label[kind == "sd"]
    )
  }
  # One key per row, so RE rows align across models by structure.
  key <- .re_row_key(vc)
  part <- .re_component(vc)

  new <- data.frame(
    term = key,
    parent_var = ifelse(
      nzchar(part),
      .REG_BLOCKS_RE_PART[part],
      .REG_BLOCK_RE
    ),
    label = label,
    factor_level_pos = seq_len(nrow(vc)),
    is_ref = FALSE,
    estimate_type = "vc",
    estimate = as.numeric(est),
    std_error = as.numeric(se),
    df = NA_real_,
    statistic = NA_real_,
    p_value = NA_real_,
    ci_lower = as.numeric(cil),
    ci_upper = as.numeric(ciu),
    test_type = NA_character_,
    outcome_level = NA_character_,
    stringsAsFactors = FALSE
  )

  # Opt-in per-term tests (re_test = "lrt" / "rlrt"): fill statistic / df /
  # p_value on the matching SD rows (never on correlation / residual rows --
  # a correlation is tested jointly with its slope's variance, and the
  # residual has no zero-variance null).
  if (
    !is.null(term_tests) && is.data.frame(term_tests) && nrow(term_tests) > 0L
  ) {
    row_key <- paste(part, vc$group, vc$term, sep = "\r")
    test_key <- paste(
      .re_component(term_tests),
      term_tests$group,
      term_tests$term,
      sep = "\r"
    )
    idx <- match(row_key, test_key)
    hit <- !is.na(idx) & kind == "sd" & !is_resid
    new$statistic[hit] <- term_tests$statistic[idx[hit]]
    new$df[hit] <- term_tests$df[idx[hit]]
    new$p_value[hit] <- term_tests$p_value[idx[hit]]
    new$test_type[hit] <- if (identical(re_test, "rlrt")) "rlrt" else "chibar2"
  }
  .rbind_union(coefs, new)
}


# Internal: p-value formatter for the LR test line. Returns strings like
# "< .001" or "= 0.034" so the line reads naturally after "p".
#
# The number follows the table's `decimal_mark` like every other rendered
# number: the same footer carries the star legend, and a table built with
# `decimal_mark = ","` used to read "p < .001" three lines above
# "*** p < 0,001". The floor branch quotes `format_p_threshold()` -- the
# legend's own producer -- so the two can no longer disagree, and the
# ordinary branch goes through `.footer_num()`.
#
# Its LEADING ZERO is the package's, not this footer's: `.001` and
# `.500` under a point (the APA drop spicy defaults to), `0,001` and
# `0,500` under a comma (the only form the SI brochure admits), and a
# `p_style` in scope settles it outright for both branches at once.
# This line used to write "= 0.500" under a point while every p cell
# in the table above it wrote ".500".
format_p_value_for_panel <- function(p, decimal_mark = ".") {
  if (!is.finite(p)) {
    return("=\u00A0NA")
  }
  if (p < 0.001) {
    return(paste0("<\u00A0", format_p_threshold(0.001, decimal_mark)))
  }
  paste0(
    "=\u00A0",
    .strip_leading_zero(
      .footer_num(p, 3L, decimal_mark),
      decimal_mark,
      .style_p_leading_zero(decimal_mark)
    )
  )
}


# Label for a single row of the random-effects panel. The glyphs are the
# registry's (`symbol_sigma`, `symbol_rho`), the very keys the note's
# definitions of these rows read. `param`: the parameter a row of a whole
# structured block holds (see .re_block_rows()).
.re_panel_label <- function(
  group,
  term,
  is_correlation,
  is_residual,
  param = NA_character_
) {
  sigma <- spicy_str("symbol_sigma")
  if (isTRUE(is_residual)) {
    return(paste(sigma, "(Residual)"))
  }
  if (!is.na(param)) {
    # A smooth of glmmTMB is its group: "s(x)".
    block <- paste(c(group, term[nzchar(term)]), collapse = " ")
    if (param %in% .RE_DISTANCE_PARAMS) {
      head <- switch(
        param,
        range = spicy_str("label_re_range"),
        smoothness = spicy_str("label_re_smoothness")
      )
      return(paste(head, block))
    }
    if (!isTRUE(is_correlation)) {
      return(paste(sigma, block))
    }
    lag <- sub("^lag ", "", param)
    code <- if (lag == param) param else spicy_fmt("label_re_lag", lag)
    return(paste(
      c(
        spicy_str("symbol_rho"),
        block,
        if (nzchar(code)) sprintf("(%s)", code)
      ),
      collapse = " "
    ))
  }
  if (isTRUE(is_correlation)) {
    return(sprintf("%s %s (%s)", spicy_str("symbol_rho"), group, term))
  }
  if (is.na(term) || !nzchar(term) || term == "(Intercept)") {
    return(sprintf("%s %s (Intercept)", sigma, group))
  }
  sprintf("%s %s %s", sigma, group, term)
}


# The sentence of the likelihood-ratio test of the smooths of a glmmTMB fit
# (.glmmTMB_smooth_lrt()), "" without one: what they are compared with, then
# the statistic as that of the random effects.
.smooth_lrt_text <- function(re, decimal_mark = ".") {
  lrt <- re$smooth_lrt
  if (is.null(lrt)) {
    return("")
  }
  null <- c(
    linear = "note_smooths_null_linear",
    other = "note_smooths_null_other",
    none = "note_smooths_null_none"
  )
  spicy_fmt(
    "note_re_line_lrt",
    spicy_fmt("note_re_method", spicy_str("note_smooths"), re$method),
    .lrt_text(
      spicy_str(null[[lrt$null]]),
      lrt,
      decimal_mark
    )
  )
}

.lrt_text <- function(null_model, lrt, decimal_mark) {
  spicy_fmt(
    "note_re_lrt",
    null_model,
    as.integer(lrt$df),
    .footer_num(lrt$chi2, 2L, decimal_mark),
    format_p_value_for_panel(lrt$p_chibar2, decimal_mark)
  )
}

# Format the per-frame random-effects sentence. Returns NULL when the
# frame has no random-effects content (lm / glm / coxph / etc.).
.format_random_effects_for_frame <- function(frame, decimal_mark = ".", ...) {
  re <- frame$info$random_effects
  if (is.null(re)) {
    return(NULL)
  }
  # A block whose covariance matrix is given has no row. A smooth is no
  # random effect.
  if (
    length(.re_groups_of(re$variance_components)) == 0L &&
      length(re$structures) == 0L
  ) {
    return(NULL)
  }

  # The variance parameters render as table rows; Groups (<factor>) + ICC render as
  # fit-stat rows (aligned per model). The footer keeps only what has no row
  # home: the estimation method (REML / ML) and the model-level LR test vs the
  # no-random-effects model, referred to the chi-bar-squared mixture null
  # (Self & Liang 1987; Stram & Lee 1994) -- the correct, boundary-aware
  # significance signal for the random part. There is deliberately no per-row
  # Wald p on the variance components (no reporting guideline asks for it;
  # see dev/mixed_random_effects_rows_spec.md).
  method_tag <- re$method
  has_method <- !is.null(method_tag) &&
    is.character(method_tag) &&
    length(method_tag) == 1L &&
    !is.na(method_tag) &&
    nzchar(method_tag)
  header <- if (has_method) {
    spicy_fmt(
      "note_re_method",
      spicy_str("label_block_random_effects"),
      method_tag
    )
  } else {
    spicy_str("label_block_random_effects")
  }

  lrt <- re$null_lrt
  lrt_part <- NULL
  if (!is.null(lrt) && is.finite(lrt$chi2) && is.finite(lrt$df)) {
    # The null model in the table language, from the key its producer
    # chose; a frame built without one keeps its English label.
    null_model <- if (is.null(lrt$family_key)) {
      lrt$family_label %||% "no-random model"
    } else {
      # A number among the holes (the theta of a negative binomial) is
      # formatted as the statistic beside it; a family hole (the null of
      # a two-part glmmTMB fit) is written as the titles of the table
      # language write the family, French two-part titles included
      # (.fr_two_part(): "binomiale negative NB1 (modele hurdle)").
      lang <- .spicy_language_option(getOption("spicy.language", "en"))
      args <- lapply(lrt$family_args, function(a) {
        if (is.numeric(a)) {
          .footer_num(a, 2L, decimal_mark)
        } else if (inherits(a, "spicy_family_hole")) {
          word <- .title_family_word(a, lang)
          if (identical(lang, "fr")) .fr_two_part(word) else word
        } else {
          a
        }
      })
      do.call(spicy_fmt, c(list(lrt$family_key), args))
    }
    if (isTRUE(lrt$smooths)) {
      null_model <- spicy_fmt("note_re_null_with_smooths", null_model)
    }
    lrt_part <- .lrt_text(null_model, lrt, decimal_mark)
  }
  # Nothing informative (no method tag, no LR test): suppress entirely.
  if (!has_method && is.null(lrt_part)) {
    return(NULL)
  }
  if (is.null(lrt_part)) {
    return(spicy_fmt("note_re_line", header))
  }
  spicy_fmt("note_re_line_lrt", header, lrt_part)
}


build_singular_footer_block_from_frames <- function(
  frames,
  fit_only = FALSE,
  re_se_ci_shown = TRUE
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # A mixed frame's flag says that its random part is singular; a fixed
  # coefficient it dropped is read off its rows.
  flags <- vapply(
    frames,
    function(f) {
      (isTRUE(f$info$extras$has_singular) ||
        (.is_mixed_frame(f) && .frame_has_dropped_coefs(f))) &&
        !.plm_drops_explained(f)
    },
    logical(1)
  )
  if (!any(flags)) {
    return(NULL)
  }
  affected <- which(flags)
  is_mixed <- vapply(frames[affected], .is_mixed_frame, logical(1))
  # A fit-only table keeps the fact about the random part, which its ICC
  # and conditional R-squared rows rest on, and leaves the rank-deficient
  # design, a fact about coefficients it does not show.
  if (fit_only) {
    keep <- is_mixed &
      vapply(
        frames[affected],
        function(f) isTRUE(f$info$extras$has_singular),
        logical(1)
      )
    affected <- affected[keep]
    is_mixed <- is_mixed[keep]
    if (length(affected) == 0L) {
      return(NULL)
    }
  }
  # Without an SE or CI cell on the random-effect rows, the mixed note
  # keeps the fact and leaves the clause about the omitted cells.
  msg <- function(k) {
    .singular_msg_for_frame(
      frames[[affected[k]]],
      is_mixed[k],
      fit_only,
      fact_only = fit_only || !isTRUE(re_se_ci_shown)
    )
  }
  if (length(frames) == 1L) {
    return(msg(1L))
  }
  per <- vapply(
    seq_along(affected),
    function(k) .model_line(frames, affected[k], msg(k)),
    character(1)
  )
  paste(per, collapse = "\n")
}

# Phase 7c21: distinguish the two singular regimes:
#   * lm / glm: rank-deficient fixed-effect design -- dropped coefs
#     render as -. ASCII en-dash in the renderer.
#   * lmer / glmer / glmmTMB / lme: variance components on the
#     boundary 0 (lme4::isSingular). Random-effect SE / CI are
#     suppressed in `.merMod_attach_wald_se_ci()` to avoid
#     reporting unreliable values; the footer now tells the
#     reader why.
.singular_msg_for_frame <- function(
  frame,
  is_mixed,
  fit_only = FALSE,
  fact_only = fit_only
) {
  rank_msg <- spicy_fmt("note_rank_deficient", spicy_str("cell_undefined"))
  if (isTRUE(is_mixed)) {
    # Table notes state facts about what is shown; the actionable advice
    # ("consider simplifying the random structure") is for the ANALYST
    # at build time, not the reader of a published table -- it moved to
    # the consolidated spicy_caveat warning in table_regression().
    #
    # "at the boundary (0)" named only one of the two boundary regimes
    # and overstated the other: a collapsed component reaches 0 exactly
    # only under lme4 (glmmTMB and nlme optimize a log scale and land
    # near it), and a random-effect correlation pinned at +/-1 is a
    # boundary estimate with no zero variance at all.
    # A table without an SE or CI of the variance components: the fact
    # alone. A mixed fit that dropped a fixed coefficient gets the
    # rank-deficiency fact too, when its rows are shown.
    msg <- c(
      if (!isFALSE(frame$info$extras$has_singular)) {
        spicy_str(
          if (fact_only) "note_singular_mixed_fit" else "note_singular_mixed"
        )
      },
      if (!fit_only && .frame_has_dropped_coefs(frame)) rank_msg
    )
    return(paste(msg, collapse = " "))
  }
  # The note names the glyph the cells carry, so it takes it as an
  # argument rather than re-typing it.
  rank_msg
}

# A coefficient (a B row) the fit could not estimate
# (.unestimated_coefs()); an empty beta, AME or estimand row is not one.
.frame_has_dropped_coefs <- function(frame) {
  cf <- frame$coefs
  is.data.frame(cf) &&
    nrow(cf) > 0L &&
    any(is.na(cf$estimate) & !cf$is_ref & cf$estimate_type %in% "B")
}

.is_mixed_frame <- function(frame) {
  cls <- frame$info$class %||% ""
  cls %in%
    c("lmerMod", "lmerModLmerTest", "glmerMod", "glmmTMB", "lme", "clmm")
}


# re_ci = "profile": the CI cells of the variance-component rows are
# profile-likelihood intervals (asymmetric; no SE by construction), so
# the footer must disclose the method -- a profile CI cannot be
# reconstructed from any SE, mirroring the fixed-effects profile
# disclosure for polr / clm. A fit whose rows have no such interval (a
# singular one, or one whose profile failed) has nothing to disclose.
build_re_profile_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  flags <- vapply(
    frames,
    function(f) {
      vc <- f$info$random_effects$variance_components
      identical(f$info$extras$re_ci %||% "wald", "profile") &&
        any(vc$ci_method %in% "profile")
    },
    logical(1)
  )
  if (!any(flags)) {
    return(NULL)
  }
  # `re_ci` is a single table-wide argument and only mixed frames carry
  # variance-component rows, so one shared line is always unambiguous.
  # lme4 profiles the ML deviance even for a REML fit (devfun2() calls
  # refitML(), lme4 2.1-0 R/profile.R line 511): when a profiled model
  # was fitted by REML the line says so.
  reml <- vapply(
    frames[flags],
    function(f) identical(f$info$random_effects$method, "REML"),
    logical(1)
  )
  if (any(reml)) {
    return(paste(
      spicy_str("note_re_profile_ci"),
      spicy_str("note_re_profile_reml")
    ))
  }
  spicy_str("note_re_profile_ci")
}


# A glmer fit without a stored Hessian (lme4 computes none from 10,000
# observations on): vcov() then takes the variance parameters as known,
# which the label of the standard errors does not say. One shared line when
# one model or every model is such a fit, else a line per model.
build_glmer_vcov_footer_block_from_frames <- function(frames) {
  hit <- which(vapply(
    frames,
    function(f) isTRUE(f$info$extras$vcov_without_hessian),
    logical(1)
  ))
  if (length(hit) == 0L) {
    return(NULL)
  }
  note <- spicy_str("note_glmer_no_hessian")
  if (length(hit) == length(frames)) {
    return(note)
  }
  lines <- vapply(hit, function(k) .model_line(frames, k, note), character(1))
  paste(lines, collapse = "\n")
}


# Variance-component SE / CI of an lmer / glmer fit missing for a
# reason the reader cannot see in the table (extras$re_se_unavailable,
# see .merMod_re_sdcor_vcov): an estimated dispersion, a Hessian that is
# not positive definite, a covariance structure the Hessian route does
# not cover. Same layout as the nlme twin below: one shared line when
# every model is affected for the same reason, else one line per
# affected model. A singular fit is not flagged: its own note says why.
build_re_se_unavailable_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  reasons <- vapply(
    frames,
    function(f) {
      as.character(f$info$extras$re_se_unavailable %||% NA_character_)
    },
    character(1)
  )
  affected <- which(!is.na(reasons))
  if (length(affected) == 0L) {
    return(NULL)
  }
  # Literal keys, so the registry check sees each one used.
  msg <- function(reason) {
    spicy_str(switch(
      reason,
      dispersion = "note_re_se_unavailable_dispersion",
      hessian = "note_re_se_unavailable_hessian",
      structure = "note_re_se_unavailable_structure",
      moments = "note_re_se_unavailable_moments",
      imputed = "note_re_se_unavailable_imputed"
    ))
  }
  if (
    length(frames) == 1L ||
      (length(affected) == length(frames) &&
        length(unique(reasons)) == 1L)
  ) {
    return(msg(reasons[affected[1L]]))
  }
  per <- vapply(
    affected,
    function(k) .model_line(frames, k, msg(reasons[k])),
    character(1)
  )
  paste(per, collapse = "\n")
}


# An rms fit estimated by penalized maximum likelihood
# (extras$penalty, see .rms_penalty()): its coefficients and their
# variance are those of the penalized fit, which the rows do not say.
# "Penalized estimates (penalty: 2)." when every kind of term has the
# same penalty, else the factors that differ ("simple 1, nonlinear 4"):
# the interaction penalties are named only when they differ from the
# nonlinear one, which rms gives them by default. Same layout as the
# notes below: one shared line when one model or every model has the
# same penalty, a line per penalized model otherwise. A likelihood row
# shown for a penalized model (.PENALIZED_LL_TOKENS) adds the sentence
# that says which likelihood and df it uses (.lrm_loglik()), also in a
# table of fit statistics only, where `coef_note` drops the first one.
.PENALIZED_LL_TOKENS <- c(
  "log_lik",
  "deviance",
  "aic",
  "aicc",
  "bic",
  "pseudo_r2_mcfadden"
)

build_penalized_footer_block_from_frames <- function(
  frames,
  decimal_mark = ".",
  show_fit_stats = character(0),
  coef_note = TRUE
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  pen <- lapply(frames, function(f) f$info$extras$penalty)
  shown <- intersect(.PENALIZED_LL_TOKENS, show_fit_stats)
  ll_rows <- vapply(
    frames,
    function(f) {
      fs <- f$info$fit_stats
      any(vapply(
        shown,
        function(k) isTRUE(is.finite(fs[[if (k == "aicc") "aic" else k]])),
        logical(1)
      ))
    },
    logical(1)
  )
  has_pen <- !vapply(pen, is.null, logical(1))
  affected <- which(has_pen & (coef_note | ll_rows))
  if (length(affected) == 0L) {
    return(NULL)
  }
  num <- function(v) {
    .group_digits(trimws(
      formatC(v, format = "fg", digits = 6L, decimal.mark = decimal_mark)
    ))
  }
  txt <- vapply(
    pen[affected],
    function(p) {
      if (length(unique(p)) == 1L) {
        return(spicy_fmt("note_penalized", num(p[[1L]])))
      }
      keys <- c(
        simple = "note_penalty_simple",
        nonlinear = "note_penalty_nonlinear",
        interaction = "note_penalty_interaction",
        nonlinear.interaction = "note_penalty_nonlinear_interaction"
      )
      p <- p[names(p) %in% names(keys)]
      show <- names(p) %in%
        c("simple", "nonlinear") |
        p != unname(p["nonlinear"])
      parts <- vapply(
        names(p)[show %in% TRUE],
        function(k) spicy_fmt(keys[[k]], num(p[[k]])),
        character(1)
      )
      spicy_fmt("note_penalized", .join_note_vars(parts))
    },
    character(1)
  )
  txt <- vapply(
    seq_along(affected),
    function(j) {
      paste(
        c(
          if (coef_note) txt[[j]],
          if (ll_rows[[affected[[j]]]]) spicy_str("note_penalized_fit_stats")
        ),
        collapse = " "
      )
    },
    character(1)
  )
  if (
    length(frames) == 1L ||
      (length(affected) == length(frames) && length(unique(txt)) == 1L)
  ) {
    return(txt[[1L]])
  }
  per <- vapply(
    seq_along(affected),
    function(j) .model_line(frames, affected[[j]], txt[[j]]),
    character(1)
  )
  paste(per, collapse = "\n")
}


# Variance-component SE / CI missing because the approximate covariance
# matrix of the variance parameters is not positive definite
# (extras$re_apvar_not_pd, see .lme_apvar_not_pd). Same layout as the
# size note above: one shared line when one model or every model is
# affected, a prefixed line per affected model otherwise.
build_re_apvar_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  affected <- vapply(
    frames,
    function(f) isTRUE(f$info$extras$re_apvar_not_pd),
    logical(1)
  )
  if (!any(affected)) {
    return(NULL)
  }
  msg <- spicy_str("note_re_apvar_not_pd")
  if (length(frames) == 1L || all(affected)) {
    return(msg)
  }
  per <- vapply(
    which(affected),
    function(k) .model_line(frames, k, msg),
    character(1)
  )
  paste(per, collapse = "\n")
}


# Why the ICC row is not there, when the reason is the model's own
# structure: `random_effects$icc_omitted` (see
# .merMod_icc_omitted_reason). A mixed table asks for `icc` by default
# and simply drops the row when it is NA, which leaves a reader of a
# two-factor fit comparing their table against a one-factor example and
# finding a line missing with nothing said. The row STAYS absent -- there
# is no single number it could hold -- and the footer states why.
#
# Gated on the token actually being asked for: a caller who dropped the
# fit-statistics block wants no fit-statistics prose either.
build_icc_omitted_footer_block_from_frames <- function(
  frames,
  show_fit_stats = character(0)
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  if (!"icc" %in% show_fit_stats) {
    return(NULL)
  }
  reasons <- vapply(
    frames,
    function(f) {
      as.character(f$info$random_effects$icc_omitted %||% NA_character_)
    },
    character(1)
  )
  if (all(is.na(reasons))) {
    return(NULL)
  }
  # The vocabulary of `icc_omitted` is closed: `.merMod_icc_omitted_reason()`
  # emits "multi_group" or NA, and the NA half never reaches here. The
  # default therefore names an internal inconsistency rather than
  # returning a value -- because the value it used to return was
  # NA_character_, and a footer builder that hands back NA does not stay
  # silent: with one model it made the block itself NA, and with two it
  # composed the literal line "Model 1: NA". Measured, on a made-up
  # token. A reason token added without its sentence must fail here, not
  # print the word NA to a reader.
  msg <- function(reason) {
    switch(
      reason,
      multi_group = spicy_str("note_icc_multi_group"),
      spicy_abort(
        c(
          sprintf(
            "Internal: no footer sentence for `icc_omitted` reason %s.",
            sQuote(reason)
          ),
          "i" = paste0(
            "Add the reason to build_icc_omitted_footer_block_from_frames() ",
            "together with its i18n key."
          )
        ),
        class = "spicy_internal_invariant"
      )
    )
  }
  affected <- which(!is.na(reasons))
  # One shared line when every model says the same thing -- the reason is
  # a property of a structure, and several models usually share it.
  if (
    length(affected) == length(frames) &&
      length(unique(reasons[affected])) == 1L
  ) {
    return(msg(reasons[affected][1L]))
  }
  paste(
    vapply(
      affected,
      function(k) .model_line(frames, k, msg(reasons[k])),
      character(1)
    ),
    collapse = "\n"
  )
}


# Conditional-logit reference (base) alternative, read from
# extras$reference_alternative -- the discrete-choice sibling of the
# multinomial reference-outcome note below (Stata asclogit's "base
# alternative"). Fact-only; deduped across models like its sibling.
build_reference_alternative_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  refs <- vapply(
    frames,
    function(f) {
      as.character(f$info$extras$reference_alternative %||% NA_character_)
    },
    character(1)
  )
  if (all(is.na(refs))) {
    return(NULL)
  }
  affected <- which(!is.na(refs))
  msg <- function(ref) spicy_fmt("note_reference_alternative", ref)
  if (
    length(affected) == length(frames) &&
      length(unique(refs[affected])) == 1L
  ) {
    return(msg(refs[affected][1L]))
  }
  per <- vapply(
    affected,
    function(k) {
      .model_line(frames, k, msg(refs[k]))
    },
    character(1)
  )
  paste(per, collapse = "\n")
}


# Multinomial reference (base) outcome, read from
# extras$reference_outcome. Stata prints its "base outcome" under
# every mlogit table; a multinomial table is unreadable without it
# (every coefficient is a contrast AGAINST that category), so the
# note is emitted for every multinomial frame in BOTH layouts
# (outcome-as-columns and per-outcome rows). Fact-only.
build_reference_outcome_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  refs <- vapply(
    frames,
    function(f) {
      as.character(f$info$extras$reference_outcome %||% NA_character_)
    },
    character(1)
  )
  if (all(is.na(refs))) {
    return(NULL)
  }
  affected <- which(!is.na(refs))
  msg <- function(ref) spicy_fmt("note_reference_outcome", ref)
  # One shared line only when EVERY model in the table is multinomial
  # and shares one reference -- in a mixed-class table an unqualified
  # line would read as applying to the non-multinomial models too
  # (same all-affected bar as the other per-model notes).
  if (
    length(affected) == length(frames) &&
      length(unique(refs[affected])) == 1L
  ) {
    return(msg(refs[affected][1L]))
  }
  per <- vapply(
    affected,
    function(k) {
      .model_line(frames, k, msg(refs[k]))
    },
    character(1)
  )
  paste(per, collapse = "\n")
}


# Frame-aware sibling of build_exponentiate_footer_block(). Reads
#   frame$info$extras$exp_applied (was extract$exp_applied)
#   frame$info$extras$exp_header  (was extract$exp_header)
#
# G4 disclosure: when an SE column is actually displayed, the sentence
# also states the SE scale (delta method; Stata [R] logistic convention
# se(OR) = OR x se(b)) and that the CI -- the exponential of the
# link-scale CI endpoints, Wald or profile alike -- is asymmetric. The
# table note says what IS shown; the negative-space explanation (the CI
# is NOT reconstructable as estimate +/- z x SE) is reader pedagogy and
# lives in ?table_regression, not in a publication table note. Without a
# visible SE column the short sentence suffices. In a table mixing
# exponentiated and identity-link models, the sentence is scoped to the
# exponentiated models (an lm's SE column in the same table is
# OLS-scale).
build_exponentiate_footer_block_from_frames <- function(
  frames,
  show_columns = character(0),
  column_labels = NULL
) {
  relabeled <- names(column_labels)
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  applied <- vapply(
    frames,
    function(f) isTRUE(f$info$extras$exp_applied),
    logical(1)
  )
  # Without a `b` column the coefficients shown are the standardized ones,
  # exponentiated in every model but a Bayesian one.
  beta_shown <- !"b" %in% show_columns && "beta" %in% show_columns
  if (beta_shown) {
    exp_beta <- vapply(
      frames,
      function(f) {
        any(f$coefs$exponentiated & f$coefs$estimate_type %in% "beta")
      },
      logical(1)
    )
    beta_shown <- any(exp_beta)
    if (!any(c("se", "ci") %in% show_columns)) {
      applied <- applied & exp_beta
    }
  }
  if (!any(applied)) {
    return(NULL)
  }
  hdrs <- unique(vapply(
    frames[applied],
    function(f) f$info$extras$exp_header,
    character(1)
  ))
  # A `b` column the user relabeled does not show the abbreviation: the
  # quantity is named in full ("odds ratios" for "OR"), and so is the
  # scale of the SE ("on the odds ratio scale").
  scale_hdr <- hdrs[1L]
  if ("b" %in% relabeled) {
    scale_hdr <- .reg_exp_header_term(hdrs[1L], "note_exp_scale_")
    hdrs <- unique(vapply(hdrs, .reg_exp_header_term, character(1)))
  }

  scope <- if (all(applied)) {
    spicy_str("note_exp_scope_all")
  } else {
    spicy_fmt(
      "note_exp_scope_partial",
      paste(
        vapply(
          which(applied),
          function(i) .model_ref(frames, i),
          character(1)
        ),
        collapse = ", "
      )
    )
  }

  # Bayesian frames exponentiate the DRAWS (SE = posterior MAD SD of
  # exp(draws), exact) rather than crossing scales by the delta
  # method, and under ci_method = "hdi" the interval is recomputed on
  # the exponentiated draws rather than transformed -- the gloss must
  # say which mechanism produced the displayed numbers.
  is_bayes_f <- vapply(
    frames,
    function(f) {
      !is.null(f$info$extras$posterior_engine)
    },
    logical(1)
  )
  bayes_applied <- is_bayes_f & applied
  se_gloss <- if (all(is_bayes_f[applied])) {
    spicy_str("note_exp_se_gloss_bayes")
  } else if (any(bayes_applied)) {
    spicy_str("note_exp_se_gloss_mixed")
  } else {
    spicy_str("note_exp_se_gloss_delta")
  }
  any_hdi <- any(vapply(
    frames[applied],
    function(f) {
      identical(f$info$ci_method, "posterior_hdi")
    },
    logical(1)
  ))
  # A displayed SE column also makes the gloss say the interval is
  # asymmetric. The qualifier lives inside the key, so a language can
  # place it and agree it with its noun. Without a CI column the sentence
  # says nothing of an interval (the `_no_ci` keys).
  se_shown <- "se" %in% show_columns
  ci_shown <- "ci" %in% show_columns
  # The SE and CI columns are named by their headers: the default terms,
  # or the labels `column_labels` gives them (`note_column_ref`), passed as
  # arguments.
  ref <- function(tk, default, ref_key = "note_column_ref") {
    if (tk %in% relabeled) {
      spicy_fmt(ref_key, column_labels[[tk]])
    } else {
      spicy_str(default)
    }
  }
  ci_gloss <- if (any_hdi) {
    spicy_fmt(
      if (se_shown) "note_exp_ci_gloss_hdi_asym" else "note_exp_ci_gloss_hdi",
      ref("ci", "note_exp_ci_term")
    )
  } else {
    spicy_fmt(
      if (se_shown) {
        "note_exp_ci_gloss_standard_asym"
      } else {
        "note_exp_ci_gloss_standard"
      },
      ref("ci", "note_exp_ci_term_of")
    )
  }

  # Cumulative-cloglog frames print the grouped-time proportional-
  # hazards ratio exp(-B) (the parametrization puts hazards on -B);
  # the sign convention must be disclosed next to the HR definition. The
  # exp(B) of a gamma flexsurvreg fit is a ratio of rates.
  told <- function(flag) {
    any(vapply(
      frames[applied],
      function(f) isTRUE(f$info$extras[[flag]]),
      logical(1)
    ))
  }
  meaning <- paste(
    c(
      if (told("exp_hr_negated")) spicy_str("note_exp_hr_negated"),
      if (told("exp_rate_ratio")) spicy_str("note_exp_rate_ratio")
    ),
    collapse = ""
  )

  single <- length(hdrs) == 1L || (beta_shown && !se_shown)
  shown <- if (!beta_shown) {
    paste(hdrs, collapse = " / ")
  } else if ("beta" %in% relabeled) {
    column_labels[["beta"]]
  } else {
    spicy_str("header_exp_beta")
  }
  key <- if (se_shown && single) {
    if (ci_shown) "note_exp_with_se_single" else "note_exp_with_se_single_no_ci"
  } else if (se_shown) {
    if (ci_shown) "note_exp_with_se_multi" else "note_exp_with_se_multi_no_ci"
  } else if (single) {
    if (ci_shown) "note_exp_no_se_single" else "note_exp_no_se_single_no_ci"
  } else {
    if (ci_shown) "note_exp_no_se_multi" else "note_exp_no_se_multi_no_ci"
  }
  # The holes of the four sentences: the scope, the header (twice in the
  # single-family SE sentence), the SE gloss when an SE column is shown,
  # the CI gloss when a CI column is, the cloglog and the gamma sentences.
  args <- c(
    list(scope, shown),
    if (se_shown) list(ref("se", "note_exp_se_term", "note_exp_se_ref")),
    if (se_shown && single) list(scale_hdr),
    if (se_shown) list(se_gloss),
    if (ci_shown) list(ci_gloss),
    list(meaning)
  )
  do.call(spicy_fmt, c(list(key), args))
}


# The sentence that names an exponentiated intercept. exp(B0) sits under
# the ratio header without being a ratio: it is the baseline value of
# what the link models (Stata: "_cons estimates baseline odds"), named
# from the family and the link `spicy_glm_exp_header()` reads too. One
# estimand for every model that shows an intercept: no model named.
# Otherwise each estimand with its models, as the other per-model notes
# name them. The row is named by the label it shows, `intercept_label`
# (what `labels` gives "(Intercept)"), or "(Intercept)" when that label
# is blank; one sentence per label when the models show two.
# ADR dev/decisions/2026-09-05-exp-intercept-under-ratio-header.md.
build_exp_intercept_footer_block_from_frames <- function(
  frames,
  show_columns = character(0),
  show_intercept = TRUE,
  intercept_label = "(Intercept)"
) {
  if (
    !is.list(frames) ||
      length(frames) == 0L ||
      !any(c("b", "se", "ci") %in% show_columns)
  ) {
    return(NULL)
  }
  if (!nzchar(trimws(intercept_label))) {
    intercept_label <- "(Intercept)"
  }
  row <- vapply(
    frames,
    .frame_intercept_label,
    character(1),
    show_intercept,
    intercept_label
  )
  key <- vapply(
    seq_along(frames),
    function(i) {
      if (is.na(row[i]) || !isTRUE(frames[[i]]$info$extras$exp_applied)) {
        return(NA_character_)
      }
      .exp_intercept_key(frames[[i]]$info)
    },
    character(1)
  )
  labs <- unique(row[!is.na(key)])
  if (length(labs) == 0L) {
    return(NULL)
  }
  vapply(
    labs,
    function(lab) {
      on <- row %in% lab
      keys <- unique(key[on & !is.na(key)])
      if (length(keys) == 1L && !anyNA(key[on])) {
        return(spicy_fmt("note_exp_intercept", lab, spicy_str(keys)))
      }
      items <- vapply(
        keys,
        function(k) {
          refs <- vapply(
            which(on & key %in% k),
            function(i) .model_ref(frames, i),
            character(1)
          )
          spicy_fmt(
            "note_exp_intercept_models",
            spicy_str(k),
            paste(refs, collapse = ", ")
          )
        },
        character(1)
      )
      # The estimands are objects of one verb: commas, as every list a
      # note gives (a semicolon only when an item holds a comma).
      spicy_fmt("note_exp_intercept", lab, .join_note_vars(items))
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# The label of the intercept row the table shows for the model of `f`,
# NA when it shows none: its tagged intercept (`is_intercept`, else the
# "(Intercept)" term) under `show_intercept = TRUE`, which takes
# `intercept_label`, or an intercept `show_intercept` does not govern
# (the alternative-specific constants of mlogit), which `labels` does
# not reach and keeps "(Intercept)". The intercepts of the component
# blocks are named in the gloss of their block.
.frame_intercept_label <- function(
  f,
  show_intercept = TRUE,
  intercept_label = "(Intercept)"
) {
  cf <- f$coefs
  if (is.null(cf) || nrow(cf) == 0L) {
    return(NA_character_)
  }
  b <- cf$estimate_type == "B" &
    !((cf$is_component %||% FALSE) %in% TRUE) &
    !(cf$is_ref %in% TRUE) &
    !is.na(cf$estimate)
  tagged <- if (!is.null(cf$is_intercept)) {
    cf$is_intercept %in% TRUE
  } else {
    cf$term == "(Intercept)"
  }
  if (isTRUE(show_intercept) && any(b & tagged)) {
    intercept_label
  } else if (any(b & !tagged & cf$label %in% "(Intercept)")) {
    "(Intercept)"
  } else {
    NA_character_
  }
}

# The registry key of the estimand of an exponentiated intercept, by
# family and link; NA when they name no single quantity, and the note
# then says nothing rather than something wrong. A cumulative (ordinal)
# model has cut-points, never exponentiated, and a Cox model no
# intercept. That of an extended-support beta regression is a location of
# its latent variable, no odds. The quantile of a log-time survreg
# distribution that equals exp(B0) whatever its scale: the mean of the
# exponential, the median of the lognormal and the log-logistic, the 63.2nd
# percentile of the Weibull.
.exp_intercept_key <- function(info) {
  fam <- info$family$family
  link <- info$family$link
  if (!is.character(fam) || length(fam) != 1L || !is.character(link)) {
    return(NA_character_)
  }
  if (identical(info$class, "survreg")) {
    return(switch(
      fam,
      exponential = "note_exp_intercept_survival_mean",
      lognormal = ,
      loglogistic = "note_exp_intercept_survival_median",
      weibull = ,
      rayleigh = "note_exp_intercept_survival_p632",
      NA_character_
    ))
  }
  binom <- fam %in% c("binomial", "quasibinomial", "bernoulli")
  count <- grepl(
    "poisson|nbinom|negbin|neg_binomial|^Negative Binomial|geometric|genpois|compois",
    fam
  )
  mean_fam <- fam %in%
    c(
      "gaussian",
      "Gamma",
      "gamma",
      "inverse.gaussian",
      "tweedie",
      "lognormal",
      "ziGamma",
      "beta",
      "quasi"
    )
  if (fam %in% c("cumulative", "cox", .BETAREG_EXTENDED)) {
    return(NA_character_)
  }
  if (identical(link, "logit")) {
    return("note_exp_intercept_odds")
  }
  if (identical(link, "cloglog") && binom) {
    return("note_exp_intercept_cumhazard")
  }
  if (!identical(link, "log")) {
    return(NA_character_)
  }
  if (binom) {
    "note_exp_intercept_risk"
  } else if (count) {
    "note_exp_intercept_rate"
  } else if (mean_fam) {
    "note_exp_intercept_mean"
  } else {
    NA_character_
  }
}


# Frame-aware sibling of build_p_adjust_footer_block().
# Column mapping (legacy -> frame, established in Phase 0b sub-step 2):
#   cf$estimate_type -> coefs$estimate_type   (same column name)
#   cf$is_intercept  -> derived (term == "(Intercept)")
#   cf$is_reference  -> coefs$is_ref          (renamed)
#   cf$p_value       -> coefs$p_value         (same)
build_p_adjust_footer_block_from_frames <- function(
  frames,
  p_adjust,
  show_columns = NULL,
  column_labels = NULL,
  starred = FALSE
) {
  if (
    identical(p_adjust, "none") ||
      is.null(p_adjust) ||
      !is.list(frames) ||
      length(frames) == 0L
  ) {
    return(NULL)
  }
  # Inside `p_adjust_tables()`, the families span the tables.
  over <- .p_family_current()
  if (!is.null(over)) {
    return(.p_family_reg_note(over, show_columns, column_labels, starred))
  }
  fam <- .p_adjust_families(frames, show_columns, starred)
  # A table of outcomes is one family: the exposure rows of every model.
  blocks <- frames[[1L]]$info$extras$outcome_blocks
  if (length(frames) == 1L && is.data.frame(blocks) && fam$m[[1L]] >= 2L) {
    return(.p_adjust_name_columns(
      spicy_fmt(
        "note_p_adjusted_outcomes",
        nrow(blocks),
        fam$m[[1L]],
        .p_adjust_method_name(p_adjust)
      ),
      show_columns,
      column_labels
    ))
  }
  .p_adjust_note_text(
    p_adjust,
    fam$m,
    fam$ame,
    fam$ame_ref,
    fam$m_ref,
    show_columns = show_columns,
    labels = column_labels,
    estimands = fam$estimands,
    show_p = fam$show_p
  )
}

# Beside the raw p column (`show_columns = "p_adj"`), the sentence of the
# adjustment of the coefficients opens on the header of the adjusted
# column ("p adj.: p-values adjusted for 3 tests (Holm method)."), and the
# raw column, when shown, is named next ("p: unadjusted p-values."): the
# reader knows which of the two columns is adjusted, and how. Each column
# is named by the header it shows: its `column_labels` entry, if any.
.p_adjust_name_columns <- function(sentence, show_columns, labels = NULL) {
  if (is.null(sentence) || !"p_adj" %in% show_columns) {
    return(sentence)
  }
  header <- function(tk, key) {
    if (tk %in% names(labels)) labels[[tk]] else spicy_str(key)
  }
  out <- spicy_fmt(
    "note_p_adj_column",
    header("p_adj", "header_p_adj"),
    lowercase_first(sentence)
  )
  if ("p" %in% show_columns) {
    out <- paste(out, spicy_fmt("note_p_raw_column", header("p", "header_p")))
  }
  out
}

# The sentence of a family other than the coefficients' (`kind`: "ame",
# "rmst", "risk_diff"), named by the header `column_labels` gives its
# estimand, and opened by the header of its p column when the user names
# it ("AME p adj.: AME p-values adjusted ..."). The catalog sentence takes
# its lower case after that label before the estimand's label replaces its
# abbreviation, which the user's label keeps as typed.
.p_adjust_own_column <- function(txt, kind, labels = NULL) {
  col <- paste0(kind, "_p")
  named <- col %in% names(labels)
  if (named) {
    txt <- lowercase_first(txt)
  }
  txt <- .p_adjust_estimand_label(txt, kind, labels)
  if (named) {
    txt <- spicy_fmt("note_p_adj_column", labels[[col]], txt)
  }
  txt
}

# The sentence of an estimand's p-values (`kind`, "rmst" or "risk_diff")
# names the estimand by the header of its column: under a `column_labels`
# entry, the label, which the note defines in place of "dRMST" or
# "dRisk" (`build_survival_estimand_footer_block_from_frames()`).
.p_adjust_estimand_label <- function(txt, kind, labels = NULL) {
  key <- c(
    rmst = "header_rmst_no_horizon",
    risk_diff = "header_risk_diff_no_horizon"
  )
  if (!kind %in% names(key) || !kind %in% names(labels)) {
    return(txt)
  }
  abbr <- spicy_str(key[[kind]])
  at <- regexpr(abbr, txt, fixed = TRUE)
  if (at < 0L) {
    return(txt)
  }
  paste0(
    substr(txt, 1L, at - 1L),
    labels[[kind]],
    substring(txt, at + nchar(abbr))
  )
}

# The size of the family of term tests of a frame (`.TERM_TEST_TYPES`):
# one test per term, however many coefficient rows repeat it.
.term_test_family_size <- function(f) {
  cf <- f$coefs
  if (is.null(cf) || nrow(cf) == 0L) {
    return(0L)
  }
  rows <- which(.partial_p_rows(cf) & !is.na(cf$p_value))
  rows <- rows[!(cf$is_ref[rows] %in% TRUE)]
  length(unique(.reg_term_test_groups(cf, rows)))
}

# The sentence of the adjustment of the term tests, when the table shows
# their p-values (`partial_p`): a family of its own in each model, as in
# tidy(), named by the header of its column ("p (F): p-values adjusted
# for 3 tests (Holm method)."), or over the tables of `p_adjust_tables()`.
# Without the column, nothing is said of it.
build_term_p_adjust_footer_block_from_frames <- function(
  frames,
  p_adjust,
  show_columns = NULL,
  column_labels = NULL
) {
  if (
    identical(p_adjust, "none") ||
      is.null(p_adjust) ||
      !"partial_p" %in% show_columns ||
      !is.list(frames) ||
      length(frames) == 0L
  ) {
    return(NULL)
  }
  m <- vapply(frames, .term_test_family_size, integer(1))
  if (all(m == 0L)) {
    return(NULL)
  }
  # Inside `p_adjust_tables()`, the family spans the tables; one that
  # only this table enters is worded as its own adjustment.
  over <- .p_family_current()$families[[.TERM_TEST_FAMILY]]
  # A table of outcomes is one family across its outcomes, as the
  # coefficients' sentence says.
  blocks <- frames[[1L]]$info$extras$outcome_blocks
  sentence <- if (!is.null(over)) {
    method <- .p_family_current()$method
    if (over$tables > 1L) {
      .p_family_sentence("note_p_adjusted_family", over, method)
    } else {
      .p_adjust_sentence(method, over$m)
    }
  } else if (length(frames) == 1L && is.data.frame(blocks) && m >= 2L) {
    spicy_fmt(
      "note_p_adjusted_outcomes",
      nrow(blocks),
      m,
      .p_adjust_method_name(p_adjust)
    )
  } else {
    .p_adjust_sentence(p_adjust, m[m > 0L])
  }
  headers <- if ("partial_p" %in% names(column_labels)) {
    column_labels[["partial_p"]]
  } else {
    tests <- lapply(frames, function(f) .partial_p_tests(f$coefs))
    unique(vapply(
      tests[lengths(tests) > 0L],
      .partial_p_header,
      character(1),
      show_columns = show_columns
    ))
  }
  spicy_fmt(
    "note_p_adj_column",
    .join_and(headers),
    .case_after_label(sentence)
  )
}

# The families of tests the p-value note counts, one size per model:
# `m`, the family of the coefficients (or of the AME, when the table
# shows only their p-values), and `ame`, the AME family of each model
# that has one, when the table shows the AME p-values.
.p_adjust_families <- function(frames, show_columns = NULL, starred = FALSE) {
  # The families the table shows, by the one predicate the family of
  # `p_adjust_tables()` reads too (`.reg_p_families_shown()`): a p column,
  # or stars on an estimate. A family the table does not show has nothing
  # for the note to say.
  shown <- if (is.null(show_columns)) {
    c("B", "ame", "rmst", "risk_diff")
  } else {
    .reg_p_families_shown(show_columns, starred)
  }
  # The size of one family of a model: the rows of one estimate type that
  # apply_p_adjust_to_frame_coefs() adjusts together.
  family_size <- function(f, type) {
    cf <- f$coefs
    if (is.null(cf) || nrow(cf) == 0L) {
      return(0L)
    }
    # Mirror apply_p_adjust_to_frame_coefs() exactly: component-block
    # intercepts ("Zero-inflation::(Intercept)", ...) are excluded
    # from the family by their display LABEL -- counting them here made
    # the footer's m overstate the adjustment actually performed.
    # (label may be absent on synthetic frames; treat as non-intercept.)
    # The cut-points of an ordinal model, the scale effects of a clm, the
    # error terms of a selection or an mlogit model and the random
    # coefficients of a mixed logit join the rows after the adjustment,
    # outside its family.
    lbl <- cf$label %||% rep(NA_character_, nrow(cf))
    thr <- cf$is_threshold %||% rep(FALSE, nrow(cf))
    pv <- cf$parent_var %||% rep(NA_character_, nrow(cf))
    sum(
      cf$estimate_type == type &
        cf$term != "(Intercept)" &
        !(lbl %in% "(Intercept)") &
        !((cf$is_intercept %||% FALSE) %in% TRUE) &
        !cf$is_ref &
        !(thr %in% TRUE) &
        !(pv %in% c(.REG_BLOCK_SCALE, .REG_BLOCKS_AUX)) &
        !is.na(cf$p_value)
    )
  }
  sizes <- if ("B" %in% shown) {
    vapply(frames, family_size, integer(1), type = "B")
  } else {
    integer(length(frames))
  }
  # The AME p-values are a family of their own, which the note counts when
  # the table shows them: as large as the coefficients' for a single
  # outcome, k times larger for the AME on k outcome categories.
  ame <- if ("ame" %in% shown) {
    vapply(frames, family_size, integer(1), type = "ame")
  } else {
    integer(length(frames))
  }
  # The p-values of the survival estimands (dRMST, dRisk) are adjusted in
  # families of their own too, one per estimand, counted when the table
  # shows them.
  est <- lapply(
    c(rmst = "rmst", risk_diff = "risk_diff"),
    function(type) {
      if (type %in% shown) {
        vapply(frames, family_size, integer(1), type = type)
      } else {
        integer(length(frames))
      }
    }
  )
  refs <- vapply(
    seq_along(frames),
    function(i) .model_ref(frames, i),
    character(1)
  )
  c(
    .p_adjust_combine(sizes, ame, "B" %in% shown, refs),
    list(estimands = .p_adjust_estimands(est, refs)),
    # Each model's own counts, which a stacked table combines over its
    # panels as this function combines them over the models.
    list(
      b_raw = sizes,
      ame_raw = ame,
      estimands_raw = est,
      show_p = "B" %in% shown,
      show_columns = intersect(c("p", "p_adj"), show_columns)
    )
  )
}

# The families of the survival estimands' p-values from each model's
# counts (`raw`, a list named by estimand): the counts of the models that
# have one, named by their models (`ref`) when another model of the table
# has none, as `.p_adjust_combine()` names the AME family. An estimand no
# model tests is left out.
.p_adjust_estimands <- function(raw, refs) {
  out <- lapply(raw, function(x) {
    has <- x > 0L
    if (!any(has)) {
      return(NULL)
    }
    list(m = x[has], ref = if (any(!has) && sum(has) >= 2L) refs[has])
  })
  out[!vapply(out, is.null, logical(1))]
}

# The families the note counts from each model's own counts: `b`, the
# coefficients', and `ame`, the AME's (0 for a model with no AME, a Cox
# model, a fallback). `show_p`, whether the table shows the coefficients'
# p-values; `refs`, the names of the models. When the table shows only
# the AME p-values, the AME family is the family of the note. When two
# models at least carry a family and another does not (an intercept-only
# model, a Cox model beside AME), the family is named by its models
# (`m_ref`, `ame_ref`): "respectively" would count over the wrong models.
.p_adjust_combine <- function(b, ame, show_p, refs) {
  ref_of <- function(x) {
    has <- x > 0L
    if (any(!has) && sum(has) >= 2L) refs[has]
  }
  ame_ref <- ref_of(ame)
  ame <- ame[ame > 0L]
  if (length(ame) > 0L && (all(b == 0L) || !show_p)) {
    return(list(m = ame, ame = ame, ame_ref = ame_ref, m_ref = ame_ref))
  }
  m_ref <- ref_of(b)
  if (!is.null(m_ref)) {
    b <- b[b > 0L]
  }
  list(m = b, ame = ame, ame_ref = ame_ref, m_ref = m_ref)
}

# The p-value note of families `m` and `ame` (`.p_adjust_families()`),
# each named by its models (`m_ref`, `ame_ref`) when not every model of
# the table has one.
.p_adjust_note_text <- function(
  p_adjust,
  m,
  ame = integer(0),
  ame_ref = NULL,
  m_ref = NULL,
  show_columns = NULL,
  labels = NULL,
  estimands = list(),
  show_p = NULL
) {
  # No coefficient tested, nothing adjusted: no sentence, as in the
  # descriptive tables.
  if (all(m == 0L) && !length(estimands)) {
    return(NULL)
  }
  named <- function(key, sizes, ref) {
    spicy_fmt(
      key,
      .join_and(as.character(sizes)),
      .join_and(ref),
      .p_adjust_method_name(p_adjust)
    )
  }
  # The sentence of one family other than the coefficients' (`kind`: the
  # AME, an estimand), opened by the header `column_labels` gives its p
  # column, as `p_adj` opens its own.
  own_family <- function(kind, sizes, ref) {
    txt <- if (length(ref) == length(sizes)) {
      named(.P_ADJUST_SENTENCE_KEYS[[kind]][["named"]], sizes, ref)
    } else {
      .p_adjust_sentence(p_adjust, sizes, kind = kind)
    }
    .p_adjust_own_column(txt, kind, labels)
  }
  # A table that shows the p-values of the estimands alone, neither the
  # coefficients' nor the AME's, words only their sentences. Whether the
  # coefficients' p-values are shown, by a p column or by stars, is the
  # verdict of `.reg_p_families_shown()` (`show_p`).
  shows_b <- show_p %||% any(c("p", "p_adj") %in% show_columns)
  main <- !all(m == 0L) &&
    (!length(estimands) || length(ame) > 0L || isTRUE(shows_b))
  # Two families adjusted or more (the coefficients and the AME, a
  # survival estimand): one sentence names them all, with the number of
  # tests in each (`.p_adjust_families_sentence()`), so that no reader
  # takes them for one family.
  fams <- list()
  if (main) {
    first <- if (length(ame) > 0L && !isTRUE(shows_b)) "ame" else "coef"
    fams[[first]] <- list(m = m, ref = m_ref)
  }
  if (length(ame) > 0L && is.null(fams$ame)) {
    fams$ame <- list(m = ame, ref = ame_ref)
  }
  for (kind in names(estimands)) {
    fams[[kind]] <- list(m = estimands[[kind]]$m, ref = estimands[[kind]]$ref)
  }
  if (length(fams) >= 2L && !"p_adj" %in% show_columns) {
    whole <- .p_adjust_families_sentence(p_adjust, fams, labels)
    if (!is.null(whole)) {
      return(whole)
    }
  }
  # Each coefficient is a test, and the family is one model. The sentence
  # keeps its subject, "P-values adjusted ...": no "P-values:" lead comes
  # before it here, unlike in the descriptive tables
  # (`.desc_p_adjust_note()`).
  out <- if (!main) {
    NULL
  } else if (length(m_ref) == length(m)) {
    named("note_p_adjusted_per_named_model", m, m_ref)
  } else {
    .p_adjust_sentence(p_adjust, m)
  }
  # Beside the sentence of another family, the coefficients' names its
  # family ("Coefficients: p-values adjusted ...").
  if (
    !is.null(out) &&
      identical(names(fams)[[1L]], "coef") &&
      length(fams) >= 2L &&
      !"p_adj" %in% show_columns
  ) {
    out <- spicy_fmt("note_p_family_coef_lead", lowercase_first(out))
  }
  # When only the AME p-values are shown, the sentence is theirs (`m` is
  # the AME family): it names no p column.
  if (main && any(c("p", "p_adj") %in% show_columns)) {
    out <- .p_adjust_name_columns(out, show_columns, labels)
  }
  # The AME family, and the family of each estimand, get their own
  # sentence when its size differs, and beside `p_adj`, whose sentence
  # names the coefficients' column only.
  same <- identical(ame, m) && identical(ame_ref, m_ref)
  if (length(ame) > 0L && (!same || "p_adj" %in% show_columns)) {
    out <- paste(c(out, own_family("ame", ame, ame_ref)), collapse = " ")
  }
  for (kind in names(estimands)) {
    e <- estimands[[kind]]
    same <- main && identical(e$m, m) && identical(e$ref, m_ref)
    if (!same || "p_adj" %in% show_columns) {
      out <- paste(c(out, own_family(kind, e$m, e$ref)), collapse = " ")
    }
  }
  out
}


# The sentence of an adjustment run in several families at once (`fams`,
# a list named by family -- "coef", "ame", "rmst", "risk_diff" -- each
# with the size of the family in each model, `m`, and the models that
# carry it, `ref`), which names the families: "P-values adjusted for 2
# tests in each family (coefficients and dRMST; Holm method)." When the
# families differ in size, the numbers follow in the order of the
# families ("for 2 and 4 tests respectively"); in a table of several
# models, the numbers follow the models when every family has the same.
# NULL when one sentence cannot say it -- families on different models,
# sizes that differ both between the families and between the models, a
# p column the user named -- and each family keeps its own sentence
# (`.p_adjust_note_text()`).
.p_adjust_families_sentence <- function(p_adjust, fams, labels = NULL) {
  if (
    any(vapply(fams, function(f) !is.null(f$ref), logical(1))) ||
      any(paste0(names(fams), "_p") %in% names(labels))
  ) {
    return(NULL)
  }
  name_of <- function(kind) {
    if (kind %in% c("rmst", "risk_diff") && kind %in% names(labels)) {
      return(labels[[kind]])
    }
    spicy_str(switch(
      kind,
      coef = "note_p_family_coef",
      ame = "header_ame",
      rmst = "header_rmst_no_horizon",
      risk_diff = "header_risk_diff_no_horizon"
    ))
  }
  families <- .join_and(vapply(names(fams), name_of, character(1)))
  method <- .p_adjust_method_name(p_adjust)
  sizes <- lapply(fams, `[[`, "m")
  m <- sizes[[1L]]
  same <- all(vapply(sizes, identical, logical(1), m))
  if (same && length(m) == 1L) {
    if (m == 1L) {
      return(spicy_fmt("note_p_adjusted_families_one", families, method))
    }
    return(spicy_fmt(
      "note_p_adjusted_families",
      as.character(m),
      families,
      method
    ))
  }
  if (same) {
    if (all(m == 1L)) {
      return(spicy_fmt(
        "note_p_adjusted_families_per_model_one",
        families,
        method
      ))
    }
    if (length(unique(m)) == 1L) {
      return(spicy_fmt(
        "note_p_adjusted_families_per_model",
        as.character(m[[1L]]),
        families,
        method
      ))
    }
    return(spicy_fmt(
      "note_p_adjusted_families_per_model_unequal",
      families,
      method,
      .join_and(as.character(m))
    ))
  }
  if (all(lengths(sizes) == 1L)) {
    return(spicy_fmt(
      "note_p_adjusted_families_unequal",
      families,
      method,
      .join_and(as.character(unlist(sizes)))
    ))
  }
  NULL
}


# Frame-aware sibling of build_polynomial_contrasts_footer_block().
# Column mapping:
#   coefs$factor_level -> coefs$label   (renamed; never NA in frame --
#                                        fallback to term for non-factor
#                                        predictors: a coefficient named
#                                        ".lin" or a variable named ".x"
#                                        is no trend).
#   coefs$factor_term  -> coefs$parent_var
build_polynomial_contrasts_footer_block_from_frames <- function(
  frames,
  displayed_parent_vars = NULL,
  labels = NULL
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  poly_vars <- character(0)
  poly_suffixes <- character(0)
  for (f in frames) {
    coefs <- f$coefs
    if (is.null(coefs) || nrow(coefs) == 0L) {
      next
    }
    is_poly <- .is_poly_suffix(coefs$label) &
      !coefs$label %in% coefs$parent_var
    if (any(is_poly)) {
      poly_vars <- union(poly_vars, unique(coefs$parent_var[is_poly]))
      poly_suffixes <- union(poly_suffixes, unique(coefs$label[is_poly]))
    }
  }
  if (length(poly_vars) == 0L) {
    return(NULL)
  }
  # Phase 7c22 (item f): only emit the polynomial-trends note when the
  # ordered factor SURVIVES the keep / drop display filter. Without
  # the filter, the note would describe a variable that the reader
  # doesn't actually see in the table.
  if (!is.null(displayed_parent_vars)) {
    poly_vars <- intersect(poly_vars, displayed_parent_vars)
    if (length(poly_vars) == 0L) return(NULL)
  }
  inform_polynomial_pedagogy()

  # Named as the header of its rows, without a backtick, which is code and
  # which LaTeX prints as an opening quote.
  vars_str <- paste(
    vapply(poly_vars, .reg_factor_display, character(1), labels = labels),
    collapse = ", "
  )
  plural <- length(poly_vars) > 1L

  suffix_label <- function(s) {
    switch(
      s,
      ".L" = spicy_str("note_poly_degree_linear"),
      ".Q" = spicy_str("note_poly_degree_quadratic"),
      ".C" = spicy_str("note_poly_degree_cubic"),
      ordinal_label(poly_suffix_degree(s))
    )
  }
  degree <- vapply(poly_suffixes, poly_suffix_degree, integer(1))
  poly_suffixes <- poly_suffixes[order(degree)]
  legend <- paste(
    vapply(
      poly_suffixes,
      function(s) sprintf("%s\u00A0=\u00A0%s", s, suffix_label(s)),
      character(1)
    ),
    collapse = ", "
  )

  spicy_fmt(
    if (plural) "note_poly_trends_plural" else "note_poly_trends_singular",
    vars_str,
    legend
  )
}


# The factors whose coefficients a table shows under their contrasts, in a
# block, a component or an interaction. Read once `keep` and `drop` have
# run. None in a table without a column of coefficients.
.reg_coded_factors <- function(aligned) {
  if (!aligned$b_shown) {
    return(character(0))
  }
  ca <- aligned$coefs_aligned
  b <- ca[ca$estimate_type %in% "B" & !ca$is_reference, ]
  # A row of a component names its factor behind its block.
  block <- .reg_block_prefix(b$factor_term)
  of <- .reg_row_factor(b$factor_term, b$factor_level, b$term)
  within <- !is.na(of) & startsWith(of, paste0(b$factor_term, "::"))
  of[within] <- substring(of, nchar(b$factor_term) + 3L)[within]
  parts <- lapply(aligned$interaction_parts[unique(b$term)], `[[`, "parts")
  crossed <- unlist(lapply(unlist(parts, recursive = FALSE), function(p) {
    if (isTRUE(p$coded)) p$var
  }))
  unique(c(of, crossed))
}

# The sentences on the coding of the factors: `coded`, by model, what to say
# of each factor by its name, and `text`, which words it for several factors.
# A factor that its models code and show alike is said once for the table,
# any other by model.
.coding_notes <- function(frames, coded, text, ...) {
  # What each model with factor `v` says of it, NULL when it codes it
  # otherwise.
  said_by <- function(v) {
    has <- vapply(
      frames,
      function(f) {
        levels <- lapply(.screen_fits(attr(f, "fit")), .reg_fit_levels)
        v %in% unlist(lapply(levels, names))
      },
      NA
    )
    unique(lapply(coded[has], `[[`, v))
  }
  vars <- unique(unlist(lapply(coded, names)))
  says <- lapply(stats::setNames(nm = vars), said_by)
  common <- Filter(function(x) length(x) == 1L, says)
  out <- if (length(common) > 0L) text(lapply(common, `[[`, 1L), ...)
  own <- lapply(coded, function(x) x[setdiff(names(x), names(common))])
  idx <- which(lengths(own) > 0L)
  if (length(idx) > 0L) {
    texts <- vapply(
      own[idx],
      function(x) paste(text(x, ...), collapse = " "),
      ""
    )
    out <- c(out, .note_lines_by_model(frames, idx, texts))
  }
  out
}

# What the rows of a contrast coding are, the factors of one coding together:
# `factors`, the name of the coding, or NA, by factor.
.note_contrast_coding <- function(factors, labels = NULL) {
  shown <- vapply(names(factors), .reg_factor_display, "", labels = labels)
  codings <- unlist(factors)
  vapply(
    unique(codings),
    function(coding) {
      vars <- shown[codings %in% coding]
      many <- length(vars) > 1L
      if (is.na(coding)) {
        key <- if (many) "note_contrasts_many" else "note_contrasts_one"
        return(spicy_fmt(key, .join_note_vars(vars)))
      }
      spicy_fmt(
        if (many) "note_contrasts_many_named" else "note_contrasts_one_named",
        .join_note_vars(vars),
        coding
      )
    },
    ""
  )
}

# The factors of `coded` under a sum-to-zero coding, by model: the level
# without a coefficient (`left_out`), the one its AME or its survival
# differences are against (`ref`, NA without) and whether the coefficients
# are exponentiated.
.reg_sum_coded <- function(frames, coded) {
  if (length(coded) == 0L) {
    return(list())
  }
  lapply(frames, function(f) {
    left_out <- .sum_left_out(attr(f, "fit"))
    cf <- .reg_bare_outcome_rows(f$coefs, "label")
    ref <- cf[cf$is_ref %in% TRUE & cf$estimate_type %in% .CONTRAST_TYPES, ]
    shown <- intersect(names(left_out), coded)
    lapply(stats::setNames(nm = shown), function(v) {
      list(
        left_out = left_out[[v]],
        ref = ref$label[match(v, ref$parent_var)],
        exp = isTRUE(f$info$extras$exp_applied)
      )
    })
  })
}

# The same for the other contrasts, polynomials excepted: the name of the
# coding, or NA.
.reg_contrast_coded <- function(frames, coded) {
  if (length(coded) == 0L) {
    return(list())
  }
  lapply(frames, function(f) {
    x <- .contrast_coding_names(attr(f, "fit"))
    as.list(x[names(x) %in% coded])
  })
}

# What the rows of a sum-to-zero coding compare, and the level without one;
# with AME or survival differences beside them, the level these are against.
# Exponentiated, a coefficient compares with the geometric mean.
build_sum_coding_footer_block_from_frames <- function(
  frames,
  summed,
  show_columns,
  labels = NULL,
  grouped = TRUE,
  column_labels = NULL
) {
  tokens <- c(
    if (any(.AME_COLUMN_TOKENS %in% show_columns)) "ame",
    intersect(c("rmst", "risk_diff"), show_columns)
  )
  keys <- c(
    ame = "header_ame",
    rmst = "header_rmst_no_horizon",
    risk_diff = "header_risk_diff_no_horizon"
  )
  contrasts <- vapply(
    tokens,
    function(tk) {
      if (tk %in% names(column_labels)) {
        column_labels[[tk]]
      } else {
        spicy_str(keys[[tk]])
      }
    },
    ""
  )
  name <- function(v) .reg_factor_display(v, if (grouped) labels)
  # "c", or "c (g), z (h)" for several factors.
  level <- function(factors, what) {
    lv <- vapply(factors, `[[`, "", what)
    lv <- mapply(.reg_ref_level_label, names(factors), lv, list(labels))
    if (length(factors) > 1L) {
      lv <- mapply(
        spicy_fmt,
        "note_reference_categories_item",
        lv,
        vapply(names(factors), name, "")
      )
    }
    .join_note_vars(lv)
  }
  text <- function(factors) {
    many <- length(factors) > 1L
    said <- spicy_fmt(
      if (many) "note_sum_coding_many" else "note_sum_coding_one",
      .join_note_vars(vapply(names(factors), name, "")),
      spicy_str(
        if (factors[[1L]]$exp) {
          "note_sum_coding_geometric_mean"
        } else {
          "note_sum_coding_mean"
        }
      ),
      level(factors, "left_out")
    )
    factors <- Filter(function(x) !is.na(x$ref), factors)
    if (length(contrasts) > 0L && length(factors) > 0L) {
      said <- paste(
        said,
        spicy_fmt(
          "note_sum_coding_reference",
          .join_and(contrasts),
          .join_note_vars(vapply(names(factors), name, "")),
          level(factors, "ref")
        )
      )
    }
    said
  }
  .coding_notes(frames, summed, function(factors) {
    exp <- vapply(factors, `[[`, NA, "exp")
    vapply(unique(exp), function(e) text(factors[exp == e]), "")
  })
}


# Ordinal labels for polynomial degrees >= 4 (.L .Q .C are
# special-cased in suffix_label). "^4" -> "quartic", "^5" -> "quintic",
# "^k" for k > 6 falls back to "degree-k".
ordinal_label <- function(k) {
  switch(
    as.character(k),
    "4" = spicy_str("note_poly_degree_quartic"),
    "5" = spicy_str("note_poly_degree_quintic"),
    "6" = spicy_str("note_poly_degree_sextic"),
    spicy_fmt("note_poly_degree_generic", k)
  )
}

# Pedagogical inform fired ONCE per R session the first time any
# ordered (contr.poly) factor is rendered by table_regression().
# Uses rlang::inform's built-in frequency mechanism: subsequent
# calls in the same session with the same `.frequency_id` are
# muffled. Resets at the start of a new R session, which is the
# correct cadence for a "did you know" hint.
inform_polynomial_pedagogy <- function() {
  rlang::inform(
    c(
      paste0(
        "Ordered factor(s) detected. Polynomial contrasts ",
        "(the R default for `ordered()`) decompose the factor ",
        "into orthogonal trend components: `.L` = linear, ",
        "`.Q` = quadratic, `.C` = cubic, `^k` = degree k. ",
        "Coefficients are trends across the ordered levels, ",
        "NOT per-level effects against a reference."
      ),
      "i" = paste0(
        "To display per-level (treatment) effects, refit ",
        "with `factor(x, ordered = FALSE)` or set ",
        "`options(contrasts = c(\"contr.treatment\", ",
        "\"contr.treatment\"))`."
      )
    ),
    # rlang::inform is called directly (spicy_inform has no
    # .frequency passthrough); the spicy_info parent is attached
    # by hand so the spicy_inform() contract holds regardless.
    class = c("spicy_polynomial_contrasts_info", "spicy_info"),
    .frequency = "once",
    .frequency_id = "spicy_polynomial_contrasts_info"
  )
}


# Frame-aware sibling of build_reference_categories_footer_block().
# Column mapping:
#   coefs$is_reference -> coefs$is_ref       (renamed)
#   coefs$factor_term  -> coefs$parent_var   (renamed; fallback to term
#                                             handled at reshape time;
#                                             for is_ref rows the
#                                             parent_var IS the factor
#                                             variable name)
#   coefs$factor_level -> coefs$label        (renamed; for is_ref rows
#                                             the label IS the reference
#                                             level name)
build_reference_categories_footer_block_from_frames <- function(
  frames,
  reference_style,
  labels = NULL,
  grouped = TRUE,
  summed = character(0)
) {
  if (!identical(reference_style, "footer")) {
    return(NULL)
  }
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  pairs <- character(0)
  seen <- character(0)
  frames <- lapply(frames, function(f) {
    f$coefs <- .reg_bare_outcome_rows(f$coefs, c("term", "label")) |>
      .reg_bare_predictor_rows()
    # The reference of the AME of a factor under a sum-to-zero coding,
    # which has a note of its own.
    ame <- f$coefs$estimate_type %in% .CONTRAST_TYPES
    f$coefs <- f$coefs[!(ame & f$coefs$parent_var %in% summed), ]
    f
  })
  ref_mixed <- .reg_ref_mixed_factors_from_frames(frames)
  for (f in frames) {
    coefs <- f$coefs
    if (is.null(coefs) || nrow(coefs) == 0L) {
      next
    }
    ref_rows <- coefs[isTRUE_vec(coefs$is_ref), , drop = FALSE]
    if (nrow(ref_rows) == 0L) {
      next
    }
    for (i in seq_len(nrow(ref_rows))) {
      ft <- ref_rows$parent_var[i]
      lvl <- ref_rows$label[i]
      if (is.na(ft) || !nzchar(ft) || is.na(lvl) || !nzchar(lvl)) {
        next
      }
      fct <- .reg_row_factor(ft, lvl, ref_rows$term[i])
      mixed <- fct %in% ref_mixed
      key <- if (mixed) fct else paste0(fct, "=", lvl)
      if (key %in% seen) {
        next
      }
      seen <- c(seen, key)
      # A reference the models do not share: each level followed by the
      # models it is the reference of, "sex = Men (Model 1), Women
      # (Model 2)", once for the factor.
      shown <- if (mixed) {
        .reg_ref_levels_by_model(frames, fct, labels)
      } else {
        .reg_ref_level_label(ft, lvl, labels, ref_rows$term[i])
      }
      # The reference row of a component or of a linear predictor carries
      # its factor in its label ("mined: yes"): the pair is the header of
      # its rows and that label, as the table shows them, so a caption
      # with "=" in it ("Zero hurdle, Pr(y = 0)") never reads as the
      # pair's equation.
      pairs <- c(
        pairs,
        if (fct != ft) {
          paste(
            spicy_fmt("label_block_header", .reg_block_label(ft)),
            shown
          )
        } else {
          # Named as the header of its rows. A flat table has no header:
          # its rows carry the name of the variable, not its label.
          var <- .reg_factor_display(ft, if (grouped) labels)
          sprintf("%s\u00A0=\u00A0%s", var, shown)
        }
      )
    }
  }
  if (!length(pairs)) {
    return(NULL)
  }
  spicy_fmt(
    "note_reference_categories",
    paste(pairs, collapse = spicy_str("note_reference_categories_sep"))
  )
}


# Coefficient rows given per outcome category ("b: Men", of the term
# "b: sexMen") with the names they share across categories, in the columns
# `cols`: a factor has one reference in all of them, which a note or a
# header says once.
.reg_bare_outcome_rows <- function(cf, cols) {
  for (o in setdiff(cf$outcome_level, NA)) {
    pre <- paste0(o, ": ")
    for (col in cols) {
      i <- which(cf$outcome_level == o & startsWith(cf[[col]], pre))
      cf[[col]][i] <- substring(cf[[col]][i], nchar(pre) + 1L)
    }
  }
  cf
}


# The same for the rows of a linear predictor of a vglm fit ("mean::gb",
# shown "g: b" under "mean:"): the coding of a factor is that of the fit,
# so its reference is one. A component has its own model and stays apart.
.reg_bare_predictor_rows <- function(cf) {
  if (length(cf$term) == 0L) {
    return(cf)
  }
  fct <- .reg_row_factor(cf$parent_var, cf$label, cf$term)
  i <- which(fct != cf$parent_var & !.reg_is_block(cf$parent_var))
  if (length(i)) {
    at <- nchar(cf$parent_var[i]) + 3L
    var <- substring(fct[i], at)
    cf$term[i] <- substring(cf$term[i], at)
    cf$label[i] <- substring(cf$label[i], nchar(var) + 3L)
    cf$parent_var[i] <- var
  }
  cf
}


# `.reg_ref_mixed_factors()` over the coefficient rows of `frames`.
.reg_ref_mixed_factors_from_frames <- function(frames) {
  rows <- lapply(frames, function(f) {
    cf <- f$coefs
    if (
      is.null(cf) || nrow(cf) == 0L || is.null(cf$is_ref) || is.null(cf$term)
    ) {
      return(NULL)
    }
    data.frame(
      term = cf$term,
      is_ref = cf$is_ref %in% TRUE,
      factor = .reg_row_factor(cf$parent_var, cf$label, cf$term),
      stringsAsFactors = FALSE
    )
  })
  rows <- do.call(rbind, rows)
  if (is.null(rows)) {
    return(character(0))
  }
  .reg_ref_mixed_factors(rows$term, rows$is_ref, rows$factor)
}

# The references of factor `fct` (`.reg_row_factor()`) in a table whose models do not share it:
# each level followed by the models it is the reference of, in the order
# of the models, "Men (Model 1), Women (Model 2)" -- the item form of the
# notes that give one value per model ("12 (Model 1), 9 (Model 2)").
.reg_ref_levels_by_model <- function(frames, fct, labels = NULL) {
  lvl <- vapply(
    frames,
    function(f) {
      cf <- f$coefs
      if (is.null(cf) || nrow(cf) == 0L) {
        return(NA_character_)
      }
      own <- .reg_row_factor(cf$parent_var, cf$label, cf$term)
      i <- which(isTRUE_vec(cf$is_ref) & own %in% fct)[1L]
      if (is.na(i)) {
        return(NA_character_)
      }
      .reg_ref_level_label(cf$parent_var[i], cf$label[i], labels, cf$term[i])
    },
    character(1)
  )
  items <- vapply(
    unique(lvl[!is.na(lvl)]),
    function(l) {
      refs <- vapply(
        which(lvl %in% l),
        function(i) .model_ref(frames, i),
        character(1)
      )
      spicy_fmt(
        "note_reference_categories_item",
        l,
        .join_note_vars(refs)
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
  paste(items, collapse = spicy_str("note_list_sep_comma"))
}

# Vectorized isTRUE: maps each element to TRUE iff it is TRUE
# (length-1, non-NA, non-FALSE). Used in the footer collector
# above where `coefs$is_reference` may carry NAs for non-factor
# rows in some bind paths.
isTRUE_vec <- function(x) {
  !is.na(x) & as.logical(x)
}


# ---- Theme: nested declaration (Q6) --------------------------------------

# Returns NULL by design: the nested comparison block emitted by
# format_nested_comparison_footer() (Step 9) is self-explanatory under
# its "-- Model comparison --" header. Adding a paragraph that
# announces it would just be redundant noise above the block. The
# function is kept as a hook so Phase 2/3 can reintroduce
# class-specific declarations (LRT for glm, REML for merMod, etc.)
# without changing the dispatcher.
build_nested_footer_block <- function(nested) {
  NULL
}


# The models that estimate the coefficients of collinear predictors without
# dropping one, a multinom or a gam: nothing in the rows says that the values
# are not those of each predictor.
build_rank_kept_footer_block_from_frames <- function(frames) {
  kept <- vapply(frames, function(f) isTRUE(f$info$extras$rank_kept), NA)
  if (!any(kept)) {
    return(NULL)
  }
  idx <- which(kept)
  .note_lines_by_model(
    frames,
    idx,
    rep(spicy_str("note_rank_kept"), length(idx))
  )
}


# The parameter a clm fit estimates for its link (.clm_link_parameter()), with
# its standard error when the fit has one.
build_link_parameter_footer_block_from_frames <- function(
  frames,
  decimal_mark = "."
) {
  texts <- vapply(
    frames,
    function(f) {
      p <- f$info$extras$link_parameter
      if (!isTRUE(is.finite(p$estimate))) {
        return(NA_character_)
      }
      est <- .surv_param_num(p$estimate, decimal_mark)
      if (is.finite(p$std_error)) {
        spicy_fmt(
          "note_link_parameter_se",
          f$info$family$link,
          est,
          .surv_param_num(p$std_error, decimal_mark)
        )
      } else {
        spicy_fmt("note_link_parameter", f$info$family$link, est)
      }
    },
    character(1)
  )
  idx <- which(!is.na(texts))
  if (length(idx) == 0L) {
    return(NULL)
  }
  .note_lines_by_model(frames, idx, texts[idx])
}


# The sign of the non-proportional effects of a clm fit, the opposite of that
# of its summary(): link(P(Y <= j)) = theta_j - x'beta - u'gamma_j. A vglm fit
# has the same block with one sign for all its rows, which its own note gives.
build_npo_direction_footer_block_from_frames <- function(frames) {
  texts <- vapply(
    frames,
    function(f) {
      cf <- f$coefs
      v <- cf$parent_var[cf$estimate_type %in% "B" & !is.na(cf$estimate)]
      if (!identical(f$info$class, "clm") || !any(v %in% .REG_BLOCK_NPO)) {
        return(NA_character_)
      }
      # Every predictor can be in `nominal =`: no other row to compare with.
      # Under `sign.location = "positive"`, the other rows have the other sign.
      spicy_str(
        if (isTRUE(f$info$extras$structured_thresholds)) {
          "note_npo_direction_structured"
        } else if (
          all(.reg_is_block(v)) || .clm_sign(attr(f, "fit"), "location") > 0
        ) {
          "note_npo_direction_alone"
        } else {
          "note_npo_direction"
        }
      )
    },
    character(1)
  )
  idx <- which(!is.na(texts))
  if (length(idx) == 0L) {
    return(NULL)
  }
  .note_lines_by_model(frames, idx, texts[idx])
}


# An extended-support beta regression: its coefficients are those of the
# latent variable its outcome censors at 0 and 1 (`coefs_shown`), and the
# exceedance nu given in the call, which has no row, is said here.
build_extended_support_footer_block_from_frames <- function(
  frames,
  coefs_shown = TRUE,
  decimal_mark = "."
) {
  said <- function(text) {
    texts <- vapply(
      frames,
      function(f) {
        if (identical(f$info$family$family, .BETAREG_EXTENDED)) {
          text(f$info$extras$nu_given)
        } else {
          NA_character_
        }
      },
      character(1)
    )
    idx <- which(!is.na(texts))
    if (length(idx) > 0L) .note_lines_by_model(frames, idx, texts[idx])
  }
  c(
    if (coefs_shown) said(function(nu) spicy_str("note_extended_support")),
    said(function(nu) {
      if (is.null(nu)) {
        return(NA_character_)
      }
      nu <- formatC(nu, format = "fg", digits = 6L, decimal.mark = decimal_mark)
      spicy_fmt("note_extended_support_nu", trimws(nu))
    })
  )
}


# Footer gloss for the "Scale effects" block of a heteroskedastic clm
# (`scale = ~`). The coefficients act on log(sigma) of the latent variable,
# so exp(zeta) is a ratio of latent standard deviations -- NOT an odds ratio.
# The rows are materialized after exponentiation, so under exponentiate = TRUE
# they stay on the log scale and the note says so.
build_scale_effects_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  has_scale <- any(vapply(
    frames,
    function(f) {
      ft <- f$coefs$parent_var
      # Deliberately the ONE block, not `.reg_is_block()`: this gloss
      # explains the scale equation and nothing else.
      !is.null(ft) && any(ft %in% .REG_BLOCK_SCALE)
    },
    logical(1)
  ))
  if (!has_scale) {
    return(NULL)
  }
  gloss <- spicy_fmt(
    "note_scale_effects_gloss",
    spicy_str("label_block_scale_effects")
  )
  exp_any <- any(vapply(
    frames,
    function(f) {
      isTRUE(f$info$extras$exp_applied)
    },
    logical(1)
  ))
  if (isTRUE(exp_any)) {
    gloss <- paste0(gloss, spicy_str("note_scale_effects_not_exp"))
  }
  paste0(gloss, ".")
}


# One Bayesian footer note, under the table's decimal mark.
#
# The Stan frame builds its two notes at BUILD time, where the mark is
# not known -- a frame is the model's data and carries no typography.
# So it stores the numeric diagnostics beside the baked sentence, and
# the render layer replays the SAME producer with the table's mark.
# Under a point the replay is byte-identical to the stored string (same
# function, same arguments), which is what makes this safe; a frame
# with no diagnostics (glmmTMB's convergence verdict, a test stub, a
# frame from an older cached fixture) keeps its string verbatim.
.marked_stan_note <- function(numbers, baked, producer, decimal_mark) {
  if (is.list(numbers)) {
    out <- tryCatch(
      list(value = producer(numbers, decimal_mark)),
      error = function(e) NULL
    )
    if (!is.null(out)) {
      return(as.character(out$value %||% NA_character_))
    }
    # An ERROR from the producer -- a malformed slot on a foreign or
    # future-schema frame -- falls back to the baked string the frame
    # carries for exactly that case. A legitimate NULL (the producer
    # has nothing to say) does NOT: the two must stay distinct, or a
    # quiet diagnostics set would resurrect a stale sentence.
  }
  as.character(baked %||% NA_character_)
}


# Footer note for the PSIS-LOO fit-stat rows: the elpd SE, without
# which the ELPD / LOOIC rows cannot support a comparison judgment.
# Same dedupe convention as the sibling builders.
#
# The sentence is re-rendered HERE, under the table's mark, from the
# numeric diagnostics the frame carries (`extras$stan_loo`) -- the
# frame's baked `loo_note` is the same producer's output at a point
# and stays the fallback for anything that supplies only the string.
build_loo_footer_block_from_frames <- function(frames, decimal_mark = ".") {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  notes <- vapply(
    frames,
    function(f) {
      .marked_stan_note(
        f$info$extras$stan_loo,
        f$info$extras$loo_note,
        .stan_loo_text,
        decimal_mark
      )
    },
    character(1)
  )
  if (all(is.na(notes))) {
    return(NULL)
  }
  affected <- which(!is.na(notes))
  # The bare (unattributed) note is only honest when EVERY model in
  # the table carries the same note: in a mixed frequentist+Bayesian
  # table the SE(ELPD) and its reliability caveats are per-model
  # facts and keep their "Model k:" prefix (same convention as the
  # convergence and reference-outcome builders).
  if (
    length(unique(notes[affected])) == 1L &&
      length(affected) == length(notes)
  ) {
    return(notes[affected][1L])
  }
  paste(
    vapply(
      affected,
      function(k) {
        .model_line(frames, k, notes[k])
      },
      character(1)
    ),
    collapse = "\n"
  )
}


# Footer note from an engine's own convergence verdict, whatever the
# engine: the Bayesian sampler-diagnostics guard (max R-hat / min ESS /
# divergent transitions past their Vehtari-et-al. targets) and the
# glmmTMB optimizer's non-convergence flags both fill
# extras$convergence_note. NULL -- and therefore silent -- for a fit
# whose engine reports no problem.
#
# The Bayesian arm carries numeric diagnostics as well (R-hat, E-BFMI),
# so its sentence is re-rendered here under the table's mark; the
# glmmTMB arm has no number in it and passes through as the string its
# engine wrote. A non-converged fit whose table shows a fit statistic
# other than a count (`show_fit_stats`, the rows printed) adds that the
# statistics come from the same stopping point
# (`note_nonconvergence_fit_stats`): they are kept, and the note says
# what they are worth.
build_convergence_footer_block_from_frames <- function(
  frames,
  decimal_mark = ".",
  show_fit_stats = character(0)
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  notes <- vapply(
    frames,
    function(f) {
      .marked_stan_note(
        f$info$extras$stan_convergence,
        f$info$extras$convergence_note,
        .stan_convergence_text,
        decimal_mark
      )
    },
    character(1)
  )
  if (all(is.na(notes))) {
    return(NULL)
  }
  counts <- c(
    "nobs",
    "weighted_nobs",
    "n_events",
    "n_groups",
    "max_cluster_size",
    "fixed_effects"
  )
  for (k in which(!is.na(notes))) {
    f <- frames[[k]]
    if (
      is.null(f$info$extras$stan_convergence) &&
        length(setdiff(.reg_shown_fit_stats(list(f), show_fit_stats), counts))
    ) {
      notes[k] <- paste(notes[k], spicy_str("note_nonconvergence_fit_stats"))
    }
  }
  affected <- which(!is.na(notes))
  if (
    length(unique(notes[affected])) == 1L && length(affected) == length(notes)
  ) {
    return(notes[affected][1L])
  }
  paste(
    vapply(
      affected,
      function(k) {
        .model_line(frames, k, notes[k])
      },
      character(1)
    ),
    collapse = "\n"
  )
}
