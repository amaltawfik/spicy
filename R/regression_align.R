# ---- Subordinate blocks: the frozen identity ------------------------------
#
# A subordinate block -- ordinal cut-points, partial-PO effects, the scale
# equation of a heteroskedastic clm, mixed variance components, the two-part
# count components -- is named by an English string that travels the whole
# pipeline as `coefs$parent_var` and, after alignment, as `factor_term`.
#
# That string is the block's IDENTITY, not its caption. Seven producers
# write it (the ordinal / glmmTMB / pscl frames, the random-effects
# builder), nine sites match on it (the bottom-of-table sort below, the
# refs-first exemption, the section rule, the row-label branch, the
# keep / drop exemption, the cloglog refusal, the scale-effects gloss), and
# it is PUBLISHED as data by `broom::tidy()` (the `factor_term` column) and
# by `as_structured()` (`.variable`). It is frozen English and never
# translated; the caption a reader sees is resolved from it at render time
# by `.reg_block_label()`.
#
# The literals used to be re-typed at every one of those sites -- four lists
# of seven, plus three scalars, 52 occurrences in all -- so nothing in the
# source said that the sort list and the membership list had to hold the
# same seven strings. They diverged once already: the sort list was missing
# `Non-proportional effects` until 25bf3966, which let a multi-model table
# interleave that block among a later model's predictors.
#
# The ORDER of `.REG_BLOCK_TERMS` is load-bearing: it IS the bottom-of-table
# order (`align_frames()` walks it, moving each block in turn to the end).
# Every other consumer uses it as a SET, through `.reg_is_block()`.
.REG_BLOCK_TERMS <- c(
  # First: the smooth terms of a GAM complete its parametric coefficients
  # (dev/decisions/2026-11-19-gam-smooth-terms-block.md).
  "Smooth terms",
  "Zero-inflation",
  "Zero hurdle",
  "Zero hurdle, Pr(y = 0)",
  "Dispersion",
  "Precision",
  # The sigma, rho (and two-step inverse Mills ratio) of a selection model.
  "Error terms",
  # The spread and the covariance of the random coefficients of a mixed logit.
  "Random coefficients",
  "Scale effects",
  # Before Thresholds, matching the single-model layout.
  "Non-proportional effects",
  "Thresholds",
  "Random effects",
  # Those of the other parts of a glmmTMB fit, in the order of their blocks.
  "Random effects, zero-inflation",
  "Random effects, zero hurdle, Pr(y = 0)",
  "Random effects, dispersion",
  "Random effects, precision"
)
.REG_BLOCK_SMOOTH <- "Smooth terms"
.REG_BLOCK_ZI <- "Zero-inflation"
# The two zero hurdles model opposite events, so they are two blocks:
# pscl::hurdle()'s zero part models Pr(y > 0), glmmTMB's (a hurdle family
# with a ziformula, see .glmmTMB_is_hurdle()) models Pr(y = 0). Under one
# block, a table holding both printed one gloss for the two columns, and
# one column's sign read backwards. The pscl block keeps the identity it
# was published under, "Zero hurdle"; only its caption names the event
# (`label_block_zero_hurdle`).
.REG_BLOCK_HURDLE <- "Zero hurdle"
.REG_BLOCK_HURDLE_ZERO <- "Zero hurdle, Pr(y = 0)"
.REG_BLOCK_DISP <- "Dispersion"
# The precision sub-model of a beta regression (betareg `y ~ x | z`, and
# the dispersion formula of a glmmTMB beta_family fit, whose dispersion
# parameter is the precision phi).
.REG_BLOCK_PREC <- "Precision"
# Unlike the other blocks, the rows of these two follow `keep` / `drop` by
# their coefficient name (`apply_keep_drop_filter()`): a frame holds both in
# `info$extras$error_terms`.
.REG_BLOCK_ERROR <- "Error terms"
.REG_BLOCK_RCOEF <- "Random coefficients"
.REG_BLOCKS_AUX <- c(.REG_BLOCK_ERROR, .REG_BLOCK_RCOEF)
.REG_BLOCK_SCALE <- "Scale effects"
.REG_BLOCK_NPO <- "Non-proportional effects"
.REG_BLOCK_THRESH <- "Thresholds"
.REG_BLOCK_RE <- "Random effects"
# The random effects of the other parts of a glmmTMB fit, by the block of the
# coefficients of the part.
.REG_BLOCKS_RE_PART <- stats::setNames(
  c(
    "Random effects, zero-inflation",
    "Random effects, zero hurdle, Pr(y = 0)",
    "Random effects, dispersion",
    "Random effects, precision"
  ),
  c(.REG_BLOCK_ZI, .REG_BLOCK_HURDLE_ZERO, .REG_BLOCK_DISP, .REG_BLOCK_PREC)
)
# The leading section of a conditional-logit (mlogit) table: the
# coefficients shared by every alternative. A frozen identity with a
# translated caption, like the blocks above, but NOT a subordinate
# block -- it opens the table instead of closing it -- so it stays out
# of `.REG_BLOCK_TERMS`, and `.reg_is_block()` is FALSE for it.
.REG_SECTION_ALT_INVARIANT <- "All alternatives"

# TRUE where `x` names a subordinate block. Vectorized, and FALSE on NA:
# `factor_term` is NA for every row that belongs to no factor group.
#
# Known limitation, pre-existing and unchanged here: a user variable
# literally named `Thresholds` (or any of the other seven) is treated as a
# block by every one of these sites -- exempted from `keep` / `drop`,
# sorted to the bottom, preceded by a section rule. The identity is a
# string, so a collision is indistinguishable from the real thing.
.reg_is_block <- function(x) {
  !is.na(x) & x %in% .REG_BLOCK_TERMS
}

# TRUE where `x` names a block of random effects.
.reg_is_re_block <- function(x) {
  x %in% c(.REG_BLOCK_RE, .REG_BLOCKS_RE_PART)
}

# The identity -> registry key map. One key per block, and one for the
# mlogit section above: the CAPTION is a separate layer from the
# identity, and only the caption is ever translated.
.REG_BLOCK_STR_KEYS <- c(
  "Smooth terms" = "label_block_smooth_terms",
  "Zero-inflation" = "label_block_zero_inflation",
  "Zero hurdle" = "label_block_zero_hurdle",
  "Zero hurdle, Pr(y = 0)" = "label_block_zero_hurdle_zero",
  "Dispersion" = "label_block_dispersion",
  "Precision" = "label_block_precision",
  "Error terms" = "label_block_error_terms",
  "Random coefficients" = "label_block_random_coefficients",
  "Scale effects" = "label_block_scale_effects",
  "Non-proportional effects" = "label_block_non_proportional",
  "Thresholds" = "label_block_thresholds",
  "Random effects" = "label_block_random_effects",
  "Random effects, zero-inflation" = "label_block_re_zero_inflation",
  "Random effects, zero hurdle, Pr(y = 0)" = "label_block_re_zero_hurdle_zero",
  "Random effects, dispersion" = "label_block_re_dispersion",
  "Random effects, precision" = "label_block_re_precision",
  "All alternatives" = "label_block_alternative_invariant"
)

# The caption a reader sees for one `factor_term`. A block resolves
# through the registry; anything else -- a real factor variable -- is its
# own caption and comes back unchanged, so this is a total function of
# its input and safe to call on every header.
.reg_block_label <- function(term) {
  if (
    length(term) == 1L &&
      !is.na(term) &&
      term %in% names(.REG_BLOCK_STR_KEYS)
  ) {
    return(spicy_str(.REG_BLOCK_STR_KEYS[[term]]))
  }
  term
}


# The aligner. Takes a list of frames plus a parallel `model_ids`
# vector (frames do not carry model_id; it lives in the orchestrator)
# and produces the aligned object the body builder consumes.
#
# It replaced an align_extracts() that read the legacy extract shape,
# and was deliberately built SHAPE-IDENTICAL to that function's return
# value so the body builder could migrate without changing. Both
# align_extracts() and the extract shape are gone; the layout described
# below is now simply this function's own contract.
#
# Internal strategy:
#   1. Build the long-format coefs data.frame by stacking each frame's
#      coefs with the legacy column names. The Phase 0b sub-step 2
#      reshape map applies in reverse:
#        se               <- std_error
#        ci_low           <- ci_lower
#        ci_high          <- ci_upper
#        is_reference     <- is_ref
#        is_intercept     <- cf$is_intercept when the frame carries it
#                            (univariable-screen blocks tag their own
#                            fit's intercept under a per-block unique
#                            term); derived term == "(Intercept)"
#                            otherwise
#        is_singular      <- derived: term %in% info$extras$singular_terms
#        factor_term      <- NA when parent_var == term, unless the level
#                            is named "", else parent_var
#        factor_level     <- NA when label      == term, else label
#        test_type        <- coefs$test_type (preserved per row)
#        model_id         <- model_ids[i]   (injected)
#        outcome          <- frames[[i]]$info$dv  (injected)
#   2. Build the fit_stats data.frame by compacting each frame's
#      fit_stats list via .compact_fit_stats_for_legacy().
#   3. Key apart the rows that share a name without sharing a role
#      (`.reg_key_rows()`); the order of the terms is then their order
#      of first appearance, model after model.
#   3b. Under `interactions = TRUE` (the display of table_regression()),
#      group the rows of an interaction with a factor under its term
#      (`.reg_interaction_blocks()`); the machine outputs align without.
#   3c. `b_shown`: whether the table has a column of coefficients. The row
#      of a level that is the reference of the AME, and has a coefficient of
#      its own under a sum-to-zero coding, is a reference row without one.
#   4. The remaining alignment logic (factor_refs capture,
#      group_factor_terms,
#      reference-style filter, order_idx assignment, outcome_labels
#      and exp_headers vectors) was carried over unchanged from the
#      legacy aligner, just reading from frames for the input-time
#      vapply.
#
# Phase 0c sub-step C3.
align_frames <- function(
  frames,
  model_ids,
  show_intercept = TRUE,
  intercept_position = c("first", "last"),
  reference_style = c("row", "annotation", "footer", "none"),
  interactions = FALSE,
  b_shown = TRUE
) {
  intercept_position <- match.arg(intercept_position)
  reference_style <- match.arg(reference_style)

  if (length(frames) == 0L) {
    return(list(
      coefs_aligned = empty_coefs_aligned(),
      fit_stats_aligned = empty_fit_stats_aligned(),
      term_order = character(0),
      n_models = 0L
    ))
  }

  # ---- Build legacy-shape long coefs from frames ------------------------
  # `p_adjust` applies to every model of the table: one adjusted frame
  # says the table is adjusted, and every frame then carries the column.
  adjusted <- any(vapply(
    frames,
    function(f) "p_unadjusted" %in% names(f$coefs),
    logical(1)
  ))
  coefs_long <- do.call(
    rbind,
    lapply(seq_along(frames), function(i) {
      cf <- frames[[i]]$coefs
      singular_terms <- frames[[i]]$info$extras$singular_terms %||% character(0)
      test_type_col <- if (!is.null(cf$test_type)) {
        as.character(cf$test_type)
      } else {
        rep(NA_character_, nrow(cf))
      }
      # Optional per-row N (univariable screening frames: each predictor
      # block is its own fit, so N varies by row block). NA elsewhere.
      n_obs_col <- if (!is.null(cf$n_obs)) {
        as.numeric(cf$n_obs)
      } else {
        rep(NA_real_, nrow(cf))
      }
      # Optional per-row variance explained (univariable screening
      # frames again: the R^2 of each predictor's own fit, carried on
      # the block's first row like n_obs). NA elsewhere.
      r2_col <- if (!is.null(cf$r2)) {
        as.numeric(cf$r2)
      } else {
        rep(NA_real_, nrow(cf))
      }
      adj_r2_col <- if (!is.null(cf$adj_r2)) {
        as.numeric(cf$adj_r2)
      } else {
        rep(NA_real_, nrow(cf))
      }
      # Optional per-row outcome event counts (show_columns "n_events",
      # binomial fits): events observed in the row's factor level /
      # model totals for continuous rows. NA elsewhere.
      events_col <- if (!is.null(cf$events)) {
        as.numeric(cf$events)
      } else {
        rep(NA_real_, nrow(cf))
      }
      events_n_col <- if (!is.null(cf$events_n)) {
        as.numeric(cf$events_n)
      } else {
        rep(NA_real_, nrow(cf))
      }
      # Optional second df of an F test (the partial F of an lm or of a
      # glm with an estimated dispersion, the lm effect sizes); NA elsewhere.
      df_residual_col <- if (!is.null(cf$df_residual)) {
        as.numeric(cf$df_residual)
      } else {
        rep(NA_real_, nrow(cf))
      }
      # A frame whose rows come from several models carries the outcome of
      # each row; a row without one takes the frame's. `cf$outcome` would
      # read `outcome_level` in the other frames.
      outcome_col <- as.character(cf[["outcome"]] %||% rep(NA, nrow(cf)))
      outcome_col[is.na(outcome_col)] <- frames[[i]]$info$dv
      data.frame(
        model_id = rep(model_ids[i], nrow(cf)),
        outcome = outcome_col,
        term = cf$term,
        estimate_type = cf$estimate_type,
        estimate = cf$estimate,
        se = cf$std_error,
        ci_low = cf$ci_lower,
        ci_high = cf$ci_upper,
        statistic = cf$statistic,
        df = cf$df,
        df_residual = df_residual_col,
        p_value = cf$p_value,
        # The p-value before `p_adjust` (the p-value itself on the rows
        # outside the family), dropped below without an adjustment.
        p_unadjusted = .reg_p_unadjusted(cf),
        # Whether `p_adjust` reached the row (apply_p_adjust_to_frame_coefs());
        # dropped below without an adjustment, and from the long output.
        p_in_family = (cf$p_in_family %||% logical(nrow(cf))) %in% TRUE,
        test_type = test_type_col,
        # The hypothesis of a partial row's test (`partial_type`), "II" or
        # "III"; NA on every other row.
        partial_type = ifelse(
          cf$estimate_type %in% .PARTIAL_ES_TOKENS,
          frames[[i]]$info$extras$partial_type %||% "II",
          NA_character_
        ),
        n_obs = n_obs_col,
        r2 = r2_col,
        adj_r2 = adj_r2_col,
        events = events_col,
        events_n = events_n_col,
        is_singular = cf$term %in% singular_terms,
        # %in% TRUE: rows bound in without the column (AME) read FALSE.
        is_intercept = if (!is.null(cf$is_intercept)) {
          cf$is_intercept %in% TRUE
        } else {
          cf$term == "(Intercept)"
        },
        is_reference = cf$is_ref,
        # A level named "" is a row "g" of the block of `g`.
        factor_term = ifelse(
          cf$parent_var == cf$term & !cf$label %in% "",
          NA_character_,
          cf$parent_var
        ),
        factor_level = ifelse(cf$label == cf$term, NA_character_, cf$label),
        factor_level_pos = as.integer(cf$factor_level_pos),
        # Outcome category for per-category AME rows (ordinal / multinomial);
        # NA for single-outcome frames that don't carry it. Drives the
        # renderer's per-category AME column pivot.
        outcome_level = if (!is.null(cf$outcome_level)) {
          as.character(cf$outcome_level)
        } else {
          rep(NA_character_, nrow(cf))
        },
        # Probability of direction (Bayesian frames only; NA elsewhere).
        pd = if (!is.null(cf$pd)) {
          as.numeric(cf$pd)
        } else {
          rep(NA_real_, nrow(cf))
        },
        # Per-parameter sampler diagnostics (Bayesian frames only).
        # rep(), like every other optional column above: data.frame()
        # recycles a length-1 default into a populated frame silently,
        # but refuses it against zero rows ("arguments imply differing
        # number of rows: 0, 1"). An intercept-only ordinal fit is
        # exactly that frame.
        rhat = if (!is.null(cf$rhat)) {
          as.numeric(cf$rhat)
        } else {
          rep(NA_real_, nrow(cf))
        },
        ess_bulk = if (!is.null(cf$ess_bulk)) {
          as.numeric(cf$ess_bulk)
        } else {
          rep(NA_real_, nrow(cf))
        },
        ess_tail = if (!is.null(cf$ess_tail)) {
          as.numeric(cf$ess_tail)
        } else {
          rep(NA_real_, nrow(cf))
        },
        # Whether the row's estimate is exponentiated, as its frame set it
        # (table_regression()); a frame aligned without the flag reads it
        # off its own exponentiation.
        exponentiated = if (!is.null(cf$exponentiated)) {
          cf$exponentiated %in% TRUE
        } else {
          .reg_rows_exponentiated(
            cf,
            isTRUE(frames[[i]]$info$extras$exp_applied)
          )
        },
        mcse = if (!is.null(cf$mcse)) {
          as.numeric(cf$mcse)
        } else {
          rep(NA_real_, nrow(cf))
        },
        stringsAsFactors = FALSE
      )
    })
  )
  # The raw p-value exists under an adjustment only, as in the descriptive
  # tables.
  if (!adjusted) {
    coefs_long$p_unadjusted <- NULL
    coefs_long$p_in_family <- NULL
  }
  # What a model fitted on imputed data adds (R/regression_pool.R), in a
  # table that has one.
  m_imputed <- vapply(
    frames,
    function(f) as.numeric(f$info$extras$mi$m %||% NA),
    numeric(1)
  )
  pooled <- !all(is.na(m_imputed))
  if (pooled) {
    for (col in .MI_ROW_STATS) {
      coefs_long[[col]] <- unlist(lapply(
        frames,
        function(f) f$coefs[[col]] %||% rep(NA_real_, nrow(f$coefs))
      ))
    }
  }

  # ---- Build legacy-shape fit_stats from frames -------------------------
  fit_stats <- do.call(
    rbind,
    lapply(seq_along(frames), function(i) {
      as.data.frame(
        .compact_fit_stats_for_legacy(
          frames[[i]]$info$fit_stats,
          model_ids[i],
          frames[[i]]$info$dv,
          icc = frames[[i]]$info$random_effects$icc %||% NA_real_,
          n_groups = frames[[i]]$info$n_groups
        ),
        stringsAsFactors = FALSE
      )
    })
  )
  if (pooled) {
    fit_stats$nimp <- m_imputed
  }

  # A column that rms names as a term ("a'") is a level of its block, as
  # the "1" of poly() is: inline() and the machine outputs reach it so. So
  # is a contrast named by its whole coefficient (.spicy_factor_codings()).
  # Only these blocks: the equations of a selection model keep their own
  # sub-row labels.
  for (i in seq_along(frames)) {
    lv <- coefs_long$model_id == model_ids[[i]] &
      is.na(coefs_long$factor_level) &
      !is.na(coefs_long$factor_term)
    if (!any(lv)) {
      next
    }
    fit <- attr(frames[[i]], "fit")
    mt <- unlist(tryCatch(
      c(.reg_matrix_term_vars(list(fit)), names(.spicy_codings(fit))),
      error = function(e) list()
    ))
    lv <- lv & coefs_long$factor_term %in% mt
    coefs_long$factor_level[lv] <- coefs_long$term[lv]
  }

  keyed <- .reg_key_rows(coefs_long, frames, model_ids, interactions)
  coefs_long <- keyed$coefs
  # The order of first appearance, model after model.
  term_order <- unique(coefs_long$term)

  # The display groups the rows of an interaction with a factor under a
  # header, as a factor's levels (`.reg_interaction_blocks()`); the machine
  # outputs align without it.
  inter <- if (isTRUE(interactions)) {
    .reg_interaction_blocks(coefs_long, frames, model_ids)
  } else {
    list(coefs = coefs_long, blocks = character(0), parts = list())
  }
  coefs_long <- inter$coefs
  if (nrow(inter$keys %||% keyed$keys[0L, ]) > 0L) {
    keyed$keys <- rbind(keyed$keys, inter$keys)
    term_order <- unique(coefs_long$term)
  }

  # ---- Everything below carried over from the legacy aligner ------------
  # The reference of each factor, kept when its row is dropped: the
  # annotation of the header or of the first level names it.
  coefs_long$factor <- .reg_row_factor(
    coefs_long$factor_term,
    coefs_long$factor_level,
    coefs_long$term
  )
  # Named as every model names them: a row of a multinomial model beside
  # another model ("b: Men") has the reference of all its categories, "Men".
  bare <- .reg_bare_outcome_rows(coefs_long, c("term", "factor_level"))
  factor_refs <- bare[
    coefs_long$is_reference &
      !is.na(coefs_long$factor_term) &
      !coefs_long$factor_level %in% c(NA, ""),
    c("factor_term", "factor_level", "term", "factor")
  ]
  factor_refs <- factor_refs[!duplicated(factor_refs$factor), ]

  if (!isTRUE(show_intercept)) {
    # Filter on is_intercept, not the literal "(Intercept)" term: the
    # univariable-screen blocks carry their own fits' intercepts under
    # per-block unique terms ("<pred>: (Intercept)"), tagged by the
    # frame's own is_intercept column. Component-block intercepts
    # (zero-inflation / dispersion) are NOT tagged and stay.
    intercept_terms <- unique(coefs_long$term[coefs_long$is_intercept])
    term_order <- setdiff(term_order, intercept_terms)
    coefs_long <- coefs_long[!coefs_long$is_intercept, , drop = FALSE]
  } else if (identical(intercept_position, "last")) {
    # The constants of a multinomial model beside another model too.
    last <- intersect(term_order, coefs_long$term[bare$term == "(Intercept)"])
    term_order <- c(setdiff(term_order, last), last)
  }

  term_order <- group_factor_terms(term_order, coefs_long)
  term_order <- .reg_group_outcome_terms(term_order, coefs_long)
  # The AME that heads the block of its term comes just before the
  # block's first row: the header of the block in the grouped layout, the
  # row above its columns in the flat one.
  for (h in intersect(keyed$heads, term_order)) {
    rest <- setdiff(term_order, h)
    at <- match(TRUE, rest %in% coefs_long$term[coefs_long$factor_term %in% h])
    if (!is.na(at)) {
      term_order <- append(rest, h, after = at - 1L)
    }
  }

  # Subordinate blocks always sort to the very bottom, after every predictor,
  # in the fixed order of `.REG_BLOCK_TERMS` -- that constant's order IS the
  # final bottom-of-table order. Their synthetic parents (created only by the
  # show_thresholds / show_re paths) would otherwise land at their
  # first-appearance position, which in a multi-model table can fall ahead of a
  # predictor a later model introduces.
  for (blk in .REG_BLOCK_TERMS) {
    blk_terms <- unique(coefs_long$term[coefs_long$factor_term %in% blk])
    if (length(blk_terms) > 0L) {
      blk_in_order <- intersect(term_order, blk_terms)
      if (.reg_is_re_block(blk)) {
        rows <- coefs_long[coefs_long$factor_term %in% blk, ]
        rows <- rows[order(rows$factor_level_pos), ]
        blk_in_order <- .re_merge_keys(
          split(rows$term, factor(rows$model_id, unique(coefs_long$model_id)))
        )
      }
      term_order <- c(setdiff(term_order, blk_terms), blk_in_order)
    }
  }

  # A factor whose reference the models do not share: no header
  # annotation can name its reference, so it has none, and its reference
  # rows stay in every style, where the cell of each model says which
  # level is its own (`.reg_term_meta()`).
  ref_mixed <- .reg_ref_mixed_factors(
    .reg_bare_outcome_rows(coefs_long, "term")$term,
    coefs_long$is_reference,
    coefs_long$factor
  )
  # Nor for a factor under a sum-to-zero coding: its coefficients have no
  # reference, and the note names that of the AME.
  summed <- lapply(stats::setNames(frames, model_ids), function(f) {
    if (b_shown) names(.sum_left_out(attr(f, "fit")))
  })
  ref_mixed <- union(ref_mixed, unlist(summed))
  factor_refs <- factor_refs[!factor_refs$factor %in% ref_mixed, ]

  if (!identical(reference_style, "row")) {
    coefs_long <- coefs_long[
      !coefs_long$is_reference | coefs_long$factor %in% ref_mixed,
      ,
      drop = FALSE
    ]
    term_order <- intersect(term_order, unique(coefs_long$term))
  }
  coefs_long$factor <- NULL

  coefs_long$order_idx <- match(coefs_long$term, term_order)
  coefs_long <- coefs_long[
    order(coefs_long$order_idx, coefs_long$estimate_type, coefs_long$model_id),
    ,
    drop = FALSE
  ]
  rownames(coefs_long) <- NULL

  # Each outcome as the table names it: the display `labels` resolved
  # (decision 54, `info$dv_display`), else the variable name. Never the
  # bare `label` attribute (`info$dv_label`): the table shows it only
  # when `labels` asks for it.
  outcome_labels_auto <- vapply(
    frames,
    function(f) {
      f$info$dv_display %||% f$info$dv
    },
    character(1)
  )

  exp_headers_auto <- vapply(
    frames,
    function(f) {
      if (isTRUE(f$info$extras$exp_applied)) {
        f$info$extras$exp_header
      } else {
        NA_character_
      }
    },
    character(1)
  )
  names(exp_headers_auto) <- model_ids
  # The models whose standardized coefficients are exponentiated.
  on <- coefs_long$exponentiated & coefs_long$estimate_type %in% "beta"
  models_with_exp_beta <- intersect(model_ids, coefs_long$model_id[on])

  # Per-model statistic-column header: the "t" TOKEN is API-stable, but
  # the displayed header follows the model's actual reference
  # distribution (coefs$test_type on the B rows): "z" for z-asymptotic
  # classes (cox, ordinal, glmmTMB, a glm with a fixed dispersion,
  # resampling vcov), "t" for t-referenced ones (lm, lmer-Satterthwaite,
  # a glm whose dispersion is estimated). Stata prints z for logit
  # and t for regress; a hardcoded "t" header over z statistics
  # mislabels the column.
  stat_headers_auto <- vapply(
    frames,
    function(f) {
      tt <- unique(f$coefs$test_type[
        f$coefs$estimate_type == "B" &
          !f$coefs$is_ref
      ])
      tt <- tt[!is.na(tt)]
      # `tt` is the internal TOKEN; the header is its registry label. The
      # likelihood-ratio chi-square on 1 df of each row heads the
      # coefficients of a logistf fit whose rows are profile tests: "LR",
      # so that it is not read as the partial chi-square of the term.
      if (length(tt) == 1L && tt %in% c("t", "z", "X2")) {
        switch(
          tt,
          t = spicy_str("symbol_t"),
          z = spicy_str("symbol_z"),
          X2 = spicy_str("symbol_chi_sq_lr")
        )
      } else if (length(tt) == 0L && !is.null(f$info$extras$fallback)) {
        # broom::tidy() returns a `statistic` column without its test:
        # the header says no more than the tidier.
        spicy_str("header_statistic")
      } else {
        NA_character_
      }
    },
    character(1)
  )
  names(stat_headers_auto) <- model_ids

  # Raw per-model grouping-factor counts (named integer vectors; NULL for
  # non-mixed models). Read by the fit-stat builders so the `n_groups` row
  # can carry a dynamic label ("Groups (Subject)") + numeric counts when every
  # model shares the same single grouping factor.
  n_groups_by_model <- stats::setNames(
    lapply(frames, function(f) f$info$n_groups),
    model_ids
  )

  # Per-model absorbed-intercept factors (character vectors; NULL for
  # non-fixest models). Drives the "Fixed effects" Yes/No block. The
  # DISTINCTION matters: n_groups counts every grouping factor (a
  # sample statistic, slope-only included), fixef_by_model lists only
  # genuinely absorbed intercepts (a design disclosure).
  fixef_by_model <- stats::setNames(
    lapply(frames, function(f) f$info$extras$fixef_intercept),
    model_ids
  )

  # Survival estimand horizons (resolved values, e.g. a numeric tau
  # even when the user passed "minmax") for the column headers.
  estimand_horizons <- NULL
  for (f in frames) {
    es <- f$info$extras$survival_estimands
    if (!is.null(es)) {
      estimand_horizons <- list(tau = es$tau, at_time = es$at_time)
      break
    }
  }

  # Models whose fit-stat NAs are display blanks by design (multinom
  # categories-as-columns pseudo-models after the first; the
  # univariable-screen bundle): the renderers keep those cells empty
  # instead of the mixed-table per-cell en-dash.
  blank_fit_stats_models <- model_ids[vapply(
    frames,
    function(f) isTRUE(f$info$extras$fit_stats_display_blank),
    logical(1)
  )]

  list(
    coefs_aligned = coefs_long,
    fit_stats_aligned = fit_stats,
    term_order = term_order,
    factor_refs = factor_refs,
    outcome_labels_auto = outcome_labels_auto,
    exp_headers_auto = exp_headers_auto,
    models_with_exp_beta = models_with_exp_beta,
    stat_headers_auto = stat_headers_auto,
    model_ids = model_ids,
    n_models = length(frames),
    n_groups_by_model = n_groups_by_model,
    fixef_by_model = fixef_by_model,
    estimand_horizons = estimand_horizons,
    blank_fit_stats_models = blank_fit_stats_models,
    coef_terms = keyed$keys,
    ame_heads = keyed$heads,
    interaction_blocks = inter$blocks,
    interaction_parts = inter$parts,
    b_shown = b_shown,
    summed = summed
  )
}


# One display row per term, in canonical order: the row metadata the
# console body and the structured body both walk. A level that is the
# reference in one model and a coefficient in another (two models that
# disagree on the reference of a factor) is ONE row, and an unmarked one:
# the mark is true of some columns only, so the cell of each model that
# takes the level as its reference carries it instead
# (`.reg_ref_cell_mark()`). When the models agree, nothing changes. The
# level the AME of a sum-to-zero coding are against, which has a coefficient,
# is such a row too, unless the table shows no coefficient (`b_shown`).
.reg_term_meta <- function(coefs, b_shown = TRUE) {
  meta <- coefs[, c(
    "term",
    "order_idx",
    "is_reference",
    "is_intercept",
    "factor_term",
    "factor_level"
  )]
  is_ref <- meta$is_reference %in% TRUE
  own <- !is_ref & (b_shown | coefs$estimate_type %in% .CONTRAST_TYPES)
  mixed <- meta$term %in% meta$term[is_ref] & meta$term %in% meta$term[own]
  if (!b_shown) {
    meta$is_reference <- meta$term %in% meta$term[is_ref]
  }
  meta$is_reference[mixed] <- FALSE
  meta <- unique(meta)
  meta <- meta[order(meta$order_idx), , drop = FALSE]
  rownames(meta) <- NULL
  meta
}

# The table has one row per term, the name of a coefficient. Two rows of
# the models that share a name without sharing a role would fall on one
# row; the aligner keys them apart, for the display only
# (`.reg_coef_terms()` gives the machine outputs and `keep` / `drop` the
# names the models give):
#   * the AME of a variable that a model enters through a term of several
#     columns (poly(hp, 2), splines::ns(), an rms rcs()) is the effect of
#     the variable through all of them. It is keyed as that term, and
#     heads its block (`heads`): the bodies show it on the header. It
#     used to fall on a row of its own below the predictors, or on the
#     first column of an rms spline, which rms names after the variable.
#     So do its RMST and risk differences (`.CONTRAST_TYPES`).
#   * a row of a block whose name a row of another role carries (the
#     first column of rcs(hp, 4) is "hp", as is the slope of a linear fit
#     beside it) is keyed by its block, "rcs(hp, 4)hp". Its level still
#     reads "hp".
#   * a coefficient whose name is not that of its level (`contr.treatment(3,
#     base = 2)` names those of the levels "0" and "2" "g1" and "g3") is
#     keyed as R's default coding names that level, "g0", "g2": the AME of
#     the level, and the level in another model, are on its row. So are the
#     "g1" and "g2" of `contr.sum(3)`, the levels "0" and "1".
#   * a contrast that bears the name of a level (the "g1" of `contr.helmert()`,
#     and that of the level "1") is keyed by its block too, "gg1".
#   * for the display, a level or a term whose name brms rewrites
#     ("doselowdose", "IxE2") is keyed as another class names it ("doselow
#     dose", "I(x^2)"): one row. Interactions: .reg_interaction_blocks().
# Returns the coefficients, the keys given (model_id, key, the name the
# model gives, and `of_coef` when it is that of the coefficient alone, the
# AME of the level bearing the key as its name) and the terms whose block an AME
# heads.
.reg_key_rows <- function(cl, frames, model_ids, display = FALSE) {
  k_model <- k_key <- k_name <- heads <- character(0)
  blk <- !is.na(cl$factor_term) & !.reg_is_block(cl$factor_term)
  lone_ame <- cl$estimate_type %in% .CONTRAST_TYPES & is.na(cl$factor_term)
  for (i in seq_along(frames)) {
    in_m <- cl$model_id == model_ids[[i]]
    a <- which(in_m & lone_ame)
    if (length(a) == 0L || !any(in_m & blk)) {
      next
    }
    vars <- tryCatch(
      .reg_matrix_term_vars(list(attr(frames[[i]], "fit"))),
      error = function(e) list()
    )
    own <- unique(cl$factor_term[in_m & blk])
    plain <- cl$term[in_m & is.na(cl$factor_term) & !lone_ame]
    for (r in a) {
      v <- cl$term[[r]]
      ft <- intersect(vars[[v]], own)
      if (length(ft) != 1L || v %in% plain) {
        next
      }
      k_model <- c(k_model, model_ids[[i]])
      k_key <- c(k_key, ft)
      k_name <- c(k_name, v)
      cl$term[[r]] <- ft
      heads <- union(heads, ft)
    }
  }
  blk <- !is.na(cl$factor_term) & !.reg_is_block(cl$factor_term)
  named <- .reg_level_terms(cl, frames, model_ids)
  given <- cl$term
  new <- named != given
  k_model <- c(k_model, cl$model_id[new])
  k_key <- c(k_key, named[new])
  k_name <- c(k_name, given[new])
  cl$term <- named
  role <- ifelse(is.na(cl$factor_term), "", cl$factor_term)
  roles <- tapply(role, cl$term, function(x) length(unique(x)))
  clash <- blk & cl$term %in% names(roles)[roles > 1L]
  # A row named by its coefficient, beside a level of the same name.
  whole <- !is.na(cl$factor_term) &
    cl$factor_level == sub("^.*::", "", cl$term)
  clash <- clash |
    (whole %in% TRUE & cl$term %in% cl$term[whole %in% FALSE])
  if (any(clash)) {
    key <- paste0(cl$factor_term[clash], cl$term[clash])
    k_model <- c(k_model, cl$model_id[clash])
    k_key <- c(k_key, key)
    k_name <- c(k_name, cl$term[clash])
    cl$term[clash] <- key
  }
  if (isTRUE(display)) {
    brms <- vapply(frames, function(f) inherits(attr(f, "fit"), "brmsfit"), NA)
    one <- is.na(cl$factor_term) & !grepl(":", cl$term, fixed = TRUE)
    from <- which((blk | one) & cl$model_id %in% model_ids[brms])
    to <- setdiff(which(blk | one), from)
    level <- paste(cl$factor_term, cl$factor_level, sep = "\r")
    at <- to[match(
      paste(level, cl$term)[from],
      paste(level, .brms_coef_names(cl$term))[to]
    )]
    new <- which(cl$term[from] != cl$term[at])
    k_model <- c(k_model, cl$model_id[from[new]])
    k_key <- c(k_key, cl$term[at[new]])
    k_name <- c(k_name, cl$term[from[new]])
    cl$term[from[new]] <- cl$term[at[new]]
  }
  keys <- unique(data.frame(
    model_id = k_model,
    key = k_key,
    name = k_name,
    of_coef = k_key %in% named[named != given],
    stringsAsFactors = FALSE
  ))
  list(coefs = cl, keys = keys, heads = heads)
}

# The term of each row of `cl`, a coefficient that is that of a level under
# the name R's default coding gives it, whatever the contrasts of its model,
# as the class writes it.
.reg_level_terms <- function(cl, frames, model_ids) {
  out <- cl$term
  coded <- !is.na(cl$factor_term) & !cl$is_reference %in% TRUE
  # A multinomial row starts with its outcome: "b: g1", of the level "b: A".
  pre <- paste0(cl$outcome_level, ": ")
  pre[!startsWith(cl$term, pre)] <- ""
  name <- substring(cl$term, nchar(pre) + 1L)
  level <- substring(cl$factor_level, nchar(pre) + 1L)
  for (i in seq_along(frames)) {
    fit <- attr(frames[[i]], "fit")
    codings <- tryCatch(
      .spicy_codings(fit),
      error = function(e) list()
    )
    for (v in names(codings)) {
      cd <- codings[[v]]
      on <- which(coded & cl$model_id == model_ids[[i]] & cl$factor_term == v)
      j <- match(name[on], .as_coef_names(paste0(v, cd$suffix), fit))
      by_level <- !is.na(cd$reference) || !is.na(cd$left_out)
      on <- on[level[on] == cd$level[j] & by_level & !is.na(j)]
      out[on] <- paste0(pre[on], .as_coef_names(paste0(v, level[on]), fit))
    }
  }
  # The row of a component names its factor in its level, "g: A" of the term
  # "Zero-inflation::g1".
  factor <- .reg_row_factor(cl$factor_term, cl$factor_level, cl$term)
  on <- which(coded & factor != cl$factor_term)
  v <- substring(factor[on], nchar(cl$factor_term[on]) + 3L)
  pre <- paste0(.reg_block_prefix(cl$factor_term[on]), v)
  own <- startsWith(cl$term[on], pre)
  out[on[own]] <- paste0(pre, sub("^.*?: ", "", cl$factor_level[on]))[own]
  out
}

# The name each row of the aligned coefficients takes in the model:
# the key `.reg_key_rows()` gave a row, its coefficient's own name. `keep`
# and `drop` read one name by row, that of the coefficient. The machine
# outputs (`by_type`) name the AME of a level by it.
.reg_coef_terms <- function(ca, keys = NULL, by_type = FALSE) {
  out <- ca$term
  if (is.null(keys) || nrow(keys) == 0L || length(out) == 0L) {
    return(out)
  }
  i <- match(
    paste(ca$model_id, out, sep = "\r"),
    paste(keys$model_id, keys$key, sep = "\r")
  )
  if (by_type) {
    i[ca$estimate_type %in% .CONTRAST_TYPES & keys$of_coef[i]] <- NA
  }
  out[!is.na(i)] <- keys$name[i[!is.na(i)]]
  out
}

# The factor each row is a level of: its `factor_term`, or, for a level
# of a component or of a linear predictor ("mined: no", of the term
# "Zero-inflation::minedno"), the variable with its block,
# "Zero-inflation::mined". A level of an i() factor of fixest is what
# follows "::" in its term, whatever it holds.
.reg_row_factor <- function(factor_term, level, term) {
  pre <- .reg_block_prefix(factor_term)
  in_block <- startsWith(term, pre) &
    grepl(": ", level, fixed = TRUE) &
    level != substring(term, nchar(pre) + 1L)
  # Of no row, ifelse() is a logical.
  as.character(ifelse(
    in_block %in% TRUE,
    paste0(factor_term, "::", sub(": .*$", "", level)),
    factor_term
  ))
}

# What the term of a row of a component or of a linear predictor opens on,
# before the name of its coefficient: "Zero-inflation::" of the term
# "Zero-inflation::minedno", "scale_" of the scale effects of a clm.
.reg_block_prefix <- function(block) {
  pre <- paste0(block, "::")
  pre[block %in% .REG_BLOCK_SCALE] <- "scale_"
  pre
}

# The factors whose reference the models do not share: one of their
# levels is the reference of one model and a coefficient of another (two
# references, or a fit without an intercept beside one with). Vectors
# over the rows of every model, `factor` that of `.reg_row_factor()`;
# subordinate blocks are never such a factor.
.reg_ref_mixed_factors <- function(term, is_ref, factor) {
  is_ref <- is_ref %in% TRUE
  mixed <- term %in% term[is_ref] & term %in% term[!is_ref]
  out <- unique(factor[mixed & !is.na(factor)])
  out[!.reg_is_block(out)]
}

# The cell of a model whose reference is the level of row `rt`: NA, an
# undefined value. On a row left unmarked (`.reg_term_meta()`) the estimate
# cell carries the reference mark of the table, the others stay blank. The
# mark is `reference_label`, so it follows the language and the user's
# wording; a suffix that opens on punctuation (", ref.") loses it, as it no
# longer follows a level. The AME of a sum-to-zero coding (`summed`, the
# factors under one by model) are against a level that is no reference of the
# coefficients, which the note says: undefined too.
.reg_ref_cell_mark <- function(cs, reference_label, rt, summed) {
  ame_alone <- cs$estimate_type %in%
    .CONTRAST_TYPES &&
    rt$factor_term %in% summed[[cs$model_id]]
  if (isTRUE(rt$is_reference) || ame_alone) {
    NA_character_
  } else if (identical(cs$fields, "estimate")) {
    sub("^[,;:]\\s*", "", reference_label)
  } else {
    ""
  }
}


# Reorder a term sequence so that the rows a term has for each category of
# a multinomial model ("b: x", "c: x") and its row in another model ("x")
# stand together, where the first of them stands. The rows of a factor
# are together already; those of an interaction that one model shows
# under a header ("x × g") join it.
.reg_group_outcome_terms <- function(term_order, coefs_long) {
  cl <- coefs_long[!duplicated(coefs_long$term), , drop = FALSE]
  bare <- .reg_bare_outcome_rows(cl, "term")$term
  if (identical(bare, cl$term)) {
    return(term_order)
  }
  key <- cl$factor_term
  lone <- is.na(key)
  key[lone] <- key[!lone][match(bare[lone], cl$term[!lone])]
  key[is.na(key)] <- bare[is.na(key)]
  key <- key[match(term_order, cl$term)]
  term_order[order(match(key, key))]
}

# Reorder a term sequence so that coefs sharing the same `factor_term`
# stay contiguous (in factor-level order). Non-factor terms keep their
# relative order. A reference row sits at its level's place: first under
# R's default coding, wherever the coding puts it otherwise.
#
# Sorting key: `factor_level_pos` (an integer carried per row by the
# extract layer, see `match_coef_to_factor()`). For treatment-coded
# levels it is the level's position in the original `levels()` vector
# (so the displayed order matches `factor(x, levels = c(...))` rather
# than an alphabetical sort on the level string). For polynomial-coded
# levels (`.L`, `.Q`, `.C`, `^4`, ...) it is the polynomial degree so
# the table reads linear -> quadratic -> cubic -> ...
group_factor_terms <- function(term_order, coefs_long) {
  meta <- unique(coefs_long[, c(
    "term",
    "factor_term",
    "factor_level",
    "factor_level_pos",
    "is_reference",
    "is_intercept"
  )])
  meta <- meta[!duplicated(meta$term), , drop = FALSE]
  rownames(meta) <- meta$term

  out <- character(0)
  visited <- setNames(logical(length(term_order)), term_order)

  for (t in term_order) {
    if (isTRUE(visited[[t]])) {
      next
    }
    ft <- meta[t, "factor_term"]
    if (is.na(ft)) {
      out <- c(out, t)
      visited[[t]] <- TRUE
      next
    }
    group <- meta$term[!is.na(meta$factor_term) & meta$factor_term == ft]
    group_meta <- meta[group, , drop = FALSE]
    # Subordinate BLOCKS (their rows all share the block label as
    # factor_term) keep their builder-supplied row order (factor_level_pos =
    # a sequence): the level-order rule below is a per-FACTOR convention and
    # would reorder the rows of the whole block. The rows of one factor
    # stay together when two models give the block different terms.
    is_block <- .reg_is_block(ft)
    group_meta <- if (is_block) {
      m <- group_meta[
        order(group_meta$factor_level_pos, na.last = TRUE),
        ,
        drop = FALSE
      ]
      of <- .reg_row_factor(m$factor_term, m$factor_level, m$term)
      of <- ifelse(of == ft, m$term, of)
      m[order(match(of, of)), , drop = FALSE]
    } else {
      # A block's own intercept (a bundle keys one fit's rows under one
      # factor_term) opens it. The rows then follow the order of the
      # levels, the reference at its place: first under R's default
      # coding and after relevel(), second under
      # `contr.treatment(3, base = 2)`. A reference row breaks a tie (the
      # AME baseline of a polynomial factor shares position 1 with `.L`),
      # and one without a position counts as first. The positions are each
      # model's own: a model that lost a level (droplevels()) ranks the
      # levels after it one place lower. So each model's order is taken
      # apart, and the orders are merged (`.reg_merge_level_orders()`).
      rows <- coefs_long[
        !is.na(coefs_long$factor_term) & coefs_long$factor_term == ft,
        ,
        drop = FALSE
      ]
      mid <- if ("model_id" %in% names(rows)) rows$model_id else 1L
      seqs <- lapply(
        split(rows, factor(mid, levels = unique(mid))),
        function(r) {
          pos <- r$factor_level_pos
          pos[is.na(pos) & r$is_reference %in% TRUE] <- 0L
          # Contrasts come first, then the levels of the AME or of the
          # estimands, their reference with them. Coefficients that are
          # those of levels share the rows of the AME.
          of_level <- r$estimate_type %in% .CONTRAST_TYPES
          b <- r[!of_level, ]
          shared <- any(b$is_reference | b$term %in% r$term[of_level])
          after <- of_level & !shared
          unique(r$term[order(
            !r$is_intercept,
            after,
            pos,
            !r$is_reference,
            na.last = TRUE
          )])
        }
      )
      group_meta[
        order(match(group_meta$term, .reg_merge_level_orders(seqs))),
        ,
        drop = FALSE
      ]
    }
    new <- intersect(group_meta$term, term_order) # preserve any drops
    out <- c(out, new)
    visited[new] <- TRUE
  }
  out
}

# One order of the rows of a factor (or of an interaction with one) from
# the order each model gives them (`seqs`, a list of character vectors,
# the models in table order). The first model's order holds. A row it
# lacks is placed as its own model places it: right before the first row
# already placed that follows it there, else right after the last row
# already placed that precedes it there, else last. The follower comes
# first because the reference row precedes every level: placed after it,
# a level would go to the top. A model that lost a level (droplevels())
# so never moves the levels around it, and two models that order the
# same levels differently keep the first one's order.
.reg_merge_level_orders <- function(seqs) {
  out <- character(0)
  for (s in seqs) {
    for (k in seq_along(s)) {
      t <- s[[k]]
      if (t %in% out) {
        next
      }
      after <- intersect(s[-seq_len(k)], out)
      before <- intersect(rev(s[seq_len(k - 1L)]), out)
      at <- if (length(after) > 0L) {
        match(after[[1L]], out) - 1L
      } else if (length(before) > 0L) {
        match(before[[1L]], out)
      } else {
        length(out)
      }
      out <- append(out, t, after = at)
    }
  }
  out
}


# ---- pivot_aligned_wide() ------------------------------------------------

# Internal wide-format builder: reshapes a long aligned-coefs object into
# one row per term with per-model value columns. Intentionally retained
# (with its own unit tests) but NOT yet wired to a public output -- it is
# the foundation for a future side-by-side wide export. Kept rather than
# deleted so the tested shaping logic is ready when a consumer is added.
pivot_aligned_wide <- function(
  aligned,
  value_fields = c(
    "estimate",
    "se",
    "ci_low",
    "ci_high",
    "statistic",
    "df",
    "p_value"
  ),
  model_labels = NULL
) {
  coefs <- aligned$coefs_aligned
  if (nrow(coefs) == 0L) {
    return(empty_coefs_wide(value_fields, model_labels))
  }

  # Use canonical model_id order from `aligned` (input order from
  # the user). `unique(coefs$model_id)` would return the post-sort
  # alphabetical order, which de-aligns label_map (B5 audit fix).
  model_ids <- aligned$model_ids %||% unique(coefs$model_id)
  n_models <- length(model_ids)
  # Column names, worded from the English registry in every language.
  if (is.null(model_labels)) {
    model_labels <- .spicy_fmt_en("label_model_name", seq_len(n_models))
  } else if (length(model_labels) != n_models) {
    spicy_abort(
      sprintf(
        "`model_labels` length (%d) must equal number of models (%d).",
        length(model_labels),
        n_models
      ),
      class = "spicy_invalid_input"
    )
  }
  label_map <- setNames(model_labels, model_ids)

  # Term-level metadata: one row per (term, estimate_type), in the
  # canonical display order.
  meta_cols <- c(
    "term",
    "estimate_type",
    "is_intercept",
    "is_reference",
    "factor_term",
    "factor_level",
    "order_idx",
    "test_type"
  )
  meta <- coefs[
    !duplicated(coefs[, c("term", "estimate_type")]),
    meta_cols,
    drop = FALSE
  ]
  meta <- meta[order(meta$order_idx, meta$estimate_type), , drop = FALSE]
  rownames(meta) <- NULL

  # Spread per-model values
  meta_keys <- paste(meta$term, meta$estimate_type, sep = "::")
  for (m_id in model_ids) {
    sub <- coefs[coefs$model_id == m_id, , drop = FALSE]
    sub_keys <- paste(sub$term, sub$estimate_type, sep = "::")
    idx <- match(meta_keys, sub_keys)
    label <- label_map[[m_id]]
    for (vf in value_fields) {
      colname <- paste0(label, "__", vf)
      meta[[colname]] <- sub[[vf]][idx]
    }
  }
  meta
}


# ---- Empty-frame helpers -------------------------------------------------

empty_coefs_aligned <- function() {
  e <- empty_coefs_long()
  e$order_idx <- integer(0)
  e
}

empty_fit_stats_aligned <- function() {
  data.frame(
    model_id = character(0),
    outcome = character(0),
    nobs = integer(0),
    stringsAsFactors = FALSE
  )
}

empty_coefs_wide <- function(value_fields, model_labels) {
  base <- data.frame(
    term = character(0),
    estimate_type = character(0),
    is_intercept = logical(0),
    is_reference = logical(0),
    factor_term = character(0),
    factor_level = character(0),
    order_idx = integer(0),
    test_type = character(0),
    partial_type = character(0),
    stringsAsFactors = FALSE
  )
  if (is.null(model_labels)) {
    return(base)
  }
  for (lbl in model_labels) {
    for (vf in value_fields) {
      base[[paste0(lbl, "__", vf)]] <- numeric(0)
    }
  }
  base
}
