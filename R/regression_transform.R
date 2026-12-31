# Frame-aware sibling of apply_p_adjust(). Operates on the frame's
# coefs tibble whose column naming differs from the legacy long coefs:
#   is_intercept -> derived (term == "(Intercept)")
#   is_reference -> is_ref
# The estimate_type / p_value column names are identical in both
# schemas, so the per-family adjustment loop is unchanged.
#
# Phase 0c sub-step C3: align_frames() now reads p-values from the
# frame side, so the orchestrator must adjust the frame coefs (not
# just the legacy extract coefs) for the displayed values to reflect
# the chosen p_adjust method.
#
# `families` names the families the table shows (`.reg_p_families_shown()`):
# inside `p_adjust_tables()` they join the families of the other tables
# (`.p_family_adjust()`), the others stay adjusted within the model.
#
# A coefficient and its standardized twin ("beta") are two writings of
# one test, which enters a family of `p_adjust_tables()` once: `lead`,
# the writing the table shows (`.reg_p_lead()`), enters; the other is
# adjusted in its place, its raw p-values substituted for the lead's
# within the family (`.p_family_twin()`).
apply_p_adjust_to_frame_coefs <- function(
  coefs,
  method,
  families = NULL,
  lead = "B"
) {
  if (identical(method, "none") || is.null(method)) {
    return(coefs)
  }
  if (is.null(coefs) || nrow(coefs) == 0L) {
    return(coefs)
  }
  # The unadjusted p-value of every row, kept for the `p` column beside
  # `p_adj`, the typed view and the machine outputs (`p_unadjusted`, the
  # name of the descriptive tables). The rows bound in after the
  # adjustment (cut-points, random effects) leave it NA: their p-value is
  # unadjusted, and the aligner reads it there.
  coefs$p_unadjusted <- coefs$p_value

  # Intercepts are excluded from the family: the main one by term, the
  # component-block ones (zero-inflation / dispersion, terms
  # "Zero-inflation::(Intercept)", ...) by their display label, and the
  # prefixed ones of a multinomial or Heckman model ("Student:
  # (Intercept)", "selection: (Intercept)") by `is_intercept`.
  family_mask <- coefs$term != "(Intercept)" &
    !(coefs$label %in% "(Intercept)") &
    !((coefs$is_intercept %||% FALSE) %in% TRUE) &
    !coefs$is_ref &
    !is.na(coefs$p_value)
  # Whether the row is in a family the adjustment reaches: the `p_adj`
  # column leaves the other rows blank (their p-value is unadjusted).
  coefs$p_in_family <- family_mask

  if (!any(family_mask)) {
    return(coefs)
  }

  # The test of a GAM's smooth term ("edf" row) is a hypothesis on the
  # model's mean, like a coefficient's: it joins the B family.
  fam_type <- ifelse(coefs$estimate_type == "edf", "B", coefs$estimate_type)
  # The term tests, partial F or chi-square, are one family.
  # Of a fit that carries both, the test `partial_p` reads.
  fam_type[.partial_p_rows(coefs)] <- .TERM_TEST_FAMILY
  # The lead writing enters the coefficients' family under its name.
  twinned <- "B" %in% families
  twin <- setdiff(c("B", "beta"), lead)
  lead_rows <- lead_rec <- NULL
  for (et in unique(fam_type[family_mask])) {
    rows <- which(family_mask & fam_type == et)
    if (length(rows) == 0L) {
      next
    }
    # A term-level test repeats its value on every coefficient row of
    # its term: the family counts the term once, and the adjusted value
    # goes back to each of its rows.
    grp <- if (et %in% c(.PARTIAL_ES_TOKENS, .TERM_TEST_FAMILY)) {
      .reg_term_test_groups(coefs, rows)
    } else {
      seq_along(rows)
    }
    p <- coefs$p_value[rows][!duplicated(grp)]
    fam <- if (twinned && et == lead) {
      "B"
    } else if (twinned && et == twin) {
      NA
    } else {
      et
    }
    adj <- if (fam %in% families) {
      .p_family_adjust(p, fam, method)
    } else {
      stats::p.adjust(p, method = method)
    }
    if (twinned && et == lead) {
      lead_rows <- rows
      lead_rec <- .p_family_record()
    }
    coefs$p_value[rows] <- adj[grp]
  }
  # The twin rows of the lead's terms, adjusted in their place.
  rows <- which(family_mask & fam_type %in% twin)
  if (!is.null(lead_rec) && length(rows) > 0L) {
    key <- function(r) {
      paste(
        coefs[["outcome"]][r] %||% "",
        coefs$outcome_level[r] %||% "",
        coefs$term[r]
      )
    }
    at <- match(key(rows), key(lead_rows))
    ok <- !is.na(at)
    coefs$p_value[rows[ok]] <- .p_family_twin(
      lead_rec,
      at[ok],
      coefs$p_unadjusted[rows[ok]],
      method
    )
  }
  coefs
}

# The unadjusted p-value of each row of a frame's coefficients under
# `p_adjust`: the one apply_p_adjust_to_frame_coefs() kept, else the
# row's own (a row bound in after the adjustment).
.reg_p_unadjusted <- function(cf) {
  raw <- cf$p_unadjusted %||% cf$p_value
  miss <- is.na(raw)
  raw[miss] <- cf$p_value[miss]
  as.numeric(raw)
}

# The test of each row `rows` of a term-level test, as group numbers: its
# model term (`model_term`: "factor(cyl)", "poly(hp, 2)", "factor(cyl):wt")
# within its model and equation (`outcome`, `outcome_level`). A row with
# no model term is a test of its own.
.reg_term_test_groups <- function(coefs, rows) {
  col <- function(nm) coefs[[nm]] %||% rep(NA_character_, nrow(coefs))
  mt <- col("model_term")[rows]
  key <- paste(col("outcome")[rows], col("outcome_level")[rows], mt)
  key[is.na(mt)] <- paste("row", which(is.na(mt)))
  match(key, unique(key))
}


# ---- keep / drop filter ---------------------------------------------------

# The names `keep` and `drop` match, one per row of the aligned
# coefficients: the term under the name its model gives it (a row the
# aligner keyed apart takes its coefficient's name back, `keys`,
# `.reg_coef_terms()`), except for the error terms of a selection or an
# mlogit model and the random coefficients of a mixed logit, which are
# coefficients of `coef(fit)` ("sigma", "rho", "iv", "sd.price") and are
# matched under that name, without the block key their row carries
# ("Error terms::rho").
.reg_filter_terms <- function(ca, keys = NULL) {
  terms <- .reg_coef_terms(ca, keys)
  aux <- ca$factor_term %in% .REG_BLOCKS_AUX
  terms[aux] <- .reg_aux_names(terms[aux])
  terms
}

# "rho" of "Error terms::rho".
.reg_aux_names <- function(terms) {
  sub(paste0("^(", paste(.REG_BLOCKS_AUX, collapse = "|"), ")::"), "", terms)
}

# Which rows are the AME, or a contrast of a survival model, of a variable at
# the head of the block of its term (`.reg_key_rows()`). Named "x", it is
# shown on the line "bs(x)": `keep` and `drop` find it under both names, and
# `order` moves it with the block.
.reg_is_ame_head <- function(aligned) {
  ca <- aligned$coefs_aligned
  if (length(aligned$ame_heads) == 0L) {
    return(rep(FALSE, nrow(ca)))
  }
  ca$estimate_type %in%
    .CONTRAST_TYPES &
    is.na(ca$factor_term) &
    ca$term %in% aligned$ame_heads
}

# The keys of `labels` that the frames name and the fits do not
# (`.reg_label_keys()`), as `keep` and `drop` list them: the rows of the
# subordinate blocks ("s(age)", "rho", "Precision::persons") and the
# reference rows of the factors ("sexMale", the name the level's
# coefficient would take; a multinomial row drops its category, as its
# coefficient rows do), and the variables of the AME of an nls fit, whose
# coefficients are its parameters. `labels` renames each row under that name
# (`format_term_label()`).
.reg_frame_label_keys <- function(frames) {
  unique(unlist(lapply(frames, function(f) {
    cf <- f$coefs
    blk <- .reg_is_block(cf$parent_var %||% rep(NA_character_, nrow(cf)))
    is_ref <- cf$is_ref %in% TRUE & !blk
    ref <- cf$term[is_ref]
    ol <- (cf$outcome_level %||% rep(NA_character_, nrow(cf)))[is_ref]
    pre <- !is.na(ol) & startsWith(ref, paste0(ol, ": "))
    ref[pre] <- substring(ref[pre], nchar(ol[pre]) + 3L)
    c(
      .reg_filter_terms(list(
        term = cf$term[blk],
        factor_term = cf$parent_var[blk]
      )),
      ref,
      if (identical(f$info$class, "nls")) {
        ame <- cf[cf$estimate_type == "ame", ]
        c(ame$term, ame$parent_var)
      },
      unlist(.reg_subordinate_keys(f))
    )
  })))
}

# "The terms of this table: ...", the first twelve: the names a regression
# table builds from its models, listed where a pattern of `keep` / `drop`
# or a name of `labels` matches none of them.
.reg_terms_sentence <- function(terms) {
  terms <- unique(terms)
  paste0(
    "The terms of this table: ",
    paste(.quote_val(utils::head(terms, 12L)), collapse = ", "),
    if (length(terms) > 12L) ", ..." else "",
    "."
  )
}

# Filter the aligned long format by regular expression match on the
# `term` column. Applied AFTER p_adjust (so adjusted p-values
# reflect the model's full coefficient family, not just the
# displayed subset) and AFTER alignment (so canonical term ordering
# is preserved for the surviving terms).
#
# `keep` and `drop` are validated upstream as mutually exclusive
# character vectors of patterns: term names or regular expressions
# (`.reg_pattern_hits()`). Multiple patterns combine with logical OR (a
# row matches if ANY pattern matches).
#
# Side effect on `aligned`:
#   * `coefs_aligned` filtered to the surviving terms
#   * `term_order` filtered to the same set
#   * `factor_refs` cleaned of factors whose group is now empty
#
# `warn = FALSE` leaves the patterns that match no term to the caller:
# the driver of a stacked table, whose panels each see one model, checks
# them once against the terms of every model (`.reg_warn_dead_patterns()`).
apply_keep_drop_filter <- function(
  aligned,
  keep = NULL,
  drop = NULL,
  warn = TRUE,
  call = rlang::caller_env()
) {
  if (is.null(keep) && is.null(drop)) {
    return(aligned)
  }
  if (
    is.null(aligned$coefs_aligned) ||
      nrow(aligned$coefs_aligned) == 0L
  ) {
    return(aligned)
  }

  terms <- .reg_filter_terms(aligned$coefs_aligned, aligned$coef_terms)
  # The error terms and the random coefficients follow `keep` / `drop`; the
  # other blocks are exempt (below).
  err <- aligned$coefs_aligned$factor_term %in% .REG_BLOCKS_AUX
  heads <- .reg_is_ame_head(aligned)
  block <- ifelse(heads, aligned$coefs_aligned$term, terms)
  matches_any <- function(patterns) {
    Reduce(
      `|`,
      lapply(patterns, function(p) {
        .reg_pattern_hits(p, terms) | .reg_pattern_hits(p, block)
      }),
      rep(FALSE, length(terms))
    )
  }

  if (isTRUE(warn)) {
    # A pattern that matches only a cut-point or a random-effect row is
    # told so, with the argument that governs those rows.
    exempt <- .reg_exempt_names(aligned)
    .reg_warn_dead_patterns(
      setdiff(c(terms, block), unlist(exempt, use.names = FALSE)),
      keep,
      drop,
      call = call,
      exempt = exempt
    )
  }

  keep_mask <- if (!is.null(keep)) {
    matches_any(keep)
  } else {
    rep(TRUE, length(terms))
  }
  drop_mask <- if (!is.null(drop)) {
    matches_any(drop)
  } else {
    rep(FALSE, length(terms))
  }
  final_mask <- keep_mask & !drop_mask

  # Subordinate blocks are exempt from keep / drop: `keep` / `drop` select
  # PREDICTORS, and a regex accidentally matching an ordinal cut-point or a
  # synthetic random-effect key ("re::Subject::Days") would mutilate the block
  # into a statistically incoherent subset (e.g. a correlation without its
  # variances). The whole-block switches are `show_thresholds` / `show_re`.
  # The one exception: the smooth terms of a GAM are predictors of the
  # model, so their rows obey `keep` / `drop` like the coefficients, and
  # `drop = "^s\\("` removes the block with its header and its note.
  ca <- aligned$coefs_aligned
  subordinate <- (.reg_is_block(ca$factor_term) &
    !err &
    !ca$factor_term %in% .REG_BLOCK_SMOOTH) |
    (!is.null(ca$estimate_type) & ca$estimate_type == "vc")
  final_mask <- final_mask | subordinate
  # Intercepts are exempt from keep / drop matching: `show_intercept`
  # alone decides their visibility. Without the exemption the
  # univariable-screen intercepts (keyed "<pred>: (Intercept)") would
  # match any pattern containing the predictor name while the
  # multivariable "(Intercept)" would not -- an asymmetric, layout-
  # dependent filter no regex on predictors should trigger. A uv
  # intercept still FOLLOWS its own block: it survives exactly when a
  # non-intercept row of its predictor's fit does, so a dropped block
  # never leaves an orphan intercept behind.
  is_int <- if (!is.null(ca$is_intercept)) {
    ca$is_intercept %in% TRUE
  } else {
    rep(FALSE, nrow(ca))
  }
  if (any(is_int)) {
    owner <- ifelse(is.na(ca$factor_term), ca$term, ca$factor_term)
    surviving_owners <- unique(owner[final_mask & !is_int])
    # Only a univariable-screen intercept is keyed by a predictor; a
    # multinomial one ("Student: (Intercept)") is keyed by its outcome.
    uv_pred <- sub(": \\(Intercept\\)$", "", ca$term)
    uv_int <- is_int &
      grepl(": \\(Intercept\\)$", ca$term) &
      uv_pred %in% owner[!is_int]
    final_mask[is_int] <- !uv_int[is_int] |
      (uv_pred[is_int] %in% surviving_owners)
  }

  aligned$coefs_aligned <- aligned$coefs_aligned[final_mask, , drop = FALSE]
  rownames(aligned$coefs_aligned) <- NULL

  surviving_terms <- unique(aligned$coefs_aligned$term)
  aligned$term_order <- intersect(aligned$term_order, surviving_terms)

  # Drop the references whose factor has no remaining
  # rows (otherwise the renderer would emit an orphan
  # "<factor>: [ref: <level>]" header for a factor with no rows).
  ca <- aligned$coefs_aligned
  shown <- .reg_row_factor(ca$factor_term, ca$factor_level, ca$term)
  aligned$factor_refs <- aligned$factor_refs[
    aligned$factor_refs$factor %in% shown,
  ]

  aligned
}

# A pattern that matches NO term is almost always a mistake -- the
# classic one being a pattern written against a display LABEL ("Sexe")
# instead of the model term ("sexMale"). With `drop` the failure is
# invisible: the filter is inert and the table stays plausible. Name
# every dead pattern instead of staying silent (the `coef_omit` bug class
# documented in the 2026-08 field audit). `terms`: every term the
# patterns were matched against.
#
# A pattern that names no term and is no regular expression either is
# refused, in the name of `call`: it could select nothing, under any
# table.
.reg_warn_dead_patterns <- function(
  terms,
  keep = NULL,
  drop = NULL,
  call = rlang::caller_env(),
  arg = NULL,
  exempt = list()
) {
  dead <- character(0)
  for (p in c(keep, drop)) {
    if (!any(.reg_pattern_hits(p, terms))) {
      dead <- c(dead, p)
    }
  }
  if (length(dead) == 0L) {
    return(invisible(NULL))
  }
  arg <- arg %||% if (is.null(keep)) "`drop`" else "`keep`"
  # `exempt`: the names of the rows the patterns leave alone, by the
  # argument that governs them (`.reg_exempt_names()`). A dead pattern
  # that matches one of them is told what it matched, and by what those
  # rows are shown.
  gov <- vapply(
    dead,
    function(p) {
      hit <- vapply(
        exempt,
        function(nm) any(.reg_pattern_hits(p, nm)),
        logical(1)
      )
      if (any(hit)) names(exempt)[hit][[1L]] else NA_character_
    },
    character(1)
  )
  verb <- switch(arg, "`keep`" = "select", "`drop`" = "remove", "move")
  what <- c(
    show_thresholds = "cut-points of an ordinal model",
    show_re = "random-effect rows"
  )
  for (a in unique(gov[!is.na(gov)])) {
    pats <- dead[gov %in% a]
    spicy_warn(
      c(
        sprintf(
          "%s pattern%s %s match%s only %s, which %s does not %s.",
          arg,
          if (length(pats) > 1L) "s" else "",
          paste(.quote_val(pats), collapse = ", "),
          if (length(pats) > 1L) "" else "es",
          what[[a]],
          arg,
          verb
        ),
        "i" = sprintf("`%s` shows or hides them as a block.", a)
      ),
      class = "spicy_no_match"
    )
  }
  dead <- dead[is.na(gov)]
  if (length(dead) == 0L) {
    return(invisible(NULL))
  }
  bad <- dead[!vapply(dead, .is_valid_perl_regex, logical(1))]
  if (length(bad) > 0L) {
    spicy_abort(
      c(
        sprintf(
          "%s must hold term names or regular expressions; %s %s neither.",
          arg,
          paste(.quote_val(bad), collapse = ", "),
          if (length(bad) == 1L) "is" else "are"
        ),
        "i" = paste0(
          "Escape a literal character with a double backslash: ",
          "`\"\\\\(\"` for a parenthesis. ",
          .reg_terms_sentence(terms)
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  spicy_warn(
    c(
      sprintf(
        "%s pattern(s) %s matched no coefficient term.",
        arg,
        paste(.quote_val(dead), collapse = ", ")
      ),
      "i" = paste0(
        "A pattern is a term name as in `stats::coef()` (e.g. ",
        "\"sexMale\", \"factor(cyl)8\"; an rms fit's in lm's spelling, ",
        "\"sexMale\" for \"sex=Male\"), written as is, or a regular ",
        "expression over those names, never a display label. ",
        .reg_terms_sentence(terms)
      )
    ),
    class = "spicy_no_match"
  )
}

# Which of `terms` a `keep` / `drop` pattern selects: the term it names
# exactly, as written ("log(bili)", "I(age^2)", "s(age)", whose
# parentheses and carets a regular expression reads otherwise), those of the
# column it names, when the terms write it in backticks ("Weight (kg)"), and
# the terms it matches as a Perl regular expression. A pattern that is no
# regular expression selects by name only.
.reg_pattern_hits <- function(pattern, terms) {
  column <- paste0("`", pattern, "`")
  hit <- terms %in% pattern | grepl(column, terms, fixed = TRUE)
  if (.is_valid_perl_regex(pattern)) {
    hit <- hit | grepl(pattern, terms, perl = TRUE)
  }
  hit
}

# ---- order ------------------------------------------------------------------

# The blocks whose rows `order` leaves in place, as `keep` and `drop` do:
# the cut-points of an ordinal model and the random effects.
.REG_ORDER_FIXED_BLOCKS <- c(
  .REG_BLOCK_THRESH,
  .REG_BLOCK_RE,
  .REG_BLOCKS_RE_PART
)

# The rows of the aligned coefficients as `order` sees them, one per row:
# the name a pattern matches (`.reg_filter_terms()`, the names of `keep`),
# the segment the row moves within ("" for the coefficients, the label of
# its block otherwise), the unit it moves with (a factor with its header
# and levels, a term of several columns, a univariable fit's intercept
# with its predictor), and whether it is an intercept or a row of a fixed
# block, which never move and which no pattern selects. An intercept is
# a unit of its own, as is a row of a fixed block.
.reg_order_rows <- function(aligned) {
  ca <- aligned$coefs_aligned
  name <- .reg_filter_terms(ca, aligned$coef_terms)
  heads <- .reg_is_ame_head(aligned)
  ft <- ca$factor_term
  ft[heads] <- ca$term[heads]
  blk <- .reg_is_block(ft)
  fixed <- (blk & ft %in% .REG_ORDER_FIXED_BLOCKS) |
    (ca$estimate_type %in% "vc")
  # A random intercept ("re::Subject::(Intercept)") is a row of a fixed
  # block, not an intercept.
  is_int <- ((ca$is_intercept %in% TRUE) |
    (blk & endsWith(ca$term, "::(Intercept)"))) &
    !fixed
  # A factor and a plain term of the same name are two units: the rows of
  # a multinomial model's "wt" (its categories under a "wt" header) do not
  # move with the "wt" row of a linear model beside it.
  plain <- blk | is.na(ft)
  owner <- ifelse(plain, ca$term, ft)
  unit <- paste0(ifelse(plain, "T:", "F:"), owner)
  # The intercept of a univariable fit ("wt: (Intercept)") follows its
  # predictor, as it does under `keep`.
  uv_pred <- sub(": \\(Intercept\\)$", "", ca$term)
  uv_int <- is_int &
    is.na(ft) &
    grepl(": \\(Intercept\\)$", ca$term) &
    uv_pred %in% owner[!is_int]
  unit[uv_int] <- unit[!is_int][match(uv_pred[uv_int], owner[!is_int])]
  alone <- (is_int & !uv_int) | fixed
  unit[alone] <- paste0("T:", ca$term[alone])
  data.frame(
    term = ca$term,
    name = name,
    key = paste(ifelse(blk, ft, ""), unit, sep = "\r"),
    segment = ifelse(blk, ft, ""),
    is_int = is_int,
    movable_row = !alone,
    selectable = !is_int & !fixed,
    stringsAsFactors = FALSE
  )
}

# The names `order` can select in a table (`orderable`) and the names of
# its intercepts (`intercept`), read before `keep` and `drop` filter the
# rows: the patterns are judged against them (`.reg_check_order_patterns()`).
.reg_order_seen <- function(aligned) {
  if (NROW(aligned$coefs_aligned) == 0L) {
    return(list(orderable = character(0), intercept = character(0)))
  }
  r <- .reg_order_rows(aligned)
  list(
    orderable = unique(r$name[r$selectable]),
    intercept = unique(r$name[r$is_int]),
    exempt = .reg_exempt_names(aligned)
  )
}

# The names of the rows `keep`, `drop` and `order` leave alone, by the
# argument that shows or hides them as a block: the cut-points of an
# ordinal model (`show_thresholds`) and the random effects (`show_re`).
.reg_exempt_names <- function(aligned) {
  ca <- aligned$coefs_aligned
  if (NROW(ca) == 0L) {
    return(list())
  }
  name <- .reg_filter_terms(ca, aligned$coef_terms)
  ft <- ca$factor_term
  list(
    show_thresholds = unique(name[ft %in% .REG_BLOCK_THRESH]),
    show_re = unique(name[.reg_is_re_block(ft) | ca$estimate_type %in% "vc"])
  )
}

# A pattern of `order` that selects an intercept and nothing else is
# refused: `intercept_position` places the intercept. One that selects
# nothing is told as a pattern of `keep` is (`.reg_warn_dead_patterns()`).
.reg_check_order_patterns <- function(
  order_patterns,
  seen,
  call = rlang::caller_env()
) {
  if (is.null(order_patterns)) {
    return(invisible(NULL))
  }
  hits <- function(p, terms) any(.reg_pattern_hits(p, terms))
  icpt <- vapply(
    order_patterns,
    function(p) !hits(p, seen$orderable) && hits(p, seen$intercept),
    logical(1)
  )
  if (any(icpt)) {
    bad <- order_patterns[icpt]
    spicy_abort(
      c(
        sprintf(
          "`order` pattern%s %s select%s the intercept only.",
          if (length(bad) > 1L) "s" else "",
          paste(.quote_val(bad), collapse = ", "),
          if (length(bad) > 1L) "" else "s"
        ),
        "i" = paste0(
          "`order` leaves the intercept in place: ",
          "`intercept_position = \"last\"` moves it to the bottom."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  .reg_warn_dead_patterns(
    seen$orderable,
    keep = order_patterns,
    call = call,
    arg = "`order`",
    exempt = seen$exempt %||% list()
  )
}

# Reorder the rows of the aligned coefficients by the patterns of `order`:
# the units a pattern selects come first, in the order of the patterns (a
# unit selected by several takes the rank of the first), then the others,
# in the order of the model. Each segment -- the coefficients, then each
# block -- is reordered within itself; an intercept and the rows of a
# fixed block never move ahead of a unit that preceded them. Runs after
# `keep` and `drop`, on what they left.
apply_order <- function(aligned, order_patterns = NULL) {
  if (is.null(order_patterns) || NROW(aligned$coefs_aligned) == 0L) {
    return(aligned)
  }
  r <- .reg_order_rows(aligned)
  rank_row <- rep(Inf, nrow(r))
  for (k in rev(seq_along(order_patterns))) {
    hit <- r$selectable & .reg_pattern_hits(order_patterns[[k]], r$name)
    rank_row[hit] <- k
  }
  if (all(is.infinite(rank_row))) {
    return(aligned)
  }
  term_order <- aligned$term_order
  tk <- r$key[match(term_order, r$term)]
  tk[is.na(tk)] <- term_order[is.na(tk)] # nocov -- every term has a row
  units <- unique(tk)
  u_rank <- vapply(
    units,
    function(u) suppressWarnings(min(rank_row[r$key == u])),
    numeric(1)
  )
  u_move <- vapply(
    units,
    function(u) all(r$movable_row[r$key == u]),
    logical(1)
  )
  u_seg <- r$segment[match(units, r$key)]
  new_units <- units
  for (s in unique(u_seg)) {
    idx <- which(u_seg %in% s)
    # What opens the segment before its first movable unit (the intercept
    # under `intercept_position = "first"`, the intercept of a block)
    # stays first; the selected units follow, then every other unit in
    # its place, an intercept placed last included.
    first <- match(TRUE, u_move[idx])
    if (is.na(first)) {
      next
    }
    lead <- idx[seq_len(first - 1L)]
    rest <- setdiff(idx, lead)
    sel <- rest[u_move[rest] & is.finite(u_rank[rest])]
    sel <- sel[order(u_rank[sel], sel)]
    new_units[idx] <- units[c(lead, sel, setdiff(rest, sel))]
  }
  term_order <- unlist(
    lapply(new_units, function(u) term_order[tk == u]),
    use.names = FALSE
  )
  aligned$term_order <- term_order
  aligned$coefs_aligned <- .reg_rows_in_term_order(
    aligned$coefs_aligned,
    aligned$coefs_aligned$term,
    term_order
  )
  aligned
}

# The rows of `ca` in the order of `term_order`, by `terms` (one per row:
# the term itself, or the bare term a row of a multinomial or selection
# model shows under), the rows of one term keeping their order.
.reg_rows_in_term_order <- function(ca, terms, term_order) {
  pos <- match(terms, term_order)
  ca <- ca[order(pos), , drop = FALSE]
  ca$order_idx <- match(ca$term, unique(ca$term))
  rownames(ca) <- NULL
  ca
}
