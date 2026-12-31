# ---------------------------------------------------------------------------
# The rows of a random-effect block, with a structured covariance (`ar1()`,
# `cs()`, `diag()`, `toep()`, `ou()`, ... of glmmTMB, `ar1()`, `cs()` and
# `diag()` of lme4 >= 2.0) or without.
#
# A structured block has one row per parameter of its covariance: one standard
# deviation when it is common to all the effects, one correlation when they
# all come from one parameter, one per lag for a Toeplitz matrix. An
# unstructured block, `(x | g)`, has one row per effect and one per pair of
# effects. So does a block with one effect, which has no structure. Those of
# lme4 are built by its frame.
#
# Both engines describe a block with .re_block(), list its rows with
# .re_block_rows() and name it with .re_structure_text(): the same model has
# the same rows, the same keys and the same labels in both.
# ---------------------------------------------------------------------------

# The structures with one standard deviation for all their effects, under
# the names glmmTMB gives the structures.
.RE_COMMON_SD <- c(
  "homdiag",
  "homcs",
  "ar1",
  "homtoep",
  "ou",
  "exp",
  "gau",
  "mat",
  "propto"
)

# Those with one per effect. A structure in neither list, equalto() aside,
# is unknown here.
.RE_EFFECT_SD <- c("us", "diag", "cs", "hetar1", "toep", "rr")

# The parameters that are neither a standard deviation nor a correlation:
# those of a correlation that depends on a distance.
.RE_DISTANCE_PARAMS <- c("range", "smoothness")

# A block: `key`, its name in VarCorr(); `type`, its structure; `effects`,
# its columns; `vars`, the variables of its bar, without a level ("ft" for
# `0 + ft | g`, "(Intercept)" and "x" for `x | g`); `structured`, whether its
# rows are its parameters. A given matrix, equalto(), is a structure whatever
# its size: nothing of it is estimated.
.re_block <- function(key, type, effects, bar) {
  tt <- stats::terms(stats::as.formula(call("~", bar[[2L]])))
  list(
    key = key,
    type = type,
    effects = effects,
    vars = c(
      if (attr(tt, "intercept") == 1L) "(Intercept)",
      attr(tt, "term.labels")
    ),
    structured = type == "equalto" || (type != "us" && length(effects) > 1L)
  )
}

# The rows of a block, its standard deviations first. `term` is the effect,
# the pair of effects or, for a parameter of the whole block, its variables.
# `param` says which parameter that is, "" for the standard deviation and for
# a correlation that needs no name; it is NA for one effect or one pair, as in
# an unstructured block. The loadings of a reduced-rank block (rr()) and the
# correlations of a structure unknown here have no row.
.re_block_rows <- function(b) {
  n <- length(b$effects)
  type <- if (b$structured) b$type else "us"
  block <- paste(b$vars, collapse = ", ")
  sd_term <- if (type %in% .RE_COMMON_SD) {
    block
  } else if (type != "equalto") {
    b$effects
  }
  rest <- switch(
    type,
    us = rep("", choose(n, 2L)),
    cs = ,
    homcs = "",
    ar1 = ,
    hetar1 = "AR(1)",
    toep = ,
    homtoep = paste("lag", seq_len(n - 1L)),
    ou = ,
    exp = ,
    gau = "range",
    mat = c("range", "smoothness"),
    character(0)
  )
  is_cor <- !rest %in% .RE_DISTANCE_PARAMS
  # A correlation of two effects has the row of their pair: each of those of
  # an unstructured block, and that of a structure on two effects.
  pair <- is_cor & (type == "us" | n == 2L)
  rest_term <- rep(block, length(rest))
  if (any(pair)) {
    rest_term[pair] <- utils::combn(b$effects, 2L, paste, collapse = ", ")
    rest[pair] <- NA_character_
  }
  sd_param <- if (type %in% .RE_COMMON_SD) "" else NA_character_
  data.frame(
    group = rep(b$key, length(sd_term) + length(rest)),
    term = as.character(c(sd_term, rest_term)),
    param = c(rep(sd_param, length(sd_term)), rest),
    is_correlation = c(rep(FALSE, length(sd_term)), is_cor),
    stringsAsFactors = FALSE
  )
}

# The grouping factors of a table of variance components. The row of the
# residual and that of a smooth of glmmTMB, `s(x)`, have an empty term: they
# are no effect of a group.
.re_groups_of <- function(vc) unique(vc$group[nzchar(vc$term)])

# What each row of `variance_components` holds: "sd", "cor", or "other" for a
# parameter of the distance, whose value is in `corr` and which `re_scale`
# leaves as it is.
.re_row_kind <- function(vc) {
  kind <- rep("sd", nrow(vc))
  kind[vc$is_correlation %in% TRUE] <- "cor"
  kind[vc$param %in% .RE_DISTANCE_PARAMS] <- "other"
  kind
}

# The part of a glmmTMB fit each row belongs to: the block of the
# coefficients of the part, "" for the conditional one.
.re_component <- function(vc) {
  part <- vc$component %||% rep(NA_character_, nrow(vc))
  ifelse(is.na(part), "", part)
}

# The random effects `re` of a frame without those of the other parts, whose
# blocks `show_components = FALSE` leaves out.
.re_conditional <- function(re) {
  vc <- re$variance_components
  if (!is.null(vc$component)) {
    re$variance_components <- vc[is.na(vc$component), , drop = FALSE]
    re$structures <- Filter(function(b) is.null(b$component), re$structures)
  }
  re
}

# The key of each row of a "Random effects" block, one per row whatever
# the engine and the language: "re::<group>::<term>", with the name of the
# parameter of a structured block when it has one, "::cor" at the end for a
# correlation. The part comes first when it is not the conditional one:
# "re::Zero-inflation::<group>::<term>". .re_key_parts() reads them back.
.re_row_key <- function(vc) {
  param <- vc$param %||% rep(NA_character_, nrow(vc))
  part <- .re_component(vc)
  paste0(
    "re::",
    part,
    ifelse(nzchar(part), "::", ""),
    vc$group,
    "::",
    vc$term,
    ifelse(is.na(param) | !nzchar(param), "", paste0("::", param)),
    ifelse(vc$is_correlation %in% TRUE, "::cor", "")
  )
}

# The group, the term and the parameter of a key, without its part.
.re_key_parts <- function(key) {
  parts <- paste(.escape_regex(names(.REG_BLOCKS_RE_PART)), collapse = "|")
  pattern <- paste0(
    sprintf("^re::(?:(?:%s)::)?(.*?)::(.*?)", parts),
    "(?:::(AR\\(1\\)|lag [0-9]+|range|smoothness))?(::cor)?$"
  )
  part <- function(i) sub(pattern, paste0("\\", i), key, perl = TRUE)
  data.frame(
    group = part(1L),
    term = part(2L),
    param = part(3L),
    is_correlation = nzchar(part(4L)),
    stringsAsFactors = FALSE
  )
}

# The keys of the rows of a table, from those of each model (`keys`, a
# list), in the order the table of one model has: the groups one after the
# other, the standard deviations of each before its other parameters, the
# residual last.
.re_merge_keys <- function(keys) {
  keys <- .reg_merge_level_orders(keys)
  row <- .re_key_parts(keys)
  keys[order(
    row$group == "Residual",
    match(row$group, row$group),
    .re_row_kind(row) != "sd"
  )]
}

# The rows of a block with their values, on the scale of the estimate. A
# standard deviation is stored with its variance, on whose scale its SE and
# its interval are.
.re_block_values <- function(rows, est, se = NA, lower = NA, upper = NA) {
  n <- nrow(rows)
  sd <- .re_row_kind(rows) == "sd"
  se <- rep_len(as.numeric(se), n)
  lower <- rep_len(as.numeric(lower), n)
  upper <- rep_len(as.numeric(upper), n)
  data.frame(
    group = rows$group,
    term = rows$term,
    variance = ifelse(sd, est^2, NA_real_),
    sd = ifelse(sd, est, NA_real_),
    corr = ifelse(sd, NA_real_, est),
    is_correlation = rows$is_correlation,
    std_error = ifelse(sd, 2 * est * se, se),
    ci_lower = ifelse(sd, lower^2, lower),
    ci_upper = ifelse(sd, upper^2, upper),
    ci_method = ifelse(is.na(se), NA_character_, "wald"),
    param = rows$param,
    stringsAsFactors = FALSE
  )
}

# The rows of `blocks` with their values, one data frame per block: those
# `values(b, rows)` reads off the parameters of the fit or, for a structure
# unknown here, the standard deviations of `vc`, its VarCorr(), without a
# standard error.
.re_valued_rows <- function(blocks, vc, values) {
  lapply(blocks, function(b) {
    rows <- .re_block_rows(b)
    if (b$type %in% c(.RE_COMMON_SD, .RE_EFFECT_SD, "equalto")) {
      values(b, rows)
    } else {
      .re_block_values(rows, unname(attr(vc[[b$key]], "stddev")))
    }
  })
}

# The rows of some blocks, `rows`, with the table `vc_df` of the others and of
# the residual: the standard deviations of all the blocks, in the order of
# `keys` (the names of VarCorr()), then their other parameters, then the
# residual. The table has a `param` column when a row needs one.
.re_put_blocks <- function(vc_df, rows, keys) {
  if (length(rows) == 0L) {
    return(vc_df)
  }
  out <- .rbind_union(vc_df, do.call(rbind, unname(rows)))
  block <- match(out$group, keys)
  out <- out[order(is.na(block), .re_row_kind(out) != "sd", block), ]
  rownames(out) <- NULL
  if (all(is.na(out$param))) {
    out$param <- NULL
  }
  out
}

# The structured blocks the note names, with the group their rows show and
# the variables of their bar.
.re_structures <- function(blocks, vc_df, keys, factors) {
  shown <- .re_group_names(vc_df, keys, factors)
  noted <- Filter(function(b) b$structured && !isTRUE(b$silent), blocks)
  lapply(noted, function(b) {
    list(
      group = shown[match(b$key, keys)],
      vars = b$vars,
      type = b$type,
      rank = b$rank,
      scaled = isTRUE(b$scaled)
    )
  })
}

# The sentences of the note on the structured blocks of a model, "" when it
# has none.
.re_structures_text <- function(structures) {
  text <- vapply(
    structures,
    function(b) {
      spicy_fmt(
        "note_re_covariance",
        paste0(
          if (!is.null(b$component)) .reg_flat_prefix(b$component),
          paste(b$group, paste(b$vars, collapse = ", "))
        ),
        .re_structure_text(b)
      )
    },
    character(1)
  )
  paste(text, collapse = " ")
}

# The covariance structure of a block in words, for the note: those of
# gls() and mmrm() when they have it. The correlation of a distance is
# written out, since the range has no other definition. A structure unknown
# here keeps the name its engine gives it.
.re_structure_text <- function(b) {
  switch(
    b$type,
    diag = spicy_str("note_cov_structure_diag"),
    homdiag = spicy_str("note_cov_structure_homdiag"),
    cs = spicy_str("note_cov_structure_csh"),
    homcs = spicy_str("note_cov_structure_cs"),
    ar1 = spicy_str("note_cov_structure_ar1"),
    hetar1 = spicy_str("note_cov_structure_ar1h"),
    toep = spicy_str("note_cov_structure_toeph"),
    homtoep = spicy_str("note_cov_structure_toep"),
    ou = spicy_fmt(
      "note_cov_corr_exp",
      spicy_str("note_cov_structure_car1")
    ),
    exp = spicy_fmt(
      "note_cov_corr_exp",
      spicy_str("note_cov_structure_sp_exp")
    ),
    gau = spicy_fmt(
      "note_cov_corr_gau",
      spicy_str("note_cov_structure_sp_gau")
    ),
    mat = spicy_str("note_cov_structure_matern"),
    rr = spicy_fmt("note_cov_structure_rr", b$rank),
    propto = spicy_str(
      if (b$scaled) "note_cov_structure_scaled" else "note_cov_structure_propto"
    ),
    equalto = spicy_str("note_cov_structure_equalto"),
    b$type
  )
}
