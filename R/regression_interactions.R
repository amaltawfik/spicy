# ---- Interaction rows ------------------------------------------------------
#
# The row of an interaction is named by composing the labels of its parts,
# joined by `label_interaction_sep` (the multiplication sign): "Horsepower
# x Weight", "Horsepower x manual". An interaction with a factor that
# leaves several rows heads them as a factor heads its levels, and its
# header carries the values of the term (`partial_f`, `partial_chi2`, the
# partial effect sizes). Display only: each row keeps the coefficient name
# that `keep`, `drop`, `order`, `labels`, inline(), tidy() and the long
# output read, and the machine outputs give the rows as the models do
# (`.reg_interaction_unblock()`). A user's label wins: one given to the
# term ("hp:am") names its header, or its row when it has one, and one
# given to a row ("hp:ammanual") names the row.

# The parts of each interaction coefficient of `fit` (its main equation).
# See `.reg_interaction_parts_of()`.
.reg_interaction_parts <- function(fit) {
  # A selection model has one design per equation.
  if (inherits(fit, "selection")) {
    nm <- .reg_coef_keys_of(fit)
    out <- lapply(c(selection = "betaS", outcome = "betaO"), function(i) {
      nm[fit$param$index[[i]]]
    })
    out <- Map(function(eq, cf) .selection_design(fit, eq, cf), names(out), out)
    out <- lapply(Filter(Negate(is.null), out), function(d) {
      class(d) <- "lm"
      .reg_interaction_parts_of(d, d$terms, names(d$coefficients))
    })
    return(do.call(c, unname(out)))
  }
  tt <- tryCatch(.spicy_get_terms(fit), error = function(e) NULL)
  cf <- tryCatch(.reg_coef_keys_of(fit), error = function(e) NULL)
  c(
    .reg_interaction_parts_of(fit, tt, cf),
    if (inherits(fit, "fixest")) .fixest_i_slope_parts(fit, tt, cf)
  )
}

# The parts of the coefficients of each `i(f, x)` term of a fixest fit, x
# numeric: a term of order 1 that crosses the factor f with x, one slope
# per level ("g::a:x"), as `.reg_interaction_parts_of()` gives them for
# `x:f` in lm. Other forms of i() (`i(f, i.z)`) keep their rows as fixest
# names them.
.fixest_i_slope_parts <- function(fit, tt, cf) {
  out <- list()
  for (t in attr(tt, "term.labels")) {
    e <- tryCatch(str2lang(t), error = function(e) NULL)
    if (!is.call(e) || !identical(e[[1L]], as.name("i"))) {
      next
    }
    a <- as.list(e)[-1L]
    nms <- names(a) %||% rep("", length(a))
    pos <- which(!nzchar(nms))
    if (length(pos) != 2L || !is.name(a[[pos[1L]]]) || !is.name(a[[pos[2L]]])) {
      next
    }
    f <- as.character(a[[pos[1L]]])
    x <- as.character(a[[pos[2L]]])
    for (m in fit[["model_matrix_info"]]) {
      if (!identical(m[["f_name"]], f) || !isTRUE(m[["is_inter_num"]])) {
        next
      }
      items <- as.character(m[["items"]])
      for (j in which(paste0(f, "::", items, ":", x) %in% cf)) {
        out[[paste0(f, "::", items[[j]], ":", x)]] <- list(
          term = t,
          pos = j,
          parts = list(
            list(
              var = f,
              kind = "factor",
              suffix = items[[j]],
              level = items[[j]],
              key = paste0(f, "::", items[[j]])
            ),
            list(
              var = x,
              kind = "numeric",
              suffix = "",
              level = NA_character_,
              key = x
            )
          )
        )
      }
    }
  }
  out
}

# The components of `fit` that the table shows as blocks of their own: the
# zero-inflation or hurdle part (`zero`) and the dispersion or precision
# part (`disp`) of glmmTMB, the precision part of betareg, the zero part of
# pscl, the scale effects of clm. A list by component: its terms (`tt`), the
# names of its coefficients (`cf`) and the block of its rows (`block`).
.reg_component_parts <- function(fit) {
  tryCatch(
    if (inherits(fit, "glmmTMB")) {
      fe <- glmmTMB::fixef(fit)
      forms <- fit$modelInfo$allForm
      disp <- stats::terms(forms$dispformula)
      list(
        # No zero part without a coefficient or a random effect: glmmTMB
        # then leaves out its offset too (`~ 0 + offset(v)`).
        zero = if (.glmmTMB_has_zi(fit)) {
          list(
            tt = stats::terms(forms$ziformula),
            cf = names(fe$zi),
            block = .glmmTMB_component_label(fit, "zi")
          )
        },
        # `~ 0 + offset(v)` gives the dispersion without a coefficient. A
        # family that has none leaves the whole formula out: its offset is 0.
        disp = if (length(fe$disp) || any(fit$obj$env$data$dispoffset != 0)) {
          list(
            tt = disp,
            cf = names(fe$disp),
            block = .glmmTMB_component_label(fit, "disp")
          )
        }
      )
    } else if (inherits(fit, "betareg")) {
      list(
        disp = list(
          tt = .betareg_part(fit, "terms", "precision"),
          cf = names(stats::coef(fit, model = "precision")),
          block = .REG_BLOCK_PREC
        )
      )
    } else if (inherits(fit, c("zeroinfl", "hurdle"))) {
      list(
        zero = list(
          tt = fit$terms$zero,
          cf = names(stats::coef(fit, model = "zero")),
          block = if (inherits(fit, "hurdle")) {
            .REG_BLOCK_HURDLE
          } else {
            .REG_BLOCK_ZI
          }
        )
      )
    } else if (inherits(fit, "clm")) {
      list(
        scale = list(
          tt = fit$S.terms,
          cf = names(fit$zeta),
          block = .REG_BLOCK_SCALE
        )
      )
    },
    error = function(e) NULL
  )
}

# The parts of each interaction coefficient of these components. A list by
# component, each as `.reg_interaction_parts_of()` returns it.
.reg_interaction_component_parts <- function(fit) {
  lapply(.reg_component_parts(fit), function(cp) {
    .reg_interaction_parts_of(fit, cp$tt, cp$cf)
  })
}

# The blocks of the table that hold the rows of each component
# (`.reg_interaction_component_parts()`).
.reg_interaction_component_blocks <- function() {
  list(
    zero = c(.REG_BLOCK_ZI, .REG_BLOCK_HURDLE, .REG_BLOCK_HURDLE_ZERO),
    disp = c(.REG_BLOCK_DISP, .REG_BLOCK_PREC),
    scale = .REG_BLOCK_SCALE
  )
}

# The parts of each interaction coefficient of the terms `tt` of `fit`,
# whose coefficients are named `cf`, read off the terms and the coding of
# each variable, never off the ":" of a name (a factor level may hold
# one). The names model.matrix() gives the columns of an interaction term
# are rebuilt: for each variable of the term, in the order of the term
# label, the variable as the term label writes it followed by the name of
# each of its columns (the contrast columns of a factor, or all its levels
# where the term codes them all, the columns of a matrix, nothing for a
# numeric vector), crossed with the first variable varying fastest and
# joined by ":". A coefficient whose name comes out of the crossing is
# decomposed; a name that two crossings give is ambiguous and left out,
# as is every term with a variable that cannot be read. A named list,
# coefficient name -> list(
#   term  = the term label ("hp:am"),
#   pos   = the rank of the column by the levels it crosses,
#   parts = one entry per variable: list(var, kind ("numeric", "factor"
#           or "matrix"), coded (a factor under its contrasts),
#           suffix (the column name model.matrix() appends,
#           "" for a numeric vector), level (the level of a factor column,
#           the suffix itself under a coding without one level per
#           column), key (the name of the same column as a main effect,
#           which `labels` keys its row by))).
.reg_interaction_parts_of <- function(fit, tt, cf) {
  fac <- attr(tt, "factors")
  ord <- attr(tt, "order")
  tl <- attr(tt, "term.labels")
  if (
    !is.matrix(fac) ||
      length(ord) == 0L ||
      !any(ord >= 2L) ||
      !is.character(cf) ||
      length(cf) == 0L
  ) {
    return(list())
  }
  xlev <- tryCatch(.spicy_get_xlevels(fit), error = function(e) NULL)
  if (inherits(fit, "rms")) {
    xlev <- .reg_rms_xlevels(fit, xlev)
  }
  specs <- tryCatch(.spicy_contrast_specs(fit), error = function(e) NULL)
  # The model frame is read once, and only for a variable the fit keeps
  # no levels or coding of: a matrix column (poly(), ns()), a factor of a
  # component alone.
  mf_cache <- new.env(parent = emptyenv())
  mf <- function() {
    if (!exists("mf", envir = mf_cache, inherits = FALSE)) {
      mf_cache$mf <- tryCatch(.fit_model_frame(fit), error = function(e) {
        NULL
      })
    }
    mf_cache$mf
  }
  out <- list()
  made <- character(0)
  for (t in intersect(tl[ord >= 2L], colnames(fac))) {
    vars <- rownames(fac)[fac[, t] > 0L]
    cols <- lapply(vars, function(v) {
      .reg_interaction_engine_columns(fit, v) %||%
        .reg_interaction_columns(v, fac[v, t], xlev, specs, mf)
    })
    if (any(vapply(cols, is.null, logical(1)))) {
      next
    }
    grid <- as.matrix(expand.grid(lapply(cols, function(c) {
      seq_along(c$suffix)
    })))
    nm <- apply(grid, 1L, function(ix) {
      paste(
        vapply(
          seq_along(vars),
          function(k) {
            cols[[k]]$name[[ix[[k]]]] %||%
              paste0(vars[[k]], cols[[k]]$suffix[[ix[[k]]]])
          },
          character(1)
        ),
        collapse = ":"
      )
    })
    if (inherits(fit, "brmsfit")) {
      nm <- .brms_coef_names(nm)
      cols <- lapply(cols, function(c) {
        c$key <- .brms_coef_names(c$key)
        c
      })
    }
    made <- c(made, nm)
    # The rank of a column by the levels it crosses, the first variable
    # varying fastest, read off this model's levels. A model that lost a
    # level (droplevels()) ranks the columns after it lower than a model
    # that has it: the table merges the order of each model, the first
    # model's holding (.reg_merge_level_orders()).
    n <- vapply(cols, function(c) c$n, numeric(1))
    stride <- cumprod(c(1, n[-length(n)]))
    for (j in which(nm %in% cf)) {
      rank <- vapply(
        seq_along(vars),
        function(k) cols[[k]]$index[[grid[j, k]]],
        numeric(1)
      )
      out[[nm[[j]]]] <- list(
        term = t,
        pos = as.integer(1 + sum((rank - 1) * stride)),
        parts = lapply(seq_along(vars), function(k) {
          c(
            list(
              var = vars[[k]],
              kind = cols[[k]]$kind,
              coded = isTRUE(cols[[k]]$coded)
            ),
            lapply(cols[[k]][c("suffix", "level", "key")], `[[`, grid[j, k])
          )
        })
      )
    }
  }
  # A name two columns would take tells neither apart.
  out[!names(out) %in% made[duplicated(made)]]
}

# The names brms gives the columns model.matrix() names `x`: it drops the
# spaces, brackets, quotes, commas and question marks and spells the signs
# out ("doselow dose" gives "doselowdose", "dose2+" gives "dose2P"). brms
# stops on a fit in which two columns would then share a name.
.brms_coef_names <- function(x) {
  x <- gsub("[] ()[,\"'?]", "", x)
  signs <- c("+", "-", "*", "/", "^", "=", "$")
  spelled <- c("P", "M", "MU", "D", "E", "EQ", "USD")
  for (i in seq_along(signs)) {
    x <- gsub(signs[[i]], spelled[[i]], x, fixed = TRUE)
  }
  x
}

# The names `x` of model.matrix() as the coefficients of `fit` bear them.
.as_coef_names <- function(x, fit) {
  if (inherits(fit, "brmsfit")) .brms_coef_names(x) else x
}

# The levels of the factors of an rms fit, read off the fit: rms keeps
# them in its design (`fit$Design$parms`, one entry per variable it
# assumes "category"), in the order of its coding, first level the
# reference. The generic reading goes through model.frame(), which fails
# on a cph that dropped rows (survival's method negates the na.action,
# which rms stores as a list of class "delete"), and the interaction rows
# of such a fit kept their raw names ("age:sexf"). The other entries of
# `xlev` (a logical predictor) are kept.
.reg_rms_xlevels <- function(fit, xlev) {
  D <- fit$Design
  cat_vars <- D$name[D$assume %in% "category"]
  lev <- D$parms[intersect(cat_vars, names(D$parms))]
  lev <- Filter(function(x) is.character(x) && length(x) > 0L, lev)
  if (length(lev) == 0L) {
    return(xlev)
  }
  names(lev) <- .reg_tick_as_terms(names(lev), fit)
  xlev <- xlev %||% list()
  xlev[names(lev)] <- lapply(lev, .level_names)
  xlev
}

# The columns a variable opens in an interaction term when its engine
# names them otherwise than model.matrix() does, each with the full
# `name` its coefficients use: a spline or polynomial of rms (rcs(),
# pol(), lsp()), whose columns are named "x", "x'" (.rms_expanded_rows()),
# and a plain i() factor of fixest, whose columns are named "g::a" by
# their level. NULL for any other variable.
.reg_interaction_engine_columns <- function(fit, v) {
  if (inherits(fit, "rms")) {
    rows <- .rms_expanded_rows(fit)[[v]]
    if (length(rows) == 0L) {
      return(NULL)
    }
    rows <- .rms_row_terms(rows)
    return(list(
      kind = "matrix",
      suffix = rows,
      name = rows,
      level = rows,
      key = rows,
      index = seq_along(rows),
      n = length(rows)
    ))
  }
  if (!inherits(fit, "fixest") || !startsWith(v, "i(")) {
    return(NULL)
  }
  e <- tryCatch(str2lang(v), error = function(e) NULL)
  a <- if (is.call(e) && identical(e[[1L]], as.name("i"))) as.list(e)[-1L]
  nms <- names(a) %||% rep("", length(a))
  pos <- which(!nzchar(nms))
  if (length(pos) != 1L || !is.name(a[[pos]])) {
    return(NULL)
  }
  f <- as.character(a[[pos]])
  for (m in fit[["model_matrix_info"]]) {
    if (
      identical(m[["f_name"]], f) &&
        !isTRUE(m[["is_inter_num"]]) &&
        !isTRUE(m[["is_inter_fact"]])
    ) {
      items <- as.character(m[["items"]])
      return(list(
        kind = "factor",
        suffix = items,
        name = paste0(f, "::", items),
        level = items,
        key = paste0(f, "::", items),
        index = seq_along(items),
        n = length(items)
      ))
    }
  }
  NULL
}

# The columns one variable opens in an interaction term: `coding` 1 for
# its contrast columns, 2 for one column per level (a term codes a factor
# fully when the factor's main effect is absent). Each column with its
# suffix, level, main-effect key and rank (`index`, out of `n`). The
# levels and the coding are the fit's, else the model frame's, as
# model.matrix() reads them there. NULL when the variable cannot be read.
.reg_interaction_columns <- function(v, coding, xlev, specs, mf) {
  bare <- .reg_untick(v)
  col <- NULL
  lvls <- xlev[[v]]
  if (is.null(lvls)) {
    col <- mf()[[bare]] %||% mf()[[v]]
    lvls <- if (is.logical(col)) {
      c("FALSE", "TRUE")
    } else if (is.factor(col)) {
      .level_names(levels(col))
    } else if (is.character(col)) {
      sort(unique(col))
    }
  }
  if (!is.null(lvls)) {
    if (identical(as.integer(coding), 2L)) {
      return(list(
        kind = "factor",
        suffix = lvls,
        level = lvls,
        key = paste0(v, lvls),
        index = seq_along(lvls),
        n = length(lvls)
      ))
    }
    spec <- specs[[v]] %||% specs[[bare]]
    if (is.null(spec)) {
      col <- col %||% mf()[[bare]] %||% mf()[[v]]
      spec <- attr(col, "contrasts") %||%
        getOption("contrasts")[[if (is.ordered(col)) 2L else 1L]]
    }
    m <- .spicy_contrast_matrix(spec, lvls)
    if (!is.matrix(m) || nrow(m) != length(lvls) || ncol(m) == 0L) {
      return(NULL)
    }
    cd <- .spicy_factor_codings(
      stats::setNames(list(lvls), v),
      stats::setNames(list(m), v),
      character(0)
    )[[v]]
    return(list(
      kind = "factor",
      suffix = cd$suffix,
      level = cd$level,
      key = paste0(v, cd$suffix),
      index = cd$pos,
      n = max(length(cd$suffix), cd$pos),
      coded = TRUE
    ))
  }
  if (is.matrix(col) && ncol(col) >= 2L) {
    suffix <- colnames(col) %||% as.character(seq_len(ncol(col)))
    return(list(
      kind = "matrix",
      suffix = suffix,
      level = suffix,
      key = paste0(v, suffix),
      index = seq_along(suffix),
      n = length(suffix)
    ))
  }
  list(
    kind = "numeric",
    suffix = "",
    level = NA_character_,
    key = v,
    index = 1L,
    n = 1L
  )
}

# The interaction rows of the aligned coefficients (`cl`, every model):
# the parts of each row an interaction coefficient names (by its term, by
# the term of its header, as a multinomial row is headed by its
# coefficient, or, in the block of a component, by the coefficient of
# that component), and the blocks. A term whose rows, over every model,
# are two or more is a block: its rows take the term label as their
# `factor_term`, their coefficient name as their `factor_level` and their
# rank as their `factor_level_pos`, which group them under a header as a
# factor's levels are grouped, and move them as one unit under `order`.
# A row already in a block (a multinomial category, a component) stays
# in it.
.reg_interaction_blocks <- function(cl, frames, model_ids) {
  parts <- list()
  owner <- rep(NA_character_, nrow(cl))
  pos <- rep(NA_integer_, nrow(cl))
  with_factor <- rep(FALSE, nrow(cl))
  plain <- is.na(cl$factor_term)
  given <- cl$term
  for (i in seq_along(frames)) {
    fit <- attr(frames[[i]], "fit")
    in_m <- cl$model_id == model_ids[[i]]
    p <- tryCatch(.reg_interaction_parts(fit), error = function(e) list())
    for (r in which(in_m & plain & cl$term %in% names(p))) {
      q <- p[[cl$term[[r]]]]
      owner[[r]] <- q$term
      pos[[r]] <- q$pos
      with_factor[[r]] <- .reg_interaction_has_factor(q)
      key <- .reg_interaction_key(q)
      cl$term[[r]] <- key
      parts[[key]] <- parts[[key]] %||% q
    }
    named <- intersect(c(given[in_m & !plain], cl$factor_term[in_m]), names(p))
    named <- setdiff(named, names(parts))
    parts[named] <- p[named]
    # The rows of a component or a linear predictor: "loglink(sd)::x:gb".
    comps <- tryCatch(
      .reg_interaction_component_parts(fit),
      error = function(e) list()
    )
    under <- startsWith(cl$term, .reg_block_prefix(cl$factor_term))
    for (r in which(in_m & under & !cl$term %in% names(parts))) {
      blk <- cl$factor_term[[r]]
      k <- vapply(.reg_interaction_component_blocks(), `%in%`, NA, x = blk)
      from <- if (any(k)) comps[[names(which(k))]] else p
      q <- from[[substring(cl$term[[r]], nchar(.reg_block_prefix(blk)) + 1L)]]
      if (!is.null(q)) {
        key <- paste0(.reg_block_prefix(blk), .reg_interaction_key(q))
        if (key != cl$term[[r]]) {
          cl$term[[r]] <- key
          cl$factor_level[[r]] <- .reg_interaction_key(q)
        }
        parts[[key]] <- parts[[key]] %||% c(q, list(block = blk))
      }
    }
  }
  # A row that its own fit does not decompose (a selection model) follows
  # the model that does: it would else stand twice, in the block and out.
  for (r in which(plain & is.na(owner) & cl$term %in% names(parts))) {
    q <- parts[[cl$term[[r]]]]
    owner[[r]] <- q$term
    pos[[r]] <- q$pos
    with_factor[[r]] <- .reg_interaction_has_factor(q)
  }
  # brms rewrites the names of its coefficients ("doselowdose:x"): their
  # rows take the name another class gives the same column of the term.
  brms <- vapply(frames, function(f) inherits(attr(f, "fit"), "brmsfit"), NA)
  brms <- !is.na(owner) & cl$model_id %in% model_ids[brms]
  others <- !is.na(owner) & !brms
  named <- cl$term[others][match(
    paste(owner, cl$term)[brms],
    paste(owner, .brms_coef_names(cl$term))[others]
  )]
  new <- !is.na(named) & named != cl$term[brms]
  cl$term[brms][new] <- named[new]
  new <- cl$term != given
  keys <- unique(data.frame(
    model_id = cl$model_id[new],
    key = cl$term[new],
    name = given[new],
    of_coef = rep(FALSE, sum(new))
  ))
  blocks <- .reg_interaction_heads(owner, cl$term, with_factor)
  blk <- owner %in% blocks
  cl$factor_term[blk] <- owner[blk]
  cl$factor_level[blk] <- cl$term[blk]
  cl$factor_level_pos[blk] <- pos[blk]
  list(
    coefs = cl,
    blocks = blocks %||% character(0),
    parts = parts,
    keys = keys
  )
}

# The name of an interaction coefficient on the levels its factors measure,
# as `.reg_key_rows()` keys those of the main effects: "g0:age" for the
# "g1:age" of `contr.treatment(3, base = 2)`, "gg1:age" for that of
# `contr.helmert()` when "1" is a level of `g`, its own name otherwise.
.reg_interaction_key <- function(q) {
  paste(vapply(q$parts, .reg_part_name, "", whole = TRUE), collapse = ":")
}

# The name of one part of it. `whole`: a contrast named by its whole
# coefficient, "g1", is told from the level "1" by its block, "gg1".
.reg_part_name <- function(p, whole = FALSE) {
  on_level <- p$kind == "factor" &&
    p$key == paste0(p$var, p$suffix) &&
    (whole || p$level != p$key)
  if (on_level) paste0(p$var, p$level) else p$key
}

# The labels of the interaction rows and headers, to add to the labels
# the renderer looks every row up in (`labels`, the user's and the
# variables' own, which win). A part is named as the table names it
# elsewhere: a variable (a numeric one in a row, any in a header) by its
# label, else its name; a factor level as on its own level row, by the
# label `labels` gives the main-effect coefficient ("ammanual"), else the
# level in the grouped layout and that coefficient name in the flat one;
# a column of a matrix term ("poly(hp, 2)1") by its name. In the block of
# a component, whose rows name their variables, a part is named as that
# block names it: "x", "g: b". The parts are joined by
# `label_interaction_sep`. A named character vector: row term or header
# term -> label.
.reg_interaction_labels <- function(aligned, labels, grouped = TRUE) {
  parts <- aligned$interaction_parts
  if (length(parts) == 0L) {
    return(character(0))
  }
  sep <- spicy_str("label_interaction_sep")
  own <- function(k, other) {
    k <- intersect(k, names(labels))
    if (length(k) > 0L) labels[[k[[1L]]]] else other
  }
  # A level under the name of its coefficient, "g1", or its own, "ga", when no
  # coefficient bears it.
  coefs <- unlist(lapply(parts, function(p) lapply(p$parts, `[[`, "key")))
  keys_of <- function(q) c(q$key, setdiff(.reg_part_name(q), coefs))
  part_text <- function(q, header, block) {
    if (!is.null(block)) {
      if (
        q$kind == "factor" &&
          !identical(q$level, q$key) &&
          (grouped || q$var %in% names(labels))
      ) {
        return(paste0(
          own(q$var, .reg_untick(q$var)),
          .reg_level_sep(),
          own(keys_of(q), q$level)
        ))
      }
      return(own(keys_of(q), .reg_untick(.reg_part_name(q))))
    }
    if (header || q$kind == "numeric") {
      return(own(q$var, .reg_untick(q$var)))
    }
    by_level <- q$kind == "factor" && isTRUE(grouped)
    own(keys_of(q), .reg_untick(if (by_level) q$level else .reg_part_name(q)))
  }
  compose <- function(p, header) {
    txt <- vapply(
      p$parts,
      part_text,
      character(1),
      header = header,
      block = p$block
    )
    flat <- !grouped && !is.null(p$block)
    paste0(if (flat) .reg_flat_prefix(p$block), paste(txt, collapse = sep))
  }
  out <- vapply(parts, compose, character(1), header = FALSE)
  terms <- vapply(parts, `[[`, character(1), "term")
  blocks <- intersect(aligned$interaction_blocks, terms)
  heads <- vapply(
    blocks,
    function(t) compose(parts[[match(t, terms)]], header = TRUE),
    character(1)
  )
  # Flat, a row given per outcome category ("b: age:smkYes") composes the
  # name it has behind its category.
  if (!grouped) {
    cf <- unique(aligned$coefs_aligned[c("term", "outcome_level")])
    bare <- .reg_bare_outcome_rows(cf, "term")$term
    i <- which(bare != cf$term & bare %in% names(out))
    pre <- vapply(cf$outcome_level[i], .reg_equation_prefix, "")
    out[cf$term[i]] <- paste0(pre, out[bare[i]])
  }
  c(out, heads)
}

# The aligned coefficients as the models give them: the rows of each
# interaction block back to plain rows (no `factor_term`, no level), for
# the machine outputs and the note.
.reg_interaction_unblock <- function(aligned) {
  ca <- aligned$coefs_aligned
  blk <- !is.na(ca$factor_term) &
    ca$factor_term %in% aligned$interaction_blocks
  if (any(blk)) {
    ca$factor_term[blk] <- NA_character_
    ca$factor_level[blk] <- NA_character_
    ca$factor_level_pos[blk] <- NA_integer_
    aligned$coefs_aligned <- ca
  }
  aligned
}

# The variables the interaction terms of `fit` cross, as the term labels
# write them: the keys `labels` names them by, a variable that enters the
# model only through an interaction (`y ~ a:b`, `a / b`) included.
.reg_interaction_vars <- function(fit) {
  tt <- tryCatch(.spicy_get_terms(fit), error = function(e) NULL)
  fac <- attr(tt, "factors")
  ord <- attr(tt, "order")
  if (!is.matrix(fac) || !any(ord >= 2L)) {
    return(character(0))
  }
  rownames(fac)[rowSums(fac[, ord >= 2L, drop = FALSE]) > 0L]
}

# Whether a factor (or a logical or character variable) enters the
# interaction coefficient `q` (an entry of .reg_interaction_parts()).
.reg_interaction_has_factor <- function(q) {
  any(vapply(q$parts, function(x) identical(x$kind, "factor"), logical(1)))
}

# The interaction terms that head a block, from the term each row belongs
# to (`owner`, NA for a row of no interaction), the row's coefficient
# name (`term`) and whether a factor enters it (`with_factor`). A term
# heads a block when a factor enters it, as a factor heads its levels,
# even with one row; a term of numeric variables heads one only when it
# names two rows or more (a matrix term: "poly(hp, 2)1:wt").
.reg_interaction_heads <- function(owner, term, with_factor) {
  has <- !is.na(owner)
  if (!any(has)) {
    return(character(0))
  }
  n_rows <- tapply(term[has], owner[has], function(x) length(unique(x)))
  fac <- tapply(with_factor[has], owner[has], any)
  names(n_rows)[n_rows > 1L | fac[names(n_rows)]]
}

# The interaction terms that head a block, over every model, read off the
# fits as `.reg_interaction_blocks()` reads them.
.reg_interaction_block_terms <- function(models) {
  # unname(): the names of a named list of models would prefix the
  # coefficient names ("A.hp:wt"), and one row shared by two models would
  # count twice.
  ps <- unlist(
    unname(lapply(models, function(fit) {
      tryCatch(.reg_interaction_parts(fit), error = function(e) list())
    })),
    recursive = FALSE
  )
  if (length(ps) == 0L) {
    return(character(0))
  }
  .reg_interaction_heads(
    vapply(ps, `[[`, character(1), "term"),
    names(ps),
    vapply(ps, .reg_interaction_has_factor, logical(1))
  )
}
