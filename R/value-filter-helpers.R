# Value filter helpers, from blockr.dm main (R/value-filter-block.R and
# R/drill-filter-block.R), unchanged unless noted.

VALUE_FILTER_NA <- "<NA>"        # nolint: object_name_linter.
VALUE_FILTER_EMPTY <- "<empty>"  # nolint: object_name_linter.

#' Migrate a pre-column-object filter state into the new column-object shape.
#'
#' Old shape:
#'   `list(columns = c("A", "B"), modes = list(A = "single", B = "multi"),
#'         values = list(A = "x", B = c("y","z")))`
#' New shape:
#'   `list(columns = list(list(name="A", mode="single", values="x"),
#'                        list(name="B", mode="multi",  values=c("y","z"))))`
#'
#' Idempotent: passing a new-shape state returns it unchanged (with the
#' `operator` field normalized to "&" or "|", defaulting to "&").
#'
#' @param state Filter state (old or new shape).
#' @return Filter state in the new column-object shape.
#' @noRd
migrate_value_filter_state <- function(state) {
  if (is.null(state)) {
    return(list(columns = list(), operator = "&"))
  }
  op <- state$operator %||% "&"
  if (!identical(op, "|")) op <- "&"
  cols <- state$columns
  # Already new shape: `columns` is a list of column-object entries.
  if (is.list(cols) && length(cols) > 0L &&
      is.list(cols[[1L]]) && !is.null(cols[[1L]]$name)) {
    return(list(columns = cols, operator = op))
  }
  if (is.list(cols) && length(cols) == 0L && is.null(state$modes) &&
      is.null(state$values)) {
    return(list(columns = list(), operator = op))
  }
  cols_vec <- as.character(cols %||% character())
  modes <- state$modes %||% list()
  values <- state$values %||% list()
  entries <- lapply(cols_vec, function(cn) {
    list(
      name   = cn,
      mode   = modes[[cn]] %||% "single",
      values = as.character(values[[cn]] %||% character())
    )
  })
  list(columns = entries, operator = op)
}

#' Build cheap column metadata (names/labels/table) for the JS side.
#'
#' Returns a list with `columns` (metadata entries) plus `is_dm` so the JS
#' side can render the dm variant. Per-column unique values are deliberately
#' NOT computed here — they load lazily on dropdown-open via [column_values()].
#' For a `dm` input, column metadata entries include `table` and `column`
#' fields and the `value` key is `"table.column"`.
#'
#' @noRd
build_column_meta <- function(data) {
  if (inherits(data, "dm")) {
    build_column_meta_dm(data)
  } else if (is.data.frame(data) && ncol(data) > 0L) {
    build_column_meta_df(data)
  } else {
    NULL
  }
}

#' @noRd
build_column_meta_df <- function(df) {
  cols <- lapply(names(df), function(cn) {
    list(
      value = cn,
      label = column_label(df[[cn]]),
      type  = column_meta_type(df[[cn]])
    )
  })
  list(columns = cols, is_dm = FALSE)
}

#' @noRd
build_column_meta_dm <- function(dm_obj) {
  if (!requireNamespace("dm", quietly = TRUE)) {
    stop("Package 'dm' is required for dm input. ",
         "Install with install.packages('dm').")
  }
  tbls <- dm::dm_get_tables(dm_obj)
  cols <- list()
  for (tbl_nm in names(tbls)) {
    # A 0-row template carries column names and storage types via one cheap
    # LIMIT 0 query, so a remote (lazy) table is never collected just to
    # enumerate its columns.
    src <- tbls[[tbl_nm]]
    head0 <- table_head0(src)
    if (ncol(head0) == 0L) next
    for (cn in names(head0)) {
      # The LABEL must come off the ORIGINAL column, not the template:
      # `[.data.frame` row-subsetting drops a column's attributes, so reading
      # it off the 0-row template silently yields "" and the field renders
      # with no label at all. Taking `src[[cn]]` is free -- it references the
      # column, it does not copy it. A lazy table has no R attributes to lose,
      # so the template stands in there.
      lbl_src <- if (is.data.frame(src) && cn %in% names(src)) src[[cn]] else head0[[cn]]
      cols[[length(cols) + 1L]] <- list(
        value  = paste0(tbl_nm, ".", cn),
        label  = column_label(lbl_src),
        type   = column_meta_type(head0[[cn]]),
        table  = tbl_nm,
        column = cn
      )
    }
  }
  list(columns = cols, is_dm = TRUE)
}

#' A 0-row, in-memory template of a (possibly lazy) table.
#'
#' For a remote `tbl_lazy` this issues a single `LIMIT 0` query and collects
#' the result, so column names/types/labels are obtained without pulling row
#' data. In-memory tables are sliced to 0 rows directly.
#' @noRd
table_head0 <- function(tbl) {
  if (inherits(tbl, "tbl_lazy")) {
    return(as.data.frame(dplyr::collect(utils::head(tbl, 0L))))
  }
  as.data.frame(tbl)[0L, , drop = FALSE]
}

#' One column's label attribute as a length-1 character ("" if none).
#' @noRd
column_label <- function(col) {
  lbl <- attr(col, "label", exact = TRUE)
  if (is.null(lbl)) "" else as.character(lbl)[1L]
}

#' Coarse column type for the JS side: "logical" columns render as a
#' click-to-cycle value pill instead of a dropdown; everything else is "".
#' @noRd
column_meta_type <- function(col) {
  # js-state: also "integer" and "numeric", which the widget writes into the
  # entry's `type`, so that the expression casts values without the data.
  if (is.logical(col)) {
    "logical"
  } else if (is.integer(col) && !is.factor(col)) {
    "integer"
  } else if (is.numeric(col)) {
    "numeric"
  } else {
    ""
  }
}

#' Value options for one column, each with its row count under the other
#' columns' selections.
#'
#' This is what a dropdown shows when it opens. The options are the same as
#' [column_values()] gives, in the same order, every value of the whole input;
#' each carries a `count`: the rows that have that value once the OTHER active
#' columns' selections are applied. A value with no such rows reads 0 and the
#' widget greys it and sinks it to the end. The column's own selection never
#' narrows its own list.
#'
#' The conditions come from [column_condition_expr()], the builder the block's
#' expression uses, so the `<NA>` / `<empty>` tokens and the logical include
#' checkbox narrow exactly as they filter. With the OR operator on a data
#' frame nothing narrows. On a `dm` only selections on the same table narrow;
#' the cross-table cascade of `dm::dm_filter()` is not run per open. A lazy
#' table gets the conditions and the count pushed down as one query.
#'
#' @param data The block's input, a data frame or a `dm`.
#' @param key The qualified column key (see [column_values()]).
#' @param state The filter state whose other entries narrow the list.
#' @return A list of options `list(value, label?, count)`, or `NULL` if the key
#'   does not resolve.
#' @noRd
narrowed_column_values <- function(data, key, state = NULL) {
  loc <- locate_value_column(data, key)
  if (is.null(loc)) return(NULL)
  cond <- tryCatch(
    narrowing_condition(state, loc),
    error = function(e) NULL
  )
  counted <- tryCatch(
    count_column_values(loc$tbl, loc$name, cond),
    # A condition the backend cannot run must not cost the user the list:
    # fall back to the unnarrowed counts.
    error = function(e) count_column_values(loc$tbl, loc$name, NULL)
  )
  opts <- unique_value_options(counted$src)
  lapply(opts, function(o) {
    v <- if (is.list(o)) o$value else o
    n <- if (identical(v, VALUE_FILTER_NA)) {
      counted$n_na
    } else if (identical(v, VALUE_FILTER_EMPTY)) {
      counted$n_empty
    } else {
      unname(counted$real[v])
    }
    if (length(n) != 1L || is.na(n)) n <- 0
    out <- if (is.list(o)) o else list(value = o)
    out$count <- as.integer(n)
    out
  })
}

#' Resolve a qualified key to its table and column.
#' @return `list(tbl, table, name)` (`table` is `NULL` for a data frame), or
#'   `NULL`.
#' @noRd
locate_value_column <- function(data, key) {
  if (is.null(key) || !is.character(key) || length(key) != 1L ||
      !nzchar(key)) {
    return(NULL)
  }
  if (inherits(data, "dm")) {
    if (!requireNamespace("dm", quietly = TRUE)) return(NULL)
    parts <- strsplit(key, ".", fixed = TRUE)[[1L]]
    if (length(parts) < 2L) return(NULL)
    tbl_nm <- parts[[1L]]
    cn <- paste(parts[-1L], collapse = ".")
    tbls <- dm::dm_get_tables(data)
    if (!tbl_nm %in% names(tbls)) return(NULL)
    tbl <- tbls[[tbl_nm]]
  } else if (is.data.frame(data)) {
    tbl_nm <- NULL
    cn <- key
    tbl <- data
  } else {
    return(NULL)
  }
  if (!cn %in% colnames(tbl)) return(NULL)
  list(tbl = tbl, table = tbl_nm, name = cn)
}

#' The other active columns' conditions for one column's list, AND-ed.
#'
#' `NULL` when nothing narrows: no other selection, or OR on a data frame.
#' @noRd
narrowing_condition <- function(state, loc) {
  is_dm <- !is.null(loc$table)
  if (!is_dm && identical(state$operator, "|")) return(NULL)
  tmpl <- table_head0(loc$tbl)
  conds <- list()
  for (entry in state$columns %||% list()) {
    nm <- entry$name %||% ""
    if (is_dm && !identical(entry$table %||% "", loc$table)) next
    if (identical(nm, loc$name)) next
    if (!nm %in% names(tmpl)) next
    cond <- column_condition_expr(entry, tmpl)
    if (!is.null(cond)) conds[[length(conds) + 1L]] <- cond
  }
  if (length(conds) == 0L) return(NULL)
  combine_conds(conds, "&")
}

#' One column's distinct values and, under `cond`, their row counts.
#'
#' Returns `src` (a vector holding every distinct value of the whole column,
#' for [unique_value_options()]), `real` (row counts under `cond`, named by
#' `as.character()` of the value), `n_na` and `n_empty`. A lazy table runs a
#' `count()` per call, with `cond` as a `filter()` before it, so neither query
#' collects more than one row per value.
#' @noRd
count_column_values <- function(tbl, cn, cond = NULL) {
  sym <- as.name(cn)
  if (inherits(tbl, "tbl_lazy")) {
    lazy_count <- function(x) {
      as.data.frame(dplyr::collect(dplyr::count(x, !!sym, name = "n")))
    }
    full <- lazy_count(tbl)
    hit <- if (is.null(cond)) full else lazy_count(dplyr::filter(tbl, !!cond))
    return(c(
      list(src = full[[cn]]),
      tally_counts(hit[[cn]], as.numeric(hit$n))
    ))
  }
  df <- as.data.frame(tbl)
  src <- df[[cn]]
  hit <- if (is.null(cond)) {
    src
  } else {
    # Only the columns the condition reads, so filter() copies no more.
    used <- unique(c(cn, intersect(all.vars(cond), names(df))))
    dplyr::filter(df[, used, drop = FALSE], !!cond)[[cn]]
  }
  c(list(src = src), tally_counts(hit, rep(1, length(hit))))
}

#' Sum row counts by value, splitting off missing and empty strings.
#' @noRd
tally_counts <- function(values, n) {
  is_text <- is.character(values) || is.factor(values)
  miss <- is.na(values)
  key <- as.character(values)
  empty <- !miss & is_text & key == ""
  keep <- !miss & !empty
  real <- if (any(keep)) {
    vapply(split(n[keep], key[keep]), sum, numeric(1))
  } else {
    stats::setNames(numeric(), character())
  }
  list(real = real, n_na = sum(n[miss]), n_empty = sum(n[empty]))
}

#' Distinct, stably-ordered value options for one column.
#'
#' Honors haven-style `labels` attributes by emitting `{value, label}` pairs.
#' Otherwise returns a plain list of stringified unique values. When the column
#' contains missings (or, for text columns, empty strings) the corresponding
#' `<NA>` / `<empty>` token is appended after the real values so they can be
#' selected; see the design note at the top of this file.
#' @noRd
unique_value_options <- function(col) {
  labs <- attr(col, "labels", exact = TRUE)
  is_text <- is.character(col) || is.factor(col)
  has_na <- anyNA(col)
  uv <- unique(col)
  uv <- uv[!is.na(uv)]
  # "" is represented via the <empty> token, not as a blank-looking option.
  has_empty <- is_text && any(as.character(uv) == "")
  if (is_text) uv <- uv[as.character(uv) != ""]
  if (length(uv) > 0L) {
    if (is.factor(col)) {
      uv <- uv[order(match(as.character(uv), levels(col)))]
    } else if (is.numeric(uv) || is.logical(uv)) {
      uv <- sort(uv)
    } else {
      uv <- sort(as.character(uv))
    }
  }
  opts <- if (!is.null(labs) && is.vector(labs) && !is.null(names(labs))) {
    lab_names <- names(labs)
    lapply(uv, function(v) {
      idx <- match(v, labs)
      list(
        value = as.character(v),
        label = if (is.na(idx)) "" else as.character(lab_names[idx])
      )
    })
  } else {
    as.list(as.character(uv))
  }
  if (has_empty) opts <- c(opts, list(VALUE_FILTER_EMPTY))
  if (has_na) opts <- c(opts, list(VALUE_FILTER_NA))
  opts
}

#' Build the condition for a single column-object entry.
#'
#' Real values become `<col> %in% <values>` (coerced to the source column's
#' type when safe — numeric, logical, integer). The `<NA>` / `<empty>` tokens
#' become `is.na(col)` / `col == ""` and are OR'd in (see the design note at
#' the top of this file). Returns the bare `%in%` call when no tokens are
#' selected, so the common case is unchanged.
#'
#' Special case — single-mode LOGICAL columns (the switch UI): ON emits
#' `col %in% TRUE` (missings excluded, as always), OFF emits
#' `!(col %in% TRUE)` so missings count as FALSE. A flag that was never set
#' is not "treatment-emergent", so the OFF side must keep NA rows; users who
#' need NA as its own category flip the column to Multi (the `<NA>` token)
#' or use the dplyr filter block.
#' @noRd
column_condition_expr <- function(entry, src_df) {
  v <- entry$values
  if (is.null(v) || length(v) == 0L) return(NULL)
  v <- as.character(v)
  col <- entry$name
  if (is.null(col) || !nzchar(col)) return(NULL)

  has_na <- VALUE_FILTER_NA %in% v
  has_empty <- VALUE_FILTER_EMPTY %in% v
  real <- v[!v %in% c(VALUE_FILTER_NA, VALUE_FILTER_EMPTY)]

  sym <- as.name(col)

  mode <- entry$mode %||% "single"

  if (identical(mode, "single") && length(real) == 1L &&
      !has_na && !has_empty &&
      is.data.frame(src_df) && col %in% names(src_df) &&
      is.logical(src_df[[col]]) && real %in% c("TRUE", "FALSE")) {
    return(
      if (identical(real, "TRUE")) {
        bquote(.(sym) %in% TRUE)
      } else {
        bquote(!(.(sym) %in% TRUE))
      }
    )
  }

  parts <- list()

  if (length(real) > 0L) {
    casted <- real
    if (is.data.frame(src_df) && col %in% names(src_df)) {
      src <- src_df[[col]]
      if (is.integer(src)) {
        intv <- suppressWarnings(as.integer(real))
        if (!any(is.na(intv))) casted <- intv
      } else if (is.numeric(src)) {
        num <- suppressWarnings(as.numeric(real))
        if (!any(is.na(num))) casted <- num
      } else if (is.logical(src)) {
        bool <- as.logical(real)
        if (!any(is.na(bool))) casted <- bool
      }
    }
    parts <- c(parts, list(bquote(.(sym) %in% .(casted))))
  }
  if (has_na) parts <- c(parts, list(bquote(is.na(.(sym)))))
  if (has_empty) parts <- c(parts, list(bquote(.(sym) == "")))

  if (length(parts) == 0L) return(NULL)
  # Build the OR tree explicitly; a single part stays the bare expression so
  # the no-token path is byte-identical to before.
  Reduce(function(a, b) bquote(.(a) | .(b)), parts)
}

#' Combine N condition expressions with `&` or `|`.
#' @noRd
combine_conds <- function(exprs, operator = "&") {
  if (!identical(operator, "|")) operator <- "&"
  combined <- exprs[[1L]]
  if (length(exprs) > 1L) {
    for (i in seq.int(2L, length(exprs))) {
      combined <- call(operator, combined, exprs[[i]])
    }
  }
  combined
}

#' Fill in the `table` of every claim entry that lacks one.
#'
#' Idempotent, and it must be: the observer calling it both reads and writes
#' `r_state`, and relies on a second pass being `identical()` to stop.
#'
#' @param state The filter state.
#' @param shape A `filter_input_shape()`: `tables` (0-row templates) and `pks`.
#' @return `list(state=, unresolved=)`, `unresolved` being the claimed column
#'   names no table carries.
#' @noRd
resolve_claim_tables <- function(state, shape) {

  cols <- state$columns %||% list()

  if (!length(cols) || !isTRUE(shape$is_dm)) {
    return(list(state = state, unresolved = character()))
  }

  tbls <- shape$tables %||% list()
  pks <- shape$pks %||% list()
  unresolved <- character()

  for (i in seq_along(cols)) {

    entry <- cols[[i]]
    tbl <- entry$table %||% ""

    # Already placed -- by the sender's `ctrl_table`, or by a previous pass.
    if (nzchar(tbl) && tbl %in% names(tbls)) {
      next
    }

    hit <- claim_table_for(entry$name, tbls, pks)

    if (is.null(hit)) {
      unresolved <- c(unresolved, as.character(entry$name))
      next
    }

    cols[[i]]$table <- hit
  }

  state$columns <- cols

  list(state = state, unresolved = unresolved)
}

#' Which table a claimed column belongs to.
#'
#' `NULL` when no table carries it. With several candidates the PRIMARY KEY
#' table wins: `dm::dm_filter()` cascades along foreign keys, so restricting the
#' parent restricts every child, whereas restricting one child leaves its
#' siblings untouched. A customer id claimed off an orders table should narrow the
#' whole data model, not just the orders.
#' @noRd
claim_table_for <- function(col, tbls, pks) {

  if (!is.character(col) || length(col) != 1L || is.na(col) || !nzchar(col)) {
    return(NULL)
  }

  hits <- names(tbls)[vapply(
    tbls, function(t) col %in% names(t), logical(1L)
  )]

  if (!length(hits)) {
    return(NULL)
  }

  if (length(hits) == 1L) {
    return(hits[[1L]])
  }

  pk_hit <- hits[vapply(
    hits, function(h) col %in% (pks[[h]] %||% character()), logical(1L)
  )]

  if (length(pk_hit)) {
    return(pk_hit[[1L]])
  }

  hits[[1L]]
}

#' Table -> primary key columns, as a plain named list.
#'
#' Metadata the dm already holds, so this costs no query. Wrapped because a dm
#' with no keys set at all is a normal input, not a failure.
#' @noRd
dm_pk_map <- function(dm_obj) {

  pks <- tryCatch(dm::dm_get_all_pks(dm_obj), error = function(e) NULL)

  if (is.null(pks) || !nrow(pks)) {
    return(list())
  }

  stats::setNames(
    lapply(pks$pk_col, as.character),
    as.character(pks$table)
  )
}

#' Everything the expression builder needs to know about the input.
#'
#' The builder reads exactly two things off the live data: the BRANCH (a `dm`
#' yields `dm::dm_filter()` calls, anything else `dplyr::filter()`) and, per
#' table, the column names and types that drive the per-column value cast in
#' `column_condition_expr()`. Both are captured here as a plain list of 0-row
#' column templates, so the block server can derive the decision once per data
#' change (in an observer) instead of re-reading `data()` from `expr` — see the
#' note on the observer in [new_value_filter_block()].
#'
#' Two equal-but-freshly-built inputs produce an `identical()` shape, which is
#' what lets the `reactiveVal` holding it treat a spurious re-derivation as a
#' no-op. A 0-row template also keeps a remote (lazy) dm table from being
#' collected just to read its column types, the same trick `table_head0()` is
#' already used for in `build_column_meta_dm()`.
#'
#' @noRd
filter_input_shape <- function(data) {
  if (inherits(data, "dm")) {
    if (!requireNamespace("dm", quietly = TRUE)) {
      stop("Package 'dm' is required for dm input. ",
           "Install with install.packages('dm').")
    }
    return(list(
      is_dm  = TRUE,
      tables = lapply(dm::dm_get_tables(data), table_head0),
      # For the drill target only, and cheap: the key table is metadata the dm
      # already holds, no query. It decides which table a claim goes to when
      # several carry the column (see `claim_table_for()`).
      pks    = dm_pk_map(data)
    ))
  }
  list(
    is_dm = FALSE,
    df    = if (is.data.frame(data)) data[0L, , drop = FALSE] else NULL
  )
}

#' `make_filter_block_expr()` against a pre-derived `filter_input_shape()`.
#'
#' This is the form the block server uses: the shape is computed once per data
#' change in an observer, so building the expression touches no live data.
#' @noRd
make_filter_expr_from_shape <- function(columns, shape, operator = "&") {
  if (is.null(shape)) shape <- list(is_dm = FALSE, df = NULL)
  if (length(columns) == 0L) {
    if (isTRUE(shape$is_dm)) {
      return(bquote(dm::dm_filter(.(d)), list(d = data_slot())))
    }
    return(bquote(dplyr::filter(.(d), TRUE), list(d = data_slot())))
  }
  if (isTRUE(shape$is_dm)) {
    make_dm_filter_expr(columns, shape$tables)
  } else {
    make_df_filter_expr(columns, shape$df, operator = operator)
  }
}

#' @noRd
make_df_filter_expr <- function(columns, df, operator = "&") {
  exprs <- list()
  for (entry in columns) {
    cond <- column_condition_expr(entry, df)
    if (!is.null(cond)) exprs[[length(exprs) + 1L]] <- cond
  }
  if (length(exprs) == 0L) {
    return(bquote(dplyr::filter(.(d), TRUE), list(d = data_slot())))
  }
  combined <- combine_conds(exprs, operator)
  as.call(list(quote(dplyr::filter), data_slot(), combined))
}

#' @param tbls_dm Named list of 0-row column templates, one per dm table (the
#'   `tables` element of a `filter_input_shape()`).
#' @noRd
make_dm_filter_expr <- function(columns, tbls_dm) {
  by_table <- list()
  for (entry in columns) {
    tbl <- entry$table %||% ""
    if (!nzchar(tbl) || !tbl %in% names(tbls_dm)) next
    src_tbl <- tbls_dm[[tbl]]
    cond <- column_condition_expr(entry, src_tbl)
    if (is.null(cond)) next
    by_table[[tbl]] <- c(by_table[[tbl]], list(cond))
  }
  if (length(by_table) == 0L) {
    return(bquote(dm::dm_filter(.(d)), list(d = data_slot())))
  }
  # Build nested dm::dm_filter() calls. Table name becomes a named argument
  # — this is how dm::dm_filter() targets a table via tidy-eval.
  result <- data_slot()
  for (tbl in names(by_table)) {
    cond <- combine_conds(by_table[[tbl]], "&")
    cl <- call("dm_filter", result)
    cl[[tbl]] <- cond
    cl[[1L]] <- quote(dm::dm_filter)
    result <- cl
  }
  result
}

# The data SLOT, as blockr.core's `.()` placeholder.
#
# These blocks are expr_type = "bquoted", where blockr.core substitutes
# `.()` placeholders and NOTHING else. A bare `data` symbol therefore
# resolves at RUNTIME (the block's eval env binds it) and looks perfectly
# fine in the app, while the EXPORTED code keeps the bare name: in a
# generated script or a report chunk it falls through to utils::data, the
# chunk "succeeds" holding a function, and every dependent dies with "no
# applicable method for 'filter' applied to an object of class \"function\"".
# Built by hand rather than through bbquote, which walks the expression and
# cannot be given one that defines a function.
data_slot <- function() {
  call(".", as.name("data"))
}
