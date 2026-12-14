#' @include dm-output.R crossfilter-helpers.R crossfilter-backends.R
NULL

# The input as main's server read it: a data frame becomes a one-table dm
# named `.tbl`, and the tables sorted parents first.
crossfilter_dm_info <- function(data) {
  dm_obj <- if (is.data.frame(data)) dm::dm(.tbl = data) else data
  table_names <- names(dm::dm_get_tables(dm_obj))
  tables <- stats::setNames(
    lapply(table_names, function(tbl) dm_obj[[tbl]]),
    table_names
  )
  pks <- dm::dm_get_all_pks(dm_obj)
  fks <- dm::dm_get_all_fks(dm_obj)
  n_fks <- vapply(table_names, function(tbl) sum(fks$child_table == tbl),
                  integer(1))
  list(
    dm = dm_obj,
    table_names = table_names[order(n_fks)],
    tables = tables,
    pks = pks,
    fks = fks
  )
}

# Main's column_info_per_table(): which columns are categorical, range and
# date dimensions, which are measures, and their labels.
crossfilter_column_info <- function(info) {
  result <- list()
  for (tbl_name in info$table_names) {
    df <- info$tables[[tbl_name]]
    if (!is.data.frame(df) || ncol(df) == 0) next
    is_numeric <- vapply(df, is.numeric, logical(1))
    is_date <- vapply(df, function(col) {
      inherits(col, c("Date", "POSIXct", "POSIXlt"))
    }, logical(1))
    is_low_cardinality <- vapply(seq_along(df), function(i) {
      col <- df[[i]]
      if (is.numeric(col)) {
        length(unique(col[is.finite(col)])) <= 10
      } else {
        length(unique(col)) <= 10
      }
    }, logical(1))
    names(is_low_cardinality) <- names(df)
    is_dimension <- (!is_numeric & !is_date) | (is_numeric & is_low_cardinality)
    is_range_dim <- is_numeric & !is_low_cardinality
    is_date_dim <- is_date
    fk_rows <- info$fks[info$fks$child_table == tbl_name, ]
    all_fk_cols <- if (nrow(fk_rows) > 0) {
      unique(unlist(fk_rows$child_fk_cols))
    } else {
      character()
    }
    for (ec in all_fk_cols) {
      if (ec %in% names(is_dimension)) {
        is_dimension[ec] <- FALSE
        is_range_dim[ec] <- FALSE
        is_date_dim[ec] <- FALSE
      }
    }
    col_labels <- vapply(names(df), function(cn) {
      lbl <- attr(df[[cn]], "label")
      if (is.null(lbl)) "" else as.character(lbl)[1L]
    }, character(1))
    result[[tbl_name]] <- list(
      dimensions = as.list(names(df)[is_dimension]),
      range_dimensions = as.list(names(df)[is_range_dim]),
      date_dimensions = as.list(names(df)[is_date_dim]),
      measures = as.list(names(df)[is_numeric & !is_low_cardinality]),
      labels = as.list(col_labels)
    )
  }
  result
}

#' Crossfilter payload
#'
#' What the crossfilter widget draws from, as main's server sent it in its
#' message `js-crossfilter-data`: the lookup tables, compressed, the column
#' catalog and the group settings. The filters themselves are not in it: the
#' widget reads them from the block's state. A package that builds a class
#' on the crossfilter, such as blockr.pharma's population filter, calls it
#' from its own request, with its `subject_unit`.
#'
#' @param data The block's input, a data frame or a dm
#' @param active_dims,measure,agg_func,featured,pinned,groups,subgroup,group_none
#'   The block's state, as in [new_crossfilter_block()]
#' @param subject_unit The word the header counts the subject table's keys
#'   in, or `NULL` to count rows
#' @return A string of class `json`, the payload as Shiny wrote it on main
#' @export
crossfilter_payload <- function(data, active_dims = list(), measure = NULL,
                                agg_func = NULL, featured = character(),
                                pinned = NULL, groups = list(),
                                subgroup = NULL, group_none = FALSE,
                                subject_unit = NULL) {

  info <- crossfilter_dm_info(data)
  col_info <- crossfilter_column_info(info)
  active <- crossfilter_active_dims(active_dims)
  cur_measure <- as.character(unlist(measure) %||% ".count")[1L]
  cur_agg_func <- as.character(unlist(agg_func) %||% "sum")[1L]
  groups <- crossfilter_clean_groups(groups)

  parent <- crossfilter_parent_table(info)
  feat <- crossfilter_featured_dims(as.character(unlist(featured)), col_info,
                                    parent)
  pinnable <- crossfilter_pinnable(feat, parent)
  pin <- intersect(as.character(unlist(pinned)), pinnable)
  pin_tbl <- NULL
  if (length(pin)) {
    for (f in feat) {
      if (identical(f$dim, pin[[1L]])) {
        pin_tbl <- f$table
        break
      }
    }
  }
  sub <- intersect(as.character(unlist(subgroup)), setdiff(pinnable, pin))
  pin_info <- list(
    featured = unname(feat),
    pinnable = as.list(pinnable),
    pinned = if (length(pin)) pin[[1L]] else NULL,
    pinned_table = pin_tbl,
    subgroup = if (length(pin) && length(sub)) sub[[1L]] else NULL,
    group_none = isTRUE(unlist(group_none))
  )

  column_levels <- function(column, tbl_name = NULL) {
    if (is.null(column)) return(list())
    for (tbl in unique(c(tbl_name, parent, info$table_names))) {
      df <- info$tables[[tbl]]
      if (is.data.frame(df) && column %in% names(df)) {
        return(crossfilter_levels_with_n(df, column))
      }
    }
    list()
  }

  lookup_info <- NULL
  if (any(lengths(active) > 0L)) {
    measure_col <- if (cur_measure != ".count") cur_measure else NULL
    lookup_info <- build_crossfilter_lookups(
      info$tables, active, info$pks, info$fks, measure_col
    )
    if (!is.null(lookup_info)) {
      covered <- names(lookup_info$dim_source)
      if (!all(unlist(active, use.names = FALSE) %in% covered)) {
        lookup_info <- NULL
      }
    }
    if (is.null(lookup_info)) {
      lookup_info <- build_lookups_flat(info$dm, active, measure_col)
    }
    if (is.null(lookup_info)) {
      lookup_info <- build_lookups_independent(info$tables, active,
                                               measure_col)
    }
  }

  payload <- list(
    column_info = col_info,
    all_columns = col_info,
    active_dims = lapply(active, as.list),
    measure = cur_measure,
    agg_func = cur_agg_func,
    featured = pin_info$featured,
    pinnable = pin_info$pinnable,
    group_none = pin_info$group_none,
    pinned = pin_info$pinned,
    pinned_levels = column_levels(pin_info$pinned, pin_info$pinned_table),
    subgroup = pin_info$subgroup,
    subgroup_levels = column_levels(pin_info$subgroup, pin_info$pinned_table),
    groups = crossfilter_groups_payload(groups),
    note = crossfilter_note(info$dm)
  )

  if (is.null(lookup_info)) {
    payload <- c(payload, list(lookups = structure(list(), names = character()),
                               dim_source = structure(list(), names = character()),
                               child_fk_cols = structure(list(), names = character())))
  } else {
    enc <- encode_crossfilter_payload(lookup_info$lookups)
    use_gzip <- isTRUE(getOption("blockr.dm.crossfilter_gzip", TRUE))
    payload <- c(payload, list(
      lookups = if (use_gzip) compress_crossfilter_lookups(enc$lookups) else enc$lookups,
      compression = if (use_gzip) "deflate",
      levels = enc$levels,
      dim_source = lookup_info$dim_source,
      parent_key = lookup_info$parent_key,
      parent_table = lookup_info$parent_table,
      child_fk_cols = lookup_info$child_fk_cols,
      parent_n = if (!is.null(subject_unit)) lookup_info$parent_n,
      subject_unit = subject_unit
    ))
  }

  # Written as Shiny wrote main's message, length-one vectors bare, so that
  # main's widget reads it unchanged. R sends a string of class `json` as it
  # is.
  structure(
    as.character(jsonlite::toJSON(
      payload, auto_unbox = TRUE, null = "null", na = "null",
      json_verbatim = TRUE, digits = I(16), use_signif = TRUE, force = TRUE,
      dataframe = "columns", rownames = FALSE
    )),
    class = "json"
  )
}

# active_dims as a named list of character vectors, whatever JSON made of it.
crossfilter_active_dims <- function(x) {
  if (!length(x) || is.null(names(x))) {
    return(list())
  }
  out <- lapply(x, function(v) as.character(unlist(v)))
  out[lengths(out) > 0L]
}

# The filter expression, from main's server, without the data: a filter on
# the table `.tbl` is on a data frame input, which main wraps as a dm of that
# one table, and goes through dplyr::filter(). Values stay strings, since
# their column's type is unknown here, which R compares correctly with
# numbers and dates in memory. A range is compared as numbers, as a Date
# compares with its day number.
crossfilter_expr <- function(filters = list(), range_filters = list()) {
  cat_filters <- if (length(filters) && !is.null(names(filters))) filters else list()
  rng_filters <- if (length(range_filters) && !is.null(names(range_filters))) {
    range_filters
  } else {
    list()
  }
  table_conditions <- list()
  for (tbl in unique(c(names(cat_filters), names(rng_filters)))) {
    conditions <- list()
    for (dim in names(cat_filters[[tbl]])) {
      cond <- crossfilter_cat_condition(dim, cat_filters[[tbl]][[dim]])
      if (!is.null(cond)) conditions <- c(conditions, list(cond))
    }
    for (dim in names(rng_filters[[tbl]])) {
      rng <- as.numeric(unlist(rng_filters[[tbl]][[dim]]))
      if (length(rng) == 2L && !anyNA(rng)) {
        conditions <- c(conditions, list(call(
          "&", call(">=", as.name(dim), rng[[1L]]),
          call("<=", as.name(dim), rng[[2L]])
        )))
      }
    }
    if (length(conditions)) {
      table_conditions[[tbl]] <- Reduce(function(a, b) call("&", a, b),
                                        conditions)
    }
  }
  if (!length(table_conditions)) {
    return(blockr.core::bbquote(.(data)))
  }
  if (identical(names(table_conditions), ".tbl")) {
    cl <- as.call(list(quote(dplyr::filter), quote(.(data)),
                       table_conditions[[".tbl"]]))
    return(blockr.core::bbquote(.(cl), list(cl = cl)))
  }
  cl <- call("dm_filter", quote(.(data)))
  for (tbl in names(table_conditions)) {
    cl[[tbl]] <- table_conditions[[tbl]]
  }
  cl[[1L]] <- quote(dm::dm_filter)
  blockr.core::bbquote(.(cl), list(cl = cl))
}

#' @rdname new_crossfilter_block
#' @format NULL
#' @export
crossfilter_block <- blockr.core::new_block_class(
  "crossfilter_block",
  inputs = function(data) {
    if (!is.data.frame(data) && !inherits(data, "dm")) {
      blockr.core::blockr_abort(
        "The crossfilter takes a data frame or a dm, not an object of class ",
        "{class(data)[1L]}.",
        class = "crossfilter_inputs_invalid"
      )
    }
  },
  expr = function(active_dims = list(), filters = list(),
                  range_filters = list(), measure = ".count",
                  agg_func = "sum", featured = character(), pinned = NULL,
                  groups = list(), subgroup = NULL, group_none = FALSE) {
    crossfilter_expr(filters, range_filters)
  },
  ui = blockr.core::js_module("js/crossfilter-block.js"),
  requests = list(
    payload = function(data, active_dims = list(), measure = ".count",
                       agg_func = "sum", featured = character(),
                       pinned = NULL, groups = list(), subgroup = NULL,
                       group_none = FALSE) {
      crossfilter_payload(data, active_dims, measure, agg_func, featured,
                          pinned, groups, subgroup, group_none)
    }
  ),
  output = dm_output
)

#' Crossfilter block
#'
#' Filters a data frame or a dm in the browser, with crossfilter2: R builds
#' lookup tables once, and the widget filters and counts them as the user
#' clicks. The block's expression filters the input the same way, through
#' [dm::dm_filter()] on a dm.
#'
#' @param active_dims Named list of per-table active filter columns.
#' @param filters Named list of per-table categorical filters.
#' @param range_filters Named list of per-table range filters.
#' @param measure Measure column as `"table.column"`, or `".count"`.
#' @param agg_func `"sum"` or `"mean"`.
#' @param featured Columns shown up front, as pills.
#' @param pinned The column the board is grouped by, or `NULL`.
#' @param groups Group definitions of the pinned column and the subgroup.
#' @param subgroup A second grouping column, or `NULL`.
#' @param group_none Whether the group select offers "(none)".
#'
#' @block crossfilter block
#' @blockDescr Filter linked tables in the browser
#' @blockCategory transform
#' @blockIcon funnel
#' @blockKeywords crossfilter, filter, dm, dashboard
#' @export
new_crossfilter_block <- blockr.core::block_constructor(crossfilter_block)
