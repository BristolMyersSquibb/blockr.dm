#' @include dm-output.R value-filter-helpers.R
NULL

# The state as the expression reads it: main's column-object shape, old
# shapes migrated, and each entry with its values as strings.
value_filter_state <- function(state) {
  state <- migrate_value_filter_state(state)
  state$columns <- lapply(state$columns, function(e) {
    e$values <- as.character(unlist(e$values))
    e
  })
  state
}

# What make_filter_expr_from_shape() reads off the data, rebuilt from the
# state alone: a block class's `expr` never sees its input. The input is a dm
# where an entry names a table. Each column gets an empty vector of the type
# that the widget wrote into the entry, which drives the value cast.
state_shape <- function(columns) {
  template <- function(entries) {
    cols <- lapply(entries, function(e) {
      switch(e$type %||% "",
        logical = logical(),
        integer = integer(),
        numeric = numeric(),
        character()
      )
    })
    names(cols) <- vapply(entries, function(e) e$name %||% "", "")
    cols <- cols[nzchar(names(cols)) & !duplicated(names(cols))]
    as.data.frame(cols, check.names = FALSE, stringsAsFactors = FALSE)
  }
  tables <- vapply(columns, function(e) e$table %||% "", "")
  if (any(nzchar(tables))) {
    keep <- nzchar(tables)
    list(is_dm = TRUE, tables = lapply(split(columns[keep], tables[keep]), template))
  } else {
    list(is_dm = FALSE, df = template(columns))
  }
}

value_filter_expr <- function(state) {
  state <- value_filter_state(state)
  if (!length(state$columns)) {
    return(blockr.core::bbquote(.(data)))
  }
  shape <- state_shape(state$columns)
  blockr.core::bbquote(.(cl), list(
    cl = make_filter_expr_from_shape(state$columns, shape, state$operator)
  ))
}

value_filter_inputs <- function(data) {
  if (!is.data.frame(data) && !inherits(data, "dm")) {
    blockr.core::blockr_abort(
      "The value filter takes a data frame or a dm, not an object of class ",
      "{class(data)[1L]}.",
      class = "value_filter_inputs_invalid"
    )
  }
}

value_filter_requests <- list(
  columns = function(data) build_column_meta(data),
  values = function(data, state, key = "") {
    narrowed_column_values(data, key, value_filter_state(state))
  }
)

#' @rdname new_value_filter_block
#' @format NULL
#' @export
value_filter_block <- blockr.core::new_block_class(
  "value_filter_block",
  inputs = value_filter_inputs,
  expr = function(state = list(columns = list(), operator = "&")) {
    state <- value_filter_state(state)
    value_filter_expr(state)
  },
  ui = blockr.core::js_module("js/value-filter-block.js"),
  requests = value_filter_requests,
  output = dm_output
)

#' Value filter block
#'
#' Filters a data frame or a dm by the values of chosen columns. On a dm the
#' filter goes through [dm::dm_filter()], so it cascades along the foreign
#' keys. The columns are picked behind the gear, each in single or multi
#' mode.
#'
#' @param state List with `columns`, a list of entries, and `operator`, `"&"`
#'   or `"|"`, which combines the columns' conditions on a data frame. An
#'   entry has `name`, `table` (on a dm), `mode` (`"single"` or `"multi"`),
#'   `values`, and `type` (`"logical"`, `"integer"`, `"numeric"` or `""`),
#'   which the widget sets from the column. The tokens `"<NA>"` and
#'   `"<empty>"` pick missing and empty values. Main's older shape
#'   (`columns`, `modes`, `values`) is migrated.
#'
#' @block value filter block
#' @blockDescr Filter rows by the values of chosen columns
#' @blockCategory transform
#' @blockIcon funnel
#' @blockKeywords filter, values, dm, select
#' @export
new_value_filter_block <- blockr.core::block_constructor(value_filter_block)

#' @rdname new_drill_filter_block
#' @format NULL
#' @export
drill_filter_block <- blockr.core::new_block_class(
  "drill_filter_block",
  inputs = value_filter_inputs,
  expr = function(state = list(columns = list(), operator = "&")) {
    state <- value_filter_state(state)
    untabled <- !nzchar(vapply(state$columns, function(e) e$table %||% "", ""))
    if (any(untabled)) {
      # A claim names a column and no table, and the table it belongs to
      # depends on the input, which `expr` does not see: resolved as the
      # block runs.
      return(blockr.core::bbquote(
        blockr.dm::drill_filter(.(data), .(cols), .(op)),
        list(cols = state$columns, op = state$operator)
      ))
    }
    value_filter_expr(state)
  },
  ui = blockr.core::js_module("js/drill-filter-block.js"),
  requests = c(
    value_filter_requests,
    list(
      unresolved = function(data, state) {
        resolve_claim_tables(value_filter_state(state),
                             filter_input_shape(data))$unresolved
      },
      # The claims with the tables they resolve to, which the widget shows.
      resolved = function(data, state) {
        resolve_claim_tables(value_filter_state(state),
                             filter_input_shape(data))$state$columns
      }
    )
  ),
  output = dm_output
)

#' Drill filter block
#'
#' The destination of drill claims: a value filter that a sender finds by its
#' class, and that places a claimed column in a table of its own dm. Of the
#' tables that carry the column it takes the one where the column is the
#' primary key, else the first.
#'
#' @inheritParams new_value_filter_block
#'
#' @block drill filter block
#' @blockDescr Filter by what a drill in another block claims
#' @blockCategory transform
#' @blockIcon funnel
#' @blockKeywords drill, filter, claim, dm
#' @export
new_drill_filter_block <- blockr.core::block_constructor(drill_filter_block)

#' Apply drill claims
#'
#' What a drill filter's block expression calls while a claim names no table:
#' places each claimed column in a table of the dm, as
#' [new_drill_filter_block()] describes, and filters.
#'
#' @param data A data frame or a dm
#' @param columns The filter entries, as in [new_value_filter_block()]
#' @param operator `"&"` or `"|"`
#' @return The filtered input
#' @export
drill_filter <- function(data, columns, operator = "&") {
  shape <- filter_input_shape(data)
  state <- resolve_claim_tables(list(columns = columns, operator = operator),
                                shape)$state
  expr <- make_filter_expr_from_shape(state$columns, shape, operator)
  eval(expr, list(. = function(x) data), environment())
}
