#' @include dm-output.R dm-helpers.R
#' @rdname new_dm_flatten_block
#' @format NULL
#' @export
dm_flatten_block <- blockr.core::new_block_class(
  "dm_flatten_block",
  inputs = function(data) check_dm_input(data, "dm flatten block"),
  expr = function(start_table = "", include_tables = character(),
                  join_type = c("left", "inner", "full", "right"),
                  recursive = TRUE) {
    join_type <- match.arg(join_type)
    include_tables <- as.character(unlist(include_tables))
    recursive <- isTRUE(recursive)
    if (!is.character(start_table) || length(start_table) != 1L ||
          !nzchar(start_table)) {
      blockr.core::blockr_invalid("Choose the table to start from.")
    }
    args <- c(
      list(quote(dm::dm_flatten_to_tbl), quote(.(data)), as.name(start_table)),
      lapply(include_tables, as.name)
    )
    if (length(include_tables) || join_type != "left") {
      args$.join <- call("::", quote(dplyr), as.name(paste0(join_type, "_join")))
    }
    args$.recursive <- recursive
    blockr.core::bbquote(.(cl), list(cl = as.call(args)))
  },
  ui = blockr.core::js_module("js/dm-flatten-block.js"),
  requests = list(tables = function(data) dm_table_meta(data)),
  output = blockr.core::table_output
)

#' Flatten a dm into one table
#'
#' Joins the tables of a dm onto a start table along their foreign keys, as
#' [dm::dm_flatten_to_tbl()] does.
#'
#' @param start_table The table to start from.
#' @param include_tables Tables to join on. Empty joins every table reachable
#'   from the start table.
#' @param join_type The join: `"left"`, `"inner"`, `"full"` or `"right"`.
#' @param recursive Whether to follow foreign keys beyond the tables that the
#'   start table references directly.
#'
#' @block dm flatten block
#' @blockDescr Flatten a dm into one table
#' @blockCategory transform
#' @blockIcon table
#' @blockKeywords dm, flatten, join, tables
#' @export
new_dm_flatten_block <- blockr.core::block_constructor(dm_flatten_block)
