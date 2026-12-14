#' @include dm-output.R dm-helpers.R
#' @rdname new_dm_pull_block
#' @format NULL
#' @export
dm_pull_block <- blockr.core::new_block_class(
  "dm_pull_block",
  inputs = function(data) check_dm_input(data, "dm pull block"),
  expr = function(table) {
    if (missing(table) || !nzchar(table)) {
      blockr.core::blockr_invalid("Choose the table to pull.")
    }
    blockr.core::bbquote(dm::pull_tbl(.(data), .(tbl)),
                         list(tbl = as.name(table)))
  },
  ui = blockr.core::js_module("js/dm-pull-block.js"),
  requests = list(tables = function(data) dm_table_meta(data)),
  output = blockr.core::table_output
)

#' Pull a table from a dm object
#'
#' Extracts one table of a dm as a data frame, as [dm::pull_tbl()] does.
#'
#' @param table The table to pull.
#'
#' @block dm pull block
#' @blockDescr Extract a table from a dm object
#' @blockCategory transform
#' @blockIcon table
#' @blockKeywords dm, table, pull, extract
#' @export
new_dm_pull_block <- blockr.core::block_constructor(dm_pull_block)
