#' @include dm-output.R dm-helpers.R
#' @rdname new_dm_select_block
#' @format NULL
#' @export
dm_select_block <- blockr.core::new_block_class(
  "dm_select_block",
  inputs = function(data) check_dm_input(data, "dm select block"),
  expr = function(tables = character()) {
    tables <- as.character(unlist(tables))
    if (!length(tables)) {
      return(blockr.core::bbquote(.(data)))
    }
    blockr.core::bbquote(dm::dm_select_tbl(.(data), ..(tbls)),
                         list(tbls = lapply(tables, as.name)), splice = TRUE)
  },
  ui = blockr.core::js_module("js/dm-select-block.js"),
  requests = list(tables = function(data) dm_table_meta(data)),
  output = dm_output
)

#' Select tables from a dm object
#'
#' Keeps a subset of the tables of a dm, as [dm::dm_select_tbl()] does.
#'
#' @param tables Tables to keep. Empty keeps every table.
#'
#' @block dm select block
#' @blockDescr Select tables from a dm object
#' @blockCategory transform
#' @blockIcon table
#' @blockKeywords dm, tables, select
#' @export
new_dm_select_block <- blockr.core::block_constructor(dm_select_block)
