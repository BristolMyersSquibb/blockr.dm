#' dm output
#'
#' The output family of the dm blocks. It shows a dm as the Key-lines
#' schematic of its tables and keys, and below it a page of the table that a
#' user clicks, which the renderer asks for with the parameter `table`.
#' The schematic is built in R, as on main, and sent as HTML.
#'
#' @param result A dm
#' @param options,info,params,... As for [blockr.core::table_output()]
#' @export
dm_output <- blockr.core::new_output_family(
  function(result, options = list(), info = list(), params = list(), ...) {
    UseMethod("dm_output")
  },
  "dm_output",
  options = blockr.core::new_n_rows_option,
  families = list(blockr.core::table_output, blockr.core::text_output),
  renderer = blockr.core::new_renderer(
    "dm_output",
    blockr.core::js_module("js/dm-output.js")
  )
)

#' @rdname dm_output
#' @export
dm_output.dm <- function(result, options = list(), info = list(),
                         params = list(), ...) {
  meta <- dm_keylines_meta(result)
  html <- as.character(dm_keylines_html(meta, "dm-diagram"))
  table <- params$table
  preview <- NULL
  if (is.character(table) && length(table) == 1L &&
        table %in% names(dm::dm_get_tables(result))) {
    tbl <- dm::pull_tbl(result, !!table)
    tbl_params <- params[intersect(names(params), c("page", "sort"))]
    preview <- unclass(blockr.core::table_output(tbl, options = options,
                                                 info = info,
                                                 params = tbl_params))
    preview$renderer <- NULL
  }
  out <- list(html = html)
  if (!is.null(preview)) {
    out$table <- table
    out$preview <- preview
  }
  blockr.core::new_block_output(out, "dm_output")
}

#' @rdname dm_output
#' @export
dm_output.data.frame <- function(result, options = list(), info = list(),
                                 params = list(), ...) {
  blockr.core::table_output(result, options = options, info = info,
                            params = params, ...)
}

#' @rdname dm_output
#' @export
dm_output.default <- function(result, options = list(), info = list(),
                              params = list(), ...) {
  blockr.core::text_output(result, options = options, info = info,
                           params = params, ...)
}

#' @rdname dm_output
#' @param x An output
#' @export
output_schema.dm_output <- function(x, ...) {
  blockr.core::read_json_schema("js/dm-output.schema.json")
}
