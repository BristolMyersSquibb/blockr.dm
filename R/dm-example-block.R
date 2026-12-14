#' @include dm-output.R dm-helpers.R dm-example-data.R
#' @rdname new_dm_example_block
#' @format NULL
#' @export
dm_example_block <- blockr.core::new_block_class(
  "dm_example_block",
  expr = function(dataset = "bi_star_schema") {
    if (!dataset %in% dm_example_choices()) {
      blockr.core::blockr_invalid("Choose an example dataset.")
    }
    dm_example_expr(dataset)
  },
  ui = blockr.core::js_module("js/dm-example-block.js"),
  requests = list(datasets = function() {
    ch <- dm_example_choices()
    lapply(seq_along(ch), function(i) list(name = ch[[i]], label = names(ch)[i]))
  }),
  output = dm_output
)

#' Example dm datasets
#'
#' Loads an example data model as a dm.
#'
#' @param dataset The example to load.
#'
#' @block dm example block
#' @blockDescr Load an example dm
#' @blockCategory input
#' @blockIcon database
#' @blockKeywords dm, example, data model
#' @export
new_dm_example_block <- blockr.core::block_constructor(dm_example_block)

