# The tables of a dm with their labels, for the table pickers. A table's
# label is its `label` attribute, as annotated datasets carry it.
dm_table_meta <- function(dm_obj) {
  if (!inherits(dm_obj, "dm")) return(list())
  tbls <- dm::dm_get_tables(dm_obj)
  lapply(names(tbls), function(nm) {
    lbl <- attr(tbls[[nm]], "label")
    list(
      name = nm,
      label = if (is.character(lbl) && length(lbl) == 1L && !is.na(lbl)) lbl else ""
    )
  })
}

check_dm_input <- function(data, block) {
  if (!inherits(data, "dm")) {
    blockr.core::blockr_abort(
      "The {block} takes a dm object, not an object of class ",
      "{class(data)[1L]}.",
      class = "dm_block_inputs_invalid"
    )
  }
}
