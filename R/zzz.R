#' @importFrom blockr.core output_schema
NULL

#' @export
._BLOCKR_MODULES_ <- new.env(parent = emptyenv())

.onLoad <- function(libname, pkgname) { # nocov start
  ._BLOCKR_MODULES_$blocks <- blockr.core::read_blocks_yml(pkgname)
  invisible(NULL)
} # nocov end

utils::globalVariables("data")
