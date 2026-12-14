# Crossfilter helpers, from blockr.dm main (R/crossfilter-block.R),
# unchanged.

# The table everything else hangs off: the one no foreign key leaves. A
# featured column may only be pinned when it lives there -- a pinned card
# splits the whole block, and a column on a child table (one row per event)
# cannot split its parent (one row per subject).
crossfilter_parent_table <- function(info) {
  tbls <- info$table_names
  if (length(tbls) <= 1L) {
    return(if (length(tbls)) tbls[[1L]] else NULL)
  }
  fks <- info$fks
  if (is.null(fks) || nrow(fks) == 0L) {
    return(NULL)
  }
  counts <- table(as.character(fks$parent_table))
  names(counts)[[which.max(counts)]]
}

# Featured column names resolved to a table and a type, in the order the board
# wrote them. A name no table offers as a dimension is dropped rather than
# reported: `featured` is a vocabulary written once for a board, and boards
# outlive the columns of any one study.
crossfilter_featured_dims <- function(featured, col_info, parent = NULL) {
  out <- list()
  search_order <- c(parent, setdiff(names(col_info), parent))
  for (nm in as.character(featured)) {
    for (tbl in search_order) {
      info <- col_info[[tbl]]
      if (is.null(info)) next
      type <- if (nm %in% unlist(info$dimensions)) {
        "categorical"
      } else if (nm %in% unlist(info$range_dimensions)) {
        "range"
      } else if (nm %in% unlist(info$date_dimensions)) {
        "date"
      } else {
        NULL
      }
      if (!is.null(type)) {
        out[[length(out) + 1L]] <- list(
          table = tbl,
          dim = nm,
          type = type,
          label = info$labels[[nm]] %||% ""
        )
        break
      }
    }
  }
  out
}

# Which featured columns may take the pinned slot: the categorical ones on the
# parent table. Everything else stays on the shelf. With no parent to resolve
# (a single table, or a schema with no keys) every featured category qualifies.
crossfilter_pinnable <- function(featured_dims, parent = NULL) {
  keep <- vapply(
    featured_dims,
    function(f) {
      identical(f$type, "categorical") &&
        (is.null(parent) || identical(f$table, parent))
    },
    logical(1)
  )
  vapply(featured_dims[keep], `[[`, character(1), "dim")
}

#' Level order of a grouping column
#'
#' The order a column's levels take wherever they are listed: in the
#' crossfilter's group definition, in the stamped `Group` column and in the
#' tables built on it. A factor gives the levels that occur, in `levels()`
#' order. Anything else gives its distinct non-missing values, sorted.
#'
#' @param x A vector.
#' @return A character vector of levels.
#' @export
#' @examples
#' crossfilter_level_order(factor(c("b", "a"), levels = c("c", "b", "a")))
#' crossfilter_level_order(c("b", NA, "a", "b"))
crossfilter_level_order <- function(x) {
  if (is.factor(x)) {
    return(levels(x)[levels(x) %in% as.character(x)])
  }
  sort(unique(stats::na.omit(as.character(x))))
}

# Levels of `col` in the table the pinned column lives on, with the number of
# rows at each, in crossfilter_level_order(). Read from the block's INPUT, so
# the counts are those of the unfiltered parent table.
crossfilter_levels_with_n <- function(tbl, col) {
  if (!is.data.frame(tbl) || is.null(col) || !col %in% names(tbl)) {
    return(list())
  }
  x <- tbl[[col]]
  lv <- crossfilter_level_order(x)
  n <- as.vector(table(factor(as.character(x), levels = lv)))
  unname(Map(function(v, k) list(value = v, n = k), lv, n))
}

# The name a pool gets until someone types one. Mirrors poolDefaultName() in
# crossfilter-block.js, which is what the user sees; R only needs it when a
# pool arrives without a name.
crossfilter_pool_default_name <- function(members, levels) {
  members <- as.character(members)
  if (!length(members)) {
    return("New pool")
  }
  if (length(levels) && setequal(members, levels)) {
    return("All")
  }
  ordered <- c(intersect(levels, members), setdiff(members, levels))
  if (length(ordered) >= 2L) {
    words <- strsplit(trimws(ordered), "\\s+")
    shared <- character()
    for (i in seq_along(words[[1L]])) {
      w <- words[[1L]][[i]]
      if (!all(vapply(words, function(ws) length(ws) >= i && ws[[i]] == w,
                      logical(1)))) {
        break
      }
      shared <- c(shared, w)
    }
    if (length(shared)) {
      return(paste("All", paste(shared, collapse = " ")))
    }
  }
  paste(ordered, collapse = " + ")
}

# One column's group definition in its canonical R shape: `columns`, an
# unnamed list of list(name, members, custom) in table order. An empty name is
# a level shown on its own, one member; a name makes a pool. Accepts what Shiny
# delivers from the client (JS arrays arrive as lists), what a saved board
# gives back (length-1 arrays arrive as scalars) and the older `show` plus
# `pools` shape, which becomes its shown levels followed by its pools. A pool
# without members is kept: it is a pool being built. A pool of several
# members without a name gets the default one. `hidden_pools`, pools defined
# but unticked in the Columns list, are kept apart from `columns` so that a
# reader of `columns` never sees them; the entry carries them only when there
# are some.
crossfilter_clean_group_def <- function(def, levels = character()) {
  chr <- function(x) {
    x <- as.character(unlist(x, use.names = FALSE))
    x[!is.na(x)]
  }
  cols <- if (is.null(def$columns) && (!is.null(def$show) ||
                                       !is.null(def$pools))) {
    c(
      lapply(unique(chr(def$show)), function(v) {
        list(name = "", members = v, custom = FALSE)
      }),
      lapply(unname(def$pools %||% list()), function(p) {
        name <- chr(p$name)
        # A pool always had a name; an empty one asked for the default.
        if (!length(name) || !nzchar(trimws(name[[1L]]))) {
          p$name <- crossfilter_pool_default_name(chr(p$members), levels)
          p$custom <- FALSE
        }
        p
      })
    )
  } else {
    unname(def$columns %||% list())
  }
  cols <- lapply(cols, function(p) {
    members <- unique(chr(p$members))
    name <- chr(p$name)
    name <- if (length(name)) trimws(name[[1L]]) else ""
    custom <- isTRUE(as.logical(unlist(p$custom))[1L])
    if (!nzchar(name) && length(members) != 1L) {
      name <- crossfilter_pool_default_name(members, levels)
      custom <- FALSE
    }
    list(name = name, members = members, custom = nzchar(name) && custom)
  })
  hidden <- lapply(unname(def$hidden_pools %||% list()), function(p) {
    name <- chr(p$name)
    at <- suppressWarnings(as.integer(unlist(p$at))[1L])
    out <- list(
      name = if (length(name)) trimws(name[[1L]]) else "",
      members = unique(chr(p$members)),
      custom = isTRUE(as.logical(unlist(p$custom))[1L])
    )
    if (length(at) && !is.na(at) && at >= 0L) out$at <- at
    out
  })
  hidden <- Filter(function(p) nzchar(p$name) && length(p$members), hidden)
  out <- list(columns = cols)
  if (length(hidden)) out$hidden_pools <- hidden
  out
}

# No entry for a column means untouched: every level on its own, in level
# order. A definition that says exactly that is not stored.
crossfilter_group_def_is_default <- function(def, levels) {
  cols <- def$columns
  !length(def$hidden_pools) &&
    all(vapply(cols, function(p) !nzchar(p$name), logical(1))) &&
    identical(
      unlist(lapply(cols, `[[`, "members"), use.names = FALSE) %||%
        character(),
      as.character(levels)
    )
}

crossfilter_clean_groups <- function(groups) {
  if (!length(groups) || is.null(names(groups))) {
    return(list())
  }
  lapply(groups, crossfilter_clean_group_def)
}

# `groups` as the client reads it: {COL: {columns: [{name, members: [...],
# custom}], hidden_pools: [...]}}, `hidden_pools` only when there are some.
# as.list() keeps a one-level vector an array.
crossfilter_groups_payload <- function(groups) {
  col <- function(p) {
    out <- list(
      name = as.character(p$name),
      members = as.list(as.character(p$members)),
      custom = isTRUE(p$custom)
    )
    if (!is.null(p$at)) out$at <- as.integer(p$at)
    out
  }
  lapply(groups, function(def) {
    out <- list(columns = lapply(unname(def$columns), col))
    if (length(def$hidden_pools)) {
      out$hidden_pools <- lapply(unname(def$hidden_pools), col)
    }
    out
  })
}

#' Build crossfilter lookups using dm_flatten_to_tbl for arbitrary schemas.
#' Falls back to a single flat table when the standard star-schema builder
#' returns NULL.
#' @keywords internal
build_lookups_flat <- function(dm_obj, active_dims, measure_col = NULL) {
  if (!inherits(dm_obj, "dm")) return(NULL)

  table_names <- names(dm::dm_get_tables(dm_obj))
  pks <- dm::dm_get_all_pks(dm_obj)
  fks <- dm::dm_get_all_fks(dm_obj)

  # Need at least one FK to flatten
  if (nrow(fks) == 0) return(NULL)

  # Find the "fact table" — the table with most outgoing FKs
  fk_counts <- vapply(table_names, function(tbl) {
    sum(fks$child_table == tbl)
  }, integer(1))
  fact_table <- names(which.max(fk_counts))
  if (is.null(fact_table) || fk_counts[fact_table] == 0) return(NULL)

  # Flatten the dm starting from the fact table.
  # Non-recursive joins direct parents; if that misses dims, try recursive.
  flat <- tryCatch(
    dm::dm_flatten_to_tbl(dm_obj, !!rlang::sym(fact_table),
                          .join = dplyr::left_join),
    error = function(e) NULL
  )
  # If some active dims are missing, try recursive flatten
  if (!is.null(flat)) {
    all_dims <- unlist(active_dims, use.names = FALSE)
    missing <- setdiff(all_dims, names(flat))
    if (length(missing) > 0) {
      flat_r <- tryCatch(
        dm::dm_flatten_to_tbl(dm_obj, !!rlang::sym(fact_table),
                              .recursive = TRUE, .join = dplyr::left_join),
        error = function(e) NULL
      )
      if (!is.null(flat_r)) flat <- flat_r
    }
  }
  if (is.null(flat) || nrow(flat) == 0) return(NULL)

  # Select only the columns we need: active dims + key + measure.
  # Strip the measure's `<table>.` prefix using known table names — a regex
  # like `^[^.]+\\.` fails when the table name itself starts with a dot
  # (e.g. data.frame inputs wrapped as `dm(.tbl = df)`).
  measure_cn <- NULL
  if (!is.null(measure_col)) {
    for (tbl in table_names) {
      prefix <- paste0(tbl, ".")
      if (startsWith(measure_col, prefix)) {
        measure_cn <- substr(
          measure_col, nchar(prefix) + 1, nchar(measure_col)
        )
        break
      }
    }
  }
  keep_cols <- intersect(
    unique(c(all_dims, measure_cn)),
    names(flat)
  )
  if (length(keep_cols) == 0) return(NULL)

  # Find a key column (PK of fact table or first available PK)
  fact_pk <- NULL
  pk_row <- pks[pks$table == fact_table, ]
  if (nrow(pk_row) > 0) fact_pk <- pk_row$pk_col[[1]][[1]]

  if (!is.null(fact_pk) && fact_pk %in% names(flat)) {
    keep_cols <- unique(c(fact_pk, keep_cols))
  }

  lookup <- flat[, keep_cols, drop = FALSE]

  # Build dim_source: map each dim to its original table
  dim_source <- list()
  for (tbl in names(active_dims)) {
    for (d in active_dims[[tbl]]) {
      dim_source[[d]] <- tbl
    }
  }

  # Determine parent table (table with PK, no outgoing FKs)
  parent_candidates <- setdiff(
    pks$table,
    fks$child_table
  )
  parent_table <- if (length(parent_candidates) > 0) {
    parent_candidates[1]
  } else {
    pks$table[1]
  }
  if (!is.null(fact_pk)) {
    parent_key <- fact_pk
  } else {
    pk_row <- pks[pks$table == parent_table, ]
    parent_key <- if (nrow(pk_row) > 0) {
      pk_row$pk_col[[1]][[1]]
    } else {
      NULL
    }
  }

  list(
    lookups = stats::setNames(list(lookup), fact_table),
    dim_source = dim_source,
    parent_key = parent_key,
    # as.list(): named list, not named vector — keeps the keyed-object
    # JSON under future jsonlite (see column_info_per_table()).
    child_fk_cols = as.list(stats::setNames(parent_key, fact_table)),
    parent_table = parent_table,
    child_tables = fact_table
  )
}

#' Build per-table lookups when there are no FK relationships.
#' Each table gets its own lookup with only its active dims. No cross-table
#' filtering is possible (no shared key), but within-table filtering works.
#' @keywords internal
build_lookups_independent <- function(
  tables, active_dims, measure_col = NULL
) {
  lookups <- list()
  dim_source <- list()

  for (tbl in names(active_dims)) {
    dims <- active_dims[[tbl]]
    if (length(dims) == 0) next
    df <- tables[[tbl]]
    if (is.null(df) || !is.data.frame(df)) next

    # Select active dims + measure column. Match the measure's `<table>.`
    # prefix against the current table name — a regex like `^[^.]+\\.`
    # fails when the table name itself starts with a dot (e.g. data.frame
    # inputs wrapped as `dm(.tbl = df)`).
    keep <- intersect(dims, names(df))
    if (!is.null(measure_col)) {
      prefix <- paste0(tbl, ".")
      if (startsWith(measure_col, prefix)) {
        mc <- substr(measure_col, nchar(prefix) + 1, nchar(measure_col))
        if (mc %in% names(df)) keep <- unique(c(keep, mc))
      }
    }
    if (length(keep) == 0) next

    lookups[[tbl]] <- df[, keep, drop = FALSE]
    for (d in dims) {
      if (d %in% names(df)) dim_source[[d]] <- tbl
    }
  }

  if (length(lookups) == 0) return(NULL)

  # No parent/child structure — each table is independent.
  # Use empty strings for FK cols (no cross-table join possible).
  child_fk_cols <- as.list(stats::setNames(
    rep("", length(lookups)),
    names(lookups)
  ))

  list(
    lookups = lookups,
    dim_source = dim_source,
    parent_key = "",
    child_fk_cols = child_fk_cols,
    parent_table = "",
    child_tables = names(lookups)
  )
}

# The one line of text a data source can put under the cards, e.g. which
# study and extract the board is looking at. It is the `note` field of the
# `blockr_provenance` list (`table_provenance()`), which rides on a TABLE rather
# than on the dm: every dm verb (filter, key edits, dm_mutate_tbl) rebuilds
# the dm and drops its attributes, while a table's attributes come through,
# the way `blockr_kinds` does.
crossfilter_note <- function(dm_obj) {
  note <- table_provenance(dm_obj)$note
  if (is.character(note) && length(note) == 1L && !is.na(note) &&
      nzchar(note)) {
    note
  }
}

# Where the data came from, from main's R/filter-trail.R: a named list a
# reader sets as a `blockr_provenance` attribute on a table of its dm.
table_provenance <- function(x) {
  cands <- if (inherits(x, "dm")) {
    lapply(dm::dm_get_tables(x), attr, "blockr_provenance", exact = TRUE)
  } else {
    list(attr(x, "blockr_provenance", exact = TRUE))
  }
  for (prov in cands) {
    if (is.list(prov) && length(prov)) {
      return(prov)
    }
  }
  NULL
}
