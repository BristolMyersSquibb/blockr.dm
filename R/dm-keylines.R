# ============================================================
# Key lines — data-model viewer (replaces the dm_draw graph)
#
# Join keys are drawn as thin vertical colored lines down a left
# gutter; each table is a single row that picks up a node on every
# line whose key it carries. Source (PK owner) nodes are filled,
# referencing (FK) nodes are open. Click a row to preview its data.
#
# Ported from the design handoff (dm-viewer.js `keyLines`,
# `selfRefsOf`, `computeDepths`, `renderRails2`) onto real `dm`
# metadata. Lines are built from the FK edges (parent table + parent
# key columns), NOT column-name coincidence, so renamed FKs
# (`origin -> faa`) and composite keys (`origin + time_hour`) render.
# The schematic is the routed "Linked" layout (parents above children,
# lines jogging columns at the row that owns them) with Smart row
# detail (a tag for only the mappings the gutter can't show). Markup is
# built with htmltools tag builders, which escape interpolated values.
# ============================================================

# per-key line palette, assigned by descending member count
dm_keylines_palette <- function() {
  c("#2563eb", "#0d9488", "#7c3aed", "#b45309", "#be185d", "#4338ca")
}

#' Read the FK edges of a dm as a plain list
#'
#' Each edge is `list(child, child_cols, parent, parent_cols)` with the
#' column tuples as character vectors. This is the single source the whole
#' Key-lines derivation hangs off (mirrors `getEdges` in the design).
#' @keywords internal
dm_keylines_edges <- function(dm_obj) {
  fks <- tryCatch(dm::dm_get_all_fks(dm_obj), error = function(e) NULL)
  if (is.null(fks) || nrow(fks) == 0) return(list())
  lapply(seq_len(nrow(fks)), function(i) {
    list(
      child = as.character(fks$child_table[i]),
      child_cols = as.character(fks$child_fk_cols[[i]]),
      parent = as.character(fks$parent_table[i]),
      parent_cols = as.character(fks$parent_key_cols[[i]])
    )
  })
}

#' Group FK edges into key lines (one line per distinct parent key)
#'
#' Every edge pointing at the same `parent` + `parent_cols` becomes one
#' line; the parent is the line owner (filled node), every child attaches
#' as a referencing node regardless of the child column's name. Lines with
#' fewer than two member tables are dropped. Colours are assigned by
#' descending member count.
#' @keywords internal
dm_keylines_lines <- function(edges) {
  lines <- list()
  ord <- character(0) # preserve first-seen order for stable colouring ties
  for (e in edges) {
    if (identical(e$child, e$parent)) next # self-ref: handled as a row tag
    id <- paste0(e$parent, "|", paste(e$parent_cols, collapse = ","))
    if (is.null(lines[[id]])) {
      lines[[id]] <- list(
        id = id, parent = e$parent, parent_cols = e$parent_cols,
        name = paste(e$parent_cols, collapse = " + "),
        composite = length(e$parent_cols) > 1,
        members = e$parent, entries = list()
      )
      ord <- c(ord, id)
    }
    lines[[id]]$members <- union(lines[[id]]$members, c(e$parent, e$child))
    lines[[id]]$entries <- c(lines[[id]]$entries, list(list(
      child = e$child, child_cols = e$child_cols,
      differs = paste(e$child_cols, collapse = ",") !=
        paste(e$parent_cols, collapse = ",")
    )))
  }
  lines <- lines[ord]
  lines <- Filter(function(L) length(L$members) >= 2, lines)
  if (!length(lines)) return(list())

  # order by descending member count (stable on first-seen), assign colour + lid
  ord2 <- order(-vapply(lines, function(L) length(L$members), integer(1)),
                seq_along(lines))
  lines <- lines[ord2]
  palette <- dm_keylines_palette()
  for (i in seq_along(lines)) {
    lines[[i]]$color <- palette[((i - 1L) %% length(palette)) + 1L]
    lines[[i]]$lid <- paste0("L", i - 1L)
  }
  lines
}

#' Self-referential FKs (`child == parent`): no lane, surfaced as a row tag
#' @keywords internal
dm_keylines_selfrefs <- function(edges) {
  out <- list()
  for (e in edges) {
    if (identical(e$child, e$parent)) {
      out[[e$child]] <- c(out[[e$child]],
        list(list(child_cols = e$child_cols, parent_cols = e$parent_cols)))
    }
  }
  out
}

#' FK depth per table (parents above children) — drives the routed layout
#' @keywords internal
dm_keylines_depths <- function(table_names, edges) {
  parents <- stats::setNames(vector("list", length(table_names)), table_names)
  for (e in edges) {
    if (e$child %in% table_names && !(e$parent %in% parents[[e$child]])) {
      parents[[e$child]] <- c(parents[[e$child]], e$parent)
    }
  }
  memo <- new.env(parent = emptyenv())
  stack <- new.env(parent = emptyenv())
  d <- function(id) {
    if (!is.null(memo[[id]])) return(memo[[id]])
    if (isTRUE(stack[[id]])) return(0L) # cycle guard
    stack[[id]] <- TRUE
    mx <- 0L
    for (p in parents[[id]]) mx <- max(mx, 1L + d(p))
    stack[[id]] <- FALSE
    memo[[id]] <- mx
    mx
  }
  for (tn in table_names) d(tn)
  vapply(table_names, function(tn) as.integer(memo[[tn]]), integer(1))
}

#' Line memberships of one table (for its relationship tags)
#' @keywords internal
dm_keylines_memberships <- function(lines, table_id) {
  out <- list()
  for (L in lines) {
    if (identical(L$parent, table_id)) {
      out <- c(out, list(list(role = "parent", color = L$color, name = L$name,
        local_cols = L$parent_cols, composite = L$composite, self = FALSE)))
    }
    for (e in L$entries) {
      if (identical(e$child, table_id)) {
        out <- c(out, list(list(role = "child", color = L$color, name = L$name,
          local_cols = e$child_cols, differs = e$differs,
          self = identical(e$child, L$parent))))
      }
    }
  }
  out
}

#' Distinct line ids a table sits on (gutter membership / data-keys)
#' @keywords internal
dm_keylines_lids <- function(lines, table_id) {
  vapply(Filter(function(L) table_id %in% L$members, lines),
         function(L) L$lid, character(1))
}

#' Count of distinct FKs a table has to one parent key (>1 = `xN` badge)
#' @keywords internal
dm_keylines_childcount <- function(L, table_id) {
  sum(vapply(L$entries, function(e) {
    identical(e$child, table_id) && !identical(e$child, L$parent)
  }, logical(1)))
}

#' Lane order for the routed layout
#'
#' Seed order is FK-hierarchy depth, then member count, then name. On top of
#' that we walk the FK chain in pre-order: a key's lane is placed immediately
#' after the parent lane its owner table references at the junction. That keeps
#' the column-switch jog between two **adjacent** columns, so it no longer has
#' to overpass an unrelated lane parked between them. Falls back to seed order
#' for roots and siblings (and for any lane caught in an FK cycle).
#' @keywords internal
dm_keylines_lane_order <- function(lines, depth) {
  n <- length(lines)
  if (n < 2L) return(lines)

  # seed order: depth asc, member count desc, name asc
  d_owner <- vapply(lines, function(L) depth[[L$parent]], integer(1))
  n_memb <- vapply(lines, function(L) length(L$members), integer(1))
  nm <- vapply(lines, function(L) L$name, character(1))
  lines <- lines[order(d_owner, -n_memb, nm)]

  owner <- vapply(lines, function(L) L$parent, character(1))
  d_owner <- vapply(lines, function(L) depth[[L$parent]], integer(1))

  # one pass over the FK entries: child table -> the lane indices it references
  # (as a non-owner). Turns parent detection into O(F) map lookups, not O(L^2).
  child_parents <- list()
  for (i in seq_len(n)) {
    for (e in lines[[i]]$entries) {
      if (!identical(e$child, owner[[i]])) {
        child_parents[[e$child]] <- c(child_parents[[e$child]], i)
      }
    }
  }

  # tree-parent of each lane = the deepest parent lane its OWNER references at
  # its junction (tie-break: earliest seed index). 0 marks a root lane.
  parent <- integer(n)
  for (i in seq_len(n)) {
    cands <- child_parents[[owner[[i]]]]
    if (length(cands)) parent[[i]] <- cands[order(-d_owner[cands], cands)][[1L]]
  }

  children <- vector("list", n)
  for (i in seq_len(n)) {
    p <- parent[[i]]
    if (p != 0L) children[[p]] <- c(children[[p]], i)
  }

  # iterative pre-order DFS over the chain forest (roots in seed order); a lane
  # lands right after the parent lane it bridges, so jogs stay short.
  out_idx <- integer(n)
  k <- 0L
  visited <- logical(n)
  stack <- rev(which(parent == 0L)) # LIFO: first root on top
  while (length(stack)) {
    i <- stack[[length(stack)]]
    stack <- stack[-length(stack)]
    if (visited[[i]]) next
    visited[[i]] <- TRUE
    k <- k + 1L
    out_idx[[k]] <- i
    ch <- children[[i]]
    if (length(ch)) stack <- c(stack, rev(ch)) # push so first child pops first
  }
  if (k < n) out_idx[(k + 1L):n] <- which(!visited) # cycle safety
  lines[out_idx]
}

#' Extract Key-lines metadata from a dm object
#'
#' Derives, purely from `dm` metadata (no graph engine): the table rows,
#' the FK-edge-driven key lines, self-referential keys, per-table FK depth,
#' and the table + lane order for the routed layout (parents above children,
#' lanes ordered along the FK chain).
#'
#' @param dm_obj A dm object
#' @return A list with `tables`, `lines`, `self_refs`, `order` and
#'   `lane_order`.
#' @keywords internal
dm_keylines_meta <- function(dm_obj) {
  tbls <- dm::dm_get_tables(dm_obj)
  table_names <- names(tbls)

  tables <- lapply(table_names, function(tn) {
    raw <- tbls[[tn]]
    label <- attr(raw, "label")
    if (is.null(label) || (length(label) == 1L && is.na(label))) label <- ""
    # Only count rows for in-memory frames (nrow is O(1)). For lazy /
    # remote tables (tbl_lazy / tbl_sql) nrow() would force a COUNT(*)
    # query per table on every render, so leave it blank instead.
    rows <- if (is.data.frame(raw)) {
      tryCatch(as.integer(nrow(raw)), error = function(e) NA_integer_)
    } else {
      NA_integer_
    }
    list(id = tn, name = tn, label = label, rows = rows)
  })
  names(tables) <- table_names

  edges <- dm_keylines_edges(dm_obj)
  lines <- dm_keylines_lines(edges)
  self_refs <- dm_keylines_selfrefs(edges)
  depth <- dm_keylines_depths(table_names, edges)

  if (length(lines)) {
    oi <- stats::setNames(seq_along(table_names) - 1L, table_names)
    # rows ordered by FK-hierarchy depth (root key topmost); lanes walked along
    # the FK chain so column-switch jogs bridge adjacent columns
    order_ids <- table_names[order(depth[table_names], oi[table_names])]
    lane_order <- dm_keylines_lane_order(lines, depth)
  } else {
    order_ids <- table_names
    lane_order <- lines
  }

  list(tables = tables, lines = lines, self_refs = self_refs,
       order = order_ids, lane_order = lane_order)
}

#' Render the Key-lines schematic for a dm object
#'
#' @param meta Output of [dm_keylines_meta()]
#' @param root_id DOM id for the schematic root (the click target)
#' @keywords internal
dm_keylines_html <- function(meta, root_id) {
  lines <- meta$lines
  lane_order <- meta$lane_order
  order_ids <- meta$order
  tables <- meta$tables
  self_refs <- meta$self_refs
  no_lines <- length(lines) == 0L

  n_lines <- length(lines)
  left_pad <- if (no_lines) 0L else 22L
  right_pad <- if (no_lines) 0L else 18L
  row_h <- 40L
  # adaptive lane gap: tighten above 6 lanes so the gutter never crowds rows
  col_w <- if (n_lines > 6L) max(15, 22 - (n_lines - 6) * 1.2) else 22
  gutter <- left_pad + max(0L, n_lines - 1L) * col_w + right_pad
  header_h <- if (no_lines) 0L else n_lines * 40L + 20L
  n_h <- length(order_ids) * row_h

  row_idx <- stats::setNames(seq_along(order_ids) - 1L, order_ids)
  key_x <- stats::setNames(
    if (n_lines) left_pad + (seq_len(n_lines) - 1L) * col_w else numeric(0),
    vapply(lane_order, function(L) L$lid, character(1))
  )

  fmt_rows <- function(n) {
    if (is.na(n)) "" else format(n, big.mark = ",", trim = TRUE,
                                 scientific = FALSE)
  }
  # build an SVG element (htmltools has no svg/circle/line/... helpers); it
  # preserves attribute names verbatim, so camelCase attrs like viewBox survive
  svg_tag <- function(name, ...) htmltools::tag(name, list(...))

  # --- line caps: each key button sits at the head of its own line -----------
  caps <- NULL
  if (!no_lines) {
    caps_inner <- lapply(seq_along(lane_order), function(i) {
      L <- lane_order[[i]]
      cx <- key_x[[L$lid]]
      cy <- 16L + (i - 1L) * 40L
      htmltools::tags$button(
        class = paste0("r2key", if (L$composite) " r2key--comp" else ""),
        type = "button", `data-key` = L$lid, `data-owner` = L$parent,
        style = sprintf("--line:%s;left:%spx;top:%spx", L$color, cx - 14L, cy - 11L),
        # The name shows in blockr.ui's tooltip only while it is cut off.
        `data-blockr-tooltip` = L$name, `data-blockr-tooltip-overflow` = NA,
        htmltools::tags$span(class = "r2key__sw"),
        htmltools::tags$span(class = "r2key__name", L$name),
        htmltools::tags$span(class = "r2key__n num", length(L$members))
      )
    })
    caps <- htmltools::tags$div(class = "rails2__caps",
                            style = sprintf("height:%spx", header_h), caps_inner)
  }

  # --- svg wires: one colored line per key, routed jogs, nodes per member ----
  wires <- NULL
  if (!no_lines) {
    wires <- lapply(seq_along(lane_order), function(i) {
      L <- lane_order[[i]]
      x <- key_x[[L$lid]]
      cap_y <- 16L + (i - 1L) * 40L
      idxs <- sort(unname(row_idx[L$members]))
      y_last <- header_h + idxs[length(idxs)] * row_h + row_h / 2

      # routed interchange: at this key's OWNER row, jog in from each parent
      # lane whose child IS this owner — the line switches columns there.
      y_o <- header_h + row_idx[[L$parent]] * row_h + row_h / 2
      jogs <- lapply(lane_order, function(P) {
        if (identical(P$lid, L$lid)) return(NULL)
        feeds <- any(vapply(P$entries,
          function(e) identical(e$child, L$parent), logical(1)))
        if (!feeds) return(NULL)
        svg_tag("path", class = "r2jog",
                d = sprintf("M%s %s L%s %s", key_x[[P$lid]], y_o, x, y_o))
      })

      nodes <- lapply(L$members, function(id) {
        cyn <- header_h + row_idx[[id]] * row_h + row_h / 2
        owner <- identical(id, L$parent)
        mult <- dm_keylines_childcount(L, id)
        # hover tooltip carries the PK/FK meaning (replaces the legend): the
        # filled node owns the key, hollow nodes reference it (showing the
        # renamed mapping where the child columns differ).
        tip <- if (owner) {
          paste0("primary key \u00b7 ", L$name)
        } else {
          maps <- vapply(
            Filter(function(e) identical(e$child, id), L$entries),
            function(e) {
              lc <- paste(e$child_cols, collapse = " + ")
              if (isTRUE(e$differs)) paste0(lc, " \u2192 ", L$name) else lc
            }, character(1)
          )
          paste0("foreign key \u00b7 ", paste(unique(maps), collapse = ", "))
        }
        node <- svg_tag("circle",
          class = paste0("r2node", if (owner) " r2node--src" else "",
                         if (mult > 1L) " r2node--multi" else ""),
          `data-table` = id, cx = x, cy = cyn, r = if (owner) 5 else 4,
          svg_tag("title", tip))
        if (mult > 1L) {
          list(node, svg_tag("text", class = "r2nodect",
                             x = x + 7, y = cyn + 3, mult))
        } else node
      })

      svg_tag("g", class = "r2wire", `data-key` = L$lid,
              style = sprintf("--line:%s", L$color),
              svg_tag("line", class = "r2line",
                      x1 = x, y1 = cap_y, x2 = x, y2 = y_last),
              jogs, nodes)
    })
  }

  svg <- svg_tag("svg", class = "rails2__wire",
                 width = gutter, height = header_h + n_h,
                 viewBox = sprintf("0 0 %s %s", gutter, header_h + n_h),
                 wires)

  # --- rows: one full-width row per table ------------------------------------
  # Smart row detail (default): the description plus a tag for ONLY the mappings
  # the gutter can't show — renamed FKs, self-references. Same-name FKs and the
  # owner PK stay implicit (cap label + filled/open nodes convey them).
  rows_inner <- lapply(order_ids, function(id) {
    t <- tables[[id]]
    lids <- dm_keylines_lids(lines, id)
    mem <- dm_keylines_memberships(lines, id)
    selfs <- self_refs[[id]] %||% list()

    key_tags <- list()
    # self-referential keys first (always shown — no lane represents them)
    for (s in selfs) {
      key_tags <- c(key_tags, list(htmltools::tags$span(
        class = "r2tag r2tag--self",
        htmltools::tags$span(class = "r2tag__loop", "\u21ba"),
        htmltools::tags$span(class = "r2tag__t", paste(s$child_cols, collapse = " + ")),
        htmltools::tags$span(class = "r2tag__arrow", "\u2192"),
        htmltools::tags$span(class = "r2tag__to", paste(s$parent_cols, collapse = " + "))
      )))
    }
    for (m in mem) {
      if (isTRUE(m$self)) next # shown by the dedicated self tag
      local <- paste(m$local_cols, collapse = " + ")
      if (identical(m$role, "parent")) {
        next # smart: PK conveyed by the filled gutter node
      } else if (isTRUE(m$differs)) {
        key_tags <- c(key_tags, list(htmltools::tags$span(
          class = "r2tag r2tag--fk r2tag--map",
          style = sprintf("--line:%s", m$color),
          htmltools::tags$span(class = "r2tag__dot r2tag__dot--fk"),
          htmltools::tags$span(class = "r2tag__t", local),
          htmltools::tags$span(class = "r2tag__arrow", "\u2192"),
          htmltools::tags$span(class = "r2tag__to", m$name)
        )))
      }
      # same-name simple FK: implicit in smart mode (cap + open node convey it)
    }
    keys <- if (length(key_tags)) {
      htmltools::tags$span(class = "r2row__keys", key_tags)
    } else NULL

    htmltools::tags$button(
      class = "r2row", type = "button",
      `data-table` = id, `data-keys` = paste(lids, collapse = " "),
      `aria-pressed` = "false", style = sprintf("height:%spx", row_h),
      htmltools::tags$span(class = "r2row__id",
        htmltools::tags$span(class = "r2row__idtxt",
          htmltools::tags$span(class = "r2row__name", t$name))),
      htmltools::tags$span(class = "r2row__desc", t$label),
      keys,
      htmltools::tags$span(class = "r2row__rows num", fmt_rows(t$rows))
    )
  })
  rows <- htmltools::tags$div(class = "rails2__rows",
    style = sprintf("padding-left:%spx;padding-top:%spx", gutter, header_h),
    rows_inner)

  # --- zero-FK banner -------------------------------------------------------
  # No standing legend: the filled/hollow node convention is conveyed on hover
  # (SVG <title> tooltips on the nodes), keeping the surface uncluttered.
  banner <- if (no_lines) {
    htmltools::tags$div(class = "rails2__banner", sprintf(
      paste0("No foreign keys in this model \u2014 %d independent tables. ",
             "Select one to preview its rows."), length(tables)))
  } else NULL

  htmltools::tags$div(
    class = "dmv__schemawrap",
    htmltools::tags$div(
      class = paste0("dmv-rails2", if (no_lines) " dmv-rails2--nolines" else ""),
      id = root_id, style = sprintf("--gutter:%spx;--r2w:2px", gutter),
      banner,
      htmltools::tags$div(class = "rails2__body",
                      style = sprintf("height:%spx", header_h + n_h),
                      caps, svg, rows)
    )
  )
}
