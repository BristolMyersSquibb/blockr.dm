# A dropdown's options count their rows under the OTHER columns' picks.

counts_of <- function(opts) {
  stats::setNames(
    vapply(opts, function(o) o$count, integer(1)),
    vapply(opts, function(o) o$value, character(1))
  )
}

narrow_df <- function() {
  data.frame(
    arm = c("A", "A", "B", "B", "C"),
    sex = c("F", "M", "F", NA, ""),
    age = c(30L, 40L, 50L, 60L, 70L),
    flag = c(TRUE, FALSE, TRUE, NA, FALSE),
    stringsAsFactors = FALSE
  )
}

entry <- function(name, values, mode = "multi", table = NULL) {
  out <- list(name = name, mode = mode, values = values)
  if (!is.null(table)) out$table <- table
  out
}

test_that("other columns' picks give each option its row count", {
  st <- list(columns = list(entry("sex", "F")), operator = "&")
  opts <- narrowed_column_values(narrow_df(), "arm", st)
  # Every value stays in the list, in its natural order.
  expect_equal(counts_of(opts), c(A = 1L, B = 1L, C = 0L))
})

test_that("a column never narrows its own list", {
  st <- list(columns = list(entry("arm", "A")), operator = "&")
  opts <- narrowed_column_values(narrow_df(), "arm", st)
  expect_equal(counts_of(opts), c(A = 2L, B = 2L, C = 1L))
})

test_that("no other selection counts the whole input", {
  opts <- narrowed_column_values(narrow_df(), "sex", list(columns = list()))
  expect_equal(
    counts_of(opts),
    c(F = 2L, M = 1L, "<empty>" = 1L, "<NA>" = 1L)
  )
})

test_that("OR on a data frame leaves the lists unnarrowed", {
  st <- list(columns = list(entry("sex", "F")), operator = "|")
  opts <- narrowed_column_values(narrow_df(), "arm", st)
  expect_equal(counts_of(opts), c(A = 2L, B = 2L, C = 1L))
})

test_that("the NA and empty tokens narrow as they filter", {
  st <- list(columns = list(entry("sex", c("<NA>", "<empty>"))))
  opts <- narrowed_column_values(narrow_df(), "arm", st)
  expect_equal(counts_of(opts), c(A = 0L, B = 1L, C = 1L))

  # ... and are counted as options of their own column.
  st <- list(columns = list(entry("arm", c("B", "C"))))
  opts <- narrowed_column_values(narrow_df(), "sex", st)
  expect_equal(
    counts_of(opts),
    c(F = 1L, M = 0L, "<empty>" = 1L, "<NA>" = 1L)
  )
})

test_that("a checked logical include box narrows, an unchecked one does not", {
  checked <- list(columns = list(entry("flag", "TRUE", mode = "single")))
  opts <- narrowed_column_values(narrow_df(), "arm", checked)
  expect_equal(counts_of(opts), c(A = 1L, B = 1L, C = 0L))

  unchecked <- list(columns = list(
    entry("flag", character(), mode = "single")
  ))
  opts <- narrowed_column_values(narrow_df(), "arm", unchecked)
  expect_equal(counts_of(opts), c(A = 2L, B = 2L, C = 1L))
})

test_that("typed values are cast as the filter casts them", {
  st <- list(columns = list(entry("age", c("30", "50"))))
  opts <- narrowed_column_values(narrow_df(), "sex", st)
  expect_equal(
    counts_of(opts),
    c(F = 2L, M = 0L, "<empty>" = 0L, "<NA>" = 0L)
  )
})

test_that("haven labels survive next to the count", {
  df <- data.frame(sex = c(1L, 2L, 1L), arm = c("A", "B", "B"))
  attr(df$sex, "labels") <- c(Male = 1L, Female = 2L)
  st <- list(columns = list(entry("arm", "A")))
  opts <- narrowed_column_values(df, "sex", st)
  expect_equal(opts[[1]], list(value = "1", label = "Male", count = 1L))
  expect_equal(opts[[2]], list(value = "2", label = "Female", count = 0L))
})

test_that("a stale selection is kept and the expression is unchanged", {
  st <- list(
    columns = list(entry("arm", "C"), entry("sex", "M")),
    operator = "&"
  )
  before <- make_filter_block_expr(st$columns, narrow_df(), "&")
  opts <- narrowed_column_values(narrow_df(), "arm", st)
  # C has no rows under sex = M, still listed at 0 and still picked.
  expect_equal(counts_of(opts)[["C"]], 0L)
  expect_identical(st$columns[[1]]$values, "C")
  expect_identical(
    make_filter_block_expr(st$columns, narrow_df(), "&"),
    before
  )
  expect_identical(
    before,
    quote(dplyr::filter(.(data), arm %in% "C" & sex %in% "M"))
  )
})

test_that("an unknown key gives NULL and an unknown other column is ignored", {
  expect_null(narrowed_column_values(narrow_df(), "nope", list()))
  st <- list(columns = list(entry("ghost", "x")))
  opts <- narrowed_column_values(narrow_df(), "arm", st)
  expect_equal(counts_of(opts), c(A = 2L, B = 2L, C = 1L))
})

# dm --------------------------------------------------------------------------

narrow_dm <- function() {
  dm::as_dm(list(
    policies = data.frame(
      policy_id = c("P001", "P002", "P003"),
      status    = c("active", "active", "lapsed"),
      region    = c("N", "S", "S"),
      stringsAsFactors = FALSE
    ),
    claims = data.frame(
      claim_id   = c("C1", "C2", "C3", "C4"),
      policy_id  = c("P001", "P001", "P002", "P003"),
      claim_year = c(2024L, 2025L, 2024L, 2023L),
      stringsAsFactors = FALSE
    )
  ))
}

test_that("on a dm, picks on the same table narrow", {
  skip_if_not_installed("dm")
  st <- list(columns = list(entry("region", "S", table = "policies")))
  opts <- narrowed_column_values(narrow_dm(), "policies.status", st)
  expect_equal(counts_of(opts), c(active = 1L, lapsed = 1L))
  opts <- narrowed_column_values(narrow_dm(), "policies.region", st)
  expect_equal(counts_of(opts), c(N = 1L, S = 2L))
})

test_that("on a dm, picks on another table do not narrow", {
  skip_if_not_installed("dm")
  st <- list(columns = list(entry("claim_year", "2023", table = "claims")))
  opts <- narrowed_column_values(narrow_dm(), "policies.status", st)
  expect_equal(counts_of(opts), c(active = 2L, lapsed = 1L))
  # The claims table narrows by it, cast to integer.
  opts <- narrowed_column_values(narrow_dm(), "claims.policy_id", st)
  expect_equal(counts_of(opts), c(P001 = 0L, P002 = 0L, P003 = 1L))
})

test_that("a lazy dm table narrows by a pushed-down filter and count", {
  skip_if_not_installed("dm")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("dbplyr")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "policies", data.frame(
    policy_id = c("P001", "P002", "P003", "P004"),
    status = c("active", "active", "lapsed", NA),
    region = c("N", "S", "S", "S"),
    stringsAsFactors = FALSE
  ))
  dm_obj <- dm::as_dm(list(policies = dplyr::tbl(con, "policies")))
  st <- list(columns = list(entry("region", "S", table = "policies")))
  opts <- narrowed_column_values(dm_obj, "policies.status", st)
  expect_equal(
    counts_of(opts),
    c(active = 1L, lapsed = 1L, "<NA>" = 1L)
  )
  st <- list(columns = list(entry("region", "N", table = "policies")))
  opts <- narrowed_column_values(dm_obj, "policies.status", st)
  expect_equal(
    counts_of(opts),
    c(active = 1L, lapsed = 0L, "<NA>" = 0L)
  )
})

# server ----------------------------------------------------------------------

test_that("a value request leaves the block's expression untouched", {
  state <- list(
    columns = list(entry("arm", "A"), entry("sex", "F")),
    operator = "&"
  )
  shiny::testServer(
    value_filter_server(state),
    {
      session$flushReact()
      before <- session$returned$expr()
      session$setInputs(filter_input_request_values = list(
        key = "arm", seq = 1L,
        state = list(columns = list(entry("sex", "M")), operator = "&")
      ))
      session$setInputs(filter_input_request_values = "sex")
      session$flushReact()
      expect_identical(session$returned$expr(), before)
      expect_identical(session$returned$state$state(), state)
    },
    args = list(data = shiny::reactive(narrow_df()))
  )
})

# narrow_choices --------------------------------------------------------------

test_that("dropping ruled-out values keeps only those with rows", {
  st <- list(columns = list(entry("sex", "F")), operator = "&")
  opts <- narrowed_column_values(narrow_df(), "arm", st, drop_ruled_out = TRUE)
  expect_equal(counts_of(opts), c(A = 1L, B = 1L))
  # Off, the same request lists every value, the ruled-out one at 0.
  opts <- narrowed_column_values(narrow_df(), "arm", st)
  expect_equal(counts_of(opts), c(A = 1L, B = 1L, C = 0L))
})

test_that("a picked value stays listed even when ruled out", {
  st <- list(
    columns = list(entry("sex", "F"), entry("arm", c("A", "C"))),
    operator = "&"
  )
  opts <- narrowed_column_values(narrow_df(), "arm", st, drop_ruled_out = TRUE)
  expect_equal(counts_of(opts), c(A = 1L, B = 1L, C = 0L))
})

test_that("dropping applies to the NA and empty tokens too", {
  st <- list(columns = list(entry("arm", "A")), operator = "&")
  opts <- narrowed_column_values(narrow_df(), "sex", st, drop_ruled_out = TRUE)
  expect_equal(counts_of(opts), c(F = 1L, M = 1L))
})

test_that("with no other pick, nothing is dropped", {
  opts <- narrowed_column_values(
    narrow_df(), "sex", list(columns = list()), drop_ruled_out = TRUE
  )
  expect_equal(
    counts_of(opts),
    c(F = 2L, M = 1L, "<empty>" = 1L, "<NA>" = 1L)
  )
})

test_that("on a dm, only the same table's picks drop values", {
  skip_if_not_installed("dm")
  st <- list(columns = list(
    entry("region", "N", table = "policies"),
    entry("status", "lapsed", table = "policies")
  ))
  opts <- narrowed_column_values(
    narrow_dm(), "policies.status", st, drop_ruled_out = TRUE
  )
  # "lapsed" has no row in region N but is picked, so it stays.
  expect_equal(counts_of(opts), c(active = 1L, lapsed = 0L))
})

test_that("narrow_choices lists only the values left, and is saved", {
  state <- list(columns = list(entry("sex", "F")), operator = "&")
  shiny::testServer(
    value_filter_server(state, narrow_choices = TRUE),
    {
      sent <- NULL
      root <- session$rootScope()
      root$sendCustomMessage <- function(type, message) {
        if (identical(type, "bi-filter-column-values")) sent <<- message
      }
      session$flushReact()
      before <- session$returned$expr()
      session$setInputs(filter_input_request_values = "arm")
      expect_equal(counts_of(sent$values), c(A = 1L, B = 1L))
      expect_identical(session$returned$expr(), before)
      expect_true(session$returned$state$narrow_choices())
    },
    args = list(data = shiny::reactive(narrow_df()))
  )
})

test_that("the setting survives serialization and is off by default", {
  blk <- new_value_filter_block(narrow_choices = TRUE)
  expect_true(blockr.core::blockr_ser(blk)$payload$narrow_choices)
  restored <- blockr.core::blockr_deser(blockr.core::blockr_ser(blk))
  expect_true(blockr.core::blockr_ser(restored)$payload$narrow_choices)
  expect_false(
    blockr.core::blockr_ser(new_value_filter_block())$payload$narrow_choices
  )
  # The drill filter has no such setting.
  expect_null(
    blockr.core::blockr_ser(new_drill_filter_block())$payload$narrow_choices
  )
})

# count_distinct --------------------------------------------------------------

visits_df <- function() {
  data.frame(
    id = c("S1", "S1", "S2", "S2", "S3", "S3", NA),
    param = c("ALB", "ALB", "ALB", "ANC", "ALB", "ALB", "ALB"),
    type = c("Sched", "Sched", "Sched", "Sched", "Unsched", "Unsched", "Sched"),
    stringsAsFactors = FALSE
  )
}

test_that("count_distinct counts ids, not rows", {
  st <- list(columns = list(entry("param", "ALB")), operator = "&")
  rows <- narrowed_column_values(visits_df(), "type", st)
  expect_equal(counts_of(rows), c(Sched = 4L, Unsched = 2L))
  ids <- narrowed_column_values(visits_df(), "type", st, count_distinct = "id")
  # S1 twice and S2 once are two subjects; the row without an id counts none.
  expect_equal(counts_of(ids), c(Sched = 2L, Unsched = 1L))
})

test_that("count_distinct and dropping work together", {
  st <- list(columns = list(entry("param", "ANC")), operator = "&")
  opts <- narrowed_column_values(
    visits_df(), "type", st, drop_ruled_out = TRUE, count_distinct = "id"
  )
  expect_equal(counts_of(opts), c(Sched = 1L))
})

test_that("count_distinct counts the NA and empty tokens by id too", {
  df <- data.frame(
    id = c("S1", "S1", "S2", "S3"),
    sex = c(NA, NA, "", ""),
    stringsAsFactors = FALSE
  )
  opts <- narrowed_column_values(df, "sex", list(columns = list()),
                                 count_distinct = "id")
  expect_equal(counts_of(opts), c("<empty>" = 2L, "<NA>" = 1L))
})

test_that("count_distinct falls back to rows without the column", {
  st <- list(columns = list(entry("sex", "F")), operator = "&")
  opts <- narrowed_column_values(narrow_df(), "arm", st, count_distinct = "id")
  expect_equal(counts_of(opts), c(A = 1L, B = 1L, C = 0L))
  # The id column itself counts rows: each id is one subject anyway.
  opts <- narrowed_column_values(visits_df(), "id", list(columns = list()),
                                 count_distinct = "id")
  expect_equal(counts_of(opts), c(S1 = 2L, S2 = 2L, S3 = 2L, "<NA>" = 1L))
})

test_that("count_distinct on a dm counts tables that have the column", {
  skip_if_not_installed("dm")
  st <- list(columns = list(entry("claim_year", "2024", table = "claims")))
  opts <- narrowed_column_values(narrow_dm(), "claims.claim_year", list(),
                                 count_distinct = "policy_id")
  expect_equal(counts_of(opts), c("2023" = 1L, "2024" = 2L, "2025" = 1L))
  # policies has policy_id as its key: one row per id, so the same as rows.
  opts <- narrowed_column_values(narrow_dm(), "policies.status", list(),
                                 count_distinct = "policy_id")
  expect_equal(counts_of(opts), c(active = 2L, lapsed = 1L))
})

test_that("count_distinct on a lazy table is pushed down", {
  skip_if_not_installed("dm")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("dbplyr")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "lb", visits_df())
  dm_obj <- dm::as_dm(list(lb = dplyr::tbl(con, "lb")))
  st <- list(columns = list(entry("param", "ALB", table = "lb")))
  opts <- narrowed_column_values(dm_obj, "lb.type", st, count_distinct = "id")
  expect_equal(counts_of(opts), c(Sched = 2L, Unsched = 1L))
})

test_that("count_distinct is saved, and NULL by default", {
  blk <- new_value_filter_block(count_distinct = "USUBJID")
  expect_identical(blockr.core::blockr_ser(blk)$payload$count_distinct, "USUBJID")
  restored <- blockr.core::blockr_deser(blockr.core::blockr_ser(blk))
  expect_identical(
    blockr.core::blockr_ser(restored)$payload$count_distinct, "USUBJID"
  )
  expect_null(blockr.core::blockr_ser(new_value_filter_block())$payload$count_distinct)
  shiny::testServer(
    value_filter_server(
      list(columns = list(entry("param", "ALB")), operator = "&"),
      count_distinct = "id"
    ),
    {
      sent <- NULL
      root <- session$rootScope()
      root$sendCustomMessage <- function(type, message) {
        if (identical(type, "bi-filter-column-values")) sent <<- message
      }
      session$flushReact()
      session$setInputs(filter_input_request_values = "type")
      expect_equal(counts_of(sent$values), c(Sched = 2L, Unsched = 1L))
      expect_identical(session$returned$state$count_distinct(), "id")
    },
    args = list(data = shiny::reactive(visits_df()))
  )
})
