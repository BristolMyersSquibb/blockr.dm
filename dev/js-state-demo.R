# The dm blocks on js-state blockr. Run with the js-state library:
#   _worktrees/js-state-run/run.sh dev/js-state-demo.R
wt <- "/Users/christophsax/git/blockr/_worktrees"
pkgload::load_all(file.path(wt, "js-state-core"), quiet = TRUE)
pkgload::load_all(file.path(wt, "js-state-dm"), quiet = TRUE)
options(shiny.port = as.integer(Sys.getenv("PORT", "4317")),
        shiny.launch.browser = FALSE, shiny.host = "127.0.0.1")
options(dm.use_igraph = FALSE)
cdisc <- paste(
  "local({",
  "  tbls <- list(adsl = pharmaverseadam::adsl, adae = pharmaverseadam::adae)",
  "  d <- do.call(dm::dm, tbls)",
  "  d <- dm::dm_add_pk(d, adsl, USUBJID)",
  "  dm::dm_add_fk(d, adae, USUBJID, adsl)",
  "})",
  sep = "\n"
)
board <- new_board(
  blocks = c(
    p = new_static_block(cdisc, block_name = "CDISC"),
    q = new_crossfilter_block(
      active_dims = list(adsl = c("SEX", "RACE"), adae = "AESEV"),
      featured = c("SEX", "RACE", "ARM"), pinned = "ARM",
      block_name = "Population"
    ),
    a = new_dm_example_block("bi_star_schema"),
    b = new_dm_select_block(tables = c("orders", "customers", "products")),
    c = new_dm_pull_block(table = "orders"),
    f = new_value_filter_block(state = list(columns = list(
      list(name = "segment", table = "customers", mode = "multi",
           values = c("Consumer", "Business"))
    ))),
    g = new_dm_flatten_block(start_table = "orders", include_tables = "customers",
                             recursive = FALSE),
    h = new_value_filter_block(state = list(
      columns = "quantity", modes = list(quantity = "single"),
      values = list(quantity = "3")
    )),
    x = new_crossfilter_block(
      active_dims = list(customers = c("segment", "city"),
                         products = "unit_price"),
      filters = list(customers = list(segment = "Consumer")),
      featured = c("segment", "city"), pinned = "segment"
    ),
    d = new_drill_filter_block(state = list(columns = list(
      list(name = "customer_id", mode = "multi", values = c("1", "2")),
      list(name = "order_year", mode = "multi", values = "2024")
    )))
  ),
  links = c(
    ab = new_link("a", "b", "data"), bc = new_link("b", "c", "data"),
    af = new_link("a", "f", "data"), fg = new_link("f", "g", "data"),
    gh = new_link("g", "h", "data"), ad = new_link("a", "d", "data"),
    ax = new_link("a", "x", "data"),
    pq = new_link("p", "q", "data")
  ),
  id = "dm-demo"
)
shiny::runApp(serve(board))
