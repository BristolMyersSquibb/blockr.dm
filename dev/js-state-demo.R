# The dm blocks on js-state blockr. Run with the js-state library:
#   _worktrees/js-state-run/run.sh dev/js-state-demo.R
wt <- "/Users/christophsax/git/blockr/_worktrees"
pkgload::load_all(file.path(wt, "js-state-core"), quiet = TRUE)
pkgload::load_all(file.path(wt, "js-state-dm"), quiet = TRUE)
options(shiny.port = as.integer(Sys.getenv("PORT", "4317")),
        shiny.launch.browser = FALSE, shiny.host = "127.0.0.1")
board <- new_board(
  blocks = c(
    a = new_dm_example_block("bi_star_schema"),
    b = new_dm_select_block(tables = c("orders", "customers", "products")),
    c = new_dm_pull_block(table = "orders")
  ),
  links = c(ab = new_link("a", "b", "data"), bc = new_link("b", "c", "data")),
  id = "dm-demo"
)
shiny::runApp(serve(board))
