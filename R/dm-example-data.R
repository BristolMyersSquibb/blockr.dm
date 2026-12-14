# -- Choices & dispatch -------------------------------------------------------

dm_example_choices <- function() {
  # selectInput uses names as display labels, values as what's sent to server
  choices <- c("BI Star Schema" = "bi_star_schema")

  if (requireNamespace("nycflights13", quietly = TRUE)) {
    choices[["NYC Flights (nycflights13)"]] <- "nycflights13"
  }
  if (requireNamespace("insuranceData", quietly = TRUE)) {
    choices[["Insurance (insuranceData)"]] <- "insurancedata"
  }

  choices
}

#' Get a quoted expression for a dm example
#'
#' @param id Character, the dataset ID.
#' @return A quoted R expression that evaluates to a `dm` object.
#' @keywords internal
dm_example_expr <- function(id) {
  switch(id,
    bi_star_schema = bi_star_schema_expr(),
    nycflights13 = nycflights13_expr(),
    insurancedata = insurancedata_expr(),
    stop("Unknown dm example: ", id)
  )
}

# -- Expression builders ------------------------------------------------------

bi_star_schema_expr <- function() {
  quote(local({
    categories <- data.frame(
      category_id = 1:5,
      category_name = c("Electronics", "Clothing", "Food", "Books", "Sports"),
      stringsAsFactors = FALSE
    )

    products <- data.frame(
      product_id = 1:12,
      product_name = c(
        "Laptop", "Phone", "Tablet",
        "T-Shirt", "Jacket", "Sneakers",
        "Coffee", "Bread", "Cheese",
        "Novel", "Textbook",
        "Basketball"
      ),
      category_id = c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L, 3L, 4L, 4L, 5L),
      unit_price = c(999, 699, 449, 25, 89, 120, 12, 4, 8, 15, 65, 30),
      stringsAsFactors = FALSE
    )

    customers <- data.frame(
      customer_id = 1:8,
      name = c("Alice", "Bob", "Carol", "David",
               "Eve", "Frank", "Grace", "Hank"),
      city = c("New York", "Chicago", "Boston", "Denver",
               "Seattle", "Miami", "Portland", "Austin"),
      segment = c(
        "Consumer", "Business", "Consumer", "Enterprise",
        "Consumer", "Business", "Enterprise", "Consumer"
      ),
      stringsAsFactors = FALSE
    )

    set.seed(42)
    n_orders <- 45L
    orders <- data.frame(
      order_id = seq_len(n_orders),
      customer_id = sample(1:8, n_orders, replace = TRUE),
      product_id = sample(1:12, n_orders, replace = TRUE),
      quantity = sample(1:5, n_orders, replace = TRUE),
      order_date = as.Date("2024-01-01") +
        sample(0:364, n_orders, replace = TRUE),
      stringsAsFactors = FALSE
    )
    orders$amount <-
      orders$quantity * products$unit_price[orders$product_id]

    result <- dm::dm(
      categories = categories,
      products = products,
      customers = customers,
      orders = orders
    )
    result <- dm::dm_add_pk(result, categories, category_id)
    result <- dm::dm_add_pk(result, products, product_id)
    result <- dm::dm_add_pk(result, customers, customer_id)
    result <- dm::dm_add_pk(result, orders, order_id)
    result <- dm::dm_add_fk(result, products, category_id, categories)
    result <- dm::dm_add_fk(result, orders, customer_id, customers)
    result <- dm::dm_add_fk(result, orders, product_id, products)
    result
  }))
}

nycflights13_expr <- function() {
  quote(dm::dm_nycflights13(cycle = FALSE))
}

insurancedata_expr <- function() {
  quote(local({
    load_ins <- function(name) {
      env <- new.env(parent = emptyenv())
      utils::data(list = name, package = "insuranceData", envir = env)
      env[[name]]
    }
    dm::dm(
      dataCar = load_ins("dataCar"),
      dataOhlsson = load_ins("dataOhlsson"),
      AutoClaims = load_ins("AutoClaims"),
      AutoBi = load_ins("AutoBi"),
      AutoCollision = load_ins("AutoCollision"),
      SingaporeAuto = load_ins("SingaporeAuto"),
      ClaimsLong = load_ins("ClaimsLong"),
      IndustryAuto = load_ins("IndustryAuto"),
      WorkersComp = load_ins("WorkersComp")
    )
  }))
}
