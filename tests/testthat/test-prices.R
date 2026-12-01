skip_if_no_price_registry <- function() {
  if (!mini007ui:::has_price_registry()) {
    testthat::skip("installed mini007 has no price registry (set_prices())")
  }
}

# Start each test from an empty price registry (mini007's is global).
reset_prices <- function() {
  if (mini007ui:::has_price_registry()) mini007ui:::mini007_fn("clear_prices")()
  state <- mini007ui:::.state
  state$pushed_prices <- NULL
  state$price_sync <- NULL
}

unpriced_agent <- function(model = "brand-new-model") {
  new_agent("pricey", chat = mock_chat(model = model, price = c(NA, NA)))
}

test_that("prices are saved in the store, synced to mini007 and removed", {
  skip_if_no_price_registry()
  reset_prices()
  store <- fresh_store()
  mini007ui:::save_price(store, "m1", input = 1, output = 2)
  mini007ui:::save_price(store, "m2", input = 3, output = 4, cached_input = 0.5, provider = "OpenAI")
  saved <- mini007ui:::store_prices(store)
  expect_equal(saved$model, c("m1", "m2"))
  expect_true(is.na(saved$provider[[1]]))
  registry <- mini007::get_prices()
  expect_setequal(registry$model, c("m1", "m2"))

  # Saving again replaces the price.
  mini007ui:::save_price(store, "m1", input = 10, output = 20)
  expect_equal(mini007::get_prices()$input[mini007::get_prices()$model == "m1"], 10)

  mini007ui:::delete_price(store, "m1")
  expect_equal(mini007::get_prices()$model, "m2")
  expect_error(mini007ui:::save_price(store, "m3", input = -1, output = 1), "non-negative")
  expect_error(mini007ui:::save_price(store, " ", input = 1, output = 1), "empty")
})

test_that("prices set in the console are kept by the sync", {
  skip_if_no_price_registry()
  reset_prices()
  store <- fresh_store()
  mini007::set_prices("console-model", input = 1, output = 1)
  mini007ui:::save_price(store, "store-model", input = 2, output = 2)
  mini007ui:::delete_price(store, "store-model")
  expect_equal(mini007::get_prices()$model, "console-model")
})

test_that("a registered price gives a cost to calls of a model ellmer cannot price", {
  skip_if_no_price_registry()
  reset_prices()
  fresh_store()
  agent <- unpriced_agent()
  instrument(agent)
  suppressMessages(agent$invoke("hello"))
  expect_true(is.na(get_traces()$cost[[1]]))

  mini007ui:::save_price(get_store(), "brand-new-model", input = 2, output = 8)
  suppressMessages(agent$invoke("again"))
  trace <- get_trace(get_traces()$trace_id[[1]])
  gen <- trace[trace$type == "generation", ]
  expected <- (gen$input_tokens * 2 + gen$output_tokens * 8) / 1e6
  expect_equal(gen$cost, expected)
})

test_that("backfill_costs() fills in past calls without a cost only", {
  reset_prices()
  store <- fresh_store()
  agent <- unpriced_agent()
  instrument(agent)
  suppressMessages({
    agent$invoke("one")
    agent$invoke("two")
  })
  usage <- mini007ui:::model_usage(store)
  expect_equal(usage$unpriced, 2)
  expect_equal(nrow(mini007ui:::dashboard_unpriced(store)), 1L)

  n <- mini007ui:::backfill_costs(store, "brand-new-model", input = 1, output = 1)
  expect_equal(n, 2)
  expect_equal(mini007ui:::model_usage(store)$unpriced, 0)
  expect_equal(mini007ui:::backfill_costs(store, "brand-new-model", input = 5, output = 5), 0)
  expect_equal(nrow(mini007ui:::dashboard_unpriced(store)), 0L)
})

test_that("models_table() lists used and priced models with their price source", {
  reset_prices()
  store <- fresh_store()
  a <- unpriced_agent()
  b <- new_agent("cheap", chat = mock_chat(model = "mock-mini"))
  instrument(list(a, b))
  suppressMessages({
    a$invoke("hi")
    b$invoke("hi")
  })
  m <- mini007ui:::models_table(store)
  expect_equal(m$price_source[m$model == "brand-new-model"], "missing")
  expect_equal(m$price_source[m$model == "mock-mini"], "ellmer")

  mini007ui:::save_price(store, "future-model", input = 1, output = 2)
  m <- mini007ui:::models_table(store)
  expect_equal(m$price_source[m$model == "future-model"], "saved")
  expect_equal(m$calls[m$model == "future-model"], 0)
  expect_match(as.character(mini007ui:::models_table_ui(m, "x")), "future-model")
})

test_that("the Models page saves a price and fills in past costs", {
  reset_prices()
  store <- fresh_store()
  agent <- unpriced_agent()
  instrument(agent)
  suppressMessages(agent$invoke("hi"))
  revision <- shiny::reactive(mini007ui:::store_revision(store))
  shiny::testServer(mini007ui:::mod_models_server, args = list(store = store, revision = revision), {
    if (mini007ui:::has_price_registry()) {
      expect_match(as.character(output$notice$html), "brand-new-model")
    }
    session$setInputs(row_action = list(key = "brand-new-model", action = "edit"))
    session$setInputs(p_provider = "", p_input = 1, p_output = 4, p_cached = NA, p_backfill = TRUE)
    session$setInputs(p_save = 1)
    expect_equal(mini007ui:::store_prices(store)$model, "brand-new-model")
    expect_equal(mini007ui:::model_usage(store)$unpriced, 0)
    session$setInputs(row_action = list(key = "brand-new-model", action = "delete"))
    expect_equal(nrow(mini007ui:::store_prices(store)), 0L)
  })
})

test_that("tokens_cost() charges cached tokens at the cached or input price", {
  price <- list(input = 2, output = 10, cached_input = NA)
  expect_equal(mini007ui:::tokens_cost(c(1e6, 1e6, 1e6), price), 2 + 10 + 2)
  price$cached_input <- 0.5
  expect_equal(mini007ui:::tokens_cost(c(1e6, 0, 1e6), price), 2.5)
  expect_equal(mini007ui:::tokens_cost(c(1e6, 1e6), price), 12)
})

reset_prices()
