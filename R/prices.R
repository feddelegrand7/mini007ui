# Model prices. mini007 owns the price registry (mini007::set_prices()) that
# agents and the tracer use to compute costs; mini007ui keeps the prices set
# from the app in the store, so that they persist across sessions and are
# shared with every R process using the same store file, and pushes them
# into mini007's registry.

# Prices saved in the store. `provider` is NA for "any provider".
store_prices <- function(store) {
  out <- db_query(store, "
    SELECT provider, model, input, output, cached_input, updated_at
      FROM prices
     ORDER BY model, provider")
  out$provider[!nzchar(out$provider)] <- NA_character_
  out
}

save_price <- function(store, model, input, output, cached_input = NA, provider = NA) {
  model <- trimws(model)
  provider <- if (is.null(provider) || is.na(provider) || !nzchar(trimws(provider))) "" else trimws(provider)
  if (!nzchar(model)) stop("The model name is empty.", call. = FALSE)
  for (p in list(input, output)) {
    if (!is.numeric(p) || length(p) != 1L || is.na(p) || p < 0) {
      stop("Input and output prices must be non-negative numbers.", call. = FALSE)
    }
  }
  if (!is.null(cached_input) && !is.na(cached_input) && cached_input < 0) {
    stop("The cached input price must be a non-negative number.", call. = FALSE)
  }
  db_exec(store, "
    INSERT INTO prices (provider, model, input, output, cached_input, updated_at)
    VALUES (?, ?, ?, ?, ?, ?)
    ON CONFLICT (provider, model) DO UPDATE SET
      input = excluded.input, output = excluded.output,
      cached_input = excluded.cached_input, updated_at = excluded.updated_at",
    list(provider, model, input, output, cached_input, now_ts()))
  sync_prices(store, force = TRUE)
  invisible(NULL)
}

delete_price <- function(store, model, provider = NA) {
  provider <- if (is.null(provider) || is.na(provider)) "" else provider
  db_exec(store, "DELETE FROM prices WHERE provider = ? AND model = ?", list(provider, model))
  sync_prices(store, force = TRUE)
  invisible(NULL)
}

# Fill in the cost of past LLM calls to `model` that were recorded without
# one, from their token counts. Cached input tokens are not recorded, so they
# are not charged. Returns the number of calls updated.
backfill_costs <- function(store, model, input, output, provider = NA) {
  provider_clause <- if (is.null(provider) || is.na(provider) || !nzchar(provider)) ""
                     else " AND LOWER(provider) = LOWER(?)"
  params <- list(input, output, now_ts(), model)
  if (nzchar(provider_clause)) params <- c(params, list(provider))
  db_exec(store, paste0("
    UPDATE observations
       SET cost = (COALESCE(input_tokens, 0) * ? + COALESCE(output_tokens, 0) * ?) / 1e6,
           updated_at = ?
     WHERE type = 'generation' AND cost IS NULL AND model = ?
       AND (input_tokens IS NOT NULL OR output_tokens IS NOT NULL)", provider_clause), params)
}

# Push the store's prices into mini007's registry. Prices that mini007ui
# pushed earlier and that were since removed from the store are removed from
# the registry too; prices set with mini007::set_prices() in the console are
# left alone unless the store has a price for the same model. Cheap when
# nothing changed: called before every traced LLM call.
sync_prices <- function(store = get_store(), force = FALSE) {
  if (!has_price_registry()) return(invisible(FALSE))
  stamp <- price_stamp(store)
  if (!force && identical(.state$price_sync[[store$path]], stamp)) return(invisible(FALSE))
  prices <- store_prices(store)
  set_prices <- mini007_fn("set_prices")
  clear_prices <- mini007_fn("clear_prices")
  pushed <- .state$pushed_prices %||% list()
  keys <- price_keys(prices$provider, prices$model)
  for (old in setdiff(names(pushed), keys)) {
    p <- pushed[[old]]
    clear_prices(p$model, provider = if (!is.na(p$provider)) p$provider)
  }
  pushed <- list()
  for (i in seq_len(nrow(prices))) {
    set_prices(
      prices$model[[i]], input = prices$input[[i]], output = prices$output[[i]],
      cached_input = prices$cached_input[[i]],
      provider = if (!is.na(prices$provider[[i]])) prices$provider[[i]]
    )
    pushed[[keys[[i]]]] <- list(model = prices$model[[i]], provider = prices$provider[[i]])
  }
  .state$pushed_prices <- pushed
  .state$price_sync[[store$path]] <- stamp
  invisible(TRUE)
}

price_stamp <- function(store) {
  res <- db_query(store, "SELECT COUNT(*) AS n, COALESCE(MAX(updated_at), 0) AS upd FROM prices")
  paste(res$n, res$upd, sep = ":")
}

price_keys <- function(provider, model) {
  paste(tolower(ifelse(is.na(provider), "", provider)), model, sep = "\r")
}

# One row per model seen in the recorded LLM calls, with its usage and the
# number of calls that have tokens but no cost (ellmer had no price for it).
model_usage <- function(store) {
  db_query(store, "
    SELECT model, MAX(provider) AS provider, COUNT(*) AS calls,
           SUM(input_tokens) AS input_tokens, SUM(output_tokens) AS output_tokens,
           SUM(cost) AS cost,
           SUM(cost IS NULL AND (input_tokens IS NOT NULL OR output_tokens IS NOT NULL)) AS unpriced
      FROM observations
     WHERE type = 'generation' AND model IS NOT NULL
     GROUP BY model
     ORDER BY calls DESC")
}

# mini007 >= 0.6.0 has a price registry (set_prices(), get_prices(),
# clear_prices()); older versions only have ellmer's prices.
has_price_registry <- function() {
  all(c("set_prices", "get_prices", "clear_prices") %in% getNamespaceExports("mini007"))
}

mini007_fn <- function(name) getExportedValue("mini007", name)

# mini007's registered prices, or an empty table.
registry_prices <- function() {
  if (has_price_registry()) return(mini007_fn("get_prices")())
  data.frame(provider = character(), model = character(), input = numeric(),
             output = numeric(), cached_input = numeric(), stringsAsFactors = FALSE)
}

# The registered price of an ellmer chat's model, or NULL.
chat_price <- function(chat) {
  registry <- registry_prices()
  if (!nrow(registry)) return(NULL)
  info <- object_info(chat)
  if (!is_scalar_string(info$model)) return(NULL)
  row <- registered_price(registry, info$provider, info$model)
  if (is.null(row)) NULL else as.list(row)
}

# Cost in USD of one turn's tokens, c(input, output, cached_input), where
# `input` excludes the cached tokens (ellmer's convention). Cached tokens are
# charged at the input price when no cached price is set.
tokens_cost <- function(tokens, price) {
  tokens <- c(as.numeric(tokens), 0, 0, 0)[1:3]
  tokens[is.na(tokens)] <- 0
  cached <- price$cached_input
  if (is.null(cached) || is.na(cached)) cached <- price$input
  sum(tokens * c(price$input, price$output, cached)) / 1e6
}

# The registered price that applies to a model, as mini007 would pick it.
registered_price <- function(registry, provider, model) {
  rows <- registry[registry$model == model, , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  exact <- if (!is.na(provider %||% NA)) which(tolower(rows$provider) == tolower(provider)) else integer()
  pick <- c(exact, which(is.na(rows$provider)))
  if (length(pick)) rows[pick[[1L]], , drop = FALSE]
}
