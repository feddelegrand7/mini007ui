# Models: every model seen in the recorded LLM calls, with its usage and
# price. Prices set here are saved in the store (see prices.R) and used for
# the cost of new calls; they can also fill in the cost of past calls.

mod_models_ui <- function(id) {
  ns <- shiny::NS(id)
  tagList(
    div(
      class = "m7-page-head",
      div(
        tags$h4("Models & prices"),
        tags$p("Every model your agents called. Set a price for the models ellmer has none for, so their calls get a cost.")
      ),
      shiny::actionButton(ns("add"), "Add a price", icon = shiny::icon("plus"),
                          class = "btn-sm btn-primary")
    ),
    shiny::uiOutput(ns("notice")),
    bslib::card(bslib::card_body(shiny::uiOutput(ns("table"))))
  )
}

mod_models_server <- function(id, store, revision) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    models <- shiny::reactive({
      revision()
      models_table(store)
    })

    output$notice <- shiny::renderUI({
      if (!has_price_registry()) {
        return(div(
          class = "alert alert-warning",
          shiny::icon("triangle-exclamation"),
          " The installed mini007 has no price registry (it needs mini007 >= 0.6.0): prices set here fill in the cost of past calls, but new calls are only priced by ellmer."
        ))
      }
      m <- models()
      n <- sum(m$unpriced, na.rm = TRUE)
      if (n > 0) {
        div(
          class = "alert alert-warning",
          shiny::icon("coins"),
          sprintf(" %s LLM call(s) have no cost: %s %s no price. Set one below.",
                  fmt_count(n), paste(m$model[m$unpriced > 0], collapse = ", "),
                  if (sum(m$unpriced > 0) == 1L) "has" else "have")
        )
      }
    })

    output$table <- shiny::renderUI(models_table_ui(models(), ns("row_action")))

    # The price being edited: list(model, provider, unpriced) or NULL for a
    # new one.
    editing <- shiny::reactiveVal(NULL)

    show_price_dialog <- function(row = NULL) {
      editing(row)
      price <- row$price
      unpriced <- row$unpriced %||% 0
      shiny::showModal(shiny::modalDialog(
        title = if (is.null(row)) "Add a price" else paste("Price of", row$model),
        size = "m", easyClose = TRUE,
        if (is.null(row)) shiny::textInput(ns("p_model"), "Model", placeholder = "e.g. gpt-5.6", width = "100%"),
        shiny::textInput(
          ns("p_provider"), "Provider (optional)", width = "100%",
          value = if (!is.null(price) && !is.na(price$provider)) price$provider else "",
          placeholder = "any provider"
        ),
        div(
          class = "m7-price-grid",
          shiny::numericInput(ns("p_input"), "Input", value = price$input %||% NA, min = 0, step = 0.01, width = "100%"),
          shiny::numericInput(ns("p_output"), "Output", value = price$output %||% NA, min = 0, step = 0.01, width = "100%"),
          shiny::numericInput(ns("p_cached"), "Cached input", value = price$cached_input %||% NA, min = 0, step = 0.01, width = "100%")
        ),
        tags$p(class = "m7-muted", "USD per million tokens. Leave the cached input price empty to charge cached tokens at the input price."),
        if (unpriced > 0) {
          shiny::checkboxInput(
            ns("p_backfill"), value = TRUE, width = "100%",
            sprintf("Also fill in the cost of the %s past call(s) recorded without one", fmt_count(unpriced))
          )
        },
        footer = tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("p_save"), "Save price", class = "btn-primary")
        )
      ))
    }

    shiny::observeEvent(input$add, show_price_dialog(NULL))

    shiny::observeEvent(input$row_action, {
      act <- input$row_action
      m <- models()
      row <- m[m$model == act$key, , drop = FALSE]
      if (nrow(row) == 0L) return()
      row <- as.list(row[1L, ])
      row$price <- if (!is.na(row$price_input)) {
        list(provider = row$price_provider, input = row$price_input,
             output = row$price_output, cached_input = row$price_cached)
      }
      if (identical(act$action, "edit")) {
        show_price_dialog(row)
      } else if (identical(act$action, "delete")) {
        delete_price(store, row$model, provider = row$price_provider)
        shiny::showNotification(sprintf("Removed the price of %s.", row$model), duration = 3)
      }
    })

    shiny::observeEvent(input$p_save, {
      row <- editing()
      model <- if (is.null(row)) trimws(input$p_model %||% "") else row$model
      provider <- trimws(input$p_provider %||% "")
      cached <- input$p_cached
      res <- tryCatch({
        old <- row$price
        # A price moved to another provider replaces the old one.
        old_provider <- if (is.null(old) || is.na(old$provider)) "" else old$provider
        if (!is.null(old) && !identical(old_provider, provider)) {
          delete_price(store, model, provider = old$provider)
        }
        save_price(store, model, input = input$p_input, output = input$p_output,
                   cached_input = if (is.null(cached) || is.na(cached)) NA else cached,
                   provider = provider)
        n <- if (isTRUE(input$p_backfill)) {
          backfill_costs(store, model, input$p_input, input$p_output,
                         provider = if (nzchar(provider)) provider else NA)
        } else 0L
        n
      }, error = function(e) e)
      if (inherits(res, "error")) {
        shiny::showNotification(conditionMessage(res), type = "error")
        return()
      }
      shiny::removeModal()
      shiny::showNotification(
        sprintf("Saved the price of %s%s.", model,
                if (res > 0) sprintf(" and filled in the cost of %s past call(s)", fmt_count(res)) else ""),
        duration = 4
      )
    })
  })
}

# One row per model: the models seen in LLM calls and the models priced in
# the store, with the price that applies to each.
models_table <- function(store) {
  usage <- model_usage(store)
  stored <- store_prices(store)
  registry <- registry_prices()
  all_models <- unique(c(usage$model, stored$model))
  if (!length(all_models)) return(data.frame())
  rows <- lapply(all_models, function(model) {
    u <- usage[usage$model == model, , drop = FALSE]
    provider <- if (nrow(u)) u$provider[[1L]] else NA_character_
    s <- registered_price(stored, provider, model)
    r <- if (is.null(s)) registered_price(registry, provider, model)
    p <- s %||% r
    data.frame(
      model = model, provider = provider,
      calls = if (nrow(u)) u$calls[[1L]] else 0,
      input_tokens = if (nrow(u)) u$input_tokens[[1L]] else NA_real_,
      output_tokens = if (nrow(u)) u$output_tokens[[1L]] else NA_real_,
      cost = if (nrow(u)) u$cost[[1L]] else NA_real_,
      unpriced = if (nrow(u)) u$unpriced[[1L]] else 0,
      price_source = if (!is.null(s)) "saved" else if (!is.null(r)) "session" else
        if (nrow(u) && u$unpriced[[1L]] == 0 && u$calls[[1L]] > 0) "ellmer" else "missing",
      price_provider = if (!is.null(p)) p$provider[[1L]] else NA_character_,
      price_input = if (!is.null(p)) p$input[[1L]] else NA_real_,
      price_output = if (!is.null(p)) p$output[[1L]] else NA_real_,
      price_cached = if (!is.null(p)) p$cached_input[[1L]] else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

models_table_ui <- function(m, action_input) {
  if (!nrow(m)) {
    return(empty_state(
      "No models yet",
      tags$p("Models show up here once an instrumented agent makes an LLM call. You can also add a price ahead of time."),
      icon = "microchip"
    ))
  }
  fmt_price <- function(x) if (is.na(x)) dash else paste0("$", format(x, drop0trailing = TRUE))
  source_badge <- function(src) {
    switch(
      src,
      saved = span(class = "m7-badge m7-status-ok", title = "Saved in this store and used for new calls", "saved"),
      session = span(class = "m7-badge m7-status-running", title = "Set with mini007::set_prices() in this R session", "session"),
      ellmer = span(class = "m7-badge m7-status-unknown", title = "Priced by ellmer's built-in table", "ellmer"),
      span(class = "m7-badge m7-status-paused", title = "Neither ellmer nor mini007 has a price for this model", "missing")
    )
  }
  button <- function(key, action, icon, title, class = "btn-outline-secondary") {
    tags$button(
      type = "button", class = paste("btn btn-sm", class), title = title,
      `data-action-input` = action_input, `data-key` = key, `data-action` = action,
      shiny::icon(icon)
    )
  }
  tags$table(
    class = "m7-table m7-models",
    tags$thead(tags$tr(
      tags$th("Model"), tags$th(class = "num", "Calls"), tags$th(class = "num", "Tokens in / out"),
      tags$th(class = "num", "Cost"), tags$th("Price / 1M tokens"), tags$th("Source"), tags$th("")
    )),
    tags$tbody(lapply(seq_len(nrow(m)), function(i) {
      r <- m[i, ]
      tags$tr(
        tags$td(
          tags$strong(r$model),
          if (!is.na(r$provider)) div(class = "m7-hbar-sub", r$provider)
        ),
        tags$td(class = "num", fmt_count(r$calls)),
        tags$td(class = "num", paste(fmt_count(r$input_tokens), "/", fmt_count(r$output_tokens))),
        tags$td(
          class = "num", fmt_cost(r$cost),
          if (r$unpriced > 0) div(class = "m7-hbar-sub m7-text-warn",
                                  sprintf("%s call(s) without cost", fmt_count(r$unpriced)))
        ),
        tags$td(
          if (!is.na(r$price_input)) {
            span(sprintf("%s in \u00b7 %s out", fmt_price(r$price_input), fmt_price(r$price_output)),
                 if (!is.na(r$price_cached)) div(class = "m7-hbar-sub", paste(fmt_price(r$price_cached), "cached")),
                 if (!is.na(r$price_provider)) div(class = "m7-hbar-sub", paste("for", r$price_provider)))
          } else dash
        ),
        tags$td(source_badge(r$price_source)),
        tags$td(
          class = "text-end text-nowrap",
          button(r$model, "edit", if (is.na(r$price_input) || r$price_source != "saved") "plus" else "pen",
                 if (r$price_source == "saved") "Edit the price" else "Set a price",
                 class = if (r$price_source == "missing") "btn-primary" else "btn-outline-secondary"),
          if (r$price_source == "saved") button(r$model, "delete", "trash-can", "Remove the price", "btn-outline-danger ms-1")
        )
      )
    }))
  )
}
