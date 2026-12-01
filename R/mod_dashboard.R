# Dashboard: KPIs and breakdowns of the recorded traces.

mod_dashboard_ui <- function(id) {
  ns <- shiny::NS(id)
  tagList(
    div(
      class = "m7-page-head",
      div(tags$h4("Overview"), tags$p("Everything your instrumented agents did, at a glance.")),
      div(class = "m7-segment", shiny::radioButtons(
        ns("range"), NULL,
        choices = c("24 h" = "1", "7 days" = "7", "30 days" = "30", "All" = "all"),
        selected = "all", inline = TRUE
      ))
    ),
    shiny::uiOutput(ns("unpriced")),
    shiny::uiOutput(ns("kpis")),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(bslib::card_header("Traces over time"), bslib::card_body(shiny::uiOutput(ns("timeline")))),
      bslib::card(bslib::card_header("Cost by model"), bslib::card_body(shiny::uiOutput(ns("by_model"))))
    ),
    bslib::layout_columns(
      col_widths = c(8, 4),
      bslib::card(bslib::card_header("LLM usage by agent"), bslib::card_body(shiny::uiOutput(ns("by_agent")))),
      bslib::card(bslib::card_header("Scores"), bslib::card_body(shiny::uiOutput(ns("scores"))))
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(bslib::card_header("Recent errors"), bslib::card_body(shiny::uiOutput(ns("errors")))),
      bslib::card(bslib::card_header("Slowest traces"), bslib::card_body(shiny::uiOutput(ns("slowest"))))
    )
  )
}

mod_dashboard_server <- function(id, store, revision, navigate) {
  shiny::moduleServer(id, function(input, output, session) {
    since <- shiny::reactive({
      if (identical(input$range, "all") || is.null(input$range)) NULL
      else now_ts() - as.numeric(input$range) * 86400
    })

    data <- shiny::reactive({
      revision()
      s <- since()
      list(
        kpis = dashboard_kpis(store, s),
        ts = dashboard_timeseries(store, s, buckets = 30L),
        models = dashboard_usage(store, s, "model"),
        agents = dashboard_usage(store, s, "agent"),
        scores = dashboard_scores(store, s),
        unpriced = dashboard_unpriced(store, s),
        errors = dashboard_notable(store, s, "errors"),
        slowest = dashboard_notable(store, s, "slowest")
      )
    })

    output$unpriced <- shiny::renderUI({
      u <- data()$unpriced
      if (nrow(u) == 0L) return(NULL)
      div(
        class = "alert alert-warning d-flex align-items-center gap-2 py-2",
        shiny::icon("coins"),
        div(
          class = "flex-grow-1",
          sprintf("%s LLM call(s) have no cost because %s %s no price, so the totals below are too low.",
                  fmt_count(sum(u$n)), paste(u$model, collapse = ", "),
                  if (nrow(u) == 1L) "has" else "have")
        ),
        shiny::actionButton(session$ns("set_prices"), "Set prices", class = "btn-sm btn-warning")
      )
    })
    shiny::observeEvent(input$set_prices, navigate("models"))

    output$errors <- shiny::renderUI({
      e <- data()$errors
      if (nrow(e) == 0L) return(empty_state("No errors in this period", icon = "circle-check"))
      notable_list(session$ns("open"), e, sub = preview(e$error, 120L), value = fmt_time_short(e$start_time))
    })

    output$slowest <- shiny::renderUI({
      s <- data()$slowest
      if (nrow(s) == 0L) return(empty_state("No finished traces in this period", icon = "stopwatch"))
      notable_list(session$ns("open"), s, sub = fmt_time_short(s$start_time), value = fmt_duration(s$latency))
    })
    shiny::observeEvent(input$open, navigate("traces", input$open))

    output$kpis <- shiny::renderUI({
      k <- data()$kpis
      if (k$traces == 0L) {
        return(bslib::card(bslib::card_body(empty_state(
          "No traces yet",
          tags$p("Instrument a mini007 object and call it - its traces show up here live."),
          tags$pre(class = "m7-pre", paste(
            "library(mini007ui)",
            "instrument(my_agent)          # or a LeadAgent / Workflow",
            "my_agent$invoke(\"Hello!\")",
            sep = "\n"
          )),
          icon = "satellite-dish"
        ))))
      }
      error_rate <- k$errors / k$traces
      div(
        class = "m7-stats",
        stat_card("Traces", fmt_count(k$traces), sub = sprintf("%d paused", k$paused), icon = "list-ul"),
        stat_card("LLM calls", fmt_count(k$generations), icon = "microchip"),
        stat_card("Total cost", fmt_cost(k$cost %||% NA), icon = "dollar-sign"),
        stat_card(
          "Tokens", fmt_count(sum(k$input_tokens, k$output_tokens, na.rm = TRUE)),
          sub = sprintf("%s in \u00b7 %s out", fmt_count(k$input_tokens), fmt_count(k$output_tokens)),
          icon = "coins"
        ),
        stat_card("Latency p50", fmt_duration(k$p50), sub = paste("p95", fmt_duration(k$p95)), icon = "stopwatch"),
        stat_card(
          "Error rate", sprintf("%.1f%%", 100 * error_rate),
          sub = sprintf("%d failed trace(s)", k$errors), icon = "triangle-exclamation",
          tone = if (error_rate > 0.1) "bad" else if (error_rate > 0) "warn"
        )
      )
    })

    output$timeline <- shiny::renderUI(vbar_chart(data()$ts))

    output$by_model <- shiny::renderUI({
      m <- data()$models
      if (nrow(m) == 0L) return(empty_state("No LLM calls yet", icon = "microchip"))
      hbar_list(
        m$label, m$cost, fmt_cost(m$cost),
        subs = sprintf("%s calls \u00b7 %s tokens", fmt_count(m$calls),
                       fmt_count(rowSums(cbind(m$input_tokens, m$output_tokens), na.rm = TRUE)))
      )
    })

    output$by_agent <- shiny::renderUI({
      a <- data()$agents
      if (nrow(a) == 0L) return(empty_state("No LLM calls yet", icon = "user-astronaut"))
      tags$table(
        class = "m7-table",
        tags$thead(tags$tr(
          tags$th("Agent"), tags$th(class = "num", "Calls"), tags$th(class = "num", "Avg latency"),
          tags$th(class = "num", "Tokens in / out"), tags$th(class = "num", "Cost"),
          tags$th(class = "num", "Errors")
        )),
        tags$tbody(lapply(seq_len(nrow(a)), function(i) tags$tr(
          tags$td(tags$strong(a$label[[i]])),
          tags$td(class = "num", fmt_count(a$calls[[i]])),
          tags$td(class = "num", fmt_duration(a$avg_latency[[i]])),
          tags$td(class = "num", paste(fmt_count(a$input_tokens[[i]]), "/", fmt_count(a$output_tokens[[i]]))),
          tags$td(class = "num", fmt_cost(a$cost[[i]])),
          tags$td(class = "num", if (a$errors[[i]] > 0) status_badge("error") else "0")
        )))
      )
    })

    output$scores <- shiny::renderUI({
      s <- data()$scores
      if (nrow(s) == 0L) {
        return(empty_state(
          "No scores yet",
          tags$p(class = "m7-muted", "Rate traces from the Traces page or with score_trace()."),
          icon = "star-half-stroke"
        ))
      }
      hbar_list(s$name, s$mean, sprintf("%.2f", s$mean), subs = sprintf("%d score(s)", s$n))
    })
  })
}

# Clickable list of traces; clicking one opens it in the trace explorer.
notable_list <- function(input_id, traces, sub, value) {
  click_list(input_id, lapply(seq_len(nrow(traces)), function(i) item(
    traces$trace_id[[i]], class = "m7-list-item m7-notable",
    div(
      class = "m7-notable-main",
      div(class = "m7-li-title", traces$name[[i]]),
      div(class = "m7-li-sub", sub[[i]])
    ),
    div(class = "m7-notable-value", value[[i]])
  )))
}

fmt_time_short <- function(t) {
  ifelse(is.na(t), dash,
         ifelse(is_today(t), format(t, "%H:%M:%S"), format(t, "%b %d %H:%M")))
}
