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
        scores = dashboard_scores(store, s)
      )
    })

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
