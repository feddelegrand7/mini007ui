# Traces: a filterable list of traces and, for the selected trace, its tree
# of observations with a timeline, inputs/outputs, metadata and scores.

mod_traces_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_columns(
    col_widths = c(5, 7),
    class = "m7-traces",
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(div(
        class = "m7-filters",
        shiny::textInput(ns("search"), NULL, placeholder = "Search name, input, output", width = "100%"),
        shiny::selectInput(ns("status"), NULL, width = "6.5rem", selectize = FALSE,
                           choices = c("Status" = "", "ok", "error", "paused", "running")),
        shiny::selectInput(ns("object"), NULL, choices = c("Agent" = ""), width = "7rem",
                           selectize = FALSE),
        div(
          class = "ms-auto d-flex gap-1",
          shiny::downloadButton(ns("export"), label = NULL, class = "btn-sm btn-outline-secondary",
                                title = "Export the listed traces as JSON"),
          shiny::actionButton(ns("clear"), label = NULL, icon = shiny::icon("trash-can"),
                              class = "btn-sm btn-outline-danger", title = "Delete all traces")
        )
      )),
      bslib::card_body(fillable = FALSE, class = "m7-trace-table", DT::DTOutput(ns("table")))
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(div(
        class = "d-flex justify-content-between align-items-center",
        span("Trace"),
        bslib::input_switch(ns("markdown"), "Render markdown", value = FALSE)
      )),
      bslib::card_body(fillable = FALSE, shiny::uiOutput(ns("detail")))
    )
  )
}

mod_traces_server <- function(id, store, revision, open_trace) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    selected <- shiny::reactiveVal(NULL)
    selected_obs <- shiny::reactiveVal(NULL)
    search <- shiny::debounce(shiny::reactive(input$search), 350)

    # Agent filter choices, refreshed only when the set of names changes.
    known_objects <- shiny::reactiveVal(character())
    shiny::observe({
      revision()
      names <- trace_object_names(store)
      if (!identical(names, shiny::isolate(known_objects()))) {
        known_objects(names)
        current <- shiny::isolate(input$object) %||% ""
        shiny::updateSelectInput(session, "object", choices = c("Agent" = "", names),
                                 selected = if (current %in% names) current else "")
      }
    })

    traces <- shiny::reactive({
      revision()
      get_traces(limit = 500L, search = search(), status = input$status,
                 object = input$object, store = store)
    })

    # Open the most recent trace on first visit.
    shiny::observe({
      if (is.null(selected()) && nrow(traces()) > 0L) selected(traces()$trace_id[[1L]])
    })

    output$table <- DT::renderDT({
      data <- shiny::isolate(traces())
      sel <- shiny::isolate(selected()) %||% data$trace_id[1L]
      trace_datatable(data, ns("pick"), selected = match(sel, data$trace_id))
    })
    proxy <- DT::dataTableProxy("table")
    filters <- shiny::reactive(list(search(), input$status, input$object))
    last_filters <- shiny::reactiveVal(NULL)

    shiny::observeEvent(traces(), ignoreInit = TRUE, {
      data <- traces()
      reset <- !identical(filters(), last_filters())
      last_filters(filters())
      DT::replaceData(proxy, trace_table_data(data), resetPaging = reset,
                      rownames = FALSE, clearSelection = "all")
      idx <- match(selected(), data$trace_id)
      if (!is.na(idx)) DT::selectRows(proxy, idx)
    })

    shiny::observeEvent(input$pick, {
      selected(input$pick)
      selected_obs(NULL)
      idx <- match(input$pick, traces()$trace_id)
      if (!is.na(idx)) DT::selectRows(proxy, idx)
    })

    shiny::observeEvent(open_trace(), {
      selected(open_trace()$id)
      selected_obs(NULL)
      idx <- match(open_trace()$id, traces()$trace_id)
      DT::selectRows(proxy, if (is.na(idx)) NULL else idx)
    })

    shiny::observeEvent(input$obs_pick, selected_obs(input$obs_pick))

    trace_obs <- shiny::reactive({
      revision()
      shiny::req(selected())
      get_trace(selected(), store)
    })

    active_obs <- shiny::reactive({
      obs <- trace_obs()
      shiny::req(nrow(obs) > 0L)
      id <- selected_obs()
      if (is.null(id) || !id %in% obs$id) id <- obs$id[is.na(obs$parent_id)][1L] %||% obs$id[[1L]]
      id
    })

    output$detail <- shiny::renderUI({
      if (is.null(selected())) {
        return(empty_state(
          "No trace selected",
          tags$p("Pick a trace on the left to inspect its spans, LLM calls, inputs and outputs."),
          icon = "arrow-pointer"
        ))
      }
      tagList(
        div(
          class = "m7-trace-actions",
          shiny::actionButton(ns("delete_trace"), label = NULL, icon = shiny::icon("trash-can"),
                              class = "btn-sm btn-outline-danger", title = "Delete this trace")
        ),
        shiny::uiOutput(ns("head")),
        shiny::uiOutput(ns("tree")),
        shiny::uiOutput(ns("obs")),
        div(class = "m7-section-title", "Scores"),
        div(
          class = "m7-score-quick",
          shiny::actionButton(ns("thumb_up"), "Good", icon = shiny::icon("thumbs-up"),
                              class = "btn-sm btn-outline-success"),
          shiny::actionButton(ns("thumb_down"), "Bad", icon = shiny::icon("thumbs-down"),
                              class = "btn-sm btn-outline-danger")
        ),
        div(
          class = "m7-score-form",
          shiny::textInput(ns("score_name"), "Score", value = "quality", width = "100%"),
          shiny::numericInput(ns("score_value"), "Value", value = 1, step = 0.1, width = "100%"),
          shiny::textInput(ns("score_comment"), "Comment", placeholder = "optional", width = "100%"),
          shiny::actionButton(ns("score_add"), "Add", class = "btn-sm btn-primary")
        ),
        shiny::uiOutput(ns("scores"))
      )
    })

    output$head <- shiny::renderUI({
      obs <- trace_obs()
      if (nrow(obs) == 0L) return(empty_state("This trace no longer exists", icon = "ghost"))
      trace_header(obs)
    })

    output$tree <- shiny::renderUI({
      obs <- trace_obs()
      shiny::req(nrow(obs) > 0L)
      trace_tree(obs, active_obs(), ns("obs_pick"))
    })

    output$obs <- shiny::renderUI({
      obs <- trace_obs()
      shiny::req(nrow(obs) > 0L)
      observation_detail(obs[obs$id == active_obs(), , drop = FALSE], isTRUE(input$markdown), store)
    })

    # Bumped when a score is added here, so it shows without waiting for the
    # next poll of the store.
    scored <- shiny::reactiveVal(0L)

    output$scores <- shiny::renderUI({
      revision()
      scored()
      shiny::req(selected())
      scores_table(get_scores(selected(), store))
    })

    add_score <- function(name, value, comment = NULL, source = "human") {
      id <- tryCatch(
        score_trace(selected(), name, value, comment = comment, source = source, store = store),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (!is.null(id)) {
        scored(scored() + 1L)
        shiny::showNotification(sprintf("Scored %s = %s", name, format(value)), duration = 2)
      }
    }
    shiny::observeEvent(input$thumb_up, add_score("user_feedback", 1))
    shiny::observeEvent(input$thumb_down, add_score("user_feedback", 0))
    shiny::observeEvent(input$score_add, {
      comment <- trimws(input$score_comment %||% "")
      add_score(trimws(input$score_name %||% ""), input$score_value,
                comment = if (nzchar(comment)) comment)
      shiny::updateTextInput(session, "score_comment", value = "")
    })

    output$export <- shiny::downloadHandler(
      filename = function() paste0("mini007ui-traces-", format(Sys.time(), "%Y%m%d-%H%M%S"), ".json"),
      content = function(file) export_traces(traces(), store, file)
    )

    shiny::observeEvent(input$clear, {
      shiny::showModal(shiny::modalDialog(
        title = "Delete all traces?",
        tags$p("This removes every trace and score from ", tags$code(store$path), ". Prompts are kept."),
        footer = tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("clear_confirm"), "Delete everything", class = "btn-danger")
        )
      ))
    })
    shiny::observeEvent(input$delete_trace, {
      shiny::req(selected())
      shiny::showModal(shiny::modalDialog(
        title = "Delete this trace?",
        tags$p("This removes the trace, its observations and its scores from ", tags$code(store$path), "."),
        footer = tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("delete_trace_confirm"), "Delete trace", class = "btn-danger")
        )
      ))
    })
    shiny::observeEvent(input$delete_trace_confirm, {
      shiny::req(selected())
      delete_trace(selected(), store)
      # Move to the next trace in the list, if any.
      ids <- traces()$trace_id
      pos <- match(selected(), ids)
      rest <- if (is.na(pos)) ids else ids[-pos]
      next_pos <- min(if (is.na(pos)) 1L else pos, length(rest))
      selected(if (length(rest)) rest[[next_pos]] else NULL)
      selected_obs(NULL)
      shiny::removeModal()
    })

    shiny::observeEvent(input$clear_confirm, {
      clear_traces(store)
      selected(NULL)
      shiny::removeModal()
    })
  })
}

# -- table ----------------------------------------------------------------------------

trace_table_data <- function(traces) {
  esc <- htmltools::htmlEscape
  data.frame(
    id = traces$trace_id,
    Time = sprintf(
      '<span title="%s">%s</span>',
      format(traces$start_time, "%Y-%m-%d %H:%M:%S"),
      ifelse(is_today(traces$start_time),
             format(traces$start_time, "%H:%M:%S"), format(traces$start_time, "%b %d"))
    ),
    Trace = sprintf(
      '<div class="m7-cell-name">%s %s</div><div class="m7-cell-sub">%s</div>',
      vapply(traces$status, function(s) as.character(status_badge(s)), character(1L)),
      esc(traces$name %||% character()), esc(preview(traces$input, 90L))
    ),
    Latency = round(traces$latency, 2),
    Cost = traces$cost,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

trace_datatable <- function(traces, pick_input, selected = NA) {
  data <- trace_table_data(traces)
  table <- DT::datatable(
    data,
    rownames = FALSE,
    escape = FALSE,
    class = "compact hover",
    selection = list(mode = "single", target = "row", selected = if (!is.na(selected)) selected),
    callback = DT::JS(sprintf(
      "table.on('click', 'tbody tr', function() {
         var d = table.row(this).data();
         if (d) Shiny.setInputValue('%s', d[0], {priority: 'event'});
       });", pick_input
    )),
    options = list(
      dom = "tip",
      pageLength = 15,
      order = list(),
      autoWidth = FALSE,
      columnDefs = list(
        list(targets = 0L, visible = FALSE, searchable = FALSE),
        list(targets = 1L, width = "17%"),
        list(targets = 3L, width = "15%"),
        list(targets = 4L, width = "16%"),
        list(targets = 3:4, className = "dt-right")
      ),
      language = list(
        emptyTable = "No traces yet - instrument an agent and call it.",
        zeroRecords = "No trace matches these filters.",
        info = "_START_-_END_ of _TOTAL_ traces",
        infoEmpty = "",
        paginate = list(previous = "\u2039", `next` = "\u203a")
      )
    )
  )
  table <- DT::formatString(table, "Latency", suffix = " s")
  DT::formatCurrency(table, "Cost", currency = "$", digits = 4)
}

export_traces <- function(traces, store, file) {
  ids <- traces$trace_id
  in_clause <- paste(rep("?", length(ids)), collapse = ", ")
  observations <- if (length(ids)) {
    db_query(store, sprintf("SELECT * FROM observations WHERE trace_id IN (%s) ORDER BY start_time", in_clause), as.list(ids))
  } else data.frame()
  scores <- if (length(ids)) {
    db_query(store, sprintf("SELECT * FROM scores WHERE trace_id IN (%s)", in_clause), as.list(ids))
  } else data.frame()
  jsonlite::write_json(
    list(exported_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), traces = traces,
         observations = observations, scores = scores),
    file, pretty = TRUE, auto_unbox = TRUE, POSIXt = "ISO8601", na = "null", digits = NA
  )
}

# -- trace detail ---------------------------------------------------------------------

trace_header <- function(obs) {
  root <- obs[is.na(obs$parent_id), , drop = FALSE]
  if (nrow(root) == 0L) root <- obs[1L, , drop = FALSE]
  root <- root[1L, ]
  gens <- obs[obs$type == "generation", , drop = FALSE]
  tokens <- sum(gens$input_tokens, gens$output_tokens, na.rm = TRUE)
  div(
    class = "m7-trace-head",
    tags$h5(class_icon(root$object_class), root$name, status_badge(root$status)),
    div(
      class = "m7-chips",
      chip("started", fmt_time(root$start_time)),
      chip("latency", if (is.na(root$latency)) "running" else fmt_duration(root$latency)),
      chip("LLM calls", nrow(gens)),
      chip("tokens", fmt_count(tokens)),
      chip("cost", fmt_cost(if (all(is.na(gens$cost))) NA else sum(gens$cost, na.rm = TRUE)))
    ),
    div(class = "m7-trace-id", "trace ", root$trace_id)
  )
}

chip <- function(key, value) {
  span(class = "m7-chip", span(class = "m7-chip-k", key), value)
}

# Depth-first order of the observations, children sorted by start time.
tree_order <- function(obs) {
  ids <- obs$id
  parents <- obs$parent_id
  starts <- as.numeric(obs$start_time)
  order_idx <- integer()
  depth <- integer(nrow(obs))
  visit <- function(i, d) {
    order_idx <<- c(order_idx, i)
    depth[i] <<- d
    kids <- which(parents == ids[i])
    for (k in kids[order(starts[kids])]) visit(k, d + 1L)
  }
  roots <- which(is.na(parents) | !parents %in% ids)
  for (r in roots[order(starts[roots])]) visit(r, 0L)
  list(order = order_idx, depth = depth)
}

trace_tree <- function(obs, active_id, input_id) {
  tree <- tree_order(obs)
  starts <- as.numeric(obs$start_time)
  ends <- as.numeric(obs$end_time)
  now <- now_ts()
  ends_or_now <- ifelse(is.na(ends), now, ends)
  t0 <- min(starts)
  total <- max(max(ends_or_now) - t0, 1e-3)

  rows <- lapply(tree$order, function(i) {
    o <- obs[i, ]
    left <- 100 * (starts[i] - t0) / total
    width <- max(100 * (ends_or_now[i] - starts[i]) / total, 0.6)
    width <- min(width, 100 - left)
    bar_class <- paste0(
      "m7-bar m7-bar-", o$type,
      if (identical(o$status, "error")) " m7-bar-error" else if (identical(o$status, "paused")) " m7-bar-paused"
    )
    meta <- if (identical(o$type, "generation") && !is.na(o$output_tokens)) {
      span(class = "m7-row-meta", sprintf("%s tok \u00b7 %s",
                                          fmt_count(sum(o$input_tokens, o$output_tokens, na.rm = TRUE)),
                                          fmt_cost(o$cost)))
    }
    item(
      o$id, active = identical(o$id, active_id), class = "m7-row",
      div(
        class = "m7-row-name", style = sprintf("padding-left:%.2frem", tree$depth[i] * 1.05),
        type_badge(o$type),
        span(class = "m7-row-label", title = o$name, o$name),
        if (!identical(o$status, "ok")) status_badge(o$status),
        meta
      ),
      div(class = "m7-track", div(class = bar_class, style = sprintf("left:%.2f%%;width:%.2f%%", left, width))),
      div(class = "m7-dur", if (is.na(o$latency)) dash else fmt_duration(o$latency))
    )
  })
  click_list(input_id, rows, class = "m7-tree")
}

observation_detail <- function(o, markdown, store) {
  if (nrow(o) == 0L) return(NULL)
  o <- o[1L, ]
  md <- from_json(o$metadata)
  system_prompt <- md$system_prompt
  instruction <- md$instruction
  md$system_prompt <- NULL
  md$instruction <- NULL
  steps_ui <- run_details_ui(md)
  md$react_steps <- NULL
  md$route <- NULL
  md$plan <- NULL

  prompt_ref <- prompt_badge(store, instruction %||% system_prompt)
  tagList(
    div(
      class = "m7-obs-title",
      type_badge(o$type), tags$h6(o$name), status_badge(o$status), prompt_ref
    ),
    div(
      class = "m7-chips",
      if (!is.na(o$object_class)) chip(tolower(o$object_class), if (is.na(o$object_name)) dash else o$object_name),
      if (!is.na(o$model)) chip("model", paste0(o$model, if (!is.na(o$provider)) paste0(" (", o$provider, ")"))),
      chip("latency", fmt_duration(o$latency)),
      if (!is.na(o$input_tokens)) chip("tokens in/out", paste(fmt_count(o$input_tokens), "/", fmt_count(o$output_tokens))),
      if (!is.na(o$cost)) chip("cost", fmt_cost(o$cost))
    ),
    if (!is.na(o$error)) div(class = "m7-error-box", o$error),
    steps_ui,
    div(class = "m7-section-title", "Input"),
    text_block(o$input, markdown),
    div(class = "m7-section-title", if (identical(o$status, "paused")) "Proposed output" else "Output"),
    text_block(o$output, markdown),
    if (is_scalar_string(system_prompt) && nzchar(system_prompt)) {
      tags$details(class = "m7-details", tags$summary("System prompt"), pre_block(system_prompt))
    },
    if (is_scalar_string(instruction) && nzchar(instruction)) {
      tags$details(class = "m7-details", tags$summary("Agent instruction"), pre_block(instruction))
    },
    if (length(md)) {
      tags$details(class = "m7-details", tags$summary("Metadata"), pre_block(to_json(md, pretty = TRUE)))
    }
  )
}

# Link an instruction/system prompt to the registered prompt version with the
# same text, if any.
prompt_badge <- function(store, text) {
  if (!is_scalar_string(text) || !nzchar(text)) return(NULL)
  hit <- tryCatch(
    db_query(store, "SELECT name, version, labels FROM prompts WHERE text = ? ORDER BY version DESC LIMIT 1", list(text)),
    error = function(e) NULL
  )
  if (is.null(hit) || nrow(hit) == 0L) return(NULL)
  labels <- unlist(from_json(hit$labels))
  span(
    class = "m7-chip", title = "The agent's instruction matches this registered prompt version",
    shiny::icon("file-lines"),
    sprintf("prompt %s v%d%s", hit$name, as.integer(hit$version),
            if (length(labels)) paste0(" \u00b7 ", paste(labels, collapse = ", ")) else "")
  )
}

scores_table <- function(scores) {
  if (nrow(scores) == 0L) return(div(class = "m7-muted", "No scores for this trace yet."))
  tags$table(
    class = "m7-table mt-2",
    tags$thead(tags$tr(tags$th("Score"), tags$th(class = "num", "Value"), tags$th("Comment"),
                       tags$th("Source"), tags$th("When"))),
    tags$tbody(lapply(seq_len(nrow(scores)), function(i) tags$tr(
      tags$td(tags$strong(scores$name[[i]])),
      tags$td(class = "num", format(scores$value[[i]])),
      tags$td(if (is.na(scores$comment[[i]])) "" else scores$comment[[i]]),
      tags$td(scores$source[[i]] %||% ""),
      tags$td(class = "m7-muted", format(scores$created_at[[i]], "%m-%d %H:%M"))
    )))
  )
}

# What a run recorded on its span: a RouterAgent's decision, a ReActAgent's
# Think / Act / Observe steps, the plan of plan_and_execute().
run_details_ui <- function(md) {
  route <- md$route
  steps <- md$react_steps
  plan <- md$plan
  tagList(
    if (is.list(route) && !is.null(route$agent)) {
      div(
        class = "m7-route",
        div(class = "m7-section-title", "Routing decision"),
        div(
          class = "m7-chips",
          chip("routed to", route$agent),
          if (isTRUE(route$fallback)) span(class = "m7-badge m7-status-paused", "fallback")
        ),
        if (is_scalar_string(route$reason)) div(class = "m7-muted", route$reason)
      )
    },
    if (length(steps)) react_steps_ui(steps),
    if (length(plan)) plan_steps_ui(plan)
  )
}

react_steps_ui <- function(steps) {
  label <- c(think = "Think", act = "Act", observe = "Observe", answer = "Answer")
  tagList(
    div(class = "m7-section-title", "ReAct steps"),
    tags$table(
      class = "m7-table m7-react",
      tags$tbody(lapply(steps, function(s) {
        type <- s$type %||% ""
        tags$tr(
          class = paste0("m7-react-", type, if (isTRUE(s$is_error)) " m7-react-error"),
          tags$td(class = "num m7-muted", s$step %||% ""),
          tags$td(tags$strong(label[[type]] %||% type),
                  if (!is.null(s$tool)) span(class = "m7-chip ms-1", s$tool)),
          tags$td(preview(s$content %||% "", 400L))
        )
      }))
    )
  )
}

plan_steps_ui <- function(plan) {
  tagList(
    div(class = "m7-section-title", "Plan"),
    lapply(plan, function(s) div(
      class = "m7-step",
      div(class = "m7-step-head", sprintf("Step %s", s$step %||% "?")),
      div(class = "mb-1", s$task %||% ""),
      if (is_scalar_string(s$result)) div(class = "m7-muted", preview(s$result, 400L))
    ))
  )
}
