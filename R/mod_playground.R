# Playground: drive the live mini007 objects passed to launch_ui().

mod_playground_ui <- function(id, objects) {
  ns <- shiny::NS(id)
  if (length(objects) == 0L) {
    return(bslib::card(bslib::card_body(empty_state(
      "No live objects",
      tags$p("The Playground drives live mini007 objects. Pass them when launching the app:"),
      tags$pre(class = "m7-pre", "launch_ui(researcher, lead_agent, my_workflow)"),
      tags$p(class = "m7-muted mt-2", "Or explore a fully offline setup with launch_demo()."),
      icon = "plug"
    ))))
  }
  kinds <- vapply(objects, object_kind, character(1L))
  groups <- lapply(c("Agents", "Lead agents", "Workflows"), function(kind) {
    keys <- names(objects)[kinds == kind]
    if (length(keys) == 0L) return(NULL)
    tagList(
      div(class = "m7-list-group-title", kind),
      lapply(keys, function(key) object_item(key, objects[[key]], active = identical(key, names(objects)[[1L]])))
    )
  })
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(width = 250, title = "Live objects", click_list(ns("pick"), groups)),
    shiny::uiOutput(ns("panel"))
  )
}

mod_playground_server <- function(id, objects, store, live, touch, navigate) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (length(objects) == 0L) return(invisible(NULL))

    current_key <- shiny::reactiveVal(names(objects)[[1L]])
    shiny::observeEvent(input$pick, if (input$pick %in% names(objects)) current_key(input$pick))
    current <- shiny::reactive(objects[[current_key()]])
    results <- shiny::reactiveValues()
    last_trace <- shiny::reactiveValues()
    pending_prompt <- shiny::reactiveVal(NULL)

    output$panel <- shiny::renderUI({
      key <- current_key()
      obj <- objects[[key]]
      if (inherits(obj, "LeadAgent")) lead_panel(ns, key, obj)
      else if (inherits(obj, "Workflow")) workflow_panel(ns, key, obj)
      else agent_panel(ns, key, obj)
    })

    # Common bookkeeping after a call made from the app.
    after_run <- function(res) {
      key <- current_key()
      if (!is.null(res$trace_id)) last_trace[[key]] <- res$trace_id
      if (!is.null(res$error)) {
        shiny::showNotification(res$error, type = "error", duration = 8)
      } else if (is_pending_value(res$value)) {
        shiny::showNotification(
          sprintf("Paused for human review at step %s (%s). Open the Review tab to continue.",
                  res$value$step, res$value$station),
          type = "warning", duration = 8
        )
      }
      touch()
    }

    output$last_trace_link <- shiny::renderUI({
      live()
      if (!is.null(last_trace[[current_key()]])) {
        shiny::actionLink(ns("view_trace"), "View trace", icon = shiny::icon("magnifying-glass"),
                          class = "btn btn-sm btn-link")
      }
    })
    shiny::observeEvent(input$view_trace, navigate("traces", last_trace[[current_key()]]))
    shiny::observeEvent(input$goto_review, navigate("review"))

    # -- Agent / WorkflowAgent ----------------------------------------------------------

    output$chat_log <- shiny::renderUI({
      live()
      chat_log_ui(current()$messages)
    })

    output$agent_info <- shiny::renderUI({
      live()
      agent_info_ui(ns, current(), store)
    })

    shiny::observeEvent(input$send, {
      shiny::req(input$send > 0)
      obj <- current()
      message <- trimws(input$message %||% "")
      if (!nzchar(message)) return()
      mode <- if (identical(input$agent_mode, "plan") && is.function(obj$plan_and_execute)) "plan" else "invoke"
      res <- run_live(if (identical(mode, "plan")) obj$plan_and_execute(message) else obj$invoke(message))
      res$mode <- mode
      results[[current_key()]] <- res
      shiny::updateTextAreaInput(session, "message", value = "")
      after_run(res)
    })

    output$agent_run <- shiny::renderUI({
      live()
      obj <- current()
      res <- results[[current_key()]]
      shiny::req(inherits(obj, "Agent"), res, is.null(res$error))
      spec <- list(name = if (identical(res$mode, "plan")) "plan_and_execute" else "invoke")
      details <- run_details_ui(metadata_after(obj, spec, res$value))
      if (!length(unlist(details))) return(NULL)
      bslib::card(bslib::card_header("Last run"), bslib::card_body(details))
    })

    shiny::observeEvent(input$reset, {
      suppressMessages(current()$reset_conversation_history())
      touch()
    })

    apply_instruction <- function(text, prompt) {
      res <- run_live(suppressMessages(current()$update_instruction(text)))
      if (is.null(res$error)) {
        shiny::showNotification(sprintf("Instruction set to prompt %s v%d.", prompt$name, prompt$version), duration = 4)
      } else {
        shiny::showNotification(res$error, type = "error")
      }
      touch()
    }

    shiny::observeEvent(input$apply_prompt, {
      ref <- parse_prompt_ref(input$prompt_ref)
      shiny::req(ref)
      prompt <- tryCatch(get_prompt(ref$name, version = ref$version, store = store), error = function(e) NULL)
      shiny::req(prompt)
      if (length(prompt$variables)) {
        pending_prompt(prompt)
        shiny::showModal(shiny::modalDialog(
          title = sprintf("Fill in %s v%d", prompt$name, prompt$version),
          lapply(prompt$variables, function(v) shiny::textInput(ns(paste0("var_", v)), v, width = "100%")),
          footer = tagList(
            shiny::modalButton("Cancel"),
            shiny::actionButton(ns("apply_prompt_vars"), "Use as instruction", class = "btn-primary")
          )
        ))
      } else {
        apply_instruction(prompt$text, prompt)
      }
    })

    shiny::observeEvent(input$apply_prompt_vars, {
      prompt <- pending_prompt()
      shiny::req(prompt)
      values <- stats::setNames(
        lapply(prompt$variables, function(v) input[[paste0("var_", v)]] %||% ""),
        prompt$variables
      )
      text <- suppressWarnings(do.call(compile_prompt, c(list(prompt), values)))
      shiny::removeModal()
      apply_instruction(text, prompt)
    })

    # -- LeadAgent ----------------------------------------------------------------------

    output$lead_team <- shiny::renderUI({
      live()
      obj <- current()
      shiny::req(inherits(obj, "LeadAgent"))
      if (length(obj$agents) == 0L) return(div(class = "m7-muted", "No agents registered."))
      tagList(lapply(obj$agents, function(a) div(
        class = "m7-agent-card",
        div(class = "m7-li-title", class_icon(class(a)[[1L]]), tags$strong(obj_name(a) %||% "?"),
            if (is_scalar_string(a$model_name)) span(class = "m7-chip", a$model_name)),
        div(class = "m7-li-sub", preview(a$instruction %||% "", 140L))
      )))
    })

    shiny::observeEvent(input$lead_run, {
      shiny::req(input$lead_run > 0)
      obj <- current()
      shiny::req(inherits(obj, "LeadAgent"))
      prompt <- trimws(input$lead_prompt %||% "")
      if (!nzchar(prompt)) {
        shiny::showNotification("Write a task first.", type = "warning")
        return()
      }
      restore <- configure_hitl(obj, input$lead_hitl, input$lead_hitl_steps)
      on.exit(restore(), add = TRUE)
      mode <- input$lead_mode %||% "invoke"
      res <- run_live(switch(
        mode,
        invoke = obj$invoke(prompt),
        plan = obj$generate_plan(prompt),
        broadcast = obj$broadcast(prompt),
        judge = obj$judge_and_choose_best_response(prompt)
      ))
      res$mode <- mode
      results[[current_key()]] <- res
      after_run(res)
    })

    output$lead_result <- shiny::renderUI({
      live()
      obj <- current()
      shiny::req(inherits(obj, "LeadAgent"))
      lead_result_ui(ns, obj, results[[current_key()]])
    })

    output$lead_graph <- DiagrammeR::renderGrViz({
      live()
      obj <- current()
      shiny::req(inherits(obj, "LeadAgent"), length(obj$plan) > 0L)
      obj$visualize_plan()
    })

    # -- Workflow -----------------------------------------------------------------------

    output$wf_graph <- DiagrammeR::renderGrViz({
      obj <- current()
      shiny::req(inherits(obj, "Workflow"))
      obj$visualize()
    })

    shiny::observeEvent(input$wf_run, {
      shiny::req(input$wf_run > 0)
      obj <- current()
      shiny::req(inherits(obj, "Workflow"))
      value <- trimws(input$wf_input %||% "")
      if (!nzchar(value)) {
        shiny::showNotification("Write an input first.", type = "warning")
        return()
      }
      restore <- configure_hitl(obj, input$wf_hitl, input$wf_hitl_steps)
      on.exit(restore(), add = TRUE)
      res <- run_live(obj$run(value))
      res$mode <- "run"
      results[[current_key()]] <- res
      after_run(res)
    })

    output$wf_checks <- shiny::renderUI({
      live()
      obj <- current()
      shiny::req(inherits(obj, "Workflow"), is.function(obj$validate))
      issues <- tryCatch(obj$validate(quiet = TRUE), error = function(e) NULL)
      shiny::req(is.data.frame(issues))
      workflow_checks_ui(issues)
    })

    shiny::observeEvent(input$wf_clear_cache, {
      suppressMessages(current()$clear_cache())
      shiny::showNotification("Cache cleared.", duration = 2)
    })

    output$wf_result <- shiny::renderUI({
      live()
      res <- results[[current_key()]]
      shiny::req(res)
      result_card(ns, res)
    })

    output$wf_history <- shiny::renderUI({
      live()
      obj <- current()
      shiny::req(inherits(obj, "Workflow"))
      runs <- rev(utils::tail(obj$run_history, 10L))
      if (length(runs) == 0L) return(div(class = "m7-muted", "No completed runs yet."))
      tags$table(
        class = "m7-table",
        tags$thead(tags$tr(tags$th("Input"), tags$th("Output"), tags$th(class = "num", "Steps"))),
        tags$tbody(lapply(runs, function(r) tags$tr(
          tags$td(preview(as_text(r$input), 80L)),
          tags$td(preview(as_text(r$output), 120L)),
          tags$td(class = "num", r$steps)
        )))
      )
    })
  })
}

# -- helpers ------------------------------------------------------------------------

object_kind <- function(x) {
  if (inherits(x, "LeadAgent")) "Lead agents" else if (inherits(x, "Workflow")) "Workflows" else "Agents"
}

object_subtitle <- function(x) {
  if (inherits(x, "Workflow")) {
    n <- length(tryCatch(x$.__enclos_env__$private$.stations, error = function(e) list()))
    sprintf("%d station(s)", n)
  } else if (inherits(x, "LeadAgent")) {
    sprintf("%d agent(s) \u00b7 %s", length(x$agents), x$model_name %||% "")
  } else if (inherits(x, "WorkflowAgent")) {
    "workflow as agent"
  } else if (inherits(x, "RouterAgent")) {
    sprintf("routes to %d agent(s) \u00b7 %s", length(x$agents), x$model_name %||% "")
  } else if (inherits(x, "ReActAgent")) {
    sprintf("ReAct \u00b7 %d tool(s) \u00b7 %s", length(x$tools), x$model_name %||% "")
  } else {
    x$model_name %||% ""
  }
}

object_item <- function(key, obj, active = FALSE) {
  item(
    key, active = active,
    div(class = "m7-li-title", class_icon(class(obj)[[1L]]), key),
    div(class = "m7-li-sub", object_subtitle(obj))
  )
}

object_head <- function(key, obj) {
  div(
    class = "m7-obj-head",
    tags$h4(class_icon(class(obj)[[1L]]), " ", key),
    span(class = "m7-chip", class(obj)[[1L]]),
    if (is_scalar_string(obj$model_name)) {
      span(class = "m7-chip", paste0(obj$model_name, " (", obj$model_provider %||% "?", ")"))
    },
    if (inherits(obj, "Workflow") && is_scalar_string(obj$description)) {
      span(class = "m7-muted", obj$description)
    }
  )
}

# Evaluate a call on a live object, capturing errors and the trace it created.
run_live <- function(expr) {
  before <- .state$last_root
  value <- tryCatch(expr, error = function(e) {
    structure(list(message = strip_ansi(conditionMessage(e))), class = "m7ui_error")
  })
  list(
    value = if (!inherits(value, "m7ui_error")) value,
    error = if (inherits(value, "m7ui_error")) value$message,
    trace_id = if (!identical(.state$last_root, before)) .state$last_root
  )
}

# Console-mode HITL would block the app on readline(): in the app, pauses are
# always non-blocking. Returns a function restoring the previous settings when
# the object cannot pause (older mini007).
configure_hitl <- function(obj, enabled, steps_text) {
  if (!supports_pause(obj)) {
    old <- obj$hitl_steps
    if (!is.null(old)) {
      obj$hitl_steps <- NULL
      shiny::showNotification(
        "Human-in-the-loop steps are skipped in the app: this mini007 version only supports console review.",
        type = "warning"
      )
      return(function() obj$hitl_steps <- old)
    }
    return(function() invisible(NULL))
  }
  steps <- suppressWarnings(as.integer(strsplit(steps_text %||% "", "[^0-9]+")[[1L]]))
  steps <- unique(steps[!is.na(steps) & steps >= 1L])
  if (isTRUE(enabled) && length(steps)) {
    suppressMessages(obj$set_hitl(steps, mode = "pause"))
  } else {
    obj$hitl_steps <- NULL
  }
  function() invisible(NULL)
}

hitl_controls <- function(ns, obj, prefix) {
  if (!supports_pause(obj)) {
    return(div(class = "m7-muted mb-2", shiny::icon("circle-info"),
               " In-app human review needs mini007 >= 0.6.0 (pause/resume HITL)."))
  }
  enabled <- !is.null(obj$hitl_steps)
  div(
    class = "m7-inline-form mb-2",
    shiny::checkboxInput(ns(paste0(prefix, "_hitl")), "Pause for human review at step(s)", value = enabled),
    shiny::textInput(ns(paste0(prefix, "_hitl_steps")), NULL, width = "110px",
                     value = paste(obj$hitl_steps %||% 1L, collapse = ", "))
  )
}

agent_panel <- function(ns, key, obj) {
  tagList(
    object_head(key, obj),
    bslib::layout_columns(
      col_widths = c(8, 4),
      bslib::card(
        bslib::card_header(div(
          class = "d-flex justify-content-between align-items-center",
          span("Conversation"),
          div(
            class = "d-flex gap-1 align-items-center",
            shiny::uiOutput(ns("last_trace_link"), inline = TRUE),
            shiny::actionButton(ns("reset"), "Reset", icon = shiny::icon("rotate-left"),
                                class = "btn-sm btn-outline-secondary")
          )
        )),
        bslib::card_body(class = "m7-chat-body", shiny::uiOutput(ns("chat_log"))),
        bslib::card_footer(
          if (inherits(obj, "Agent") && is.function(obj$plan_and_execute)) {
            div(class = "m7-segment mb-2", shiny::radioButtons(
              ns("agent_mode"), NULL, inline = TRUE,
              choices = c("Chat" = "invoke", "Plan & execute" = "plan")
            ))
          },
          div(
            class = "m7-composer", `data-submit` = ns("send"),
            shiny::textAreaInput(ns("message"), NULL, rows = 2, width = "100%",
                                 placeholder = "Message the agent... (Ctrl/Cmd + Enter to send)"),
            bslib::input_task_button(ns("send"), "Send", icon = shiny::icon("paper-plane"))
          )
        )
      ),
      div(
        bslib::card(bslib::card_header("Details"), bslib::card_body(shiny::uiOutput(ns("agent_info")))),
        shiny::uiOutput(ns("agent_run"))
      )
    )
  )
}

# The issues Workflow$validate() reports.
workflow_checks_ui <- function(issues) {
  body <- if (nrow(issues) == 0L) {
    div(class = "m7-muted", shiny::icon("circle-check"), " No issues found.")
  } else {
    lapply(seq_len(nrow(issues)), function(i) {
      error <- identical(issues$level[[i]], "error")
      div(
        class = paste("m7-issue", if (error) "m7-issue-error" else "m7-issue-warning"),
        shiny::icon(if (error) "circle-xmark" else "triangle-exclamation"),
        span(issues$message[[i]])
      )
    })
  }
  n_errors <- sum(issues$level == "error")
  bslib::card(
    bslib::card_header(div(
      class = "d-flex gap-2 align-items-center",
      span("Checks"),
      if (n_errors) status_badge("error") else if (nrow(issues)) status_badge("paused") else status_badge("ok")
    )),
    bslib::card_body(body)
  )
}

chat_log_ui <- function(messages) {
  shown <- Filter(function(m) !identical(m$role, "system"), messages)
  system <- Filter(function(m) identical(m$role, "system"), messages)
  items <- lapply(shown, function(m) {
    content <- if (is_scalar_string(m$content)) m$content else as_text(m$content)
    if (is.na(content)) content <- ""
    if (grepl("^\\[tool (request|result) id=", content)) {
      div(class = "m7-msg-tool", shiny::icon("wrench"), " ", content)
    } else if (identical(m$role, "user")) {
      div(class = "m7-msg m7-msg-user", content)
    } else {
      div(class = "m7-msg m7-msg-assistant", render_markdown(content))
    }
  })
  tagList(
    if (length(system)) {
      div(class = "m7-msg m7-msg-system", tags$strong("System: "), preview(system[[1L]]$content, 220L))
    },
    if (length(items)) div(class = "m7-chat mt-2", items)
    else empty_state("Start the conversation", tags$p("Messages are sent with the agent's full history, exactly like $invoke()."), icon = "comments")
  )
}

agent_info_ui <- function(ns, obj, store) {
  stats <- if (is.function(obj$get_usage_stats)) tryCatch(obj$get_usage_stats(), error = function(e) NULL)
  tools <- tryCatch(names(obj$tools), error = function(e) NULL)
  prompts <- tryCatch(prompt_choices(store), error = function(e) character())
  n_messages <- sum(vapply(obj$messages %||% list(), function(m) !identical(m$role, "system"), logical(1L)))
  tagList(
    tags$dl(
      class = "m7-kv",
      tags$dt("Messages"), tags$dd(n_messages),
      if (!is.null(stats)) tagList(
        tags$dt("Cost so far"), tags$dd(fmt_cost(as_number(stats$estimated_cost))),
        tags$dt("Budget"), tags$dd(if (is.na(as_number(stats$budget))) "none" else fmt_cost(as_number(stats$budget))),
        tags$dt("Remaining"), tags$dd(fmt_cost(as_number(stats$budget_remaining)))
      ),
      if (inherits(obj, "Agent")) tagList(
        tags$dt("Tools"), tags$dd(tools_label(obj, tools))
      ),
      if (inherits(obj, "RouterAgent")) tagList(
        tags$dt("Routes"),
        tags$dd(paste(tryCatch(obj$route_names(), error = function(e) character()), collapse = ", "))
      ),
      if (inherits(obj, "Agent") && !is.null(tryCatch(obj$memory, error = function(e) NULL))) tagList(
        tags$dt("Memory"),
        tags$dd(tryCatch(sprintf("%d lesson(s)", length(obj$memory$lessons)), error = function(e) "on"))
      )
    ),
    if (is_scalar_string(obj$role %||% obj$instruction)) {
      tagList(div(class = "m7-section-title", "Instruction"), pre_block(obj$role %||% obj$instruction))
    },
    if (is.function(obj$update_instruction)) {
      tagList(
        div(class = "m7-section-title", "Swap in a prompt version"),
        if (length(prompts)) {
          div(
            class = "m7-inline-form",
            shiny::selectInput(ns("prompt_ref"), NULL, choices = prompts, width = "100%"),
            shiny::actionButton(ns("apply_prompt"), "Use as instruction", class = "btn-sm btn-outline-primary")
          )
        } else {
          div(class = "m7-muted", "Create prompts in the Prompts tab to swap them in here.")
        }
      )
    }
  )
}

prompt_choices <- function(store) {
  rows <- db_query(store, "SELECT name, version, labels FROM prompts ORDER BY name, version DESC")
  if (nrow(rows) == 0L) return(character())
  labels <- vapply(rows$labels, function(l) {
    l <- unlist(from_json(l))
    if (length(l)) paste0(" [", paste(l, collapse = ", "), "]") else ""
  }, character(1L))
  stats::setNames(paste0(rows$name, "::", rows$version), paste0(rows$name, " v", rows$version, labels))
}

parse_prompt_ref <- function(ref) {
  if (!is_scalar_string(ref) || !grepl("::", ref, fixed = TRUE)) return(NULL)
  parts <- strsplit(ref, "::", fixed = TRUE)[[1L]]
  list(name = paste(parts[-length(parts)], collapse = "::"), version = as.integer(parts[[length(parts)]]))
}

lead_panel <- function(ns, key, obj) {
  tagList(
    object_head(key, obj),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Run"),
        bslib::card_body(
          div(class = "m7-segment mb-2", shiny::radioButtons(
            ns("lead_mode"), NULL, inline = TRUE,
            choices = c("Orchestrate" = "invoke", "Plan only" = "plan",
                        "Broadcast" = "broadcast", "Judge" = "judge")
          )),
          div(`data-submit` = ns("lead_run"), shiny::textAreaInput(
            ns("lead_prompt"), NULL, rows = 3, width = "100%",
            placeholder = "Describe a task for the team... (Ctrl/Cmd + Enter to run)"
          )),
          hitl_controls(ns, obj, "lead"),
          div(class = "d-flex gap-2 align-items-center",
              bslib::input_task_button(ns("lead_run"), "Run", icon = shiny::icon("play")),
              shiny::uiOutput(ns("last_trace_link"), inline = TRUE))
        )
      ),
      bslib::card(bslib::card_header("Team"), bslib::card_body(shiny::uiOutput(ns("lead_team"))))
    ),
    shiny::uiOutput(ns("lead_result"))
  )
}

result_card <- function(ns, res) {
  body <- if (!is.null(res$error)) {
    div(class = "m7-error-box", res$error)
  } else if (is_pending_value(res$value)) {
    div(
      div(class = "m7-muted mb-2", sprintf("Paused at step %s (%s) - waiting for a human decision.",
                                           res$value$step, res$value$station)),
      shiny::actionButton(ns("goto_review"), "Open review", icon = shiny::icon("user-check"),
                          class = "btn-sm btn-warning")
    )
  } else {
    text_block(as_text(res$value), markdown = TRUE)
  }
  bslib::card(
    bslib::card_header(div(
      class = "d-flex gap-2 align-items-center",
      span("Result"),
      status_badge(if (!is.null(res$error)) "error" else if (is_pending_value(res$value)) "paused" else "ok")
    )),
    bslib::card_body(body)
  )
}

lead_result_ui <- function(ns, obj, res) {
  if (is.null(res)) return(NULL)
  steps <- if (identical(res$mode, "invoke")) obj$agents_interaction else if (identical(res$mode, "plan")) obj$plan
  details <- if (!is.null(res$error) || is.null(res$value)) {
    NULL
  } else if (res$mode %in% c("invoke", "plan") && length(steps)) {
    bslib::card(
      bslib::card_header(if (identical(res$mode, "plan")) "Plan" else "Delegation steps"),
      bslib::card_body(
        div(class = "m7-plan-graph", DiagrammeR::grVizOutput(ns("lead_graph"), height = "110px")),
        lapply(seq_along(steps), function(i) {
          s <- steps[[i]]
          response <- if (!is.null(s$response) && !is.na(s$response[[1L]])) s$response
          div(
            class = "m7-step",
            div(class = "m7-step-head", sprintf("Step %d", i), span(class = "m7-chip", s$agent_name),
                if (isTRUE(s$edited_by_hitl)) span(class = "m7-badge m7-status-paused", "edited by human")),
            div(class = "m7-muted mb-1", preview(s$prompt, 400L)),
            if (!is.null(response)) text_block(as_text(response), markdown = TRUE)
          )
        })
      )
    )
  } else if (identical(res$mode, "broadcast")) {
    bslib::card(
      bslib::card_header("Responses"),
      bslib::card_body(lapply(res$value, function(r) div(
        class = "m7-step",
        div(class = "m7-step-head", span(class = "m7-chip", r$agent_name), span(class = "m7-muted", r$model_name %||% "")),
        text_block(as_text(r$response), markdown = TRUE)
      )))
    )
  } else if (identical(res$mode, "judge")) {
    bslib::card(
      bslib::card_header("Proposals"),
      bslib::card_body(lapply(res$value$proposals, function(p) div(
        class = "m7-step",
        div(class = "m7-step-head", span(class = "m7-chip", p$agent_name)),
        text_block(as_text(p$response), markdown = TRUE)
      )))
    )
  }

  summary <- res
  summary$value <- switch(
    res$mode,
    plan = paste(vapply(res$value %||% list(), function(s) paste0("- ", s$agent_name, ": ", s$prompt), character(1L)), collapse = "\n"),
    broadcast = paste(length(res$value), "agents answered - see below."),
    judge = res$value$chosen_response,
    res$value
  )
  if (is_pending_value(res$value)) summary$value <- res$value
  tagList(result_card(ns, summary), details)
}

workflow_panel <- function(ns, key, obj) {
  tagList(
    object_head(key, obj),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(bslib::card_header("Graph"),
                  bslib::card_body(DiagrammeR::grVizOutput(ns("wf_graph"), height = "300px"))),
      bslib::card(
        bslib::card_header("Run"),
        bslib::card_body(
          div(`data-submit` = ns("wf_run"), shiny::textAreaInput(
            ns("wf_input"), NULL, rows = 4, width = "100%",
            placeholder = "Input for the entry Station... (Ctrl/Cmd + Enter to run)"
          )),
          hitl_controls(ns, obj, "wf"),
          div(
            class = "d-flex gap-2 align-items-center",
            bslib::input_task_button(ns("wf_run"), "Run workflow", icon = shiny::icon("play")),
            shiny::actionButton(ns("wf_clear_cache"), "Clear cache", icon = shiny::icon("broom"),
                                class = "btn-outline-secondary"),
            shiny::uiOutput(ns("last_trace_link"), inline = TRUE)
          ),
          if (isTRUE(obj$use_cache)) {
            div(class = "m7-muted mt-2", "Caching is on: Stations reuse results for inputs they have already seen.")
          }
        )
      )
    ),
    shiny::uiOutput(ns("wf_checks")),
    shiny::uiOutput(ns("wf_result")),
    bslib::card(bslib::card_header("Run history"), bslib::card_body(shiny::uiOutput(ns("wf_history"))))
  )
}

# The agent's tools, marking those that call another agent ($as_tool()).
tools_label <- function(obj, tools) {
  if (!length(tools)) return("none")
  agent_tools <- vapply(tryCatch(obj$tools, error = function(e) list()), function(tool) {
    length(tool_agents_of(tool)) > 0L
  }, logical(1L))
  labels <- ifelse(tools %in% names(agent_tools)[agent_tools], paste0(tools, " (agent)"), tools)
  paste(labels, collapse = ", ")
}

tool_agents_of <- function(tool) tool_agents_in(list(tool))
