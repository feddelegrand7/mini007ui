# Review: human-in-the-loop inbox for Workflow / LeadAgent runs paused with
# `set_hitl(steps, mode = "pause")`.

mod_review_ui <- function(id) {
  ns <- shiny::NS(id)
  tagList(
    div(
      class = "m7-page-head",
      div(
        tags$h4("Human review"),
        tags$p("Runs paused at a human-in-the-loop step. Approve the proposed output, edit it before approving, or abort the run.")
      )
    ),
    shiny::uiOutput(ns("items"))
  )
}

mod_review_server <- function(id, objects, store, live, touch, navigate) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    pending <- shiny::reactive({
      live()
      list_pending(objects)
    })

    output$items <- shiny::renderUI({
      items <- pending()
      if (length(items) == 0L) {
        return(bslib::card(bslib::card_body(empty_state(
          "Nothing to review",
          tags$p("When a Workflow or LeadAgent reaches a human-in-the-loop step in pause mode, it shows up here:"),
          tags$pre(class = "m7-pre", paste(
            "workflow$set_hitl(steps = 2, mode = \"pause\")",
            "workflow$run(\"...\")   # from the console, or from the Playground",
            sep = "\n"
          )),
          if (!any(vapply(objects, supports_pause, logical(1L)))) {
            tags$p(class = "m7-muted mt-2",
                   "None of the live objects supports pause mode (needs mini007 >= 0.6.0) - or no Workflow/LeadAgent was passed to the app.")
          },
          icon = "user-check"
        ))))
      }
      tagList(lapply(items, review_card, ns = ns))
    })

    shiny::observeEvent(input$decision, {
      decision <- input$decision
      item <- Filter(function(x) identical(x$key, decision$key), pending())
      if (length(item) == 0L) {
        shiny::showNotification("This request is no longer pending.", type = "warning")
        touch()
        return()
      }
      item <- item[[1L]]
      action <- decision$action
      value <- NULL
      if (identical(action, "approve")) {
        edited <- input[[paste0("edit_", item$key)]]
        if (is_scalar_string(edited) && !identical(edited, as_text(item$proposed_output))) {
          action <- "edit"
          value <- edited
        } else {
          action <- "continue"
        }
      }

      res <- run_live(item$object$resume(item$request_id, action = action, value = value))
      if (identical(action, "abort")) {
        shiny::showNotification(sprintf("Run of %s aborted.", item$object_name), duration = 4)
      } else if (!is.null(res$error)) {
        shiny::showNotification(res$error, type = "error", duration = 8)
      } else if (is_pending_value(res$value)) {
        shiny::showNotification(
          sprintf("%s paused again at step %s (%s).", item$object_name, res$value$step, res$value$station),
          type = "warning", duration = 6
        )
      } else {
        trace_id <- item$trace_id
        shiny::showModal(shiny::modalDialog(
          title = sprintf("%s finished", item$object_name),
          size = "l", easyClose = TRUE,
          text_block(as_text(res$value), markdown = TRUE),
          footer = tagList(
            if (!is.null(trace_id)) shiny::actionButton(ns("view_trace"), "View trace", icon = shiny::icon("magnifying-glass")),
            shiny::modalButton("Close")
          )
        ))
        last_trace(trace_id)
      }
      touch()
    })

    last_trace <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$view_trace, {
      shiny::removeModal()
      navigate("traces", last_trace())
    })

    shiny::observeEvent(input$open_trace, navigate("traces", input$open_trace))

    shiny::reactive(length(pending()))
  })
}

# Collect the pending HITL requests held by the live objects. mini007 keeps
# them in each object's private `.pending` list (they only live in memory),
# which is also why runs paused from the console before the app started show
# up here.
list_pending <- function(objects) {
  items <- list()
  for (name in names(objects)) {
    obj <- objects[[name]]
    if (!inherits(obj, c("Workflow", "LeadAgent")) || !supports_pause(obj)) next
    pending <- tryCatch(obj$.__enclos_env__$private$.pending, error = function(e) list())
    for (request_id in names(pending)) {
      p <- pending[[request_id]]
      entry <- if (inherits(obj, "Workflow")) {
        state <- p$state
        list(
          step = state$steps_taken,
          station = if (identical(state$context$kind, "parallel")) "parallel group" else state$current,
          input = state$current_input,
          proposed_output = state$proposed_result
        )
      } else {
        step <- obj$agents_interaction[[p$step]]
        list(step = p$step, station = step$agent_name, input = step$prompt, proposed_output = step$response)
      }
      items[[length(items) + 1L]] <- c(entry, list(
        key = gsub("[^A-Za-z0-9]", "_", request_id),
        request_id = request_id,
        object = obj,
        object_name = name,
        kind = class(obj)[[1L]],
        trace_id = .state$links[[request_id]]$trace_id
      ))
    }
  }
  items
}

review_card <- function(item, ns) {
  action_button <- function(label, action, icon, class) {
    tags$button(
      type = "button", class = paste("btn btn-sm", class),
      `data-action-input` = ns("decision"), `data-key` = item$key, `data-action` = action,
      shiny::icon(icon), label
    )
  }
  bslib::card(
    class = "m7-review-card",
    bslib::card_header(div(
      class = "d-flex gap-2 align-items-center flex-wrap",
      class_icon(item$kind), tags$strong(item$object_name),
      span(class = "m7-chip", sprintf("step %s", item$step)),
      span(class = "m7-chip", item$station),
      status_badge("paused"),
      if (!is.null(item$trace_id)) {
        tags$a(
          href = "#", class = "ms-auto small",
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;",
                            ns("open_trace"), item$trace_id),
          shiny::icon("magnifying-glass"), " View trace"
        )
      }
    )),
    bslib::card_body(
      div(class = "m7-section-title mt-0", "Input received"),
      text_block(as_text(item$input)),
      div(class = "m7-section-title", "Proposed output - edit it to change what the next step receives"),
      shiny::textAreaInput(ns(paste0("edit_", item$key)), NULL, value = as_text(item$proposed_output),
                           rows = 7, width = "100%"),
      div(
        class = "m7-review-actions",
        action_button(" Abort run", "abort", "ban", "btn-outline-danger"),
        action_button(" Approve", "approve", "check", "btn-success")
      )
    )
  )
}
