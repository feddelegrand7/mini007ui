# Tracing engine: records observations (spans, generations, tool calls and
# HITL events) for instrumented methods. See instrument.R for how methods are
# wrapped. Every function here is called through safely()/run_in_span() so a
# failure to record never affects the traced call.

# Entry point installed as the "hook" of every wrapped method.
traced_method <- function(spec, original, env, call_fn, get_args) {
  self <- get0("self", envir = env, inherits = FALSE)
  if (isTRUE(spec$recursive) && !is.null(self)) safely(instrument_children(self))
  # Forcing the arguments here evaluates each promise exactly once; the
  # original method then receives the already-evaluated promises.
  args <- get_args()
  args <- tryCatch(name_args(args, names(formals(original))), error = function(e) args)

  switch(
    spec$kind,
    generation = trace_generation(self, spec, args, call_fn),
    resume     = trace_resume(self, spec, args, call_fn),
    trace_span(self, spec, args, call_fn)
  )
}

# -- span context ----------------------------------------------------------------

current_context <- function() {
  n <- length(.state$stack)
  if (n == 0L) NULL else .state$stack[[n]]
}

push_context <- function(ctx) {
  .state$stack[[length(.state$stack) + 1L]] <- ctx
}

# Pop `id` and anything stacked above it (left over by a non-local exit).
pop_context <- function(id) {
  ids <- vapply(.state$stack, function(s) s$obs_id, character(1L))
  pos <- match(id, ids)
  if (!is.na(pos)) .state$stack <- .state$stack[seq_len(pos - 1L)]
}

# -- writing observations ----------------------------------------------------------

span_start <- function(type, name, input = NULL, object = list(), method = NULL,
                       metadata = NULL, parent = current_context()) {
  store <- get_store()
  id <- new_id()
  start <- now_ts()
  trace_id <- if (is.null(parent)) id else parent$trace_id
  db_exec(store, "
    INSERT INTO observations
      (id, trace_id, parent_id, type, name, object_class, object_name, object_id,
       method, model, provider, input, status, start_time, session_id, metadata,
       updated_at)
    VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'running', ?, ?, ?, ?)",
    list(
      id, trace_id, parent$obs_id, type, name, object$class, object$name,
      object$id, method, object$model, object$provider, as_text(input), start,
      .state$session_id, to_json(metadata), start
    )
  )
  push_context(list(trace_id = trace_id, obs_id = id))
  if (is.null(parent)) .state$last_root <- id
  list(id = id, trace_id = trace_id, start = start, store = store)
}

span_end <- function(span, output = NULL, status = "ok", error = NULL, usage = NULL) {
  pop_context(span$id)
  end <- now_ts()
  db_exec(span$store, "
    UPDATE observations
       SET output = ?, status = ?, error = ?, end_time = ?,
           input_tokens = ?, output_tokens = ?, cost = ?, updated_at = ?
     WHERE id = ?",
    list(
      as_text(output), status, error, end, usage$input_tokens,
      usage$output_tokens, usage$cost, end, span$id
    )
  )
  invisible(NULL)
}

# Insert an already-finished observation (tool calls, HITL events).
record_observation <- function(parent, type, name, input = NULL, output = NULL,
                               status = "ok", error = NULL, metadata = NULL,
                               start = now_ts(), end = start, object = list(),
                               usage = NULL) {
  id <- new_id()
  db_exec(parent$store, "
    INSERT INTO observations
      (id, trace_id, parent_id, type, name, object_class, object_name, model,
       provider, input, output, status, error, start_time, end_time,
       input_tokens, output_tokens, cost, session_id, metadata, updated_at)
    VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    list(
      id, parent$trace_id, parent$id, type, name, object$class, object$name,
      object$model, object$provider, as_text(input), as_text(output), status,
      error, start, end, usage$input_tokens, usage$output_tokens, usage$cost,
      .state$session_id, to_json(metadata), now_ts()
    )
  )
  id
}

# Add entries to the metadata of an observation.
add_metadata <- function(span, extra) {
  if (!length(extra)) return(invisible(NULL))
  row <- db_query(span$store, "SELECT metadata FROM observations WHERE id = ?", list(span$id))
  if (nrow(row) == 0L) return(invisible(NULL))
  metadata <- from_json(row$metadata)
  metadata[names(extra)] <- extra
  db_exec(span$store, "UPDATE observations SET metadata = ?, updated_at = ? WHERE id = ?",
          list(to_json(metadata), now_ts(), span$id))
}

# Update a finished observation in place (a paused run that got resumed).
update_observation <- function(store, id, output = NULL, status, error = NULL) {
  t <- now_ts()
  db_exec(store, "
    UPDATE observations
       SET output = COALESCE(?, output), status = ?, error = ?, end_time = ?,
           updated_at = ?
     WHERE id = ?",
    list(as_text(output), status, error, t, t, id)
  )
}

# Run `call_fn` inside `span`. Errors are recorded with a calling handler (so
# the original traceback is untouched) and the span is always closed, even
# on interrupts.
run_in_span <- function(span, call_fn, finish, on_error = NULL) {
  done <- FALSE
  err <- NULL
  on.exit(if (!done) {
    msg <- err %||% "Interrupted before completion"
    safely(span_end(span, status = "error", error = msg))
    if (is.function(on_error)) safely(on_error(msg))
  }, add = TRUE)
  result <- withCallingHandlers(
    call_fn(),
    error = function(e) err <<- strip_ansi(conditionMessage(e))
  )
  done <- TRUE
  safely(finish(result))
  result
}

# -- spans for mini007 methods -----------------------------------------------------

trace_span <- function(self, spec, args, call_fn) {
  info <- describe_call(self, spec, args)
  streamed <- is_streamed_call(self, spec, args)
  if (streamed) safely(sync_prices(get_store()))
  before <- if (streamed) safely(chat_snapshot(self$llm_object))
  span <- safely(span_start(
    type = "span", name = info$name, input = info$input, object = info$object,
    method = spec$name, metadata = info$metadata
  ))
  if (is.null(span)) return(call_fn())

  run_in_span(span, call_fn, finish = function(result) {
    if (!is.null(before)) safely(record_streamed_generation(span, self, before))
    safely(add_metadata(span, metadata_after(self, spec, result)))
    if (is_pending_value(result)) {
      span_end(span, output = result, status = "paused")
      record_pause(event_parent = span, anchor = span, pending = result)
    } else {
      span_end(span, output = result, status = "ok")
    }
  })
}

# A streamed call goes through the chat's $stream(), which is not wrapped:
# its usage is read from the chat's turns once the stream has ended.
is_streamed_call <- function(self, spec, args) {
  inherits(self, "Agent") && !inherits(self, c("LeadAgent", "RouterAgent")) &&
    spec$name %in% c("invoke", "plan_and_execute") &&
    (isTRUE(args$stream) || is.function(args$on_event)) &&
    !is.null(tryCatch(self$llm_object, error = function(e) NULL))
}

record_streamed_generation <- function(span, self, before) {
  chat <- self$llm_object
  recorded <- db_query(span$store,
    "SELECT COUNT(*) AS n FROM observations WHERE parent_id = ? AND type = 'generation'",
    list(span$id))
  if (recorded$n[[1L]] > 0L) return(invisible(NULL))
  usage <- chat_usage(chat, before)
  turns <- chat$get_turns()
  if (length(turns) <= (before$n_turns %||% length(turns))) return(invisible(NULL))
  last <- turns[[length(turns)]]
  obj <- object_info(chat)
  id <- record_observation(
    parent = span, type = "generation",
    name = paste(obj$model %||% "LLM call", "(streamed)"),
    output = content_text(slot_value(last, "contents")[[1L]]),
    start = span$start, end = now_ts(), object = obj, usage = usage,
    metadata = list(streamed = TRUE)
  )
  generation <- list(id = id, trace_id = span$trace_id, store = span$store)
  for (tool in usage$tools) safely(record_tool(generation, tool))
  invisible(id)
}

# What a call leaves on its object that is worth keeping in the trace: a
# ReActAgent's steps, a RouterAgent's decision, a plan and its results.
metadata_after <- function(self, spec, result) {
  out <- list()
  if (inherits(self, "ReActAgent") && identical(spec$name, "invoke")) {
    trace <- tryCatch(self$trace, error = function(e) NULL)
    if (is.data.frame(trace) && nrow(trace)) {
      out$react_steps <- lapply(seq_len(nrow(trace)), function(i) list(
        step = trace$step[[i]], type = trace$type[[i]],
        tool = if (is.na(trace$tool[[i]])) NULL else trace$tool[[i]],
        content = clip(trace$content[[i]]),
        is_error = isTRUE(trace$is_error[[i]])
      ))
    }
  }
  if (inherits(self, "RouterAgent") && spec$name %in% c("invoke", "route")) {
    decision <- if (identical(spec$name, "route")) result else {
      tryCatch(self$last_route(), error = function(e) NULL)
    }
    if (is.list(decision) && !is.null(decision$agent_name)) {
      out$route <- list(
        agent = decision$agent_name, reason = decision$reason,
        fallback = isTRUE(decision$fallback)
      )
    }
  }
  if (identical(spec$name, "plan_and_execute")) {
    steps <- tryCatch(self$last_plan$steps, error = function(e) NULL)
    if (is.data.frame(steps) && nrow(steps)) {
      out$plan <- lapply(seq_len(nrow(steps)), function(i) list(
        step = steps$step[[i]], task = steps$task[[i]],
        result = if (is.na(steps$result[[i]])) NULL else clip(steps$result[[i]])
      ))
    }
  }
  out
}

clip <- function(x, n = 2000L) {
  x <- as.character(x)
  if (length(x) != 1L || is.na(x)) return(x)
  if (nchar(x) > n) paste0(substr(x, 1L, n), "...") else x
}

describe_call <- function(self, spec, args) {
  obj <- object_info(self)
  method <- sub("^\\.", "", spec$name)
  input <- switch(
    spec$name,
    invoke = , generate_plan = , broadcast = , plan_and_execute = , route = ,
    judge_and_choose_best_response = , agents_dialog = args$prompt,
    design = , interview = args$goal,
    revise = , write_tools = args$feedback,
    draft_blueprint = NULL,
    run = , .invoke_handler_safe = , .execute_parallel_group_compute = args$input,
    generate_execute_r_code = args$code_description,
    validate_response = args[intersect(
      names(args), c("prompt", "response", "validation_criteria", "validation_score")
    )],
    if (length(args)) args else NULL
  )
  name <- paste0(obj$name %||% obj$class, " \u00b7 ", method)
  metadata <- obj$metadata
  if (!is.null(args$type)) {
    metadata$structured <- TRUE
    fields <- names(slot_value(args$type, "properties") %||% slot_value(slot_value(args$type, "items"), "properties"))
    if (length(fields)) metadata$fields <- as.list(fields)
  }

  if (identical(spec$kind, "station")) {
    station <- args$station
    handler <- station$handler
    handler_info <- object_info(handler)
    name <- paste0("station \u00b7 ", station$name %||% "?")
    obj <- list(
      class = "Station", name = station$name,
      model = handler_info$model, provider = handler_info$provider
    )
    metadata <- list(
      workflow = obj_name(self),
      handler = handler_label(handler),
      max_retries = station$max_retries,
      has_fallback = !is.null(station$fallback)
    )
  } else if (identical(spec$kind, "parallel")) {
    group <- args$group
    name <- paste0("parallel \u00b7 ", paste(group$stations, collapse = " | "))
    obj <- list(class = "ParallelGroup", name = obj_name(self))
    metadata <- list(
      workflow = obj_name(self), from = group$from,
      stations = as.list(group$stations), to = group$to
    )
  }

  list(name = name, input = input, object = obj, metadata = metadata)
}

obj_name <- function(x) {
  nm <- tryCatch(x$name, error = function(e) NULL)
  if (is_scalar_string(nm)) nm else NULL
}

handler_label <- function(h) {
  if (inherits(h, c("Agent", "WorkflowAgent"))) {
    paste0(class(h)[[1L]], ": ", obj_name(h) %||% "?")
  } else if (is.function(h)) {
    "function"
  } else {
    class(h)[[1L]]
  }
}

slot_value <- function(x, name) {
  tryCatch(eval(call("@", x, as.name(name))), error = function(e) NULL)
}

object_info <- function(x) {
  if (is.null(x)) return(list())
  cls <- class(x)[[1L]]

  if (inherits(x, "Chat")) {
    provider <- tryCatch(x$get_provider(), error = function(e) NULL)
    model <- slot_value(provider, "model") %||%
      tryCatch(x$get_model(), error = function(e) NULL)
    return(list(
      class = "Chat",
      name = if (is_scalar_string(model)) model else NULL,
      model = if (is_scalar_string(model)) model else NULL,
      provider = if (is_scalar_string(slot_value(provider, "name"))) slot_value(provider, "name")
    ))
  }

  if (!inherits(x, c("Agent", "WorkflowAgent", "Workflow"))) {
    return(list(class = if (is.function(x)) "function" else cls))
  }

  metadata <- list()
  if (inherits(x, "Agent")) {
    metadata$instruction <- if (inherits(x, "ReActAgent")) {
      tryCatch(x$role, error = function(e) NULL)
    } else {
      tryCatch(x$instruction, error = function(e) NULL)
    }
    tools <- tryCatch(names(x$tools), error = function(e) NULL)
    if (length(tools)) metadata$tools <- as.list(tools)
    budget <- suppressWarnings(as.numeric(tryCatch(x$budget, error = function(e) NA)))
    if (length(budget) == 1L && !is.na(budget)) metadata$budget <- budget
  }
  if (inherits(x, "RouterAgent")) {
    metadata$routes <- as.list(tryCatch(x$route_names(), error = function(e) character()))
  }
  if (inherits(x, "LeadAgent")) {
    metadata$agents <- as.list(vapply(x$agents, function(a) obj_name(a) %||% "?", character(1L)))
    metadata$hitl_steps <- as.list(x$hitl_steps)
  }
  if (inherits(x, "Workflow")) {
    stations <- tryCatch(x$.__enclos_env__$private$.stations, error = function(e) list())
    metadata$stations <- as.list(names(stations))
    metadata$hitl_steps <- as.list(x$hitl_steps)
    metadata$use_cache <- x$use_cache
  }
  scalar <- function(v) if (is_scalar_string(v)) v else NULL
  list(
    class = cls,
    name = obj_name(x),
    id = scalar(tryCatch(x$agent_id, error = function(e) NULL)),
    model = scalar(tryCatch(x$model_name, error = function(e) NULL)),
    provider = scalar(tryCatch(x$model_provider, error = function(e) NULL)),
    metadata = if (length(metadata)) metadata
  )
}

# -- generations (LLM round-trips) -------------------------------------------------

trace_generation <- function(self, spec, args, call_fn) {
  safely(sync_prices(get_store()))
  obj <- object_info(self)
  before <- safely(chat_snapshot(self), default = list())
  metadata <- list(
    system_prompt = safely(self$get_system_prompt()),
    history_turns = before$n_turns,
    structured = identical(spec$name, "chat_structured")
  )
  span <- safely(span_start(
    type = "generation", name = obj$model %||% "LLM call",
    input = generation_input(args), object = obj, method = spec$name,
    metadata = metadata
  ))
  if (is.null(span)) return(call_fn())

  run_in_span(span, call_fn, finish = function(result) {
    usage <- safely(chat_usage(self, before), default = list())
    span_end(span, output = result, status = "ok", usage = usage)
    for (tool in usage$tools) safely(record_tool(span, tool))
  })
}

generation_input <- function(args) {
  nms <- names(args) %||% rep("", length(args))
  keep <- args[!nms %in% c("echo", "type", "convert")]
  if (length(keep) == 0L) return(NULL)
  paste(vapply(keep, as_text, character(1L)), collapse = "\n\n")
}

as_number <- function(x) {
  v <- suppressWarnings(as.numeric(unclass(x)))
  if (length(v) >= 1L && !is.na(v[[1L]])) v[[1L]] else NA_real_
}

chat_snapshot <- function(chat) {
  list(
    n_turns = length(chat$get_turns()),
    cost = tryCatch(as_number(chat$get_cost()), error = function(e) NA_real_)
  )
}

# Token usage, cost and tool calls of the turns appended by one chat() call.
chat_usage <- function(chat, before) {
  turns <- chat$get_turns()
  n0 <- before$n_turns %||% length(turns)
  new_turns <- if (length(turns) > n0) turns[seq.int(n0 + 1L, length(turns))] else list()

  input_tokens <- output_tokens <- turn_cost <- 0
  has_tokens <- has_cost <- FALSE
  tools <- list()
  # A price registered with mini007::set_prices() (or on the app's Models
  # page) takes precedence over ellmer's, as it does for the agents' cost.
  price <- safely(chat_price(chat))

  for (turn in new_turns) {
    if (identical(slot_value(turn, "role"), "assistant")) {
      tokens <- as.numeric(slot_value(turn, "tokens"))
      if (length(tokens) >= 2L && !anyNA(tokens[1:2])) {
        input_tokens <- input_tokens + tokens[[1L]]
        output_tokens <- output_tokens + tokens[[2L]]
        has_tokens <- TRUE
      }
      cost <- if (!is.null(price) && length(tokens) >= 2L && !anyNA(tokens[1:2])) {
        tokens_cost(tokens, price)
      } else {
        as_number(slot_value(turn, "cost"))
      }
      if (!is.na(cost)) {
        turn_cost <- turn_cost + cost
        has_cost <- TRUE
      }
    }
    for (content in slot_value(turn, "contents") %||% list()) {
      cls <- class(content)[[1L]]
      if (grepl("ContentToolRequest", cls, fixed = TRUE)) {
        id <- slot_value(content, "id") %||% new_id()
        tools[[id]] <- list(
          name = slot_value(content, "name"),
          arguments = slot_value(content, "arguments")
        )
      } else if (grepl("ContentToolResult", cls, fixed = TRUE)) {
        id <- slot_value(slot_value(content, "request"), "id") %||% new_id()
        tool <- tools[[id]] %||% list(name = "tool")
        tool$result <- slot_value(content, "value")
        tool$error <- slot_value(content, "error")
        tools[[id]] <- tool
      }
    }
  }

  if (!has_cost && is.null(price)) {
    after <- tryCatch(as_number(chat$get_cost()), error = function(e) NA_real_)
    if (!is.na(after) && !is.na(before$cost %||% NA)) {
      turn_cost <- max(after - before$cost, 0)
      has_cost <- TRUE
    }
  }

  list(
    input_tokens = if (has_tokens) input_tokens,
    output_tokens = if (has_tokens) output_tokens,
    cost = if (has_cost) turn_cost,
    tools = unname(tools)
  )
}

record_tool <- function(span, tool) {
  error <- tool$error
  error_msg <- if (inherits(error, "condition")) conditionMessage(error)
               else if (!is.null(error)) as_text(error)
  record_observation(
    parent = span, type = "tool", name = tool$name %||% "tool",
    input = tool$arguments, output = tool$result,
    status = if (is.null(error_msg)) "ok" else "error", error = error_msg,
    object = list(class = "Tool", name = tool$name)
  )
}

# -- human-in-the-loop pauses ------------------------------------------------------

# A run/invoke returned a `mini007_pending` object: record the pause as an
# event and remember which trace it belongs to, so that `$resume()` can
# continue the same trace. `anchor` is the span of the original run.
record_pause <- function(event_parent, anchor, pending) {
  event_id <- record_observation(
    parent = event_parent, type = "event",
    name = paste0("awaiting review \u00b7 step ", pending$step, " \u00b7 ", pending$station),
    input = pending$input, output = pending$proposed_output, status = "paused",
    metadata = list(
      request_id = pending$request_id, step = pending$step, station = pending$station
    )
  )
  .state$links[[pending$request_id]] <- list(
    trace_id = anchor$trace_id, span_id = anchor$id,
    event_id = event_id, store = anchor$store
  )
  invisible(event_id)
}

resolve_pause_event <- function(link, action, value) {
  row <- db_query(link$store, "SELECT name, metadata FROM observations WHERE id = ?", list(link$event_id))
  if (nrow(row) == 0L) return(invisible(NULL))
  metadata <- from_json(row$metadata)
  metadata$decision <- action
  if (identical(action, "edit")) metadata$edited_output <- value
  t <- now_ts()
  db_exec(link$store, "
    UPDATE observations
       SET name = ?, status = ?, metadata = ?, end_time = ?, updated_at = ?
     WHERE id = ?",
    list(
      sub("^awaiting review", "human review", row$name),
      if (identical(action, "abort")) "error" else "ok",
      to_json(metadata), t, t, link$event_id
    )
  )
}

trace_resume <- function(self, spec, args, call_fn) {
  obj <- object_info(self)
  request_id <- args$request_id
  action <- (args$action %||% "continue")[[1L]]
  link <- if (is_scalar_string(request_id)) .state$links[[request_id]] else NULL
  parent <- if (!is.null(link)) {
    list(trace_id = link$trace_id, obs_id = link$span_id)
  } else {
    current_context()
  }

  span <- safely(span_start(
    type = "span",
    name = paste0(obj$name %||% obj$class, " \u00b7 resume (", action, ")"),
    input = if (identical(action, "edit")) args$value else paste("Human decision:", action),
    object = obj, method = "resume",
    metadata = list(request_id = request_id, action = action),
    parent = parent
  ))
  if (is.null(span)) return(call_fn())

  if (!is.null(link)) {
    safely(resolve_pause_event(link, action, args$value))
    .state$links[[request_id]] <- NULL
  }
  anchor <- if (!is.null(link)) {
    list(id = link$span_id, trace_id = link$trace_id, store = link$store)
  } else {
    span
  }

  run_in_span(
    span, call_fn,
    finish = function(result) {
      paused <- is_pending_value(result)
      span_end(span, output = result, status = if (paused) "paused" else "ok")
      if (paused) record_pause(event_parent = span, anchor = anchor, pending = result)
      if (!is.null(link)) {
        update_observation(link$store, link$span_id, output = result,
                           status = if (paused) "paused" else "ok")
      }
    },
    on_error = function(msg) {
      if (!is.null(link)) update_observation(link$store, link$span_id, status = "error", error = msg)
    }
  )
}
