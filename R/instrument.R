#' Instrument mini007 objects
#'
#' @description
#' `instrument()` makes a mini007 object observable. From then on, every call
#' to its main methods is recorded as a trace in the active store (see
#' [set_store()]), together with the nested calls it triggers: a `LeadAgent`
#' trace contains its planning LLM calls and one span per delegated agent, a
#' `Workflow` trace contains one span per Station, and every LLM round-trip
#' is recorded as a *generation* with its model, token usage, cost and tool
#' calls.
#'
#' | Object           | Traced methods |
#' |------------------|----------------|
#' | `Agent`          | `invoke()`, `plan_and_execute()`, `validate_response()`, `generate_execute_r_code()`, `clear_and_summarise_messages()` |
#' | `ReActAgent`     | as `Agent`; the span of `invoke()` also records the Think / Act / Observe steps |
#' | `RouterAgent`    | `invoke()`, `route()`; the span records the chosen agent and the reason |
#' | `ArchitectAgent` | `design()`, `interview()`, `draft_blueprint()`, `revise()`, `write_tools()`, `build()` |
#' | `LeadAgent`      | `invoke()`, `resume()`, `generate_plan()`, `broadcast()`, `judge_and_choose_best_response()`, `agents_dialog()`, `validate_response()` |
#' | `Workflow`       | `run()`, `resume()`, each Station, each parallel group |
#' | `WorkflowAgent`  | `invoke()` |
#' | ellmer `Chat`    | `chat()`, `chat_structured()` (as generations) |
#'
#' Agents called by other agents are traced inside the caller's trace: the
#' agents a `RouterAgent` routes to, and agents used as tools through
#' `$as_tool()` (their calls appear under the LLM call that asked for
#' them). A streamed call (`stream = TRUE` or `on_event`) is recorded as one
#' generation with its tokens and cost once the stream ends.
#'
#' Instrumentation happens **in place**: R6 objects are references, so the
#' object you pass (and every other reference to it, e.g. inside a
#' `LeadAgent` or a Workflow Station) is traced. Clones made afterwards with
#' `$clone_agent()` are traced too, and correctly attributed to the clone.
#'
#' Tracing never changes what a method returns and never makes it fail: if
#' recording fails (for example because the store file is not writable), the
#' call proceeds untraced and a single warning is emitted. Calls executed in
#' `mirai` daemons (parallel Stations, parallel broadcasts) are not traced
#' individually; the parallel group itself is. Set
#' `options(mini007ui.enabled = FALSE)` to pause tracing globally.
#'
#' @param x An `Agent`, `LeadAgent`, `Workflow`, `WorkflowAgent`, an ellmer
#'   `Chat`, or a list of those.
#' @param recursive If `TRUE` (default), also instrument the objects `x`
#'   delegates to (its LLM object, a LeadAgent's registered agents, a
#'   Workflow's Station handlers). Objects registered *after* the call are
#'   picked up automatically the next time `x` runs.
#' @param quiet If `FALSE`, print a one-line summary.
#'
#' @return `x`, invisibly.
#' @examples
#' set_store(tempfile(fileext = ".sqlite"))
#' agent <- mini007::Agent$new(
#'   name = "echo",
#'   instruction = "You repeat things.",
#'   llm_object = mock_chat()
#' )
#' instrument(agent)
#' agent$invoke("Hello there")
#' get_traces()[, c("name", "status", "input_tokens", "output_tokens")]
#' @export
instrument <- function(x, recursive = TRUE, quiet = TRUE) {
  objects <- flatten_objects(x)
  if (length(objects) == 0L) {
    stop(
      "`x` must be a mini007 Agent, LeadAgent, Workflow, WorkflowAgent, ",
      "an ellmer Chat, or a list of those.",
      call. = FALSE
    )
  }
  n <- 0L
  for (obj in objects) n <- n + instrument_tree(obj, recursive = recursive)
  if (!isTRUE(quiet)) {
    message(
      "mini007ui: ", n, " object(s) instrumented; traces are written to ",
      get_store()$path
    )
  }
  invisible(x)
}

#' @rdname instrument
#' @export
uninstrument <- function(x, recursive = TRUE) {
  for (obj in flatten_objects(x)) uninstrument_tree(obj, recursive, seen = new.env())
  invisible(x)
}

#' @rdname instrument
#' @return `is_instrumented()`: `TRUE` if any traced method of `x` is wrapped.
#' @export
is_instrumented <- function(x) {
  specs <- method_specs(x)
  if (is.null(specs)) return(FALSE)
  any(vapply(specs, function(s) {
    fn <- method_get(x, s)
    is.function(fn) && !is.null(attr(fn, "m7ui"))
  }, logical(1L)))
}

# -- internals -----------------------------------------------------------------

is_traceable <- function(x) {
  inherits(x, "R6") && !is.null(method_specs(x))
}

flatten_objects <- function(x) {
  if (is_traceable(x)) return(list(x))
  if (is.list(x) && !is.object(x)) return(unlist(lapply(x, flatten_objects), recursive = FALSE))
  list()
}

# Which methods to wrap, per class. `kind` selects the tracing behaviour and
# `where` whether the method lives in the public or the private environment.
method_specs <- function(x) {
  s <- function(name, kind = "span", where = "public") {
    list(name = name, kind = kind, where = where)
  }
  if (inherits(x, "Chat")) {
    return(list(s("chat", "generation"), s("chat_structured", "generation")))
  }
  if (inherits(x, "LeadAgent")) {
    return(list(
      s("invoke"), s("resume", "resume"), s("generate_plan"), s("broadcast"),
      s("judge_and_choose_best_response"), s("agents_dialog"),
      s("validate_response")
    ))
  }
  if (inherits(x, "ArchitectAgent")) {
    return(c(agent_specs(s), list(
      s("design"), s("interview"), s("draft_blueprint"), s("revise"),
      s("write_tools"), s("build")
    )))
  }
  if (inherits(x, "RouterAgent")) {
    return(c(agent_specs(s), list(s("route"))))
  }
  if (inherits(x, "Agent")) {
    return(agent_specs(s))
  }
  if (inherits(x, "WorkflowAgent")) {
    return(list(s("invoke")))
  }
  if (inherits(x, "Workflow")) {
    return(list(
      s("run"), s("resume", "resume"),
      s(".invoke_handler_safe", "station", "private"),
      s(".execute_parallel_group_compute", "parallel", "private")
    ))
  }
  NULL
}

# generate_and_register_tool() is deliberately left alone: it evaluates the
# generated code in its caller's environment, which a wrapper would change.
# plan_and_execute() only exists in recent mini007 versions; a method that
# is missing is simply not wrapped.
agent_specs <- function(s) {
  list(
    s("invoke"), s("plan_and_execute"), s("validate_response"),
    s("generate_execute_r_code"), s("clear_and_summarise_messages")
  )
}

method_env <- function(x, spec) {
  if (identical(spec$where, "private")) {
    tryCatch(x$.__enclos_env__$private, error = function(e) NULL)
  } else {
    x
  }
}

method_get <- function(x, spec) {
  env <- method_env(x, spec)
  if (!is.environment(env) || !exists(spec$name, envir = env, inherits = FALSE)) return(NULL)
  get(spec$name, envir = env, inherits = FALSE)
}

method_set <- function(env, name, value) {
  locked <- bindingIsLocked(name, env)
  if (locked) unlockBinding(name, env)
  assign(name, value, envir = env)
  if (locked) lockBinding(name, env)
}

# The function installed in place of a traced method. Its environment is set
# to the original method's environment (the object's R6 enclosure), so R6
# re-binds it on `$clone()` exactly like a regular method. It therefore can
# only rely on base functions: the original method and the tracing hook are
# read from its "m7ui" attribute, and the original is re-bound to the
# *current* object at call time - which is what makes clones and objects
# serialised to other processes call their own state.
#
# The hook is skipped (and the original called directly) in any other process
# than the one that instrumented the object, e.g. inside mirai daemons.
m7ui_wrapper <- function(...) {
  .m7ui <- attr(sys.function(), "m7ui")
  .m7ui_original <- .m7ui$original
  environment(.m7ui_original) <- environment(sys.function())
  if (!identical(Sys.getpid(), .m7ui$pid) ||
      isFALSE(getOption("mini007ui.enabled")) ||
      !is.function(.m7ui$hook)) {
    return(.m7ui_original(...))
  }
  .m7ui$hook(
    .m7ui$spec,
    .m7ui_original,
    environment(sys.function()),
    function() .m7ui_original(...),
    function() list(...)
  )
}

wrap_method <- function(x, spec, recursive) {
  env <- method_env(x, spec)
  original <- method_get(x, spec)
  if (!is.function(original) || !is.null(attr(original, "m7ui"))) return(FALSE)

  spec$recursive <- recursive
  wrapper <- m7ui_wrapper
  attr(wrapper, "m7ui") <- list(
    original = original,
    spec     = spec,
    hook     = traced_method,
    pid      = Sys.getpid()
  )
  environment(wrapper) <- environment(original)
  method_set(env, spec$name, wrapper)
  TRUE
}

unwrap_method <- function(x, spec) {
  env <- method_env(x, spec)
  current <- method_get(x, spec)
  meta <- if (is.function(current)) attr(current, "m7ui") else NULL
  if (is.null(meta)) return(FALSE)
  original <- meta$original
  environment(original) <- environment(current)
  method_set(env, spec$name, original)
  TRUE
}

# Instrument `x` and, when it is newly instrumented, the objects it delegates
# to. Returns the number of newly instrumented objects. Recursing only into
# newly instrumented objects keeps this safe for cyclic object graphs; the
# tracing hook re-runs `instrument_children()` at call time anyway, so
# delegates registered later are still covered.
instrument_tree <- function(x, recursive = TRUE) {
  specs <- method_specs(x)
  if (is.null(specs)) return(0L)
  wrapped <- vapply(specs, function(s) wrap_method(x, s, recursive), logical(1L))
  n <- as.integer(any(wrapped))
  if (recursive && n > 0L) n <- n + instrument_children(x)
  n
}

instrument_children <- function(x) {
  n <- 0L
  for (child in child_objects(x)) n <- n + instrument_tree(child, recursive = TRUE)
  n
}

uninstrument_tree <- function(x, recursive, seen) {
  key <- format(x$.__enclos_env__)
  if (!is.null(seen[[key]])) return(invisible(NULL))
  assign(key, TRUE, envir = seen)
  specs <- method_specs(x)
  for (s in specs) unwrap_method(x, s)
  if (recursive) for (child in child_objects(x)) uninstrument_tree(child, recursive, seen)
  invisible(NULL)
}

child_objects <- function(x) {
  children <- list()
  if (inherits(x, "Agent")) {
    llm <- tryCatch(x$llm_object, error = function(e) NULL)
    if (is_traceable(llm)) children <- c(children, list(llm))
  }
  if (inherits(x, c("LeadAgent", "RouterAgent"))) {
    children <- c(children, Filter(is_traceable, x$agents))
  }
  if (inherits(x, "Agent")) {
    children <- c(children, tool_agents(x))
  }
  if (inherits(x, "ArchitectAgent")) {
    built <- tryCatch(x$built_agents, error = function(e) NULL)
    if (is.list(built)) children <- c(children, Filter(is_traceable, built))
  }
  if (inherits(x, "WorkflowAgent") && is_traceable(x$workflow)) {
    children <- c(children, list(x$workflow))
  }
  if (inherits(x, "Workflow")) {
    stations <- tryCatch(x$.__enclos_env__$private$.stations, error = function(e) list())
    handlers <- lapply(stations, function(s) s$handler)
    children <- c(children, Filter(is_traceable, handlers))
  }
  children
}

# The agents an agent can call through its tools, ie. tools made with
# mini007's `$as_tool()`: the tool function closes over the agent it wraps.
tool_agents <- function(x) {
  tool_agents_in(tryCatch(x$tools, error = function(e) NULL))
}

tool_agents_in <- function(tools) {
  if (!is.list(tools)) return(list())
  found <- list()
  for (tool in tools) {
    env <- tryCatch(environment(tool), error = function(e) NULL)
    if (!is.environment(env) || identical(env, globalenv()) ||
        identical(env, baseenv()) || isNamespace(env)) next
    for (name in ls(env, all.names = TRUE)) {
      obj <- tryCatch(get(name, envir = env, inherits = FALSE), error = function(e) NULL)
      if (is_traceable(obj) && !inherits(obj, "Chat")) found[[length(found) + 1L]] <- obj
    }
  }
  found
}
