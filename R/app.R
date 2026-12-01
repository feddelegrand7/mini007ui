#' Launch the mini007ui app
#'
#' @description
#' Opens the mini007ui control room in your browser:
#'
#' * **Dashboard** - traces, LLM calls, cost, tokens, latency and errors over
#'   time, broken down by agent and model.
#' * **Traces** - every recorded call as a tree of spans and LLM generations
#'   with a timeline, inputs, outputs, token usage, cost, errors and scores.
#' * **Playground** - chat with live agents, run LeadAgents (orchestrate,
#'   plan, broadcast, judge) and Workflows (with their graph).
#' * **Review** - approve, edit or abort Workflow/LeadAgent runs paused at a
#'   human-in-the-loop step.
#' * **Prompts** - versioned prompts with labels, diffs and one-click use as
#'   an agent's instruction.
#' * **Models** - the models your agents called, with their usage and price.
#'   Set a price for models ellmer has none for; it is saved in the store,
#'   used for the cost of new calls and can fill in the cost of past ones.
#'
#' `launch_ui()` runs the app in the current R session, which lets the
#' Playground and Review pages drive the live objects you pass in; the R
#' console is busy until you stop the app. To keep the console free, use
#' `launch_ui_background()` instead: it serves the same app from a separate R
#' process that reads the store file, so traces recorded by the objects you
#' work with in the console appear live (the Playground and Review pages are
#' only available with `launch_ui()`).
#'
#' @param ... mini007 objects (`Agent`, `LeadAgent`, `Workflow`,
#'   `WorkflowAgent`) to make available in the app, optionally named, or
#'   lists of them.
#' @param objects For `mini007ui_app()`: a (named) list of mini007 objects,
#'   as passed to `...` in `launch_ui()`.
#' @param store A store or a path to a store file (see [set_store()]); it
#'   becomes the active store.
#' @param instrument If `TRUE` (default), [instrument()] the objects so their
#'   calls are traced.
#' @param host,port,launch.browser Passed to [shiny::runApp()].
#'
#' @return `launch_ui()` returns when the app stops. `launch_ui_background()`
#'   returns the background process (a [callr::r_bg()] handle); call
#'   `$kill()` on it to stop the app. `mini007ui_app()` returns a
#'   `shiny.appobj`, e.g. to deploy the app or embed it elsewhere.
#' @examples
#' if (interactive()) {
#'   researcher <- mini007::Agent$new(
#'     name = "researcher",
#'     instruction = "You are a research assistant.",
#'     llm_object = ellmer::chat("openai/gpt-4.1-mini", echo = "none")
#'   )
#'   launch_ui(researcher)
#' }
#' @export
launch_ui <- function(..., store = get_store(), instrument = TRUE,
                      host = "127.0.0.1", port = NULL,
                      launch.browser = interactive()) {
  objects <- collect_objects(list(...))
  store <- activate_store(store)
  if (isTRUE(instrument) && length(objects)) instrument(objects)
  shiny::runApp(
    mini007ui_app(objects, store),
    host = host, port = port, launch.browser = launch.browser
  )
}

#' @rdname launch_ui
#' @export
mini007ui_app <- function(objects = list(), store = get_store()) {
  objects <- collect_objects(objects)
  store <- open_store(store)
  shiny::shinyApp(ui = app_ui(objects, store), server = app_server(objects, store))
}

#' @rdname launch_ui
#' @export
launch_ui_background <- function(store = get_store(), host = "127.0.0.1", port = 7007L,
                                 launch.browser = interactive()) {
  if (!requireNamespace("callr", quietly = TRUE)) {
    stop("launch_ui_background() needs the 'callr' package: install.packages(\"callr\").", call. = FALSE)
  }
  store <- open_store(store)
  if (identical(store$path, ":memory:")) {
    stop("An in-memory store cannot be shared with another process; use set_store(\"traces.sqlite\").", call. = FALSE)
  }
  proc <- callr::r_bg(
    function(path, host, port) {
      mini007ui::set_store(path)
      shiny::runApp(mini007ui::mini007ui_app(), host = host, port = port, launch.browser = FALSE)
    },
    args = list(path = store$path, host = host, port = as.integer(port)),
    supervise = TRUE
  )
  url <- sprintf("http://%s:%d", host, as.integer(port))
  if (!wait_for_url(url, proc)) {
    err <- tryCatch(proc$read_all_error(), error = function(e) "")
    proc$kill()
    stop("The app did not start.\n", err, call. = FALSE)
  }
  message("mini007ui is running at ", url, " (stop it with $kill() on the returned process).")
  if (isTRUE(launch.browser)) utils::browseURL(url)
  invisible(proc)
}

#' Try mini007ui offline
#'
#' Starts the app on a fully offline demo: mock agents, a LeadAgent and a
#' Workflow (see [demo_objects()]), a few pre-recorded traces, prompt versions
#' and a run waiting for human review. No API key is needed. The demo uses a
#' temporary store and restores your active store when the app stops.
#'
#' @inheritParams launch_ui
#' @return Returns when the app stops.
#' @examples
#' if (interactive()) launch_demo()
#' @export
launch_demo <- function(host = "127.0.0.1", port = NULL, launch.browser = interactive()) {
  previous <- .state$store
  on.exit(.state$store <- previous, add = TRUE)
  path <- file.path(tempdir(), "mini007ui-demo.sqlite")
  unlink(paste0(path, c("", "-wal", "-shm")))
  store <- set_store(path)
  objects <- demo_objects()
  instrument(objects)
  message("mini007ui: recording a few demo traces...")
  seed_demo(objects, store)
  shiny::runApp(
    mini007ui_app(objects, store),
    host = host, port = port, launch.browser = launch.browser
  )
}

wait_for_url <- function(url, proc, timeout = 20) {
  deadline <- Sys.time() + timeout
  while (Sys.time() < deadline) {
    if (!proc$is_alive()) return(FALSE)
    if (url_responds(url)) return(TRUE)
    Sys.sleep(0.25)
  }
  FALSE
}

# TRUE when something answers at `url`. The connection is opened and closed
# within this call; a refused connection fails to open and returns FALSE.
url_responds <- function(url) {
  tryCatch({
    con <- suppressWarnings(url(url, open = "rb"))
    close(con)
    TRUE
  }, error = function(e) FALSE)
}

activate_store <- function(store) {
  store <- open_store(store)
  .state$store <- store
  safely(sync_prices(store))
  store
}

# Normalise the objects handed to the app into a uniquely named list.
collect_objects <- function(objects) {
  flat <- list()
  labels <- character()
  walk <- function(x, label) {
    if (inherits(x, c("Agent", "Workflow", "WorkflowAgent"))) {
      flat[[length(flat) + 1L]] <<- x
      labels[[length(labels) + 1L]] <<- if (nzchar(label)) label else (obj_name(x) %||% class(x)[[1L]])
    } else if (is.list(x) && !is.object(x)) {
      nms <- names(x) %||% rep("", length(x))
      for (i in seq_along(x)) walk(x[[i]], nms[[i]])
    } else {
      stop("Unsupported object: ", class(x)[[1L]], ". Pass mini007 Agents, LeadAgents, Workflows or WorkflowAgents.", call. = FALSE)
    }
  }
  nms <- names(objects) %||% rep("", length(objects))
  for (i in seq_along(objects)) walk(objects[[i]], nms[[i]])
  names(flat) <- make.unique(labels, sep = "_")
  flat
}

# -- UI / server ----------------------------------------------------------------------

m7ui_dependency <- function() {
  htmltools::htmlDependency(
    name = "mini007ui",
    version = as.character(utils::packageVersion("mini007ui")),
    src = system.file("www", package = "mini007ui"),
    stylesheet = "mini007ui.css",
    script = "mini007ui.js"
  )
}

app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    primary = "#4f46e5",
    base_font = bslib::font_collection(
      "Inter", "-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto",
      "Helvetica Neue", "Arial", "sans-serif"
    ),
    code_font = bslib::font_collection(
      "JetBrains Mono", "SFMono-Regular", "Menlo", "Consolas", "monospace"
    ),
    "border-radius" = "0.5rem",
    "card-cap-bg" = "transparent"
  )
}

favicon_uri <- function() {
  svg <- paste0(
    "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 32 32'>",
    "<rect width='32' height='32' rx='7' fill='%234f46e5'/>",
    "<text x='16' y='21' font-family='Arial' font-size='12' font-weight='700' ",
    "fill='white' text-anchor='middle'>007</text></svg>"
  )
  paste0("data:image/svg+xml,", svg)
}

app_ui <- function(objects, store) {
  bslib::page_navbar(
    id = "nav",
    title = span(class = "m7-brand", span(class = "m7-logo", "007"), "mini007ui"),
    window_title = "mini007ui",
    theme = app_theme(),
    fillable = FALSE,
    header = tagList(
      m7ui_dependency(),
      tags$head(tags$link(rel = "icon", type = "image/svg+xml", href = favicon_uri())),
      shiny::useBusyIndicators(spinners = FALSE, pulse = TRUE)
    ),
    bslib::nav_panel("Dashboard", value = "dashboard", icon = shiny::icon("gauge-high"),
                     div(class = "m7-page", mod_dashboard_ui("dashboard"))),
    bslib::nav_panel("Traces", value = "traces", icon = shiny::icon("list-ul"),
                     div(class = "m7-page", mod_traces_ui("traces"))),
    bslib::nav_panel("Playground", value = "playground", icon = shiny::icon("comments"),
                     div(class = "m7-page", mod_playground_ui("playground", objects))),
    bslib::nav_panel(tagList("Review", shiny::uiOutput("review_badge", inline = TRUE)),
                     value = "review", icon = shiny::icon("user-check"),
                     div(class = "m7-page", mod_review_ui("review"))),
    bslib::nav_panel("Prompts", value = "prompts", icon = shiny::icon("file-lines"),
                     div(class = "m7-page", mod_prompts_ui("prompts"))),
    bslib::nav_panel("Models", value = "models", icon = shiny::icon("microchip"),
                     div(class = "m7-page", mod_models_ui("models"))),
    bslib::nav_spacer(),
    bslib::nav_item(span(class = "m7-store-pill", title = store$path,
                         shiny::icon("database"), basename(store$path))),
    bslib::nav_item(bslib::input_dark_mode(id = "dark_mode"))
  )
}

app_server <- function(objects, store) {
  function(input, output, session) {
    # Everything shown comes from the store; polling a cheap fingerprint keeps
    # the views live, including traces written by other R processes.
    revision <- shiny::reactivePoll(
      1500, session,
      checkFunc = function() tryCatch(store_revision(store), error = function(e) NA),
      valueFunc = function() tryCatch(store_revision(store), error = function(e) NA)
    )
    # Live objects (pending HITL requests, messages) only change through the
    # app itself while it runs.
    live <- shiny::reactiveVal(0L)
    touch <- function() live(live() + 1L)

    open_trace <- shiny::reactiveVal(NULL)
    navigate <- function(tab, trace_id = NULL) {
      bslib::nav_select("nav", tab, session = session)
      if (!is.null(trace_id)) open_trace(list(id = trace_id, at = now_ts()))
    }

    mod_dashboard_server("dashboard", store, revision, navigate)
    mod_traces_server("traces", store, revision, open_trace)
    mod_playground_server("playground", objects, store, live, touch, navigate)
    pending_count <- mod_review_server("review", objects, store, live, touch, navigate)
    mod_prompts_server("prompts", store, revision, objects, touch)
    mod_models_server("models", store, revision)

    output$review_badge <- shiny::renderUI({
      n <- pending_count()
      if (n > 0L) span(class = "badge rounded-pill text-bg-warning ms-1", n)
    })
  }
}
