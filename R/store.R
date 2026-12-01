#' Trace store
#'
#' @description
#' mini007ui keeps everything it records - traces, scores and prompt
#' versions - in a single local SQLite file (the *store*).
#'
#' * `set_store()` opens (and creates if needed) a store and makes it the
#'   active one. Every instrumented object writes to the active store.
#' * `get_store()` returns the active store, opening the default one on first
#'   use.
#'
#' The default location is a file in the session's temporary directory, so
#' traces disappear when R exits. Point `set_store()` at a file of your own to
#' keep them, or set `options(mini007ui.store = "path/to/traces.sqlite")` in
#' your `.Rprofile`. Model prices set on the app's Models page are saved in the
#' store and registered with mini007 (see `mini007::set_prices()`) when the
#' store becomes active. Because the store is a plain SQLite file, a second R
#' process (see [launch_ui_background()]) can read it while you keep working in
#' the console.
#'
#' @param path Path to the SQLite file. Use `":memory:"` for a throw-away
#'   in-memory store (it cannot be shared with another process).
#'
#' @return An `m7ui_store` object (invisibly for `set_store()`).
#' @examples
#' store <- set_store(tempfile(fileext = ".sqlite"))
#' store
#' identical(get_store(), store)
#' @export
set_store <- function(path = default_store_path()) {
  store <- open_store(path)
  old <- .state$store
  if (!is.null(old) && !identical(old, store)) close_store(old)
  .state$store <- store
  # Prices saved in this store apply to every agent of the session.
  safely(sync_prices(store))
  invisible(store)
}

#' @rdname set_store
#' @export
get_store <- function() {
  if (is.null(.state$store)) set_store()
  .state$store
}

default_store_path <- function() {
  getOption("mini007ui.store", file.path(tempdir(), "mini007ui-traces.sqlite"))
}

open_store <- function(path) {
  if (inherits(path, "m7ui_store")) return(path)
  if (!is_scalar_string(path) || !nzchar(path)) {
    stop("`path` must be a single, non-empty string.", call. = FALSE)
  }
  if (!identical(path, ":memory:")) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    path <- normalizePath(path, mustWork = FALSE)
  }
  store <- new.env(parent = emptyenv())
  store$path <- path
  store$con  <- NULL
  store$pid  <- NULL
  class(store) <- "m7ui_store"
  store_con(store)
  store
}

# Return a live connection, (re)connecting when the store was never
# connected, was serialised to another process, or lost its connection.
store_con <- function(store) {
  con <- store$con
  if (is.null(con) || !identical(store$pid, Sys.getpid()) || !DBI::dbIsValid(con)) {
    con <- DBI::dbConnect(RSQLite::SQLite(), store$path)
    if (!identical(store$path, ":memory:")) {
      DBI::dbGetQuery(con, "PRAGMA journal_mode = WAL")
      DBI::dbExecute(con, "PRAGMA synchronous = NORMAL")
    }
    DBI::dbGetQuery(con, "PRAGMA busy_timeout = 5000")
    create_schema(con)
    store$con <- con
    store$pid <- Sys.getpid()
  }
  con
}

close_store <- function(store) {
  con <- store$con
  if (!is.null(con) && identical(store$pid, Sys.getpid()) && DBI::dbIsValid(con)) {
    try(DBI::dbDisconnect(con), silent = TRUE)
  }
  store$con <- NULL
  invisible(NULL)
}

create_schema <- function(con) {
  statements <- c(
    "CREATE TABLE IF NOT EXISTS observations (
       id            TEXT PRIMARY KEY,
       trace_id      TEXT NOT NULL,
       parent_id     TEXT,
       type          TEXT NOT NULL,
       name          TEXT,
       object_class  TEXT,
       object_name   TEXT,
       object_id     TEXT,
       method        TEXT,
       model         TEXT,
       provider      TEXT,
       input         TEXT,
       output        TEXT,
       status        TEXT NOT NULL DEFAULT 'running',
       error         TEXT,
       start_time    REAL NOT NULL,
       end_time      REAL,
       input_tokens  REAL,
       output_tokens REAL,
       cost          REAL,
       session_id    TEXT,
       metadata      TEXT,
       updated_at    REAL NOT NULL
     )",
    "CREATE INDEX IF NOT EXISTS idx_obs_trace   ON observations(trace_id)",
    "CREATE INDEX IF NOT EXISTS idx_obs_parent  ON observations(parent_id)",
    "CREATE INDEX IF NOT EXISTS idx_obs_start   ON observations(start_time)",
    "CREATE INDEX IF NOT EXISTS idx_obs_updated ON observations(updated_at)",
    "CREATE TABLE IF NOT EXISTS scores (
       id         TEXT PRIMARY KEY,
       trace_id   TEXT NOT NULL,
       obs_id     TEXT,
       name       TEXT NOT NULL,
       value      REAL,
       comment    TEXT,
       source     TEXT,
       created_at REAL NOT NULL
     )",
    "CREATE INDEX IF NOT EXISTS idx_scores_trace ON scores(trace_id)",
    "CREATE TABLE IF NOT EXISTS prompts (
       id             TEXT PRIMARY KEY,
       name           TEXT NOT NULL,
       version        INTEGER NOT NULL,
       text           TEXT NOT NULL,
       labels         TEXT,
       config         TEXT,
       commit_message TEXT,
       created_at     REAL NOT NULL,
       updated_at     REAL NOT NULL,
       UNIQUE (name, version)
     )",
    # Model prices in USD per million tokens. `provider` is '' for "any
    # provider" (SQLite treats NULLs as distinct in a UNIQUE constraint).
    "CREATE TABLE IF NOT EXISTS prices (
       provider     TEXT NOT NULL DEFAULT '',
       model        TEXT NOT NULL,
       input        REAL NOT NULL,
       output       REAL NOT NULL,
       cached_input REAL,
       updated_at   REAL NOT NULL,
       UNIQUE (provider, model)
     )"
  )
  for (sql in statements) DBI::dbExecute(con, sql)
  invisible(NULL)
}

# Parameters for DBI must be length-1 values; map NULL to NA (bound as NULL).
sql_params <- function(params) {
  lapply(unname(params), function(p) {
    if (is.null(p) || length(p) == 0L) return(NA)
    p[[1L]]
  })
}

db_exec <- function(store, sql, params = NULL) {
  con <- store_con(store)
  if (is.null(params)) DBI::dbExecute(con, sql)
  else DBI::dbExecute(con, sql, params = sql_params(params))
}

db_query <- function(store, sql, params = NULL) {
  con <- store_con(store)
  if (is.null(params)) DBI::dbGetQuery(con, sql)
  else DBI::dbGetQuery(con, sql, params = sql_params(params))
}

# A cheap fingerprint of the store's content, polled by the app to refresh
# its views whenever an instrumented object (in this or another R process)
# writes something.
store_revision <- function(store) {
  res <- db_query(store, "
    SELECT (SELECT COUNT(*) FROM observations)                  AS n_obs,
           (SELECT COALESCE(MAX(updated_at), 0) FROM observations) AS obs_upd,
           (SELECT COUNT(*) FROM scores)                        AS n_scores,
           (SELECT COUNT(*) FROM prompts)                       AS n_prompts,
           (SELECT COALESCE(MAX(updated_at), 0) FROM prompts)   AS prompts_upd,
           (SELECT COUNT(*) FROM prices)                        AS n_prices,
           (SELECT COALESCE(MAX(updated_at), 0) FROM prices)    AS prices_upd")
  paste(unlist(res, use.names = FALSE), collapse = ":")
}

#' Delete recorded traces
#'
#' Removes every observation (and every score) from a store. Prompts are
#' kept.
#'
#' @param store A store, see [set_store()].
#' @return The number of deleted observations, invisibly.
#' @examples
#' store <- set_store(tempfile(fileext = ".sqlite"))
#' clear_traces(store)
#' @export
clear_traces <- function(store = get_store()) {
  store <- open_store(store)
  n <- db_exec(store, "DELETE FROM observations")
  db_exec(store, "DELETE FROM scores")
  .state$links <- list()
  invisible(n)
}

# Remove one trace: its observations and its scores.
delete_trace <- function(trace_id, store = get_store()) {
  store <- open_store(store)
  n <- db_exec(store, "DELETE FROM observations WHERE trace_id = ?", list(trace_id))
  db_exec(store, "DELETE FROM scores WHERE trace_id = ?", list(trace_id))
  invisible(n)
}

#' @export
print.m7ui_store <- function(x, ...) {
  counts <- tryCatch(
    db_query(x, "SELECT (SELECT COUNT(*) FROM observations WHERE parent_id IS NULL) AS traces,
                        (SELECT COUNT(*) FROM observations) AS observations,
                        (SELECT COUNT(DISTINCT name) FROM prompts) AS prompts"),
    error = function(e) NULL
  )
  cat("<mini007ui store>\n")
  cat("  path:         ", x$path, "\n", sep = "")
  if (!is.null(counts)) {
    cat("  traces:       ", counts$traces, "\n", sep = "")
    cat("  observations: ", counts$observations, "\n", sep = "")
    cat("  prompts:      ", counts$prompts, "\n", sep = "")
  }
  invisible(x)
}
