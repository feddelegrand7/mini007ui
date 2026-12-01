#' Read recorded traces
#'
#' @description
#' * `get_traces()` returns one row per trace (a top-level call such as
#'   `agent$invoke()` or `workflow$run()`), with its total latency, token
#'   usage, cost and average score.
#' * `get_trace()` returns every observation of one trace - spans,
#'   generations, tool calls and HITL events - ordered by start time.
#'
#' @param limit Maximum number of traces to return (most recent first).
#' @param search Optional text matched against the trace name, input and
#'   output.
#' @param status Optional status filter: `"ok"`, `"error"`, `"paused"` or
#'   `"running"`.
#' @param object Optional name of the agent/workflow that started the trace.
#' @param since Optional `POSIXct` (or epoch seconds): only traces started
#'   after it.
#' @param store A store, see [set_store()].
#'
#' @return A data frame.
#' @examples
#' set_store(tempfile(fileext = ".sqlite"))
#' agent <- mini007::Agent$new("echo", "You repeat things.", mock_chat())
#' instrument(agent)
#' agent$invoke("Hi!")
#' traces <- get_traces()
#' traces[, c("name", "status", "latency", "cost")]
#' get_trace(traces$trace_id[1])[, c("type", "name", "status")]
#' @export
get_traces <- function(limit = 200L, search = NULL, status = NULL, object = NULL,
                       since = NULL, store = get_store()) {
  store <- open_store(store)
  where <- "parent_id IS NULL"
  params <- list()
  if (is_scalar_string(search) && nzchar(search)) {
    where <- c(where, "(name LIKE ? OR input LIKE ? OR output LIKE ?)")
    pattern <- paste0("%", search, "%")
    params <- c(params, pattern, pattern, pattern)
  }
  if (is_scalar_string(status) && nzchar(status)) {
    where <- c(where, "status = ?")
    params <- c(params, status)
  }
  if (is_scalar_string(object) && nzchar(object)) {
    where <- c(where, "object_name = ?")
    params <- c(params, object)
  }
  if (!is.null(since) && length(since) == 1L && !is.na(since)) {
    where <- c(where, "start_time >= ?")
    params <- c(params, as.numeric(since))
  }
  params <- c(params, as.integer(limit))

  sql <- paste0("
    WITH roots AS (
      SELECT * FROM observations
       WHERE ", paste(where, collapse = " AND "), "
       ORDER BY start_time DESC
       LIMIT ?
    ),
    agg AS (
      SELECT trace_id,
             SUM(cost)                     AS cost,
             SUM(input_tokens)             AS input_tokens,
             SUM(output_tokens)            AS output_tokens,
             COUNT(*)                      AS n_observations,
             SUM(type = 'generation')      AS n_generations,
             SUM(status = 'error')         AS n_errors
        FROM observations
       WHERE trace_id IN (SELECT id FROM roots)
       GROUP BY trace_id
    ),
    sc AS (
      SELECT trace_id, AVG(value) AS score, COUNT(*) AS n_scores
        FROM scores
       WHERE trace_id IN (SELECT id FROM roots)
       GROUP BY trace_id
    )
    SELECT r.id AS trace_id, r.name, r.object_class, r.object_name, r.method,
           r.model, r.input, r.output, r.status, r.error, r.start_time,
           r.end_time, r.end_time - r.start_time AS latency, r.session_id,
           agg.cost, agg.input_tokens, agg.output_tokens, agg.n_observations,
           agg.n_generations, agg.n_errors, sc.score, sc.n_scores
      FROM roots r
      LEFT JOIN agg ON agg.trace_id = r.id
      LEFT JOIN sc  ON sc.trace_id  = r.id
     ORDER BY r.start_time DESC")
  out <- db_query(store, sql, params)
  out$start_time <- as_posix(out$start_time)
  out$end_time <- as_posix(out$end_time)
  out
}

#' @rdname get_traces
#' @param trace_id The id of a trace, as found in `get_traces()$trace_id`.
#' @export
get_trace <- function(trace_id, store = get_store()) {
  store <- open_store(store)
  if (!is_scalar_string(trace_id)) stop("`trace_id` must be a single string.", call. = FALSE)
  out <- db_query(store, "
    SELECT id, trace_id, parent_id, type, name, object_class, object_name,
           object_id, method, model, provider, input, output, status, error,
           start_time, end_time, end_time - start_time AS latency,
           input_tokens, output_tokens, cost, session_id, metadata
      FROM observations
     WHERE trace_id = ?
     ORDER BY start_time, updated_at", list(trace_id))
  out$start_time <- as_posix(out$start_time)
  out$end_time <- as_posix(out$end_time)
  out
}

as_posix <- function(x) {
  as.POSIXct(as.numeric(x), origin = "1970-01-01")
}

# -- aggregates used by the dashboard ------------------------------------------------

dashboard_kpis <- function(store, since = NULL) {
  since <- if (is.null(since)) 0 else as.numeric(since)
  roots <- db_query(store, "
    SELECT status, end_time - start_time AS latency
      FROM observations
     WHERE parent_id IS NULL AND start_time >= ?", list(since))
  gens <- db_query(store, "
    SELECT COUNT(*) AS n, SUM(cost) AS cost, SUM(input_tokens) AS input_tokens,
           SUM(output_tokens) AS output_tokens
      FROM observations
     WHERE type = 'generation' AND start_time >= ?", list(since))
  ok_latency <- roots$latency[roots$status == "ok" & !is.na(roots$latency)]
  list(
    traces = nrow(roots),
    errors = sum(roots$status == "error"),
    paused = sum(roots$status == "paused"),
    generations = gens$n %||% 0,
    cost = gens$cost,
    input_tokens = gens$input_tokens,
    output_tokens = gens$output_tokens,
    p50 = if (length(ok_latency)) stats::median(ok_latency) else NA_real_,
    p95 = if (length(ok_latency)) unname(stats::quantile(ok_latency, 0.95)) else NA_real_
  )
}

dashboard_timeseries <- function(store, since = NULL, buckets = 24L) {
  now <- now_ts()
  first <- db_query(store, "SELECT MIN(start_time) AS t FROM observations WHERE parent_id IS NULL")$t
  if (is.null(first) || is.na(first)) return(NULL)
  # Show at least the last 30 minutes so a burst of traces still reads as a
  # timeline.
  from <- if (is.null(since)) min(first, now - 1800) else as.numeric(since)
  width <- max((now - from) / buckets, 1)
  rows <- db_query(store, "
    SELECT MIN(CAST((start_time - ?) / ? AS INTEGER), ?) AS bucket,
           COUNT(*) AS n, SUM(status = 'error') AS errors
      FROM observations
     WHERE parent_id IS NULL AND start_time >= ?
     GROUP BY bucket", list(from, width, buckets - 1L, from))
  out <- data.frame(bucket = seq_len(buckets) - 1L, n = 0, errors = 0)
  idx <- match(rows$bucket, out$bucket)
  keep <- !is.na(idx)
  out$n[idx[keep]] <- rows$n[keep]
  out$errors[idx[keep]] <- rows$errors[keep]
  out$start <- as_posix(from + out$bucket * width)
  out$width <- width
  out
}

# Usage of LLM calls grouped by the agent that made them (the object behind
# the parent span of each generation) or by model.
dashboard_usage <- function(store, since = NULL, by = c("agent", "model")) {
  by <- match.arg(by)
  since <- if (is.null(since)) 0 else as.numeric(since)
  group <- if (by == "agent") "COALESCE(p.object_name, g.model, 'unknown')" else "COALESCE(g.model, 'unknown')"
  db_query(store, paste0("
    SELECT ", group, " AS label,
           COUNT(*) AS calls,
           SUM(g.cost) AS cost,
           SUM(g.input_tokens) AS input_tokens,
           SUM(g.output_tokens) AS output_tokens,
           AVG(g.end_time - g.start_time) AS avg_latency,
           SUM(g.status = 'error') AS errors
      FROM observations g
      LEFT JOIN observations p ON p.id = g.parent_id
     WHERE g.type = 'generation' AND g.start_time >= ?
     GROUP BY label
     ORDER BY calls DESC"), list(since))
}

dashboard_scores <- function(store, since = NULL) {
  since <- if (is.null(since)) 0 else as.numeric(since)
  db_query(store, "
    SELECT name, AVG(value) AS mean, COUNT(*) AS n
      FROM scores
     WHERE created_at >= ?
     GROUP BY name
     ORDER BY n DESC", list(since))
}

# LLM calls with tokens but no cost (their model had no price), by model.
dashboard_unpriced <- function(store, since = NULL) {
  since <- if (is.null(since)) 0 else as.numeric(since)
  db_query(store, "
    SELECT model, COUNT(*) AS n
      FROM observations
     WHERE type = 'generation' AND cost IS NULL AND model IS NOT NULL
       AND (input_tokens IS NOT NULL OR output_tokens IS NOT NULL)
       AND start_time >= ?
     GROUP BY model
     ORDER BY n DESC", list(since))
}

# A few traces worth a look: the latest failures, or the slowest successes.
dashboard_notable <- function(store, since = NULL, kind = c("errors", "slowest"), n = 5L) {
  kind <- match.arg(kind)
  since <- if (is.null(since)) 0 else as.numeric(since)
  sql <- if (kind == "errors") "
    SELECT id AS trace_id, name, error, start_time, end_time - start_time AS latency
      FROM observations
     WHERE parent_id IS NULL AND status = 'error' AND start_time >= ?
     ORDER BY start_time DESC
     LIMIT ?" else "
    SELECT id AS trace_id, name, error, start_time, end_time - start_time AS latency
      FROM observations
     WHERE parent_id IS NULL AND status = 'ok' AND end_time IS NOT NULL AND start_time >= ?
     ORDER BY latency DESC
     LIMIT ?"
  out <- db_query(store, sql, list(since, as.integer(n)))
  out$start_time <- as_posix(out$start_time)
  out
}

trace_object_names <- function(store) {
  db_query(store, "
    SELECT DISTINCT object_name FROM observations
     WHERE parent_id IS NULL AND object_name IS NOT NULL
     ORDER BY object_name")$object_name
}
