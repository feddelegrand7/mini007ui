#' Score traces
#'
#' @description
#' Attach an evaluation to a trace (or to one observation of it): a human
#' rating, the result of an automated check, the verdict of an LLM judge...
#' Scores are shown in the trace explorer and averaged on the dashboard.
#'
#' @param trace_id The id of the trace to score (see [get_traces()]).
#' @param name Name of the score, e.g. `"helpfulness"` or `"correct"`.
#' @param value A single number. Use `1`/`0` for pass/fail style scores.
#' @param comment Optional free-text comment.
#' @param observation_id Optional id of a specific observation of the trace.
#' @param source Who produced the score, e.g. `"human"` or `"api"`.
#' @param store A store, see [set_store()].
#'
#' @return `score_trace()` returns the new score id, invisibly.
#'   `get_scores()` returns a data frame.
#' @examples
#' set_store(tempfile(fileext = ".sqlite"))
#' agent <- mini007::Agent$new("echo", "You repeat things.", mock_chat())
#' instrument(agent)
#' agent$invoke("Hi!")
#' id <- get_traces()$trace_id[1]
#' score_trace(id, "helpfulness", 0.8, comment = "Short but fine")
#' get_scores(id)
#' @export
score_trace <- function(trace_id, name, value, comment = NULL, observation_id = NULL,
                        source = "api", store = get_store()) {
  store <- open_store(store)
  if (!is_scalar_string(trace_id)) stop("`trace_id` must be a single string.", call. = FALSE)
  if (!is_scalar_string(name) || !nzchar(name)) stop("`name` must be a single, non-empty string.", call. = FALSE)
  if (!is.numeric(value) || length(value) != 1L || is.na(value)) {
    stop("`value` must be a single number.", call. = FALSE)
  }
  exists <- db_query(store, "SELECT COUNT(*) AS n FROM observations WHERE trace_id = ?", list(trace_id))$n
  if (exists == 0L) stop("No trace found with id '", trace_id, "'.", call. = FALSE)

  id <- new_id()
  db_exec(store, "
    INSERT INTO scores (id, trace_id, obs_id, name, value, comment, source, created_at)
    VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
    list(id, trace_id, observation_id, name, as.numeric(value), comment, source, now_ts())
  )
  invisible(id)
}

#' @rdname score_trace
#' @export
get_scores <- function(trace_id = NULL, store = get_store()) {
  store <- open_store(store)
  sql <- "SELECT id, trace_id, obs_id, name, value, comment, source, created_at FROM scores"
  out <- if (is.null(trace_id)) {
    db_query(store, paste(sql, "ORDER BY created_at DESC"))
  } else {
    db_query(store, paste(sql, "WHERE trace_id = ? ORDER BY created_at DESC"), list(trace_id))
  }
  out$created_at <- as_posix(out$created_at)
  out
}

delete_score <- function(score_id, store = get_store()) {
  db_exec(open_store(store), "DELETE FROM scores WHERE id = ?", list(score_id))
}
