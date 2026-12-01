#' Versioned prompts
#'
#' @description
#' A small prompt registry, stored alongside the traces:
#'
#' * `create_prompt()` saves a new version of a prompt (the first call
#'   creates version 1, every later call with the same `name` creates the
#'   next version).
#' * `get_prompt()` fetches a version: an explicit `version`, the version
#'   carrying a `label`, or by default the `"production"` version (falling
#'   back to the latest one).
#' * `set_prompt_labels()` moves labels such as `"production"` or
#'   `"staging"` between versions. A label points to at most one version of
#'   a prompt, so promoting a version is a one-liner.
#' * `list_prompts()` lists prompts, or the versions of one prompt.
#' * `compile_prompt()` fills \code{\{\{variable\}\}} placeholders.
#'
#' Use a prompt as an agent's instruction with
#' `Agent$new(name, instruction = get_prompt("researcher")$text, llm)` or
#' swap it on a live agent with `agent$update_instruction()`. The app shows
#' which prompt version an agent was running with in each trace.
#'
#' @param name Prompt name.
#' @param text Prompt text. May contain \code{\{\{variable\}\}} placeholders.
#' @param labels Character vector of labels to put on this version, e.g.
#'   `"production"`. Labels are moved away from other versions.
#' @param config Optional named list stored with the version (e.g. the model
#'   or temperature it was designed for).
#' @param commit_message Optional description of the change.
#' @param store A store, see [set_store()].
#'
#' @return `create_prompt()`, `get_prompt()` and `set_prompt_labels()` return
#'   an `m7ui_prompt` object (a list with `name`, `version`, `text`,
#'   `labels`, `config`, ...). `list_prompts()` returns a data frame and
#'   `compile_prompt()` a string.
#' @examples
#' set_store(tempfile(fileext = ".sqlite"))
#' create_prompt("researcher", "You are a researcher. Be concise.",
#'               labels = "production")
#' create_prompt("researcher", "You are a researcher focused on {{topic}}.",
#'               commit_message = "Parametrise the topic")
#' list_prompts()
#' get_prompt("researcher")$version            # production -> 1
#' p <- get_prompt("researcher", version = 2)
#' compile_prompt(p, topic = "polar bears")
#' set_prompt_labels("researcher", version = 2, labels = "production")
#' get_prompt("researcher")$version            # now 2
#' @export
create_prompt <- function(name, text, labels = character(), config = list(),
                          commit_message = NULL, store = get_store()) {
  store <- open_store(store)
  check_prompt_name(name)
  if (!is_scalar_string(text) || !nzchar(text)) {
    stop("`text` must be a single, non-empty string.", call. = FALSE)
  }
  labels <- check_labels(labels)
  if (!is.list(config)) stop("`config` must be a list.", call. = FALSE)

  con <- store_con(store)
  DBI::dbWithTransaction(con, {
    version <- db_query(store, "SELECT COALESCE(MAX(version), 0) + 1 AS v FROM prompts WHERE name = ?", list(name))$v
    t <- now_ts()
    db_exec(store, "
      INSERT INTO prompts (id, name, version, text, labels, config, commit_message, created_at, updated_at)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)",
      list(new_id(), name, as.integer(version), text, "[]",
           if (length(config)) to_json(config), commit_message, t, t)
    )
    if (length(labels)) assign_labels(store, name, version, labels)
  })
  get_prompt(name, version = version, store = store)
}

#' @rdname create_prompt
#' @param version Version number to fetch or label.
#' @param label Label to fetch, e.g. `"staging"`.
#' @export
get_prompt <- function(name, version = NULL, label = NULL, store = get_store()) {
  store <- open_store(store)
  check_prompt_name(name)
  rows <- prompt_rows(store, name)
  if (nrow(rows) == 0L) stop("No prompt named '", name, "'.", call. = FALSE)

  if (!is.null(version)) {
    row <- rows[rows$version == version, , drop = FALSE]
    if (nrow(row) == 0L) stop("Prompt '", name, "' has no version ", version, ".", call. = FALSE)
  } else if (!is.null(label)) {
    row <- rows[vapply(rows$labels, function(l) label %in% l, logical(1L)), , drop = FALSE]
    if (nrow(row) == 0L) stop("No version of prompt '", name, "' is labelled '", label, "'.", call. = FALSE)
  } else {
    prod <- vapply(rows$labels, function(l) "production" %in% l, logical(1L))
    row <- if (any(prod)) rows[prod, , drop = FALSE] else rows[which.max(rows$version), , drop = FALSE]
  }
  as_prompt(row[1L, , drop = FALSE])
}

#' @rdname create_prompt
#' @export
set_prompt_labels <- function(name, version, labels, store = get_store()) {
  store <- open_store(store)
  check_prompt_name(name)
  labels <- check_labels(labels)
  rows <- prompt_rows(store, name)
  if (!version %in% rows$version) stop("Prompt '", name, "' has no version ", version, ".", call. = FALSE)
  DBI::dbWithTransaction(store_con(store), {
    # Replace this version's labels, then make them unique across versions.
    db_exec(store, "UPDATE prompts SET labels = '[]', updated_at = ? WHERE name = ? AND version = ?",
            list(now_ts(), name, as.integer(version)))
    if (length(labels)) assign_labels(store, name, version, labels)
  })
  get_prompt(name, version = version, store = store)
}

#' @rdname create_prompt
#' @param name_filter For `list_prompts()`: `NULL` to list all prompts (one
#'   row per prompt), or a prompt name to list its versions.
#' @export
list_prompts <- function(name_filter = NULL, store = get_store()) {
  store <- open_store(store)
  if (!is.null(name_filter)) {
    rows <- prompt_rows(store, name_filter)
    rows <- rows[order(-rows$version), , drop = FALSE]
    rows$labels <- vapply(rows$labels, function(l) paste(l, collapse = ", "), character(1L))
    rows$created_at <- as_posix(rows$created_at)
    return(rows[, c("name", "version", "labels", "commit_message", "created_at", "text")])
  }
  rows <- db_query(store, "SELECT name, version, labels, created_at FROM prompts ORDER BY name, version")
  if (nrow(rows) == 0L) {
    return(data.frame(name = character(), versions = integer(), latest = integer(),
                      production = integer(), updated_at = as.POSIXct(character())))
  }
  rows$labels <- lapply(rows$labels, function(l) unlist(from_json(l)))
  out <- do.call(rbind, lapply(split(rows, rows$name), function(r) {
    prod <- r$version[vapply(r$labels, function(l) "production" %in% l, logical(1L))]
    data.frame(
      name = r$name[[1L]],
      versions = nrow(r),
      latest = max(r$version),
      production = if (length(prod)) prod[[1L]] else NA_integer_,
      updated_at = as_posix(max(r$created_at))
    )
  }))
  rownames(out) <- NULL
  out
}

#' @rdname create_prompt
#' @param .prompt An `m7ui_prompt` (from `get_prompt()`) or a string. (The
#'   leading dot keeps variables such as `p` from being partially matched to
#'   it.)
#' @param ... Values for the \code{\{\{variable\}\}} placeholders, as `name = value`.
#' @export
compile_prompt <- function(.prompt, ...) {
  text <- if (inherits(.prompt, "m7ui_prompt")) .prompt$text else .prompt
  if (!is_scalar_string(text)) stop("`.prompt` must be a prompt or a string.", call. = FALSE)
  values <- list(...)
  if (length(values) && (is.null(names(values)) || any(!nzchar(names(values))))) {
    stop("Variables must be named, e.g. compile_prompt(p, topic = \"R\").", call. = FALSE)
  }
  for (var in names(values)) {
    pattern <- paste0("\\{\\{\\s*", gsub("([.])", "\\\\\\1", var), "\\s*\\}\\}")
    # Escape backslashes so the value is inserted literally.
    value <- gsub("\\", "\\\\", as_text(values[[var]]), fixed = TRUE)
    text <- gsub(pattern, value, text, perl = TRUE)
  }
  missing <- prompt_variables(text)
  if (length(missing)) {
    warning("Unfilled prompt variable(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  text
}

#' @export
print.m7ui_prompt <- function(x, ...) {
  labels <- if (length(x$labels)) paste0(" [", paste(x$labels, collapse = ", "), "]") else ""
  cat("<prompt ", x$name, " v", x$version, labels, ">\n", sep = "")
  if (length(x$variables)) cat("variables: ", paste(x$variables, collapse = ", "), "\n", sep = "")
  cat(x$text, "\n", sep = "")
  invisible(x)
}

#' @export
as.character.m7ui_prompt <- function(x, ...) x$text

# -- internals -------------------------------------------------------------------

labels_json <- function(labels) {
  as.character(jsonlite::toJSON(as.character(labels)))
}

prompt_variables <- function(text) {
  m <- regmatches(text, gregexpr("\\{\\{\\s*([A-Za-z0-9_.]+)\\s*\\}\\}", text, perl = TRUE))[[1L]]
  unique(gsub("^\\{\\{\\s*|\\s*\\}\\}$", "", m))
}

check_prompt_name <- function(name) {
  if (!is_scalar_string(name) || !nzchar(trimws(name))) {
    stop("`name` must be a single, non-empty string.", call. = FALSE)
  }
}

check_labels <- function(labels) {
  if (is.null(labels)) return(character())
  if (!is.character(labels) || anyNA(labels)) stop("`labels` must be a character vector.", call. = FALSE)
  labels <- unique(trimws(labels))
  labels <- labels[nzchar(labels)]
  if ("latest" %in% labels) stop("'latest' is reserved: it always means the newest version.", call. = FALSE)
  labels
}

prompt_rows <- function(store, name) {
  rows <- db_query(store, "
    SELECT id, name, version, text, labels, config, commit_message, created_at
      FROM prompts WHERE name = ? ORDER BY version", list(name))
  rows$labels <- lapply(rows$labels, function(l) as.character(unlist(from_json(l))))
  rows
}

# Put `labels` on `version` and remove them from every other version.
assign_labels <- function(store, name, version, labels) {
  rows <- prompt_rows(store, name)
  t <- now_ts()
  for (i in seq_len(nrow(rows))) {
    current <- rows$labels[[i]]
    new <- if (rows$version[[i]] == version) union(current, labels) else setdiff(current, labels)
    if (!setequal(current, new) || rows$version[[i]] == version) {
      db_exec(store, "UPDATE prompts SET labels = ?, updated_at = ? WHERE id = ?",
              list(labels_json(new), t, rows$id[[i]]))
    }
  }
}

as_prompt <- function(row) {
  structure(
    list(
      id = row$id,
      name = row$name,
      version = as.integer(row$version),
      text = row$text,
      labels = row$labels[[1L]],
      variables = prompt_variables(row$text),
      config = from_json(row$config),
      commit_message = if (is.na(row$commit_message)) NULL else row$commit_message,
      created_at = as_posix(row$created_at)
    ),
    class = "m7ui_prompt"
  )
}

# Line-based diff (longest common subsequence) used by the prompt page.
# Returns a data frame with columns `op` ("=", "-", "+") and `line`.
diff_lines <- function(old, new) {
  a <- strsplit(old %||% "", "\n", fixed = TRUE)[[1L]]
  b <- strsplit(new %||% "", "\n", fixed = TRUE)[[1L]]
  n <- length(a)
  m <- length(b)
  lcs <- matrix(0L, n + 1L, m + 1L)
  for (i in rev(seq_len(n))) {
    for (j in rev(seq_len(m))) {
      lcs[i, j] <- if (a[i] == b[j]) lcs[i + 1L, j + 1L] + 1L else max(lcs[i + 1L, j], lcs[i, j + 1L])
    }
  }
  op <- character()
  line <- character()
  i <- 1L
  j <- 1L
  while (i <= n && j <= m) {
    if (a[i] == b[j]) {
      op <- c(op, "="); line <- c(line, a[i]); i <- i + 1L; j <- j + 1L
    } else if (lcs[i + 1L, j] >= lcs[i, j + 1L]) {
      op <- c(op, "-"); line <- c(line, a[i]); i <- i + 1L
    } else {
      op <- c(op, "+"); line <- c(line, b[j]); j <- j + 1L
    }
  }
  if (i <= n) { op <- c(op, rep("-", n - i + 1L)); line <- c(line, a[i:n]) }
  if (j <= m) { op <- c(op, rep("+", m - j + 1L)); line <- c(line, b[j:m]) }
  data.frame(op = op, line = line, stringsAsFactors = FALSE)
}
