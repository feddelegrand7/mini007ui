# Internal helpers shared across the package.

`%||%` <- function(x, y) if (is.null(x)) y else x

# Package-level mutable state: the active store, the span context stack used
# to nest observations, and the links between paused HITL requests and the
# traces they belong to.
.state <- new.env(parent = emptyenv())
.state$store      <- NULL
.state$stack      <- list()
.state$links      <- list()
.state$session_id <- NULL
.state$warned     <- FALSE

now_ts <- function() as.numeric(Sys.time())

new_id <- function() uuid::UUIDgenerate()

# Evaluate `expr`, returning `default` instead of raising. Used around every
# tracing side effect so that observability can never break the traced call.
safely <- function(expr, default = NULL) {
  tryCatch(expr, error = function(e) {
    warn_once(conditionMessage(e))
    default
  })
}

warn_once <- function(msg) {
  if (!isTRUE(.state$warned)) {
    .state$warned <- TRUE
    warning(
      "mini007ui: tracing failed and was skipped (", msg, "). ",
      "Your agents keep working; this warning is shown once per session.",
      call. = FALSE
    )
  }
}

to_json <- function(x, pretty = FALSE) {
  if (is.null(x) || length(x) == 0L) return(NA_character_)
  tryCatch(
    as.character(jsonlite::toJSON(
      x, auto_unbox = TRUE, null = "null", na = "null",
      force = TRUE, digits = NA, pretty = pretty
    )),
    error = function(e) NA_character_
  )
}

from_json <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x) || !nzchar(x)) return(list())
  tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) list())
}

# Turn any value flowing through a traced method (prompts, outputs, plans,
# structured results, pending HITL requests...) into display text.
as_text <- function(x, max_chars = 100000L) {
  if (is.null(x)) return(NA_character_)
  out <- tryCatch({
    if (inherits(x, "mini007_pending")) {
      paste0(
        "[paused for human review at step ", x$step, " - ", x$station, "]\n\n",
        as_text(x$proposed_output)
      )
    } else if (is.character(x)) {
      paste(x, collapse = "\n")
    } else if (is.atomic(x)) {
      paste(format(x), collapse = ", ")
    } else if (is.function(x)) {
      "<function>"
    } else if (is.environment(x) || isS4(x) || inherits(x, "S7_object")) {
      content_text(x) %||% paste0("<", class(x)[[1L]], ">")
    } else if (is.list(x)) {
      as.character(jsonlite::toJSON(
        strip_objects(x), auto_unbox = TRUE, pretty = TRUE,
        force = TRUE, null = "null", digits = NA
      ))
    } else {
      paste0("<", class(x)[[1L]], ">")
    }
  }, error = function(e) paste0("<", class(x)[[1L]], ">"))
  out <- as.character(out)
  if (length(out) != 1L) out <- paste(out, collapse = "\n")
  if (!is.na(out) && nchar(out) > max_chars) {
    out <- paste0(substr(out, 1L, max_chars), "\n... [truncated]")
  }
  out
}

# Replace R6 objects / environments / functions nested in a list by short
# placeholders so they can be serialised to JSON.
strip_objects <- function(x) {
  if (is.environment(x)) {
    nm <- tryCatch(x$name, error = function(e) NULL)
    return(paste0("<", class(x)[[1L]], if (is.character(nm)) paste0(": ", nm[[1L]]), ">"))
  }
  if (is.function(x)) return("<function>")
  if (isS4(x) || inherits(x, "S7_object")) return(content_text(x) %||% paste0("<", class(x)[[1L]], ">"))
  if (is.list(x)) return(lapply(x, strip_objects))
  x
}

# Best-effort text extraction from ellmer Content objects.
content_text <- function(x) {
  txt <- tryCatch(x@text, error = function(e) NULL)
  if (is.character(txt) && length(txt) >= 1L) paste(txt, collapse = "\n") else NULL
}

# Give positional arguments the names of the formals they will bind to, so
# that `list(...)` captured by a wrapper can be read as `args$prompt`.
name_args <- function(args, formal_names) {
  if (length(args) == 0L) return(args)
  nms <- names(args) %||% rep("", length(args))
  nms[is.na(nms)] <- ""
  # Positional arguments can only bind to formals declared before `...`.
  dots_at <- match("...", formal_names)
  positional <- if (is.na(dots_at)) formal_names else formal_names[seq_len(dots_at - 1L)]
  free <- setdiff(positional, nms[nzchar(nms)])
  unnamed <- which(!nzchar(nms))
  k <- min(length(unnamed), length(free))
  if (k > 0L) nms[unnamed[seq_len(k)]] <- free[seq_len(k)]
  names(args) <- nms
  args
}

is_pending_value <- function(x) inherits(x, "mini007_pending")

is_scalar_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)

# cli colours condition messages with ANSI escapes; strip them for display.
strip_ansi <- function(x) gsub("\033\\[[0-9;]*m", "", x)
