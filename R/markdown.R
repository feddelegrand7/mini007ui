# Rendering of untrusted text (LLM output, tool results) as Markdown.
#
# commonmark (as used by shiny::markdown()) passes raw HTML such as
# `<img src=x onerror=...>` and `javascript:` links straight through. LLM
# output can be steered by third-party content (web pages, tool results), so
# before rendering we escape `<` everywhere except inside code (where
# commonmark escapes it itself) and afterwards neutralise dangerous URL
# schemes.

render_markdown <- function(text) {
  if (is.null(text) || length(text) == 0L || is.na(text[[1L]]) || !nzchar(text[[1L]])) {
    return(htmltools::HTML(""))
  }
  html <- commonmark::markdown_html(escape_raw_html(text[[1L]]), extensions = TRUE)
  htmltools::HTML(strip_unsafe_urls(html))
}

escape_raw_html <- function(text) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  in_fence <- FALSE
  fence_char <- ""
  fence_len <- 0L
  for (i in seq_along(lines)) {
    marker <- regmatches(lines[[i]], regexec("^ {0,3}(`{3,}|~{3,})", lines[[i]]))[[1L]]
    if (length(marker)) {
      run <- marker[[2L]]
      if (!in_fence) {
        in_fence <- TRUE
        fence_char <- substr(run, 1L, 1L)
        fence_len <- nchar(run)
        next
      }
      if (substr(run, 1L, 1L) == fence_char && nchar(run) >= fence_len) {
        in_fence <- FALSE
        next
      }
    }
    if (!in_fence) lines[[i]] <- escape_outside_code_spans(lines[[i]])
  }
  paste(lines, collapse = "\n")
}

escape_outside_code_spans <- function(line) {
  if (!grepl("<", line, fixed = TRUE)) return(line)
  esc <- function(s) gsub("<", "&lt;", s, fixed = TRUE)
  spans <- gregexpr("(`+)[^`].*?\\1", line, perl = TRUE)[[1L]]
  if (spans[[1L]] == -1L) return(esc(line))
  starts <- as.integer(spans)
  ends <- starts + attr(spans, "match.length") - 1L
  out <- character()
  pos <- 1L
  for (k in seq_along(starts)) {
    if (starts[[k]] > pos) out <- c(out, esc(substr(line, pos, starts[[k]] - 1L)))
    out <- c(out, substr(line, starts[[k]], ends[[k]]))
    pos <- ends[[k]] + 1L
  }
  if (pos <= nchar(line)) out <- c(out, esc(substr(line, pos, nchar(line))))
  paste(out, collapse = "")
}

strip_unsafe_urls <- function(html) {
  gsub(
    "(href|src)\\s*=\\s*\"\\s*(javascript|vbscript|data):[^\"]*\"",
    "\\1=\"#\"",
    html,
    ignore.case = TRUE, perl = TRUE
  )
}
