# Formatting and small HTML components shared by the app modules.

dash <- "\u2013"

fmt_duration <- function(x) {
  vapply(as.numeric(x), function(s) {
    if (is.na(s)) dash
    else if (s < 1) sprintf("%.0f ms", s * 1000)
    else if (s < 60) sprintf("%.2f s", s)
    else sprintf("%dm %02ds", as.integer(s %/% 60), as.integer(round(s %% 60)))
  }, character(1L))
}

fmt_cost <- function(x) {
  vapply(as.numeric(x), function(c) {
    if (is.na(c)) dash
    else if (c == 0) "$0"
    else if (c < 0.0001) "<$0.0001"
    else if (c < 1) sprintf("$%.4f", c)
    else sprintf("$%.2f", c)
  }, character(1L))
}

fmt_count <- function(x) {
  vapply(as.numeric(x), function(n) {
    if (is.na(n)) dash
    else if (n >= 1e6) sprintf("%.1fM", n / 1e6)
    else if (n >= 1e4) sprintf("%.1fk", n / 1e3)
    else formatC(n, format = "d", big.mark = ",")
  }, character(1L))
}

# In the local time zone (as.Date() on a POSIXct would use UTC).
is_today <- function(t) format(t, "%Y-%m-%d") == format(Sys.Date(), "%Y-%m-%d")

fmt_time <- function(t) {
  ifelse(is.na(t), dash, format(t, "%Y-%m-%d %H:%M:%S"))
}

preview <- function(x, n = 80L) {
  x <- gsub("\\s+", " ", ifelse(is.na(x), "", x))
  ifelse(nchar(x) > n, paste0(substr(x, 1L, n - 1L), "\u2026"), x)
}

status_badge <- function(status) {
  status <- if (is.na(status)) "unknown" else status
  span(class = paste0("m7-badge m7-status-", status), status)
}

type_badge <- function(type) {
  label <- switch(type, span = "SPAN", generation = "GEN", tool = "TOOL", event = "EVENT", toupper(type))
  span(class = paste0("m7-type m7-type-", type), label)
}

class_icon <- function(cls) {
  shiny::icon(switch(
    cls %||% "",
    LeadAgent = "sitemap", Agent = "user-astronaut", Workflow = "diagram-project",
    WorkflowAgent = "diagram-project", Station = "location-dot", Chat = "microchip",
    Tool = "wrench", ParallelGroup = "grip-lines-vertical", "circle"
  ))
}

empty_state <- function(title, ..., icon = "inbox") {
  div(class = "m7-empty", shiny::icon(icon), tags$h5(title), ...)
}

pre_block <- function(text, class = NULL) {
  tags$pre(class = paste("m7-pre", class), if (is.na(text %||% NA)) "" else text)
}

# A block of text that can be shown raw or rendered as (sanitised) markdown.
text_block <- function(text, markdown = FALSE) {
  if (is.null(text) || is.na(text) || !nzchar(text)) return(div(class = "m7-muted", "(empty)"))
  if (markdown) div(class = "m7-markdown", render_markdown(text)) else pre_block(text)
}

stat_card <- function(label, value, sub = NULL, icon = NULL, tone = NULL) {
  div(
    class = paste("m7-stat", if (!is.null(tone)) paste0("m7-stat-", tone)),
    div(class = "m7-stat-label", if (!is.null(icon)) shiny::icon(icon), label),
    div(class = "m7-stat-value", value),
    if (!is.null(sub)) div(class = "m7-stat-sub", sub)
  )
}

# Vertical bar chart of trace counts per time bucket, errors stacked in red.
vbar_chart <- function(ts) {
  if (is.null(ts) || sum(ts$n) == 0) return(empty_state("No traces in this period", icon = "chart-column"))
  top <- max(ts$n)
  fmt <- if (ts$width[[1L]] >= 86400) "%b %d" else if (ts$width[[1L]] >= 3600) "%b %d %H:00" else "%H:%M"
  bars <- lapply(seq_len(nrow(ts)), function(i) {
    ok <- ts$n[[i]] - ts$errors[[i]]
    tip <- sprintf("%s \u00b7 %d trace(s), %d error(s)", format(ts$start[[i]], fmt), ts$n[[i]], ts$errors[[i]])
    div(
      class = "m7-vbar", title = tip,
      div(class = "m7-vbar-ok", style = sprintf("height:%.1f%%", 100 * ok / top)),
      div(class = "m7-vbar-err", style = sprintf("height:%.1f%%", 100 * ts$errors[[i]] / top))
    )
  })
  tagList(
    div(class = "m7-vbars", bars),
    div(
      class = "m7-vbars-axis",
      span(format(ts$start[[1L]], fmt)),
      span(format(ts$start[[nrow(ts)]] + ts$width[[1L]], fmt))
    )
  )
}

# Horizontal bars: one row per label.
hbar_list <- function(labels, values, value_labels, subs = NULL) {
  if (length(labels) == 0L) return(empty_state("Nothing yet", icon = "chart-bar"))
  top <- max(values, na.rm = TRUE)
  if (!is.finite(top) || top <= 0) top <- 1
  tagList(lapply(seq_along(labels), function(i) {
    v <- values[[i]]
    div(
      class = "m7-hbar-row",
      div(class = "m7-hbar-label", title = labels[[i]], labels[[i]],
          if (!is.null(subs)) div(class = "m7-hbar-sub", subs[[i]])),
      div(class = "m7-hbar-track",
          div(class = "m7-hbar-fill", style = sprintf("width:%.1f%%", if (is.na(v)) 0 else 100 * v / top))),
      div(class = "m7-hbar-value", value_labels[[i]])
    )
  }))
}

# A list whose items send their `data-value` to the Shiny input named by the
# container's `data-input` when clicked (see inst/www/mini007ui.js).
click_list <- function(input_id, items, class = "m7-list") {
  div(class = class, `data-input` = input_id, items)
}

# Mark an HTML tag as selected in a click_list.
item <- function(value, ..., active = FALSE, class = "m7-list-item") {
  div(class = paste(class, if (isTRUE(active)) "active"), `data-value` = value, ...)
}
