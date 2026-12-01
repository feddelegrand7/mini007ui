# Prompts: a versioned prompt registry with labels and diffs.

mod_prompts_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 260, title = "Prompts",
      shiny::actionButton(ns("new"), "New prompt", icon = shiny::icon("plus"), class = "btn-sm btn-primary w-100"),
      shiny::uiOutput(ns("list"))
    ),
    shiny::uiOutput(ns("main"))
  )
}

mod_prompts_server <- function(id, store, revision, objects, touch) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    selected <- shiny::reactiveVal(NULL)
    version <- shiny::reactiveVal(NULL)

    prompts <- shiny::reactive({
      revision()
      list_prompts(store = store)
    })

    shiny::observe({
      p <- prompts()
      if (nrow(p) && (is.null(selected()) || !selected() %in% p$name)) selected(p$name[[1L]])
    })
    shiny::observeEvent(input$pick, {
      selected(input$pick)
      version(NULL)
    })
    shiny::observeEvent(input$pick_version, version(as.integer(input$pick_version)))

    versions <- shiny::reactive({
      revision()
      shiny::req(selected())
      list_prompts(selected(), store = store)
    })

    current <- shiny::reactive({
      v <- versions()
      shiny::req(nrow(v) > 0L)
      target <- version()
      if (is.null(target) || !target %in% v$version) {
        prod <- v$version[grepl("\\bproduction\\b", v$labels)]
        target <- if (length(prod)) prod[[1L]] else max(v$version)
      }
      get_prompt(selected(), version = target, store = store)
    })

    output$list <- shiny::renderUI({
      p <- prompts()
      if (nrow(p) == 0L) return(div(class = "m7-muted mt-3", "No prompts yet."))
      click_list(ns("pick"), lapply(seq_len(nrow(p)), function(i) item(
        p$name[[i]], active = identical(p$name[[i]], selected()),
        div(class = "m7-li-title", shiny::icon("file-lines"), p$name[[i]]),
        div(class = "m7-li-sub", sprintf(
          "%d version(s)%s", p$versions[[i]],
          if (!is.na(p$production[[i]])) sprintf(" \u00b7 production v%d", p$production[[i]]) else ""
        ))
      )), class = "m7-list mt-3")
    })

    output$main <- shiny::renderUI({
      if (nrow(prompts()) == 0L) {
        return(bslib::card(bslib::card_body(empty_state(
          "Version your prompts",
          tags$p("Keep every iteration of your agents' instructions, label the one in production, compare versions and swap them into live agents."),
          tags$pre(class = "m7-pre", paste(
            "create_prompt(\"researcher\", \"You are a research assistant...\",",
            "              labels = \"production\")",
            "agent <- Agent$new(\"researcher\", get_prompt(\"researcher\")$text, llm)",
            sep = "\n"
          )),
          icon = "file-lines"
        ))))
      }
      shiny::req(selected())
      tagList(
        div(
          class = "m7-page-head",
          div(tags$h4(selected()), tags$p("Labels point to exactly one version. get_prompt() returns the production version by default.")),
          shiny::actionButton(ns("new_version"), "New version", icon = shiny::icon("code-branch"), class = "btn-sm btn-outline-primary")
        ),
        bslib::layout_columns(
          col_widths = c(4, 8),
          bslib::card(bslib::card_header("Versions"), bslib::card_body(shiny::uiOutput(ns("versions")))),
          bslib::card(
            bslib::card_header(shiny::uiOutput(ns("version_title"), inline = TRUE)),
            bslib::card_body(
              shiny::uiOutput(ns("version_body")),
              div(class = "m7-section-title", "Labels"),
              div(
                class = "m7-inline-form",
                shiny::uiOutput(ns("labels_input")),
                shiny::actionButton(ns("save_labels"), "Save labels", class = "btn-sm btn-outline-primary")
              ),
              if (length(Filter(function(o) is.function(o$update_instruction), objects))) {
                tagList(
                  div(class = "m7-section-title", "Use in a live agent"),
                  div(
                    class = "m7-inline-form",
                    shiny::selectInput(ns("agent"), NULL, width = "220px", choices = names(Filter(
                      function(o) is.function(o$update_instruction), objects
                    ))),
                    shiny::actionButton(ns("apply"), "Set as instruction", class = "btn-sm btn-outline-secondary")
                  )
                )
              },
              div(class = "m7-section-title", "Compare"),
              shiny::uiOutput(ns("compare_input")),
              shiny::uiOutput(ns("diff"))
            )
          )
        )
      )
    })

    output$versions <- shiny::renderUI({
      v <- versions()
      active <- current()$version
      click_list(ns("pick_version"), lapply(seq_len(nrow(v)), function(i) item(
        v$version[[i]], active = identical(as.integer(v$version[[i]]), active),
        div(class = "m7-li-title", paste0("v", v$version[[i]]),
            lapply(strsplit(v$labels[[i]], ", ", fixed = TRUE)[[1L]], function(l) span(class = "m7-badge m7-status-running", l))),
        div(class = "m7-li-sub", if (is.na(v$commit_message[[i]])) "" else v$commit_message[[i]]),
        div(class = "m7-li-sub", format(v$created_at[[i]], "%Y-%m-%d %H:%M"))
      )))
    })

    output$version_title <- shiny::renderUI({
      p <- current()
      span(sprintf("%s v%d", p$name, p$version))
    })

    output$version_body <- shiny::renderUI({
      p <- current()
      tagList(
        if (!is.null(p$commit_message)) div(class = "m7-muted mb-2", p$commit_message),
        if (length(p$variables)) div(class = "mb-2", span(class = "m7-muted", "Variables: "),
                                     lapply(p$variables, function(v) span(class = "m7-var me-1", paste0("{{", v, "}}")))),
        pre_block(p$text),
        if (length(p$config)) tags$details(class = "m7-details", tags$summary("Config"), pre_block(to_json(p$config, pretty = TRUE)))
      )
    })

    output$labels_input <- shiny::renderUI({
      p <- current()
      shiny::textInput(ns("labels"), NULL, value = paste(p$labels, collapse = ", "),
                       placeholder = "production, staging", width = "260px")
    })

    output$compare_input <- shiny::renderUI({
      v <- versions()
      others <- setdiff(v$version, current()$version)
      if (length(others) == 0L) return(div(class = "m7-muted", "Only one version so far."))
      shiny::selectInput(ns("compare"), NULL, width = "220px",
                         choices = stats::setNames(others, paste0("against v", others)),
                         selected = max(others[others < current()$version], min(others)))
    })

    output$diff <- shiny::renderUI({
      shiny::req(input$compare)
      p <- current()
      other <- tryCatch(get_prompt(p$name, version = as.integer(input$compare), store = store), error = function(e) NULL)
      shiny::req(other)
      older <- if (other$version < p$version) other else p
      newer <- if (other$version < p$version) p else other
      d <- diff_lines(older$text, newer$text)
      tagList(
        div(class = "m7-muted mb-1", sprintf("Changes from v%d to v%d", older$version, newer$version)),
        div(class = "m7-diff", lapply(seq_len(nrow(d)), function(i) {
          div(class = switch(d$op[[i]], "+" = "m7-diff-add", "-" = "m7-diff-del", "m7-diff-eq"), d$line[[i]])
        }))
      )
    })

    shiny::observeEvent(input$save_labels, {
      p <- current()
      labels <- trimws(strsplit(input$labels %||% "", ",", fixed = TRUE)[[1L]])
      res <- tryCatch(set_prompt_labels(p$name, p$version, labels[nzchar(labels)], store = store),
                      error = function(e) e)
      if (inherits(res, "error")) shiny::showNotification(conditionMessage(res), type = "error")
      else shiny::showNotification("Labels saved.", duration = 2)
      touch()
    })

    shiny::observeEvent(input$apply, {
      obj <- objects[[input$agent]]
      p <- current()
      shiny::req(obj)
      text <- if (length(p$variables)) suppressWarnings(compile_prompt(p)) else p$text
      res <- run_live(suppressMessages(obj$update_instruction(text)))
      if (!is.null(res$error)) {
        shiny::showNotification(res$error, type = "error")
      } else {
        shiny::showNotification(
          sprintf("%s now uses %s v%d%s.", input$agent, p$name, p$version,
                  if (length(p$variables)) " (variables left unfilled - fill them from the Playground)" else ""),
          duration = 5
        )
      }
      touch()
    })

    prompt_modal <- function(title, name = NULL, text = "", labels = "") {
      shiny::showModal(shiny::modalDialog(
        title = title, size = "l",
        if (is.null(name)) shiny::textInput(ns("form_name"), "Name", width = "100%", placeholder = "e.g. researcher"),
        shiny::textAreaInput(ns("form_text"), "Prompt", value = text, rows = 10, width = "100%",
                             placeholder = "You are... Use {{variable}} for placeholders."),
        shiny::textInput(ns("form_message"), "Commit message", width = "100%", placeholder = "What changed?"),
        shiny::textInput(ns("form_labels"), "Labels", value = labels, width = "100%", placeholder = "production, staging"),
        footer = tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("form_save"), "Save", class = "btn-primary")
        )
      ))
    }
    form_target <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$new, {
      form_target(NULL)
      prompt_modal("New prompt")
    })
    shiny::observeEvent(input$new_version, {
      p <- current()
      form_target(p$name)
      prompt_modal(sprintf("New version of %s (from v%d)", p$name, p$version), name = p$name, text = p$text)
    })

    shiny::observeEvent(input$form_save, {
      name <- form_target() %||% trimws(input$form_name %||% "")
      labels <- trimws(strsplit(input$form_labels %||% "", ",", fixed = TRUE)[[1L]])
      message <- trimws(input$form_message %||% "")
      res <- tryCatch(
        create_prompt(name, input$form_text %||% "", labels = labels[nzchar(labels)],
                      commit_message = if (nzchar(message)) message, store = store),
        error = function(e) e
      )
      if (inherits(res, "error")) {
        shiny::showNotification(conditionMessage(res), type = "error")
        return()
      }
      shiny::removeModal()
      selected(res$name)
      version(res$version)
      shiny::showNotification(sprintf("Saved %s v%d.", res$name, res$version), duration = 3)
      touch()
    })
  })
}
