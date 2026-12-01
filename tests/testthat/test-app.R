test_that("mini007ui_app() builds an app with or without live objects", {
  fresh_store()
  expect_s3_class(mini007ui_app(), "shiny.appobj")
  expect_s3_class(mini007ui_app(demo_objects(latency = 0)), "shiny.appobj")
  expect_error(mini007ui_app(list(42)), "Unsupported object")
})

test_that("collect_objects() names objects uniquely", {
  a <- new_agent("same")
  b <- new_agent("same")
  objs <- mini007ui:::collect_objects(list(a, b, custom = new_agent("x")))
  expect_equal(names(objs), c("same", "same_1", "custom"))
})

test_that("the dashboard and traces modules render from the store", {
  store <- fresh_store()
  objs <- demo_objects(latency = 0)
  instrument(objs)
  suppressMessages({
    objs$researcher$invoke("penguins")
    objs$lead$invoke("Describe tea. Answer in German.")
  })
  revision <- shiny::reactive(mini007ui:::store_revision(store))

  shiny::testServer(mini007ui:::mod_dashboard_server,
                    args = list(store = store, revision = revision, navigate = function(...) NULL), {
    session$setInputs(range = "all")
    expect_match(as.character(output$kpis$html), "LLM calls")
    expect_match(as.character(output$by_agent$html), "researcher")
  })

  shiny::testServer(mini007ui:::mod_traces_server,
                    args = list(store = store, revision = revision, open_trace = shiny::reactiveVal(NULL)), {
    session$setInputs(search = "", status = "", object = "", markdown = FALSE)
    lead <- get_traces(object = "lead")$trace_id
    session$setInputs(pick = lead)
    expect_match(as.character(output$tree$html), "lead · generate_plan")
    session$setInputs(thumb_up = 1)
    expect_equal(get_scores(lead)$value, 1)
    expect_match(as.character(output$scores$html), "user_feedback")
  })
})

test_that("the review module resumes paused runs", {
  skip_if_no_pause()
  store <- fresh_store()
  objs <- demo_objects(latency = 0)
  instrument(objs)
  suppressMessages(objs$brief$run("History of R"))
  live <- shiny::reactiveVal(0L)

  shiny::testServer(mini007ui:::mod_review_server, args = list(
    objects = objs, store = store, live = live,
    touch = function() live(live() + 1L), navigate = function(...) NULL
  ), {
    items <- pending()
    expect_length(items, 1L)
    expect_equal(items[[1]]$station, "condense")
    do.call(session$setInputs, stats::setNames(list("- my edit"), paste0("edit_", items[[1]]$key)))
    session$setInputs(decision = list(key = items[[1]]$key, action = "approve"))
    expect_length(pending(), 0L)
  })
  expect_match(objs$brief$run_history[[1]]$output, "- my edit", fixed = TRUE)
  expect_equal(get_traces()$status, "ok")
})

test_that("the playground drives live agents", {
  store <- fresh_store()
  objs <- demo_objects(latency = 0)
  instrument(objs)
  live <- shiny::reactiveVal(0L)
  shiny::testServer(mini007ui:::mod_playground_server, args = list(
    objects = objs, store = store, live = live,
    touch = function() live(live() + 1L), navigate = function(...) NULL
  ), {
    session$setInputs(pick = "summarizer", message = "Shorten this please", send = 1)
    expect_length(objs$summarizer$messages, 3L)
    expect_match(as.character(output$chat_log$html), "Shorten this please")
    session$setInputs(reset = 1)
    expect_length(objs$summarizer$messages, 1L)
  })
  expect_equal(get_traces()$name, "summarizer · invoke")
})

test_that("the dashboard lists failing and slow traces and opens them", {
  store <- fresh_store()
  ok <- new_agent("fine")
  broken <- new_agent("broken", chat = mock_chat(error_rate = 1))
  instrument(list(ok, broken))
  suppressMessages(ok$invoke("hello"))
  try(suppressMessages(broken$invoke("hello")), silent = TRUE)
  revision <- shiny::reactive(mini007ui:::store_revision(store))
  opened <- NULL

  shiny::testServer(mini007ui:::mod_dashboard_server, args = list(
    store = store, revision = revision, navigate = function(tab, id = NULL) opened <<- list(tab, id)
  ), {
    session$setInputs(range = "all")
    expect_match(as.character(output$errors$html), "broken · invoke")
    expect_match(as.character(output$slowest$html), "fine · invoke")
    failed <- get_traces(status = "error")$trace_id
    session$setInputs(open = failed)
    expect_equal(opened, list("traces", failed))
  })
})

test_that("a single trace can be deleted from the trace explorer", {
  store <- fresh_store()
  agent <- new_agent()
  instrument(agent)
  suppressMessages({
    agent$invoke("one")
    agent$invoke("two")
  })
  ids <- get_traces()$trace_id
  score_trace(ids[[1]], "quality", 1)
  revision <- shiny::reactive(mini007ui:::store_revision(store))
  shiny::testServer(mini007ui:::mod_traces_server,
                    args = list(store = store, revision = revision, open_trace = shiny::reactiveVal(NULL)), {
    session$setInputs(search = "", status = "", object = "", markdown = FALSE)
    session$setInputs(pick = ids[[1]])
    session$setInputs(delete_trace = 1, delete_trace_confirm = 1)
    expect_equal(selected(), ids[[2]])
  })
  expect_equal(get_traces()$trace_id, ids[[2]])
  expect_equal(nrow(get_scores()), 0L)
})
