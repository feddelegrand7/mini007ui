test_that("an instrumented Agent records a span with a nested generation", {
  fresh_store()
  agent <- new_agent()
  instrument(agent)
  answer <- agent$invoke("What do polar bears eat?")

  traces <- get_traces()
  expect_equal(nrow(traces), 1L)
  expect_equal(traces$name, "researcher · invoke")
  expect_equal(traces$status, "ok")
  expect_equal(traces$output, answer)
  expect_gt(traces$input_tokens, 0)
  expect_gt(traces$cost, 0)

  obs <- get_trace(traces$trace_id)
  expect_setequal(obs$type, c("span", "generation"))
  generation <- obs[obs$type == "generation", ]
  expect_equal(generation$model, "mock-mini")
  expect_equal(generation$parent_id, traces$trace_id)
  expect_equal(generation$output, answer)
  expect_match(generation$metadata, "You are a research expert", fixed = TRUE)
})

test_that("tracing does not change what methods return", {
  fresh_store()
  plain <- new_agent(chat = mock_chat(c("one", "two")))
  traced <- new_agent(chat = mock_chat(c("one", "two")))
  instrument(traced)
  expect_identical(traced$invoke("a"), plain$invoke("a"))
  expect_identical(traced$invoke("b"), plain$invoke("b"))
  expect_equal(length(traced$messages), length(plain$messages))
})

test_that("clones of an instrumented agent are traced as themselves", {
  fresh_store()
  agent <- new_agent()
  instrument(agent)
  agent$invoke("first")
  clone <- suppressMessages(agent$clone_agent("clone"))
  clone$invoke("from the clone")

  expect_equal(get_traces()$name[1], "clone · invoke")
  expect_length(agent$messages, 3L)
  expect_length(clone$messages, 5L)
})

test_that("errors propagate unchanged and close their spans", {
  fresh_store()
  agent <- new_agent("flaky", chat = mock_chat(error_rate = 1))
  instrument(agent)
  # Newer mini007 wraps provider errors; both versions keep the original message.
  expect_error(agent$invoke("boom"), "HTTP 503")

  obs <- get_trace(get_traces()$trace_id)
  expect_true(all(obs$status == "error"))
  expect_true(all(!is.na(obs$end_time)))
  expect_match(obs$error[obs$type == "generation"], "HTTP 503")
  expect_length(mini007ui:::.state$stack, 0L)
})

test_that("a LeadAgent trace nests planning generations and delegated agents", {
  fresh_store()
  objs <- demo_objects(latency = 0)
  instrument(objs$lead)
  suppressMessages(objs$lead$invoke("Describe the economy of Algeria. Answer in German."))

  traces <- get_traces()
  expect_equal(nrow(traces), 1L)
  obs <- get_trace(traces$trace_id)
  expect_true(all(obs$trace_id == traces$trace_id))
  expect_equal(parent_name(obs, "lead · generate_plan"), "lead · invoke")
  plan_id <- obs$id[obs$name == "lead · generate_plan"]
  expect_equal(sum(obs$type == "generation" & obs$parent_id %in% plan_id), 4L)
  for (agent in c("researcher", "summarizer", "translator")) {
    expect_equal(parent_name(obs, paste(agent, "· invoke")), "lead · invoke")
  }
  expect_equal(traces$n_generations, 7L)
})

test_that("Workflow stations are traced, including plain function stations", {
  fresh_store()
  wf <- suppressMessages(mini007::Workflow$new("pipe"))
  suppressMessages({
    wf$add_station("upper", function(x) toupper(x))
    wf$add_station("agent", new_agent())
    wf$add_route("upper", "agent")
  })
  instrument(wf)
  suppressMessages(wf$run("hello"))

  obs <- get_trace(get_traces()$trace_id)
  expect_true(all(c("station · upper", "station · agent", "researcher · invoke") %in% obs$name))
  expect_equal(obs$output[obs$name == "station · upper"], "HELLO")
  expect_equal(parent_name(obs, "researcher · invoke"), "station · agent")
})

test_that("a paused Workflow and its resume form a single trace", {
  skip_if_no_pause()
  fresh_store()
  objs <- demo_objects(latency = 0)
  instrument(objs$brief)
  pending <- suppressMessages(objs$brief$run("History of R"))
  expect_true(mini007::is_pending(pending))
  expect_equal(get_traces()$status, "paused")

  final <- suppressMessages(objs$brief$resume(pending$request_id, "edit", "- edited"))
  traces <- get_traces()
  expect_equal(nrow(traces), 1L)
  expect_equal(traces$status, "ok")
  expect_equal(traces$output, final)

  obs <- get_trace(traces$trace_id)
  review <- obs[obs$type == "event", ]
  expect_equal(review$status, "ok")
  expect_match(review$name, "^human review")
  expect_match(review$metadata, "\"decision\":\"edit\"", fixed = TRUE)
  expect_true(any(obs$name == "brief · resume (edit)"))
  expect_equal(parent_name(obs, "station · format"), "brief · resume (edit)")
})

test_that("aborting a paused run marks the trace as failed", {
  skip_if_no_pause()
  fresh_store()
  objs <- demo_objects(latency = 0)
  instrument(objs$brief)
  pending <- suppressMessages(objs$brief$run("History of R"))
  expect_error(suppressMessages(objs$brief$resume(pending$request_id, "abort")), "stopped by user")
  expect_equal(get_traces()$status, "error")
})

test_that("uninstrument() restores the original methods", {
  fresh_store()
  agent <- new_agent()
  original <- agent$invoke
  instrument(agent)
  expect_true(is_instrumented(agent))
  expect_null(attr(original, "m7ui"))

  uninstrument(agent)
  expect_false(is_instrumented(agent))
  expect_identical(body(agent$invoke), body(original))
  expect_identical(formals(agent$invoke), formals(original))
  agent$invoke("not traced")
  expect_equal(nrow(get_traces()), 0L)
})

test_that("instrument() is idempotent and covers agents registered later", {
  fresh_store()
  lead <- suppressMessages(mini007::LeadAgent$new("lead", mock_chat()))
  instrument(lead)
  instrument(lead)
  late <- new_agent()
  suppressMessages(lead$register_agents(c(late)))
  expect_false(is_instrumented(late))

  suppressMessages(lead$invoke("Research the history of tea"))
  expect_true(is_instrumented(late))
  obs <- get_trace(get_traces()$trace_id)
  expect_equal(sum(obs$name == "lead · invoke"), 1L)
  expect_true("researcher · invoke" %in% obs$name)
})

test_that("tracing can be switched off globally", {
  fresh_store()
  agent <- new_agent()
  instrument(agent)
  old <- options(mini007ui.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  agent$invoke("quiet")
  expect_equal(nrow(get_traces()), 0L)
})

test_that("a broken store never breaks the traced call", {
  fresh_store()
  agent <- new_agent(chat = mock_chat("still works"))
  instrument(agent)
  state <- mini007ui:::.state
  state$warned <- FALSE
  local_mocked_bindings(db_exec = function(...) stop("disk is full"))
  expect_warning(answer <- agent$invoke("hi"), "tracing failed")
  expect_equal(answer, "still works")
  expect_length(mini007ui:::.state$stack, 0L)
})

test_that("instrument() rejects unsupported objects", {
  expect_error(instrument(42), "must be a mini007")
  expect_error(instrument(list("a", 1)), "must be a mini007")
})
