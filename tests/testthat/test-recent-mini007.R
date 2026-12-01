# Tracing and app support for the classes and features of recent mini007
# versions: RouterAgent, ReActAgent, agents as tools, plan_and_execute(),
# streaming, structured output and Workflow$validate().

skip_if_no_recent_mini007 <- function() {
  ns <- asNamespace("mini007")
  if (!exists("ReActAgent", envir = ns) || !exists("RouterAgent", envir = ns) ||
      !is.function(mini007::Agent$public_methods$as_tool)) {
    testthat::skip("installed mini007 has no ReActAgent, RouterAgent or $as_tool()")
  }
}

trace_of <- function(pattern) {
  traces <- get_traces()
  get_trace(traces$trace_id[grepl(pattern, traces$name)][1])
}

root_metadata <- function(obs) {
  mini007ui:::from_json(obs$metadata[is.na(obs$parent_id)][1])
}

weather_tool <- function() {
  ellmer::tool(
    function(city) paste("Sunny in", city),
    name = "city_weather",
    description = "Weather of a city.",
    arguments = list(city = ellmer::type_string("The city."))
  )
}

# ── Mock chat ─────────────────────────────────────────────────────────────────

test_that("the mock chat calls registered tools, then answers from their results", {
  chat <- mock_chat()
  chat$register_tools(list(weather_tool()))
  answer <- chat$chat("Plan a day in Oran.")
  expect_match(answer, "city_weather", fixed = TRUE)
  expect_match(answer, "Sunny in Oran", fixed = TRUE)
  turns <- chat$get_turns()
  expect_length(turns, 4L)
  request <- turns[[2]]@contents[[2]]
  expect_true(inherits(request, "ellmer::ContentToolRequest"))
  expect_equal(request@arguments$city, "Oran")
})

test_that("the mock chat honours tool refusals from on_tool_request()", {
  chat <- mock_chat()
  chat$register_tools(list(weather_tool()))
  remove <- chat$on_tool_request(function(request) ellmer::tool_reject("step limit"))
  answer <- chat$chat("Plan a day in Oran.")
  expect_match(answer, "unavailable: Tool call rejected. step limit", fixed = TRUE)
  remove()
  expect_match(chat$chat("Plan a day in Tlemcen."), "Sunny in Tlemcen", fixed = TRUE)
})

test_that("a mock chat with canned answers does not call tools", {
  chat <- mock_chat("Just text.")
  chat$register_tools(list(weather_tool()))
  expect_equal(chat$chat("Plan a day in Oran."), "Just text.")
})

test_that("mock structured output picks a route, lists steps and fills basic types", {
  routes <- ellmer::type_object(
    reason = ellmer::type_string(),
    route = ellmer::type_enum(c("historian", "translator", "none"))
  )
  prompt <- paste(
    "Routes:", "- historian: Questions about history", "- translator: Translations into German",
    "", "Request:", "Translate this sentence into German.", sep = "\n"
  )
  out <- mini007ui:::mock_structured(routes, prompt)
  expect_equal(out$route, "translator")
  expect_match(out$reason, "translator")
  expect_named(out, c("reason", "route"))

  plan <- mini007ui:::mock_structured(
    ellmer::type_object(steps = ellmer::type_array(ellmer::type_string())), "Task: Visit Oran."
  )
  expect_length(plan$steps, 2L)

  basic <- mini007ui:::mock_structured(
    ellmer::type_object(open = ellmer::type_boolean(), rooms = ellmer::type_integer()), ""
  )
  expect_true(basic$open)
  expect_equal(basic$rooms, 1L)
})

test_that("the mock chat streams its answer as content chunks", {
  chat <- mock_chat("Welcome to Oran")
  chunks <- chat$stream("Hi", stream = "content")
  expect_equal(paste(vapply(chunks, function(c) c@text, ""), collapse = ""), "Welcome to Oran")
  expect_length(chat$get_turns(), 2L)
})

# ── Tracing ───────────────────────────────────────────────────────────────────

test_that("a RouterAgent's trace holds the routing decision and the chosen agent's call", {
  skip_if_no_recent_mini007()
  fresh_store()
  historian <- new_agent("historian", "You are a historian.")
  translator <- new_agent("translator", "You translate into German.")
  desk <- suppressMessages(mini007::RouterAgent$new("desk", mock_chat()))
  suppressMessages(desk$register_agents(
    list(historian, translator),
    descriptions = c("History questions", "Translations into German")
  ))
  instrument(desk)
  suppressMessages(desk$invoke("Translate 'good evening' into German."))

  obs <- trace_of("desk · invoke")
  expect_true(all(c("desk · route", "translator · invoke") %in% obs$name))
  expect_equal(parent_name(obs, "translator · invoke"), "desk · invoke")
  route <- root_metadata(obs)$route
  expect_equal(route$agent, "translator")
  expect_false(route$fallback)
  expect_equal(unlist(root_metadata(obs)$routes), c("historian", "translator"))
})

test_that("an agent used as a tool is traced under the LLM call that asked for it", {
  skip_if_no_recent_mini007()
  fresh_store()
  historian <- new_agent("historian", "You are a historian.")
  guide <- suppressMessages(mini007::ReActAgent$new(
    "guide", "You plan trips.", mock_chat(),
    tools = list(weather_tool(), historian$as_tool("History questions."))
  ))
  instrument(guide)
  expect_true(is_instrumented(historian))
  suppressMessages(guide$invoke("Plan a day in Constantine."))

  obs <- trace_of("guide · invoke")
  generation <- obs$name[obs$type == "generation" & obs$parent_id == obs$id[obs$name == "guide · invoke"]]
  expect_equal(parent_name(obs, "historian · invoke"), generation)
  expect_setequal(obs$name[obs$type == "tool"], c("city_weather", "historian"))

  md <- root_metadata(obs)
  types <- vapply(md$react_steps, function(s) s$type, character(1))
  expect_equal(types[c(1, length(types))], c("think", "answer"))
  expect_true(all(c("act", "observe") %in% types))
  expect_equal(unlist(md$tools), c("city_weather", "historian"))
})

test_that("plan_and_execute() is one trace with its plan", {
  skip_if_no_recent_mini007()
  fresh_store()
  agent <- new_agent("planner", "You plan.")
  instrument(agent)
  suppressMessages(agent$plan_and_execute("Compare Oran and Annaba.", max_steps = 2))

  traces <- get_traces()
  expect_equal(nrow(traces), 1L)
  obs <- get_trace(traces$trace_id)
  expect_equal(sum(obs$type == "generation"), 4L)
  plan <- root_metadata(obs)$plan
  expect_length(plan, 2L)
  expect_true(all(vapply(plan, function(s) is.character(s$result), logical(1))))
})

test_that("a streamed call is recorded as a generation with its tokens", {
  skip_if_no_recent_mini007()
  fresh_store()
  agent <- new_agent("streamer", "You talk.", mock_chat("Welcome to Oran"))
  instrument(agent)
  out <- agent$invoke("Hi", on_event = function(event) NULL)
  expect_equal(as.character(out), "Welcome to Oran")

  obs <- trace_of("streamer · invoke")
  gen <- obs[obs$type == "generation", ]
  expect_equal(nrow(gen), 1L)
  expect_match(gen$name, "(streamed)", fixed = TRUE)
  expect_gt(gen$output_tokens, 0)
  expect_gt(gen$cost, 0)
  expect_equal(gen$output, "Welcome to Oran")
})

test_that("a structured call is flagged with its fields", {
  skip_if_no_recent_mini007()
  fresh_store()
  agent <- new_agent("geo", "You know Algeria.")
  instrument(agent)
  out <- agent$invoke("Largest city?", type = ellmer::type_object(city = ellmer::type_string()))
  expect_named(out, "city")
  md <- root_metadata(trace_of("geo · invoke"))
  expect_true(md$structured)
  expect_equal(unlist(md$fields), "city")
})

# ── App ───────────────────────────────────────────────────────────────────────

test_that("the trace view shows routing decisions, ReAct steps and plans", {
  md <- list(
    route = list(agent = "translator", reason = "It asks for German.", fallback = FALSE),
    react_steps = list(
      list(step = 1, type = "act", tool = "city_weather", content = "{\"city\":\"Oran\"}", is_error = FALSE),
      list(step = 2, type = "answer", content = "Go to the beach.", is_error = FALSE)
    ),
    plan = list(list(step = 1, task = "Gather facts", result = "Done"))
  )
  html <- as.character(mini007ui:::run_details_ui(md))
  expect_match(html, "Routing decision")
  expect_match(html, "translator")
  expect_match(html, "ReAct steps")
  expect_match(html, "city_weather")
  expect_match(html, "Gather facts")
  expect_equal(as.character(mini007ui:::run_details_ui(list())), "")
})

test_that("the workflow checks card lists validate() issues", {
  issues <- data.frame(
    level = c("error", "warning"), check = c("endless_loop", "unreachable"),
    stations = c("a, b", "c"), message = c("Loops forever.", "'c' never runs."),
    stringsAsFactors = FALSE
  )
  html <- as.character(mini007ui:::workflow_checks_ui(issues))
  expect_match(html, "Loops forever.")
  expect_match(html, "m7-issue-error")
  expect_match(html, "m7-issue-warning")
  expect_match(as.character(mini007ui:::workflow_checks_ui(issues[0, ])), "No issues found")
})

test_that("the playground runs plan & execute and shows the last run", {
  skip_if_no_recent_mini007()
  store <- fresh_store()
  objs <- demo_objects(latency = 0)
  instrument(objs)
  live <- shiny::reactiveVal(0L)

  shiny::testServer(mini007ui:::mod_playground_server, args = list(
    objects = objs, store = store, live = live,
    touch = function() live(live() + 1L), navigate = function(...) NULL
  ), {
    session$setInputs(pick = "guide")
    session$setInputs(message = "Plan a day in Oran.", agent_mode = "invoke", send = 1)
    expect_match(as.character(output$agent_run$html), "ReAct steps")
    expect_match(as.character(output$agent_info$html), "historian \\(agent\\)")

    session$setInputs(pick = "summarizer")
    session$setInputs(message = "Compare Oran and Annaba.", agent_mode = "plan", send = 2)
    expect_match(as.character(output$agent_run$html), "Plan")
    expect_true(length(objs$summarizer$last_plan$steps$task) > 0)

    session$setInputs(pick = "desk")
    session$setInputs(message = "Translate 'hello' into German.", agent_mode = "invoke", send = 3)
    expect_match(as.character(output$agent_run$html), "routed to")
  })
})

test_that("the playground shows the checks of a workflow", {
  skip_if_no_recent_mini007()
  if (!is.function(mini007::Workflow$public_methods$validate)) skip("no Workflow$validate()")
  store <- fresh_store()
  wf <- mini007::Workflow$new("loop")
  suppressMessages({
    wf$add_station("a", identity)
    wf$add_station("b", identity)
    wf$add_route("a", "b")
    wf$add_route("b", "a")
  })
  live <- shiny::reactiveVal(0L)
  shiny::testServer(mini007ui:::mod_playground_server, args = list(
    objects = list(loop = wf), store = store, live = live,
    touch = function() live(live() + 1L), navigate = function(...) NULL
  ), {
    expect_match(as.character(output$wf_checks$html), "can never end")
  })
})
