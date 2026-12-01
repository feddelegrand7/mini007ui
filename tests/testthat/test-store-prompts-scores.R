test_that("set_store() creates the schema and becomes the active store", {
  path <- tempfile(fileext = ".sqlite")
  store <- set_store(path)
  expect_s3_class(store, "m7ui_store")
  expect_identical(get_store(), store)
  tables <- DBI::dbListTables(mini007ui:::store_con(store))
  expect_true(all(c("observations", "scores", "prompts") %in% tables))
  expect_output(print(store), "traces:\\s+0")
})

test_that("the store revision changes when something is recorded", {
  store <- fresh_store()
  before <- mini007ui:::store_revision(store)
  agent <- new_agent()
  instrument(agent)
  agent$invoke("hi")
  expect_false(identical(mini007ui:::store_revision(store), before))
})

test_that("a file store is readable from a second connection (another process)", {
  path <- tempfile(fileext = ".sqlite")
  set_store(path)
  agent <- new_agent()
  instrument(agent)
  agent$invoke("hi")
  other <- mini007ui:::open_store(path)
  expect_equal(nrow(get_traces(store = other)), 1L)
  mini007ui:::close_store(other)
})

test_that("get_traces() filters by text, status and object", {
  fresh_store()
  a <- new_agent("alpha")
  b <- new_agent("beta", chat = mock_chat(error_rate = 1))
  instrument(list(a, b))
  a$invoke("penguins")
  a$invoke("walruses")
  try(b$invoke("penguins"), silent = TRUE)

  expect_equal(nrow(get_traces()), 3L)
  expect_equal(nrow(get_traces(search = "walrus")), 1L)
  expect_equal(nrow(get_traces(status = "error")), 1L)
  expect_equal(nrow(get_traces(object = "alpha")), 2L)
  expect_equal(nrow(get_traces(limit = 1)), 1L)
  expect_equal(nrow(get_traces(since = Sys.time() + 60)), 0L)
})

test_that("clear_traces() removes traces and scores but keeps prompts", {
  store <- fresh_store()
  agent <- new_agent()
  instrument(agent)
  agent$invoke("hi")
  score_trace(get_traces()$trace_id, "quality", 1)
  create_prompt("p", "text")
  clear_traces()
  expect_equal(nrow(get_traces()), 0L)
  expect_equal(nrow(get_scores()), 0L)
  expect_equal(nrow(list_prompts()), 1L)
})

test_that("scores attach to traces and validate their input", {
  fresh_store()
  agent <- new_agent()
  instrument(agent)
  agent$invoke("hi")
  id <- get_traces()$trace_id
  score_trace(id, "helpfulness", 0.5, comment = "meh")
  score_trace(id, "helpfulness", 1)
  expect_equal(nrow(get_scores(id)), 2L)
  expect_equal(get_traces()$score, 0.75)
  expect_error(score_trace("nope", "x", 1), "No trace found")
  expect_error(score_trace(id, "x", "high"), "single number")
  expect_error(score_trace(id, "", 1), "non-empty")
})

test_that("prompts are versioned and labels move between versions", {
  fresh_store()
  p1 <- create_prompt("researcher", "v1 text", labels = "production", commit_message = "first")
  p2 <- create_prompt("researcher", "v2 about {{topic}}", labels = "staging")
  expect_equal(c(p1$version, p2$version), c(1L, 2L))
  expect_equal(p2$variables, "topic")

  expect_equal(get_prompt("researcher")$version, 1L)
  expect_equal(get_prompt("researcher", label = "staging")$version, 2L)
  expect_equal(get_prompt("researcher", version = 2)$text, "v2 about {{topic}}")

  set_prompt_labels("researcher", 2, c("production", "staging"))
  expect_equal(get_prompt("researcher")$version, 2L)
  expect_length(get_prompt("researcher", version = 1)$labels, 0L)

  listing <- list_prompts()
  expect_equal(listing$versions, 2L)
  expect_equal(listing$production, 2L)
  expect_equal(nrow(list_prompts("researcher")), 2L)
})

test_that("get_prompt() falls back to the latest version without a production label", {
  fresh_store()
  create_prompt("x", "one")
  create_prompt("x", "two")
  expect_equal(get_prompt("x")$text, "two")
  expect_error(get_prompt("missing"), "No prompt named")
  expect_error(get_prompt("x", version = 9), "no version 9")
  expect_error(get_prompt("x", label = "prod"), "labelled 'prod'")
  expect_error(create_prompt("x", "t", labels = "latest"), "reserved")
})

test_that("compile_prompt() fills variables literally", {
  expect_equal(compile_prompt("Hi {{ name }}, about {{topic}}", name = "Ada", topic = "R"), "Hi Ada, about R")
  expect_equal(compile_prompt("path: {{p}}", p = "C:\\temp\\1"), "path: C:\\temp\\1")
  expect_warning(compile_prompt("Hi {{name}}"), "Unfilled")
  expect_error(compile_prompt("x", "unnamed"), "must be named")
  expect_equal(compile_prompt("{{p}}{{pr}}", p = "a", pr = "b"), "ab")
})

test_that("a prompt can be used as an agent instruction and is linked in traces", {
  store <- fresh_store()
  p <- create_prompt("researcher", "You are a careful researcher.", labels = "production")
  agent <- new_agent(instruction = get_prompt("researcher")$text)
  instrument(agent)
  agent$invoke("hi")
  root <- get_trace(get_traces()$trace_id)
  badge <- mini007ui:::prompt_badge(store, "You are a careful researcher.")
  expect_match(as.character(badge), "prompt researcher v1")
})

test_that("diff_lines() reports added and removed lines", {
  d <- mini007ui:::diff_lines("a\nb\nc", "a\nc\nd")
  expect_equal(d$op, c("=", "-", "=", "+"))
  expect_equal(d$line, c("a", "b", "c", "d"))
})
