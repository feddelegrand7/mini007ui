test_that("mock_chat() works as an Agent LLM and keeps history in sync", {
  agent <- new_agent(chat = mock_chat(c("Hello!", "Goodbye!")))
  expect_equal(agent$invoke("Hi"), "Hello!")
  expect_equal(agent$invoke("Bye"), "Goodbye!")
  expect_equal(vapply(agent$messages, `[[`, "", "role"), c("system", "user", "assistant", "user", "assistant"))
  expect_gt(agent$llm_object$get_cost(), 0)
})

test_that("mock_chat() accepts a responder function", {
  chat <- mock_chat(function(prompt, system_prompt) paste0("[", system_prompt, "] ", toupper(prompt)))
  agent <- new_agent(instruction = "sys", chat = chat)
  expect_equal(agent$invoke("hey"), "[sys] HEY")
  expect_error(mock_chat(42), "responder")
})

test_that("the default mock plans and routes like a LeadAgent needs", {
  objs <- demo_objects(latency = 0)
  plan <- suppressMessages(objs$lead$generate_plan("Explain the history of tea. Answer in German."))
  expect_equal(
    vapply(plan, `[[`, "", "agent_name"),
    c("researcher", "summarizer", "translator")
  )
})

test_that("mock_chat() supports structured output for validate_response()", {
  agent <- new_agent()
  res <- suppressMessages(agent$validate_response("q", "a", "must be good"))
  expect_true(is.numeric(res$score))
  expect_true(is.character(res$feedback))
})

test_that("render_markdown() neutralises raw HTML and script URLs", {
  html <- as.character(mini007ui:::render_markdown(
    "Hi <img src=x onerror=alert(1)> [click](javascript:alert(1)) <script>alert(2)</script>"
  ))
  expect_false(grepl("<img", html, fixed = TRUE))
  expect_false(grepl("<script", html, fixed = TRUE))
  expect_false(grepl("javascript:", html, fixed = TRUE))
  expect_match(html, "&lt;img", fixed = TRUE)

  expect_false(grepl("<b>", as.character(mini007ui:::render_markdown("<b>bold</b>")), fixed = TRUE))
  expect_false(grepl("vbscript:", as.character(mini007ui:::render_markdown("[x](VBScript:msgbox)")), ignore.case = TRUE))
})

test_that("render_markdown() keeps markdown and code intact", {
  html <- as.character(mini007ui:::render_markdown(
    "**bold** and `a < b`\n\n```r\nif (x < 1) \"<div>\"\n```\n\n- item"
  ))
  expect_match(html, "<strong>bold</strong>", fixed = TRUE)
  expect_match(html, "<code>a &lt; b</code>", fixed = TRUE)
  expect_match(html, "&lt;div&gt;", fixed = TRUE)
  expect_false(grepl("&amp;lt;", html, fixed = TRUE))
  expect_match(html, "<li>item</li>", fixed = TRUE)
  expect_equal(as.character(mini007ui:::render_markdown(NA)), "")
})
