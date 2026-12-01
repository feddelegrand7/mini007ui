#' A mock LLM for offline use
#'
#' @description
#' `mock_chat()` creates a fake chat object that mini007 accepts wherever it
#' expects an ellmer chat (`Agent$new(llm_object = )`, `LeadAgent$new()`).
#' No API key and no network are needed: answers come from `responder`, token
#' usage is estimated from text length and cost is computed from `price`, so
#' traces look like the real thing. Useful to try the app, write examples
#' and unit-test agent pipelines.
#'
#' The default responder is a tiny rule-based simulator that understands the
#' prompts `LeadAgent` uses for task decomposition and agent matching, so
#' orchestration works end to end.
#'
#' @param responder `NULL` (default simulator), a character vector of canned
#'   answers (used in turn, recycled), or a
#'   `function(prompt, system_prompt)` returning a string.
#' @param model,provider Names reported in traces.
#' @param latency Seconds to wait per call: a number, or a `c(min, max)`
#'   range for a random latency.
#' @param price Price in USD per million tokens, `c(input, output)`.
#' @param error_rate Probability that a call fails with a simulated provider
#'   error.
#'
#' @return A `MockChat` object.
#' @examples
#' agent <- mini007::Agent$new(
#'   name = "assistant",
#'   instruction = "You are a helpful assistant.",
#'   llm_object = mock_chat(c("Hello!", "Goodbye!"))
#' )
#' agent$invoke("Hi")
#' agent$invoke("Bye")
#' agent$messages
#' @export
mock_chat <- function(responder = NULL, model = "mock-mini", provider = "mock",
                      latency = 0, price = c(input = 0.4, output = 1.6),
                      error_rate = 0) {
  if (!is.null(responder) && !is.function(responder) && !is.character(responder)) {
    stop("`responder` must be NULL, a character vector or a function.", call. = FALSE)
  }
  if (!is.numeric(latency) || !length(latency) %in% 1:2 || any(latency < 0)) {
    stop("`latency` must be a non-negative number or a c(min, max) range.", call. = FALSE)
  }
  MockChat$new(
    responder = responder, model = model, provider = provider,
    latency = latency, price = price, error_rate = error_rate
  )
}

methods::setClass(
  "m7uiMockProvider",
  slots = c(name = "character", model = "character")
)

# mini007 checks that an llm_object has class "Chat" (ellmer's R6 class), so
# the mock inherits from an empty R6 class of that name.
ChatInterface <- R6::R6Class("Chat")

MockChat <- R6::R6Class(
  "MockChat",
  inherit = ChatInterface,
  public = list(
    initialize = function(responder, model, provider, latency, price, error_rate) {
      private$responder <- responder
      private$model <- model
      private$provider <- provider
      private$latency <- latency
      private$price <- as.numeric(price)
      private$error_rate <- error_rate
    },

    chat = function(..., echo = NULL) {
      prompt <- mock_prompt_text(list(...))
      private$wait()
      private$maybe_fail()
      # With the default responder, registered tools are called once each,
      # like a model that looks things up before answering.
      if (length(private$tools) && is.null(private$responder)) {
        return(private$chat_with_tools(prompt))
      }
      response <- private$respond(prompt)
      private$append_exchange(prompt, response)
      response
    },

    chat_structured = function(..., type = NULL, echo = NULL, convert = TRUE) {
      prompt <- mock_prompt_text(list(...))
      private$wait()
      private$maybe_fail()
      data <- mock_structured(type, prompt)
      private$append_exchange(prompt, as_text(data))
      data
    },

    # Streams the answer word by word. A list of chunks is enough for the
    # loops that consume ellmer's streams.
    stream = function(..., stream = c("text", "content")) {
      stream <- match.arg(stream)
      prompt <- mock_prompt_text(list(...))
      private$wait()
      private$maybe_fail()
      response <- private$respond(prompt)
      private$append_exchange(prompt, response)
      chunks <- regmatches(response, gregexpr("\\S+\\s*", response))[[1L]]
      if (identical(stream, "content")) lapply(chunks, ellmer::ContentText) else as.list(chunks)
    },

    on_tool_request = function(callback) {
      id <- new_id()
      private$callbacks[[id]] <- callback
      invisible(function() {
        private$callbacks[[id]] <- NULL
        invisible(NULL)
      })
    },

    get_turns = function(include_system_prompt = FALSE) {
      turns <- private$turns
      if (isTRUE(include_system_prompt) && nzchar(private$system_prompt)) {
        system <- ellmer::Turn("system", list(ellmer::ContentText(private$system_prompt)))
        turns <- c(list(system), turns)
      }
      turns
    },

    set_turns = function(value) {
      if (length(value) && identical(slot_value(value[[1L]], "role"), "system")) {
        private$system_prompt <- content_text(slot_value(value[[1L]], "contents")[[1L]]) %||% ""
        value <- value[-1L]
      }
      private$turns <- value
      invisible(self)
    },

    last_turn = function(role = "assistant") {
      matching <- Filter(function(t) identical(slot_value(t, "role"), role), private$turns)
      if (length(matching)) matching[[length(matching)]] else NULL
    },

    get_system_prompt = function() private$system_prompt,

    set_system_prompt = function(value) {
      private$system_prompt <- if (is.null(value)) "" else paste(value, collapse = "\n\n")
      invisible(self)
    },

    get_model = function() private$model,

    get_provider = function() {
      methods::new("m7uiMockProvider", name = private$provider, model = private$model)
    },

    get_tokens = function() {
      assistant <- Filter(function(t) identical(slot_value(t, "role"), "assistant"), private$turns)
      tokens <- lapply(assistant, function(t) as.numeric(slot_value(t, "tokens")))
      pick <- function(i) vapply(tokens, function(x) if (length(x) >= i) x[[i]] else 0, numeric(1L))
      data.frame(input = pick(1L), output = pick(2L))
    },

    get_cost = function(include = c("all", "last")) {
      include <- match.arg(include)
      tokens <- self$get_tokens()
      if (nrow(tokens) == 0L) return(0)
      if (include == "last") tokens <- tokens[nrow(tokens), , drop = FALSE]
      sum(tokens$input * private$price[[1L]] + tokens$output * private$price[[2L]]) / 1e6
    },

    register_tool = function(tool) self$register_tools(list(tool)),
    register_tools = function(tools) {
      private$tools <- c(private$tools, tools)
      invisible(self)
    },
    get_tools = function() private$tools,
    set_tools = function(tools) {
      private$tools <- tools
      invisible(self)
    }
  ),

  private = list(
    responder = NULL,
    model = NULL,
    provider = NULL,
    latency = 0,
    price = c(0, 0),
    error_rate = 0,
    system_prompt = "",
    turns = list(),
    tools = list(),
    callbacks = list(),
    n_calls = 0L,

    # One round of tool calls, then an answer built from their results. The
    # requests go through the on_tool_request() callbacks, which can refuse
    # them (as a ReActAgent does at its step limit), and failing tools are
    # reported to the "model", as ellmer does.
    chat_with_tools = function(prompt) {
      topic <- demo_topic(prompt)
      requests <- lapply(seq_along(private$tools), function(i) {
        tool <- private$tools[[i]]
        ellmer::ContentToolRequest(
          id = paste0("mock_call_", private$n_calls + 1L, "_", i),
          name = slot_value(tool, "name") %||% paste0("tool_", i),
          arguments = mock_tool_arguments(tool, topic)
        )
      })
      private$n_calls <- private$n_calls + 1L
      thought <- paste0("To answer \"", topic, "\", I will look it up with my tools.")
      private$append_turns(prompt, list(ellmer::ContentText(thought)), requests)

      results <- lapply(seq_along(requests), function(i) {
        request <- requests[[i]]
        refusal <- tryCatch({
          for (callback in private$callbacks) callback(request)
          NULL
        }, error = function(e) conditionMessage(e))
        if (!is.null(refusal)) return(ellmer::ContentToolResult(error = refusal, request = request))
        tryCatch(
          ellmer::ContentToolResult(
            value = do.call(private$tools[[i]], slot_value(request, "arguments")),
            request = request
          ),
          error = function(e) ellmer::ContentToolResult(error = e, request = request)
        )
      })
      lines <- vapply(results, function(r) {
        name <- slot_value(slot_value(r, "request"), "name")
        error <- slot_value(r, "error")
        value <- if (!is.null(error)) {
          paste("unavailable:", if (inherits(error, "condition")) conditionMessage(error) else as_text(error))
        } else {
          preview(as_text(slot_value(r, "value")), 300L)
        }
        paste0("- **", name, "**: ", value)
      }, character(1L))
      answer <- paste0("Here is what I found about \"", topic, "\":\n\n", paste(lines, collapse = "\n"))
      private$append_turns(NULL, list(ellmer::ContentText(answer)), list(), results = results)
      answer
    },

    # Like append_exchange(), with tool requests in the assistant turn and,
    # instead of a user prompt, the results of earlier tool requests.
    append_turns = function(prompt, contents, requests, results = NULL) {
      text <- paste(c(prompt, vapply(contents, content_text, character(1L))), collapse = " ")
      tokens <- c(ceiling((nchar(private$system_prompt) + nchar(text)) / 4), ceiling(nchar(text) / 8) + 20, 0)
      user <- if (!is.null(prompt)) {
        ellmer::Turn("user", list(ellmer::ContentText(prompt)))
      } else {
        ellmer::Turn("user", results)
      }
      private$turns <- c(private$turns, list(
        user,
        ellmer::Turn("assistant", c(contents, requests), tokens = tokens)
      ))
    },

    wait = function() {
      secs <- if (length(private$latency) == 2L) {
        stats::runif(1L, private$latency[[1L]], private$latency[[2L]])
      } else {
        private$latency
      }
      if (secs > 0) Sys.sleep(secs)
    },

    maybe_fail = function() {
      if (private$error_rate > 0 && stats::runif(1L) < private$error_rate) {
        stop("Mock provider error: service unavailable (HTTP 503).", call. = FALSE)
      }
    },

    respond = function(prompt) {
      private$n_calls <- private$n_calls + 1L
      r <- private$responder
      out <- if (is.null(r)) {
        demo_responder(prompt, private$system_prompt)
      } else if (is.character(r)) {
        r[[(private$n_calls - 1L) %% length(r) + 1L]]
      } else if (length(formals(r)) >= 2L || "..." %in% names(formals(r))) {
        r(prompt, private$system_prompt)
      } else {
        r(prompt)
      }
      paste(as.character(out), collapse = "\n")
    },

    # Record the exchange as real ellmer turns so that mini007's message sync
    # works, with token counts estimated at ~4 characters per token. Input
    # tokens cover the whole context, like a real API call.
    append_exchange = function(prompt, response) {
      history <- vapply(private$turns, function(t) {
        paste(vapply(slot_value(t, "contents") %||% list(), function(c) content_text(c) %||% "", character(1L)), collapse = " ")
      }, character(1L))
      context_chars <- nchar(private$system_prompt) + sum(nchar(history)) + nchar(prompt)
      tokens <- c(ceiling(context_chars / 4), ceiling(nchar(response) / 4), 0)
      private$turns <- c(private$turns, list(
        ellmer::Turn("user", list(ellmer::ContentText(prompt))),
        ellmer::Turn("assistant", list(ellmer::ContentText(response)), tokens = tokens)
      ))
    }
  )
)

mock_prompt_text <- function(args) {
  nms <- names(args) %||% rep("", length(args))
  args <- args[!nms %in% c("echo", "type", "convert")]
  paste(vapply(args, function(a) as_text(a) %||% "", character(1L)), collapse = "\n")
}

mock_structured <- function(type, prompt = "") {
  # An array (eg. a list of plan steps) at the top level.
  items <- slot_value(type, "items")
  if (!is.null(items) && is.null(slot_value(type, "properties"))) {
    return(mock_value("items", items, prompt, list()))
  }
  props <- slot_value(type, "properties") %||% list()
  if (length(props) == 0L) {
    props <- list(score = ellmer::type_number(), feedback = ellmer::type_string())
  }
  # Enums first: a reason can then refer to the choice made.
  order <- order(!vapply(props, function(p) !is.null(slot_value(p, "values")), logical(1L)))
  out <- list()
  for (name in names(props)[order]) out[[name]] <- mock_value(name, props[[name]], prompt, out)
  out[names(props)]
}

mock_value <- function(name, type, prompt, chosen) {
  values <- slot_value(type, "values")
  if (!is.null(values)) return(demo_route(prompt, values))
  items <- slot_value(type, "items")
  if (!is.null(items)) {
    topic <- sub("[.?!]$", "", demo_topic(sub("(?s).*(Task|Request):\\s*", "", prompt, perl = TRUE)))
    return(c(paste("Gather the key facts for:", topic), "Write a short answer from those facts"))
  }
  cls <- class(type)[[1L]]
  if (grepl("TypeObject", cls, fixed = TRUE)) return(mock_structured(type, prompt))
  if (grepl("score|rating|confidence|probability", name, ignore.case = TRUE)) {
    return(round(stats::runif(1L, 0.72, 0.97), 2))
  }
  type_name <- slot_value(type, "type") %||% "string"
  if (identical(type_name, "boolean")) return(TRUE)
  if (type_name %in% c("integer", "number")) return(1L)
  if (identical(name, "reason") && length(chosen)) {
    return(paste0("The request fits '", chosen[[1L]], "' best."))
  }
  "Mock evaluation: the response addresses the request and is reasonably concise."
}

# Arguments for a mock tool call: the topic for text arguments, or the
# place it names for a city or place argument.
mock_tool_arguments <- function(tool, topic) {
  props <- slot_value(slot_value(tool, "arguments"), "properties") %||% list()
  words <- strsplit(gsub("[^[:alpha:] '-]", " ", topic), " +")[[1L]][-1L]
  names_in_topic <- words[grepl("^[[:upper:]]", words)]
  place <- if (length(names_in_topic)) names_in_topic[[length(names_in_topic)]] else topic
  out <- lapply(names(props), function(name) {
    type_name <- slot_value(props[[name]], "type") %||% "string"
    if (identical(type_name, "boolean")) TRUE
    else if (type_name %in% c("integer", "number")) 1L
    else if (grepl("city|place|location|town|country", name, ignore.case = TRUE)) place
    else topic
  })
  stats::setNames(out, names(props))
}

# The route of a RouterAgent prompt ("Routes:\n- label: description ...
# Request:\n...") whose label and description share the most words with
# the request.
demo_route <- function(prompt, values) {
  values <- as.character(values)
  candidates <- setdiff(values, "none")
  if (!length(candidates)) return(values[[1L]])
  request <- sub("(?s).*Request:\\s*", "", prompt, perl = TRUE)
  stems <- function(txt) {
    words <- strsplit(gsub("[^a-z ]", " ", tolower(txt)), " +")[[1L]]
    unique(substr(words[nchar(words) >= 4L], 1L, 5L))
  }
  wanted <- stems(request)
  lines <- strsplit(prompt, "\n", fixed = TRUE)[[1L]]
  scores <- vapply(candidates, function(label) {
    line <- lines[startsWith(lines, paste0("- ", label, ":"))]
    length(intersect(wanted, stems(paste(label, paste(line, collapse = " ")))))
  }, numeric(1L))
  candidates[[which.max(scores)]]
}

# -- the default, rule-based responder ----------------------------------------------

demo_responder <- function(prompt, system_prompt = "") {
  sp <- tolower(system_prompt %||% "")
  if (grepl("task decomposition assistant", sp, fixed = TRUE)) return(demo_plan(prompt))
  if (grepl("agent-matching assistant", sp, fixed = TRUE)) return(demo_match(prompt))
  if (grepl("collaborative negotiation", prompt, ignore.case = TRUE)) {
    return(paste("CONSENSUS:", demo_topic(prompt), "- we agree on a balanced, concise answer."))
  }
  if (grepl("Choose the best response", prompt, fixed = TRUE)) {
    best <- sub("(?s).*<<<<\\s*(.*?)\\s*(------------|>>>>).*", "\\1", prompt, perl = TRUE)
    return(best)
  }
  if (grepl("Generate R code", prompt, fixed = TRUE)) return("summary(mtcars)")
  if (grepl("Summarise the following conversation", prompt, fixed = TRUE)) {
    return("The user and the assistant discussed a few questions; answers were short and factual.")
  }
  if (grepl("summar", sp)) return(demo_summary(prompt))
  if (grepl("translat", sp)) return(demo_translation(prompt))
  if (grepl("research|fact|expert", sp)) return(demo_research(prompt))
  paste0(
    "(mock answer) You asked: \"", demo_topic(prompt), "\". ",
    "With a real LLM behind this agent you would get a genuine answer here."
  )
}

# The subject of a request: the LeadAgent "--- Task ---" section if present,
# else the prompt itself, trimmed to its first sentence.
demo_topic <- function(prompt) {
  task <- sub("(?s).*--- Task ---\\s*", "", prompt, perl = TRUE)
  task <- trimws(gsub("\\s+", " ", task))
  first <- sub("^(.*?[.?!])\\s.*$", "\\1", task, perl = TRUE)
  if (nchar(first) > 90L) first <- paste0(substr(first, 1L, 87L), "...")
  first
}

demo_plan <- function(prompt) {
  topic <- sub("[.?!]$", "", demo_topic(prompt))
  tasks <- c(
    paste0("Research the key facts needed to answer: ", topic),
    "Summarise the research findings in 3 concise bullet points"
  )
  language <- regmatches(prompt, regexpr("(?i)\\b(german|french|spanish|arabic|italian)\\b", prompt, perl = TRUE))
  if (length(language)) {
    tasks <- c(tasks, paste0("Translate the summary into ", tools_title(language)))
  }
  paste(tasks, collapse = "\n")
}

tools_title <- function(x) paste0(toupper(substr(x, 1L, 1L)), tolower(substring(x, 2L)))

demo_match <- function(prompt) {
  parts <- strsplit(prompt, "Available agents:", fixed = TRUE)[[1L]]
  task <- tolower(parts[[1L]])
  blocks <- strsplit(parts[[length(parts)]], "\nID: ", fixed = TRUE)[[1L]][-1L]
  if (length(blocks) == 0L) return("unknown-agent")
  ids <- trimws(sub("(?s)\n.*$", "", blocks, perl = TRUE))
  stems <- function(txt) {
    words <- strsplit(gsub("[^a-z ]", " ", tolower(txt)), " +")[[1L]]
    unique(substr(words[nchar(words) >= 5L], 1L, 6L))
  }
  task_stems <- stems(task)
  # The leading verb ("Research ...", "Translate ...") says the most about the
  # kind of agent a task needs.
  lead_stem <- stems(sub("^\\s*task:\\s*", "", task))[1L]
  scores <- vapply(blocks, function(b) {
    b_stems <- stems(b)
    length(intersect(task_stems, b_stems)) + 2 * (!is.na(lead_stem) && lead_stem %in% b_stems)
  }, numeric(1L))
  ids[[which.max(scores)]]
}

demo_research <- function(prompt) {
  topic <- demo_topic(prompt)
  paste0(
    "Key findings for \"", topic, "\":\n\n",
    "- Most reliable sources agree on the core facts, which have been stable over the past decade.\n",
    "- Recent data shows a clear trend, with the largest changes happening in the last 3 years.\n",
    "- Experts still debate long-term effects; estimates vary by roughly 15-20%."
  )
}

demo_summary <- function(prompt) {
  paste0(
    "- **Core facts** are well established and broadly agreed upon.\n",
    "- **Trend:** noticeable change over the last 3 years.\n",
    "- **Open question:** long-term effects remain uncertain (15-20% spread)."
  )
}

demo_translation <- function(prompt) {
  paste0(
    "- **Kernfakten** sind gut belegt und weitgehend anerkannt.\n",
    "- **Trend:** deutliche Ver\u00e4nderung in den letzten 3 Jahren.\n",
    "- **Offene Frage:** Langzeitfolgen bleiben unsicher (15-20 % Spanne)."
  )
}

# -- demo -----------------------------------------------------------------------------

#' Demo objects
#'
#' Builds a small, fully offline multi-agent setup backed by [mock_chat()]:
#' three agents (`researcher`, `summarizer`, `translator`), a `LeadAgent`
#' (`lead`) coordinating them, and a three-Station `Workflow` (`brief`) that
#' pauses for human review at step 2 when the installed mini007 supports
#' pause/resume human-in-the-loop. With a recent mini007, it also has a
#' `RouterAgent` (`desk`) that sends each request to one of the three agents,
#' and a `ReActAgent` (`guide`) that calls a weather tool and a `historian`
#' agent used as a tool.
#'
#' @param latency Latency of every mock call, see [mock_chat()].
#' @return A named list of mini007 objects.
#' @examples
#' objs <- demo_objects(latency = 0)
#' names(objs)
#' objs$researcher$invoke("What do polar bears eat?")
#' @export
demo_objects <- function(latency = c(0.2, 0.9)) {
  quietly <- function(expr) suppressMessages(expr)
  agent <- function(name, instruction, model, price) {
    mini007::Agent$new(
      name = name, instruction = instruction,
      llm_object = mock_chat(model = model, latency = latency, price = price)
    )
  }
  quietly({
    researcher <- agent(
      "researcher",
      "You are a research expert. Answer factual questions with accurate information in at most 5 lines.",
      "mock-large", c(2, 8)
    )
    summarizer <- agent(
      "summarizer",
      "You summarise a given text into 3 concise bullet points.",
      "mock-mini", c(0.4, 1.6)
    )
    translator <- agent(
      "translator",
      "You translate English text into German, keeping the formatting.",
      "mock-nano", c(0.1, 0.4)
    )

    lead <- mini007::LeadAgent$new(
      name = "lead",
      llm_object = mock_chat(model = "mock-mini", latency = latency)
    )
    lead$register_agents(c(researcher, summarizer, translator))

    writer <- agent(
      "writer",
      "You are a research expert who drafts short factual briefs.",
      "mock-large", c(2, 8)
    )
    editor <- agent(
      "editor",
      "You summarise drafts into 3 crisp bullet points for executives.",
      "mock-mini", c(0.4, 1.6)
    )
    brief <- mini007::Workflow$new(
      "brief",
      description = "Draft a brief, condense it, then format it"
    )
    brief$add_station("draft", writer, description = "Draft")
    brief$add_station("condense", editor, description = "Condense")
    brief$add_station(
      "format",
      function(input) paste0("## Executive brief\n\n", input, "\n\n_Generated by the brief workflow._"),
      description = "Format"
    )
    brief$add_route("draft", "condense")
    brief$add_route("condense", "format")
    if (supports_pause(brief)) brief$set_hitl(2L, mode = "pause")
  })

  objs <- list(
    researcher = researcher, summarizer = summarizer, translator = translator,
    lead = lead, brief = brief
  )
  c(objs, demo_recent_objects(agent, latency, list(
    researcher = researcher, summarizer = summarizer, translator = translator
  )))
}

# Objects for the classes and features of recent mini007 versions: a
# RouterAgent, and a ReActAgent that calls a plain tool and another agent
# ($as_tool()). Left out when the installed mini007 does not have them.
demo_recent_objects <- function(agent, latency, team) {
  ns <- asNamespace("mini007")
  out <- list()
  if (exists("RouterAgent", envir = ns)) {
    suppressMessages({
      desk <- mini007::RouterAgent$new(
        name = "desk", llm_object = mock_chat(model = "mock-nano", latency = latency, price = c(0.1, 0.4))
      )
      desk$register_agents(
        unname(team),
        descriptions = c(
          "Factual research questions",
          "Summaries of a given text",
          "Translations into German"
        )
      )
    })
    out$desk <- desk
  }
  if (exists("ReActAgent", envir = ns) && is.function(team$researcher$as_tool)) {
    historian <- agent(
      "historian",
      "You are an expert on the history and monuments of Algerian cities.",
      "mock-mini", c(0.4, 1.6)
    )
    weather <- ellmer::tool(
      function(city) {
        paste0("Forecast for ", city, ": sunny, 24\u00b0C in the afternoon, light breeze.")
      },
      name = "city_weather",
      description = "Tomorrow's weather forecast for a city.",
      arguments = list(city = ellmer::type_string("The city."))
    )
    suppressMessages({
      guide <- mini007::ReActAgent$new(
        name = "guide",
        instruction = "You plan day trips in Algeria. Check the weather and ask the historian.",
        llm_object = mock_chat(model = "mock-large", latency = latency, price = c(2, 8)),
        tools = list(
          weather,
          historian$as_tool("Answers questions about the history of Algerian cities.")
        )
      )
    })
    out$guide <- guide
  }
  out
}

supports_pause <- function(x) {
  is.function(x$resume) && "mode" %in% names(formals(x$set_hitl))
}

# Run a few calls so that the demo app opens on a populated dashboard.
seed_demo <- function(objs, store = get_store()) {
  quietly <- function(expr) suppressMessages(expr)
  set_latency <- function(obj, value) {
    chat <- obj$llm_object
    if (inherits(chat, "MockChat")) chat$.__enclos_env__$private$latency <- value
  }
  agents <- c(Filter(function(o) inherits(o, "Agent"), objs),
              list(objs$brief$.__enclos_env__$private$.stations$draft$handler,
                   objs$brief$.__enclos_env__$private$.stations$condense$handler))
  for (a in agents) set_latency(a, c(0.05, 0.35))
  on.exit(for (a in agents) set_latency(a, c(0.2, 0.9)), add = TRUE)

  quietly({
    objs$researcher$invoke("What are the main threats to polar bears?")
    objs$researcher$invoke("How many polar bears are left in the wild?")
    objs$summarizer$invoke("Polar bears depend on sea ice to hunt seals. Sea ice is shrinking fast.")
    objs$lead$invoke("Describe the economic situation of Algeria in 3 sentences. Answer in German.")
    answer <- objs$researcher$invoke("Is the Arctic warming faster than the rest of the planet?")
    objs$researcher$validate_response(
      prompt = "Is the Arctic warming faster than the rest of the planet?",
      response = answer,
      validation_criteria = "Accurate and mentions a trend"
    )
    if (!is.null(objs$guide)) objs$guide$invoke("Plan a day in Constantine for a history lover.")
    if (!is.null(objs$desk)) objs$desk$invoke("Translate 'Welcome to Algiers' into German.")
    if (is.function(objs$summarizer$plan_and_execute)) {
      objs$summarizer$plan_and_execute("Compare Oran and Annaba as summer destinations.", max_steps = 2)
    }
    flaky <- mini007::Agent$new(
      "flaky", "You are an unreliable assistant.",
      mock_chat(model = "mock-mini", error_rate = 1)
    )
    instrument(flaky)
    try(flaky$invoke("This call will fail"), silent = TRUE)
    # A model nobody has a price for (like one released after your ellmer
    # version): its calls have no cost until a price is set on the Models page.
    scout <- mini007::Agent$new(
      "scout", "You try out new models.",
      mock_chat(model = "mock-preview", price = c(NA, NA))
    )
    instrument(scout)
    scout$invoke("Which model are you, and what is new about you?")
    objs$brief$run("The history of the R programming language")
  })

  traces <- get_traces(store = store)
  ok <- traces$trace_id[traces$status == "ok"]
  if (length(ok) >= 2L) {
    score_trace(ok[[1L]], "helpfulness", 0.9, comment = "Clear and short", source = "human", store = store)
    score_trace(ok[[2L]], "helpfulness", 0.6, comment = "A bit vague", source = "human", store = store)
  }
  if (!"researcher" %in% list_prompts(store = store)$name) {
    create_prompt(
      "researcher", objs$researcher$instruction, labels = "production",
      commit_message = "Initial version", store = store
    )
    create_prompt(
      "researcher",
      paste(
        "You are a research expert on {{topic}}.",
        "Answer factual questions with accurate, sourced information in at most 5 lines.",
        "If you are unsure, say so.",
        sep = "\n"
      ),
      labels = "staging", commit_message = "Parametrise the topic, ask for sources",
      store = store
    )
  }
  invisible(NULL)
}
