# mini007ui (development version)

- Models page: every model your agents called, with its calls, tokens,
  cost and price, and where the price comes from (saved in the store, set
  with `mini007::set_prices()`, ellmer's own table, or missing). Prices set
  there are saved in the store, registered with mini007 whenever the store
  is active (so agents' costs and budgets use them too), and can fill in the
  cost of past calls recorded without one.
- Traced LLM calls use the price registered with `mini007::set_prices()`
  over ellmer's, as agents do. Calls to a model ellmer has no price for used
  to be recorded without a cost.
- Dashboard: a warning when some LLM calls have no cost (their model has no
  price), and "Recent errors" and "Slowest traces" cards that open the trace
  in the explorer.
- Trace explorer: delete a single trace.
- The trace list and the dashboard tell "today" in the local time zone
  instead of UTC.
- The offline demo has an agent on a model with no price.

# mini007ui 0.2.0

Support for the classes and features of recent mini007 versions.

- Tracing:
  - `RouterAgent`: `invoke()` and `route()` are traced, the agent a request
    is routed to is traced inside the router's trace, and the span records
    the decision (agent, reason, fallback).
  - `ReActAgent`: the span of `invoke()` records the Think / Act / Observe
    steps.
  - Agents used as tools (`$as_tool()`) are instrumented with their caller,
    and their calls appear under the LLM call that asked for them.
  - `Agent$plan_and_execute()` is one trace, with its plan and the result
    of each step. It used to be split into one trace per LLM call.
  - `ArchitectAgent`: `design()`, `interview()`, `draft_blueprint()`,
    `revise()`, `write_tools()` and `build()` are traced, and so are the
    agents it builds.
  - Streamed calls (`stream = TRUE` or `on_event`) are recorded as one
    generation with their tokens and cost; they used to have none.
  - Structured calls (`$invoke(type = )`) are flagged, with their fields.
  - Agent spans record the agent's tools and budget.
- Trace explorer: routing decisions, ReAct steps and plans are shown as
  readable steps instead of raw metadata.
- Playground: a "Plan & execute" mode for agents, a "Last run" card with
  the ReAct steps, routing decision or plan, tools that call other agents
  marked as such, a RouterAgent's routes, an agent's memory, and a "Checks"
  card with the issues `Workflow$validate()` finds.
- `mock_chat()`: with the default responder, it calls the tools it is given
  (through `on_tool_request()` callbacks, so a ReActAgent's step limit
  applies), answers routing questions from the request, returns plan steps
  and basic types for structured output, and streams.
- `demo_objects()` and `launch_demo()` add a `RouterAgent` (`desk`) and a
  `ReActAgent` (`guide`) with a weather tool and a historian agent used as a
  tool, when the installed mini007 has them.

# mini007ui 0.1.0

First version.

- `instrument()` / `uninstrument()` / `is_instrumented()`: trace mini007
  `Agent`, `LeadAgent`, `Workflow` and `WorkflowAgent` objects and ellmer
  chats (spans, generations with tokens/cost, tool calls, HITL events).
- Local SQLite store: `set_store()`, `get_store()`, `clear_traces()`, and
  `get_traces()` / `get_trace()` to read traces back into R.
- Scores: `score_trace()`, `get_scores()`.
- Versioned prompts: `create_prompt()`, `get_prompt()`, `set_prompt_labels()`,
  `list_prompts()`, `compile_prompt()`.
- The app: `launch_ui()`, `launch_ui_background()`, `mini007ui_app()`, with a
  Dashboard, a Trace explorer, a Playground, a human Review inbox and a
  Prompts page.
- Offline use: `mock_chat()`, `demo_objects()` and `launch_demo()`.
