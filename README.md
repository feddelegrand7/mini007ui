# mini007ui

<!-- badges: start -->
[![R-CMD-check](https://github.com/feddelegrand7/mini007ui/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/feddelegrand7/mini007ui/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

A small, local, [Langfuse](https://langfuse.com/)-inspired control room for
[mini007](https://github.com/feddelegrand7/mini007) agents, built with
`shiny` + `bslib`.

- **Tracing.** `instrument()` any `Agent`, `ReActAgent`, `RouterAgent`,
  `ArchitectAgent`, `LeadAgent`, `Workflow` or `WorkflowAgent`. Every call is
  recorded in a local SQLite file as a *trace*: a tree of spans (agent calls,
  planning, routing, Workflow Stations) and *generations* (LLM round-trips
  with model, tokens, cost and tool calls). Agents called by other agents,
  through a `RouterAgent` or as tools (`$as_tool()`), nest in the caller's
  trace, and streamed calls are recorded with their tokens and cost.
- **Dashboard.** Traces, LLM calls, cost, tokens, p50/p95 latency and error
  rate over time, broken down by agent and model.
- **Trace explorer.** Filter traces and open one to see its span tree on a
  timeline, the exact prompts (including LeadAgent planning prompts), outputs,
  errors and the prompt version the agent was running. Scores and 👍/👎
  feedback can be attached to any trace. A ReActAgent's Think / Act /
  Observe steps, a RouterAgent's decision and the plan of
  `plan_and_execute()` are shown as readable steps.
- **Human review.** Workflows and LeadAgents paused with
  `set_hitl(steps, mode = "pause")` land in an inbox where you approve, edit or
  abort them. The whole run, including your decision, stays one trace.
- **Playground.** Chat with live agents or let them plan and execute, see
  the last run's ReAct steps or routing decision, run a LeadAgent
  (orchestrate, plan only, broadcast, judge) or a Workflow next to its graph
  and the issues `$validate()` finds in it.
- **Prompts.** A versioned prompt registry with `production`/`staging` labels,
  diffs between versions and one-click "use as instruction" on a live agent.
- **Models & prices.** Every model your agents called, with its usage and
  cost. ellmer has no price for models newer than its price table, so their
  calls cost nothing in the totals: set their price here and it is saved in
  the store, used for new calls (and for your agents' budgets, through
  `mini007::set_prices()`), and can fill in the cost of past calls.

Everything runs locally. There is no server to deploy and no account to
create.

## Installation

```r
# install.packages("remotes")
remotes::install_github("feddelegrand7/mini007ui")
```

Human review and model prices need mini007's pause/resume human-in-the-loop
and price registry (mini007 >= 0.6.0, currently the development version:
`remotes::install_github("feddelegrand7/mini007")`). The rest works with
mini007 0.5.0.

## Try it offline

```r
mini007ui::launch_demo()
```

The demo uses mock LLMs (see `mock_chat()`), so no API key is needed. It
records a few traces, creates two prompt versions and leaves a Workflow run
waiting for your review. With a recent mini007 it also has a RouterAgent
(`desk`) and a ReActAgent (`guide`) that calls a weather tool and a
historian agent used as a tool. The mock LLM calls the tools it is given and
picks routes from the request, so these run offline too.

## Trace your own agents

```r
library(mini007)
library(mini007ui)

set_store("traces.sqlite")        # optional: persist traces (default: a temp file)

llm <- ellmer::chat("openai/gpt-4.1-mini", echo = "none")
researcher <- Agent$new("researcher", "You are a research assistant.", llm)
summarizer <- Agent$new("summarizer", "Summarise text in 3 bullet points.", llm)
lead <- LeadAgent$new("lead", llm)
lead$register_agents(c(researcher, summarizer))

instrument(lead)                  # also instruments the registered agents

lead$invoke("What are the main threats to polar bears? Summarise them.")

get_traces()                      # one row per trace
get_trace(get_traces()$trace_id[1])   # its spans and generations
```

Then open the app, either inside this session:

```r
launch_ui(lead, researcher, summarizer)   # blocks the console; Playground + Review enabled
```

or in the background, so the console stays free. New traces show up live:

```r
viewer <- launch_ui_background()          # http://127.0.0.1:7007
lead$invoke("...")                        # appears in the dashboard
viewer$kill()
```

## Human review from the browser

```r
wf <- Workflow$new("brief")
wf$add_station("draft", researcher)
wf$add_station("condense", summarizer)
wf$add_route("draft", "condense")
wf$set_hitl(2, mode = "pause")

launch_ui(wf)   # run it from the Playground, then approve / edit / abort in Review
```

Runs paused from the console before launching the app show up in the inbox
too.

## Versioned prompts

```r
create_prompt("researcher", "You are a research assistant.", labels = "production")
create_prompt("researcher", "You are a research assistant focused on {{topic}}.",
              commit_message = "Parametrise the topic")

p <- get_prompt("researcher", version = 2)
researcher$update_instruction(compile_prompt(p, topic = "the Arctic"))
set_prompt_labels("researcher", version = 2, labels = "production")
```

## How tracing works

`instrument()` wraps the traced methods of each object in place. R6 objects
are references, so every holder of the object (a LeadAgent, a Workflow
Station) sees the traced version, and nested calls nest in the trace. The
wrapper:

- never changes return values or errors, and never breaks a call. If
  recording fails, the call runs untraced and a single warning is shown;
- follows clones (`$clone_agent()`) and is skipped inside `mirai` daemons,
  so parallel Stations are traced as one "parallel group" span;
- is removed by `uninstrument()`, and can be paused globally with
  `options(mini007ui.enabled = FALSE)`.

The store is a single SQLite file (`observations`, `scores`, `prompts` and
`prices` tables) that you can query with DBI or share with teammates.

## Limitations and next steps

- Calls made inside `mirai` daemons (parallel Stations and parallel
  broadcasts) are not traced individually; mini007 brings the agents'
  history and cost back, so the Playground shows them.
- A tool made with mini007's `ask_human_tool()` asks its question in the R
  console, which blocks the app while it waits. Give it an `ask` function to
  answer from elsewhere.
- Inside the app, console-mode HITL is switched to pause mode (or skipped on
  mini007 < 0.6.0). An agent budget policy of `"ask"` would still block on
  `readline()`.
- Not yet included: datasets and experiments (run an agent over a set of
  inputs and compare versions), LLM-as-judge evaluators, sessions/users,
  and OpenTelemetry export.
