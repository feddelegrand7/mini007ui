# Fresh in-memory store for each test.
fresh_store <- function() set_store(":memory:")

new_agent <- function(name = "researcher", instruction = "You are a research expert.",
                      chat = mock_chat()) {
  suppressMessages(mini007::Agent$new(name = name, instruction = instruction, llm_object = chat))
}

skip_if_no_pause <- function() {
  if (!is.function(mini007::Workflow$public_methods$resume)) {
    testthat::skip("installed mini007 has no pause/resume human-in-the-loop")
  }
}

# Depth of each observation in its trace tree, keyed by name.
parent_name <- function(obs, name) {
  parent <- obs$parent_id[obs$name == name][1]
  if (is.na(parent)) NA_character_ else obs$name[obs$id == parent]
}
