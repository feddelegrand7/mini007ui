## Submission

This is a new submission.

## Test environments

* local: macOS (aarch64), R 4.3
* GitHub Actions: ubuntu-latest (R release and R devel), windows-latest
  (R release), each with the CRAN version of 'mini007' and, on release, the
  development version of 'mini007'

## R CMD check results

0 errors | 0 warnings | 2 notes

* checking CRAN incoming feasibility ... NOTE
  New submission

* checking R code for possible problems ... NOTE
  Found the following possibly unsafe calls:
  File 'mini007ui/R/instrument.R':
    unlockBinding(name, env)

  `instrument()` records the calls made by 'mini007' agents, which are R6
  objects. To do so it replaces their methods, in place, by wrappers that
  call the original method and record its inputs, outputs and timing. R6
  locks the bindings of an object's methods, so `instrument()` unlocks one
  binding, assigns the wrapper and locks the binding again immediately
  (see `method_set()` in R/instrument.R). It only ever modifies the R6
  objects the user passes to `instrument()` (and the agents they hold), never
  a package namespace or the global environment, and `uninstrument()`
  restores the original methods the same way.

## Notes

* Features that need the development version of 'mini007' (model prices,
  newer agent classes) are detected at run time; with the CRAN version of
  'mini007' the corresponding tests are skipped and the app hides or explains
  these features.
* Tests and examples run offline: they use `mock_chat()`, a mock LLM that
  needs no network and no API key, and an in-memory or temporary SQLite file.
