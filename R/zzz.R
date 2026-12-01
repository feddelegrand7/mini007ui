.onLoad <- function(libname, pkgname) {
  # Traces recorded by one R process share a session id.
  .state$session_id <- new_id()
  invisible()
}

.onUnload <- function(libpath) {
  if (!is.null(.state$store)) close_store(.state$store)
  invisible()
}
