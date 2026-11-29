# Under covr, a socket worker saves its trace at exit and reaches an XGBoost fit
# freed by then; COVERAGE_DIR, internal to covr, sends that trace to tempdir()
divert_worker_traces <- function(env = parent.frame()) {
  trace_dir <- Sys.getenv("COVERAGE_DIR", unset = NA)
  Sys.setenv(COVERAGE_DIR = tempdir())
  restore <- function() {
    if (is.na(trace_dir)) {
      Sys.unsetenv("COVERAGE_DIR")
    } else {
      Sys.setenv(COVERAGE_DIR = trace_dir)
    }
  }
  # restore when the calling test ends, as on.exit() there would
  do.call(on.exit, list(as.call(list(restore)), add = TRUE), envir = env)
}
