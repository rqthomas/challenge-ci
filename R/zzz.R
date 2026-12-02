# duckdb (>= 2.0) announces where it keeps extensions and secrets whenever the caller has not
# chosen, once per connection in a non-interactive session. The engine's stages are such
# sessions, and duckdbfs makes the connections without a way to pass a choice, so the engine
# chooses the per-session temporary directory itself (what duckdb would use anyway). Anything
# the user already set (the `duckdb.home` option, `DUCKDB_R_HOME`) is left alone, and so is an
# interactive session, which may have a `~/.duckdb` of its own.
.onLoad <- function(libname, pkgname) {
  if (!interactive() && is.null(getOption("duckdb.home")) &&
        !nzchar(Sys.getenv("DUCKDB_R_HOME"))) {
    options(duckdb.home = file.path(tempdir(), "duckdb"))
  }
  invisible()
}
