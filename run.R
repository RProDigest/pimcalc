# Launch pimcalc in the default browser from this folder, without installing the
# package. Installs missing packages into the user library on first use (needs
# internet once).
pkgs <- c("shiny", "bslib", "plotly")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  lib <- path.expand(strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1]][1])
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(lib, .libPaths()))
  install.packages(missing, lib = lib, repos = "https://cloud.r-project.org")
}
app <- new.env()
for (f in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) {
  sys.source(f, envir = app)
}
app$run_app(launch.browser = TRUE, host = "127.0.0.1")
