# Bundle the package code into one self-contained app.R, for shinylive.
# Run from the repository root: Rscript tools/build_app.R [output_dir]
args <- commandArgs(trailingOnly = TRUE)
app_dir <- if (length(args) > 0) args[1] else "site_app"
unlink(app_dir, recursive = TRUE)
dir.create(app_dir, recursive = TRUE)
code <- unlist(lapply(sort(list.files("R", pattern = "[.]R$", full.names = TRUE)), readLines))
code <- code[!grepl("^#'", code)]
writeLines(c("library(shiny)", "library(bslib)", "library(plotly)", "", code, "",
             "shinyApp(pimcalc_ui(), pimcalc_server)"),
           file.path(app_dir, "app.R"))
message("Wrote ", file.path(app_dir, "app.R"))
