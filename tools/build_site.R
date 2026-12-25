# Build the in-browser (shinylive) version of the app into _site/.
# Run from the repository root: Rscript tools/build_site.R
# Needs the shinylive package and an internet connection the first time.
unlink("_site", recursive = TRUE)
source("tools/build_app.R")
shinylive::export("site_app", "_site")
unlink("site_app", recursive = TRUE)
message("Wrote _site/")
