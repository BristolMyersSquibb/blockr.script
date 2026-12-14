# Fills inst/js/ for the script block on js-state blockr, since blockr.core
# serves only the files beside a module: the vanilla widgets of main
# blockr.ui (legacy-ui.js/.css, as blockr.dplyr's js-state-poc branch builds
# them with its dev/legacy-ui.R) and the Shiny version's style sheet. Run from
# the package root after `npm run build:script`:
#   Rscript dev/js-state-assets.R
legacy <- "../js-state-dplyr/inst/js"
cp <- function(from, to) {
  stopifnot(file.copy(from, file.path("inst/js", to), overwrite = TRUE))
}
cp(file.path(legacy, "legacy-ui.js"), "legacy-ui.js")
cp(file.path(legacy, "legacy-ui.css"), "legacy-ui.css")
cp("inst/css/script-block.css", "script-block-shiny.css")
