# The script block on js-state blockr. Run with the js-state library:
#   PORT=4120 ../js-state-run/run.sh dev/js-state-demo.R
library(blockr.core)
library(blockr.script)
options(shiny.port = as.integer(Sys.getenv("PORT", "4120")),
        shiny.launch.browser = FALSE, shiny.host = "127.0.0.1")
board <- new_board(
  blocks = c(
    iris = new_dataset_block("iris"),
    members = new_dataset_block("band_members", package = "dplyr"),
    instruments = new_dataset_block("band_instruments", package = "dplyr"),
    top = new_script_block(paste(
      "species <- factor(\"setosa\", levels(data$Species))",
      "n <- 5  #| number(min = 1, max = 50)",
      "desc <- TRUE",
      "#| title: Top {@n} of {@species}",
      "#| subtitle: {n} rows",
      "",
      "data |>",
      "  subset(Species == species) |>",
      "  (\\(d) d[order(d$Sepal.Length, decreasing = desc), ])() |>",
      "  head(n)",
      sep = "\n"
    )),
    merged = new_script_block("merge(data, instruments, by = \"name\")"),
    plot = new_script_block(paste(
      "cols <- factor(c(\"Sepal.Length\", \"Petal.Length\"), levels = names(data)[1:4])",
      "plot(data[cols])",
      sep = "\n"
    ))
  ),
  links = c(
    new_link("iris", "top", "1"),
    new_link("members", "merged", "1"),
    new_link("instruments", "merged", "instruments"),
    new_link("iris", "plot", "1")
  ),
  id = "script-demo"
)
shiny::runApp(serve(board))
