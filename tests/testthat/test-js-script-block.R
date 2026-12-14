script <- paste(
  "species <- factor(\"setosa\", levels(data$Species))",
  "n <- 3",
  "#| title: Top {@n} of {@species}",
  "subset(data, Species == species) |> head(n)",
  sep = "\n"
)

test_that("a control that reads the data stays code until it has a value", {
  res <- blockr.core::evaluate_block(
    script_block, list(script = script), list(... = list("a")),
    list(a = datasets::iris)
  )
  expect_identical(res$status, "ok")
  expect_identical(
    res$expr,
    quote({
      species <- as.character(factor("setosa", levels(a$Species)))
      head(subset(a, Species == species), 3)
    })
  )

  res <- blockr.core::evaluate_block(
    script_block, list(script = script, values = list(species = "virginica")),
    list(... = list("a")), list(a = datasets::iris)
  )
  expect_identical(res$expr, quote(head(subset(a, Species == "virginica"), 3)))
  expect_identical(nrow(res$result), 3L)
})

test_that("inputs read as data, by link name and as .argN", {
  res <- blockr.core::evaluate_block(
    script_block, list(script = "merge(data, instruments, by = \"name\")"),
    list(... = list("a", instruments = "b")),
    list(a = dplyr::band_members, b = dplyr::band_instruments)
  )
  expect_identical(res$expr, quote(merge(a, b, by = "name")))
  expect_identical(
    script_slots(list("a", "2" = "b")),
    c(data = "a", .arg1 = "a", .arg2 = "b")
  )
})

test_that("a script that does not parse is invalid", {
  res <- blockr.core::evaluate_block(
    script_block, list(script = "x <- "), list(... = list("a")),
    list(a = 1)
  )
  expect_identical(res$status, "invalid")
  expect_match(res$reason, "does not parse")
})

test_that("the request view gives controls, sentence and footer", {
  v <- blockr.core::run_block_request(
    script_block, "view", list(... = list(datasets::iris)),
    args = list(script = script, values = list(n = 5))
  )
  # Both controls are words of the sentence, so the grid is empty.
  expect_length(v$controls, 0L)
  expect_match(v$sentence, "blockr-script-sentence")
  expect_identical(v$status$text, "2 controls · 1 input")

  v <- blockr.core::run_block_request(
    script_block, "view", list(... = list(datasets::iris)),
    args = list(script = "flag <- TRUE\ndata")
  )
  expect_identical(v$controls[[1L]]$kind, "flag")
})

test_that("a select that stays code reads as a string", {
  script <- paste(
    ".params <- names(data)[1:4]",
    "params <- factor(.params[1:2], levels = .params)",
    "class(params)",
    sep = "\n"
  )
  res <- blockr.core::evaluate_block(
    script_block, list(script = script), list(... = list("a")),
    list(a = datasets::iris)
  )
  expect_identical(res$result, "character")
})
