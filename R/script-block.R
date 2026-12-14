# Helpers of the script block that the Shiny version and the block class
# share. The block class is in R/js-script-block.R.

#' The row above the editor: input chips, "+ Control" and "Start from"
#'
#' A chip opens a searchable list of what its input holds (columns, a dm's
#' tables, a list's elements); a pick inserts it at the cursor. The chip of
#' the first input is called `data` and also shows that input's own name.
#' "+ Control" inserts a ready line that becomes a control, and says the rule
#' in one line. Built only once the tray has been opened.
#'
#' @param info The inputs, from `sb_input_info()`.
#' @param editor_id The namespaced id of the editor.
#' @param control Name of the script's first control, for the title sentence
#'   "+ Control" offers.
#' @param dims The size each chip shows, one string per input. Defaults to
#'   the `dims` in `info`.
#' @param dims_id A function of the chip's position giving the id of a text
#'   output. With it the size is that output, so it can change without the
#'   chips being built again.
#' @param starters_key The key the browser holds the scripts of "Start from"
#'   under, from `sb_starters_key()`.
#' @noRd
sb_inputs_ui <- function(info, editor_id, control = NULL, dims = NULL,
                         dims_id = NULL, starters_key = NULL) {
  chips <- if (length(info)) {
    lapply(seq_along(info), function(i) {
      x <- info[[i]]
      size <- if (i <= length(dims)) dims[[i]] else x$dims
      shiny::tags$button(
        type = "button",
        class = "blockr-script-chip",
        `data-editor` = editor_id,
        `data-insert` = sb_symbol(x$name),
        `data-what` = x$what,
        # A chip with something to search opens a list. One without inserts
        # its name.
        `aria-haspopup` = if (nzchar(x$what)) "menu",
        title = if (nzchar(x$what)) paste("Search", x$what) else "Insert the input",
        shiny::span(class = "blockr-script-chip__name", x$name),
        if (!is.null(x$alias)) {
          shiny::span(
            class = "blockr-script-chip__alias",
            title = sprintf(
              paste(
                "The first input reads as data. It also reads as %s, which",
                "stays this input when the links change."
              ),
              x$alias
            ),
            paste("=", x$alias)
          )
        },
        shiny::span(
          id = if (!is.null(dims_id)) dims_id(i),
          class = paste(
            c("blockr-script-chip__dims",
              if (!is.null(dims_id)) "shiny-text-output"),
            collapse = " "
          ),
          size
        )
      )
    })
  } else {
    shiny::span(
      class = "blockr-script-inputs__empty",
      "none \u00b7 the script is the source"
    )
  }
  shiny::div(
    class = "blockr-script-inputs",
    chips,
    shiny::span(
      class = "blockr-script-tools",
      shiny::tags$button(
        type = "button",
        class = "blockr-script-tool blockr-script-add",
        `aria-haspopup` = "menu",
        `data-editor` = editor_id,
        `data-templates` = as.character(
          jsonlite::toJSON(sb_control_templates(info, control), auto_unbox = TRUE)
        ),
        `data-note` = paste(
          "A line at the top level that assigns a plain value becomes a",
          "control; its glyph says which. A name starting with a dot stays",
          "code."
        ),
        "+ Control"
      ),
      shiny::tags$button(
        type = "button",
        class = "blockr-script-tool blockr-script-start",
        `aria-haspopup` = "menu",
        `data-editor` = editor_id,
        `data-starters-key` = starters_key,
        `data-note` = "Replaces the script. Undo brings it back.",
        "Start from"
      ),
    )
  )
}

#' What each chip's search lists, by the name the chip inserts
#'
#' @param info The inputs, from `sb_input_info()`.
#' @return A named list of the inputs' `cols`. The names are the chips'
#'   `data-insert`.
#' @noRd
sb_tools_cols <- function(info) {
  out <- lapply(info, `[[`, "cols")
  names(out) <- vapply(info, function(x) sb_symbol(x$name), character(1L))
  out
}

#' The key of a list of starters in this session, sending the list if new
#'
#' Blocks of one kind offer the same scripts, and a board can hold many of
#' them. The first block of a session whose tray opens sends the scripts, and
#' every later one with the same list only names the key.
#'
#' @param session The block's session. The lists sent so far are kept in its
#'   `userData`, which all blocks of a session share.
#' @param starters What "Start from" offers, `NULL` for the built-in scripts.
#' @return The key, a string.
#' @noRd
sb_starters_key <- function(session, starters = NULL) {
  if (is.null(starters)) {
    starters <- sb_starters()
  }
  sent <- session$userData$blockr_script_starters
  for (i in seq_along(sent)) {
    if (identical(sent[[i]], starters)) {
      return(paste0("s", i))
    }
  }
  key <- paste0("s", length(sent) + 1L)
  session$userData$blockr_script_starters <- c(sent, list(starters))
  session$sendCustomMessage(
    "blockr-script-tools",
    list(key = key, starters = starters)
  )
  key
}

# The id, without namespace, of the text output that holds a chip's size.
sb_chip_dims_id <- function(i) {
  paste0("chip_dims_", i)
}

# Define that output. It lives in the gear tray, which is opened from JS, so
# it must not be suspended while hidden (see the footer in code-editor.R).
sb_chip_dims_output <- function(output, i, r_dims) {
  id <- sb_chip_dims_id(i)
  output[[id]] <- shiny::renderText({
    dims <- r_dims()
    if (i <= length(dims)) dims[[i]] else ""
  })
  shiny::outputOptions(output, id, suspendWhenHidden = FALSE)
}

#' Split what the chips show into what rarely changes and what often does
#'
#' @param info From `sb_input_info()`.
#' @param prev The `shape` of the last call, or `NULL`.
#' @return `shape`, the info without the sizes, and `dims`, the sizes. An
#'   input that cannot be read right now keeps the shape it had, so hiding a
#'   panel does not empty the chip's list and the completions.
#' @noRd
sb_split_info <- function(info, prev = NULL) {
  dims <- vapply(info, `[[`, character(1L), "dims")
  before <- vapply(prev, `[[`, character(1L), "name")
  shape <- lapply(info, function(x) {
    old <- match(x$name, before)
    if (identical(x$dims, "waiting") && !is.na(old)) {
      return(prev[[old]])
    }
    x$dims <- NULL
    x
  })
  list(shape = shape, dims = dims)
}

# Every name the chips list: columns, a dm's tables, a list's elements.
sb_info_names <- function(info) {
  unique(unlist(lapply(info, function(x) {
    vapply(x$cols, `[[`, character(1L), "name")
  })))
}

# The name of the script's first control, or NULL.
sb_first_control <- function(specs) {
  ok <- Filter(cb_spec_ok, specs)
  if (length(ok)) ok[[1L]]$name
}

#' A reactive that changes only when its value does
#'
#' A `reactive()` invalidates its readers whenever it is recomputed, also
#' when the result is the same. This holds the value in a `reactiveVal` that
#' is only written when the value differs.
#'
#' @param r A reactive.
#' @param priority The priority of the observer that copies `r`.
#' @return A `reactiveVal`, `NULL` until `r` has a value.
#' @noRd
sb_distinct <- function(r, priority = 0L) {
  val <- shiny::reactiveVal(NULL)
  shiny::observe({
    x <- r()
    if (!identical(x, shiny::isolate(val()))) {
      val(x)
    }
  }, priority = priority)
  val
}

#' Take one control's reported value into the values list
#'
#' @param vals The stored values.
#' @param spec The control's spec.
#' @param raw What the control's input holds.
#' @return `vals`, changed only when the report is a change. Every change of
#'   the values is a change of the block's state, and core evaluates the
#'   block again for each.
#' @noRd
sb_collect_value <- function(vals, spec, raw) {
  coerced <- cb_coerce(raw, spec)
  if (is.null(coerced)) {
    return(vals)
  }
  stored <- cb_coerce(vals[[spec$name]], spec)
  if (is.null(stored)) {
    if (!identical(coerced, spec$default)) {
      vals[[spec$name]] <- coerced
    } else if (!is.null(vals[[spec$name]])) {
      # The control reports the script's own value while a value is stored
      # that can no longer be used: a pick whose level left the data, or a
      # leftover from before the line changed kind. It goes.
      vals[[spec$name]] <- NULL
    }
    # Otherwise the control reports the script's own value and nothing is
    # stored. Writing it would add nothing.
    return(vals)
  }
  # Compared after coercion: JSON may have turned a stored 7 into 7L.
  if (!identical(coerced, stored)) {
    vals[[spec$name]] <- coerced
  }
  vals
}

#' Lines "+ Control" can insert
#'
#' The column-based dropdown reads the first text or factor column of the
#' first input, so it works as inserted. The title sentence names the first
#' control the script has.
#'
#' @noRd
sb_control_templates <- function(info, control = NULL) {
  col <- NULL
  inp <- NULL
  for (x in info) {
    hit <- Filter(
      function(cl) cl$type %in% c("chr", "fct") && is.null(cl$insert),
      x$cols
    )
    if (length(hit)) {
      col <- hit[[1L]]$name
      inp <- if (is.null(hit[[1L]]$of)) sb_symbol(x$name) else hit[[1L]]$of
      break
    }
  }
  out <- list()
  if (!is.null(col)) {
    ref <- if (identical(make.names(col), col)) {
      paste0(inp, "$", col)
    } else {
      paste0(inp, "[[\"", col, "\"]]")
    }
    out[[length(out) + 1L]] <- list(
      label = "Dropdown from a column",
      hint = col,
      line = sprintf(
        "pick <- factor(%s[1], levels = sort(unique(%s)))", ref, ref
      )
    )
  }
  c(out, list(
    list(label = "Dropdown", hint = "fixed choices",
         line = "choice <- factor(\"a\", levels = c(\"a\", \"b\", \"c\"))"),
    list(label = "Multi-select", hint = "several at once",
         line = "choices <- factor(c(\"a\", \"b\"), levels = c(\"a\", \"b\", \"c\"))"),
    list(label = "Number", hint = "with a range",
         line = "n <- 10  #| number(min = 1, max = 100)"),
    list(label = "Checkbox", hint = "TRUE or FALSE",
         line = "flag <- TRUE"),
    list(label = "Text", hint = "free text",
         line = "label <- \"text\""),
    list(label = "Date", hint = "a date picker",
         line = "from <- as.Date(\"2024-01-01\")"),
    sb_title_template(control)
  ))
}

# The sentence lines: a title whose word is one of the script's controls, a
# subtitle with a data token, and a plain caption. Delete what you don't need.
sb_title_template <- function(control = NULL) {
  name <- if (is.null(control)) "name" else control
  line <- paste(
    sprintf("#| title: Results for {@%s}", name),
    "#| subtitle: {n} rows",
    "#| caption: Source: your note here",
    sep = "\n"
  )
  list(
    label = "Title sentence",
    hint = "title, subtitle, caption",
    line = line
  )
}

# A link name need not be a syntactic R name; the script then reads it in
# backticks.
sb_symbol <- function(x) {
  if (identical(make.names(x), x)) {
    x
  } else {
    paste0("`", x, "`")
  }
}


#' The quiet line in the editor footer
#'
#' How many controls and inputs the script has, or the one thing about the
#' script that needs saying: it does not parse, a line that looks like a
#' control is not one, a name is no input.
#'
#' @param specs The control specs, `NULL` while the inputs have not been read.
#' @param parsed The result of `cb_parse()`.
#' @param n_inputs Number of connected inputs.
#' @param foreign From `sb_foreign_frames()`.
#' @param inputs The names the script reads its inputs by.
#' @noRd
sb_rest_label <- function(specs, parsed, n_inputs = 1L, foreign = list(),
                          inputs = character()) {
  problem <- cb_problem(parsed, brief = TRUE)
  if (!is.null(problem)) {
    return(sb_warn(problem))
  }
  if (is.null(specs)) {
    return("waiting for an input")
  }
  bad <- Filter(function(s) !is.null(s$error), specs)
  if (length(bad)) {
    return(sb_warn(paste0(bad[[1L]]$name, ": ", bad[[1L]]$error)))
  }
  if (length(parsed$dots)) {
    return(sb_warn(sprintf(
      paste(
        "line %d calls .(), which blockr evaluates before the script runs;",
        "write list() or another name"
      ),
      parsed$dots[[1L]]
    )))
  }
  if (length(foreign)) {
    return(sb_warn(foreign[[1L]]$title))
  }
  live <- vapply(Filter(cb_spec_ok, specs), `[[`, character(1L), "name")
  clash <- intersect(live, inputs)
  if (length(clash)) {
    return(sb_warn(sprintf(
      "%s is an input and a control; the script reads the control",
      clash[[1L]]
    )))
  }
  demoted <- cb_demoted(parsed)
  reason <- attr(demoted, "reason")
  name <- attr(demoted, "name")
  hit <- which(reason == "assigned")
  if (length(hit)) {
    return(sb_warn(sprintf(
      "%s assigned in the body, so %s stays code",
      paste(unique(name[hit]), collapse = ", "),
      if (length(unique(name[hit])) == 1L) "it" else "they"
    )))
  }
  hit <- which(reason == "redeclared")
  if (length(hit)) {
    return(sb_warn(sprintf(
      "%s declared twice, so only the last one is a control",
      paste(unique(name[hit]), collapse = ", ")
    )))
  }
  plural <- function(n, word) {
    sprintf("%d %s%s", n, word, if (n == 1L) "" else "s")
  }
  n <- length(specs)
  ctrl <- if (n) {
    plural(n, "control")
  } else {
    "no controls \u00b7 assign a plain value to get one"
  }
  paste(ctrl, plural(n_inputs, "input"), sep = " \u00b7 ")
}


#' One string to work in, one line per element to diff
#'
#' `cb_script_text()` joins lines into the working form, `cb_script_lines()`
#' cuts it back into lines. They round-trip exactly, trailing newline
#' included, which is why the split is not a bare `strsplit()`.
#'
#' @noRd
cb_script_text <- function(x) {
  if (length(x) == 1L) {
    return(x)
  }
  paste(x, collapse = "\n")
}

#' @noRd
cb_script_lines <- function(x) {
  x <- cb_script_text(x)
  if (!nzchar(x)) {
    return(x)
  }
  out <- strsplit(x, "\n", fixed = TRUE)[[1L]]
  if (endsWith(x, "\n")) {
    return(c(out, ""))
  }
  out
}

#' Why a script cannot be used, or `NULL` when it can
#'
#' A script has to parse and has to have a statement that returns the
#' result. Controls alone return nothing. Both are read off the parsed
#' script; nothing is evaluated.
#'
#' The same check guards Run, words the constructor's warning and gives the
#' block its error when such a script is its state.
#'
#' @param parsed The result of `cb_parse()`.
#' @param brief One short line for the editor footer.
#' @noRd
cb_problem <- function(parsed, brief = FALSE) {
  if (!parsed$ok) {
    where <- parse_error_brief(parsed$error)
    return(
      if (brief) paste0("does not parse: ", where)
      else paste0("The script does not parse. ", where)
    )
  }
  if (!length(parsed$stmts)) {
    return(if (brief) "the script is empty" else "The script is empty.")
  }
  if (all(vapply(parsed$stmts, `[[`, logical(1L), "input"))) {
    return(
      if (brief) "no result: add a last line that returns one"
      else paste(
        "The script has no result. It holds only controls and needs a last",
        "statement that returns something."
      )
    )
  }
  NULL
}

#' The expression of a script that cannot be used: it stops with the reason
#' @noRd
cb_stop_expr <- function(problem) {
  call("stop", problem, call. = FALSE)
}

#' A status line that warns: drawn amber in the editor's status bar.
#' @noRd
sb_warn <- function(x) {
  structure(x, kind = "warn")
}
