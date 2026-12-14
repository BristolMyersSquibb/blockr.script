# The script block as a block class of js-state blockr.core.
#
# The parts of the Shiny version that were plain functions stay as they are:
# parsing (cb_parse()), the control specs (cb_specs()), compiling the script
# (cb_expr()), the sentence (sb_sentence_ui()) and what the editor shows
# (sb_completions(), sb_rest_label()). What the module server did with them
# moves to three places:
#
# * The block expression. `expr` never sees the data, so it returns the
#   script and its values as a `script_call`, and interpolate() compiles that
#   once it knows the inputs. A control whose declaration reads the data,
#   such as `factor("a", levels(data$x))`, has its value written in where the
#   state holds one, and otherwise stays in the code as its declaration, as
#   script_expr() does.
# * The request `view`, which works out from the inputs and the state what
#   the UI shows: the controls, the sentence, the editor's marks, completions
#   and footer.
# * The UI module, inst/js/script-block.js.

#' @include script-expr.R script-block.R script-inputs.R sentence.R args.R
NULL

#' The block expression of a script block, before interpolation
#'
#' @param script The script, a string or a vector of lines.
#' @param values The stored control values.
#' @return An object of class `script_call`, which [blockr.core::interpolate()]
#'   compiles into the expression.
#' @noRd
new_script_call <- function(script, values = list()) {
  if (is.list(script)) {
    script <- unlist(script, use.names = FALSE)
  }
  if (is.null(script)) {
    script <- ""
  }
  if (!is.list(values)) {
    values <- as.list(values)
  }
  structure(
    list(script = cb_script_text(as.character(script)), values = values),
    class = c("script_call", "blockr_expr")
  )
}

#' @exportS3Method blockr.core::interpolate
interpolate.script_call <- function(x, inputs) {
  slots <- script_slots(inputs[["..."]])
  parsed <- cb_parse(x$script)
  problem <- cb_problem(parsed)
  if (!is.null(problem)) {
    return(cb_stop_expr(problem))
  }
  # The declarations are read without the data. One that needs the data
  # fails here and stays code, unless the state holds its value.
  blank <- stats::setNames(
    rep(list(NULL), length(unique(c("data", names(slots))))),
    unique(c("data", names(slots)))
  )
  specs <- cb_given_specs(cb_specs(parsed, blank, x$values), x$values)
  parsed <- script_picks_as_strings(parsed, specs)
  expr <- cb_expr(parsed, specs, x$values, data_name = slots)
  if (is.null(expr)) {
    return(quote(NULL))
  }
  ids <- unique(unname(slots))
  do.call(
    bquote,
    list(expr, stats::setNames(lapply(ids, as.name), ids), splice = TRUE)
  )
}

#' A select that stays code reads as its pick
#'
#' A control whose declaration reads the data, such as
#' `p <- factor(.params[1:3], levels = .params)`, stays in the code until the
#' state holds its value. The script reads a select's pick as a string (a
#' character vector for a multi-select), never as a factor, as it does once
#' the value is written in. So such a declaration is wrapped in
#' `as.character()`.
#'
#' @param parsed From `cb_parse()`.
#' @param specs The specs `cb_expr()` gets.
#' @return `parsed`, with those declarations wrapped.
#' @noRd
script_picks_as_strings <- function(parsed, specs) {
  live <- vapply(Filter(cb_spec_ok, specs), `[[`, character(1L), "name")
  demoted <- cb_demoted(parsed)
  for (i in seq_along(parsed$stmts)) {
    st <- parsed$stmts[[i]]
    if (!st$input || demoted[[i]] || st$name %in% live) {
      next
    }
    rhs <- st$expr[[3L]]
    if (is.call(rhs) &&
          isTRUE(cb_call_name(rhs[[1L]]) %in% c("factor", "as.factor"))) {
      parsed$stmts[[i]]$expr[[3L]] <- call("as.character", rhs)
    }
  }
  parsed
}

#' @export
print.script_call <- function(x, ...) {
  cat("<script_call>", x$script, sep = "\n")
  invisible(x)
}

#' The names a script reads its inputs by
#'
#' The rule of the Shiny version (R/args.R): the first input is `data`, every
#' input also reads by its link's input name, and an input whose link has
#' none, or a number, as `.arg1`, `.arg2`, counting only those.
#'
#' @param dots What a variadic block's `...` binds: the upstream ids in link
#'   order, named by their links' inputs.
#' @return The upstream ids, named by what the script calls each.
#' @noRd
script_slots <- function(dots) {
  if (!length(dots)) {
    return(stats::setNames(character(), character()))
  }
  ids <- as.character(unlist(dots, use.names = FALSE))
  nms <- script_input_names(names(dots), length(ids))
  out <- stats::setNames(ids, nms)
  if (!"data" %in% nms) {
    out <- c(data = ids[[1L]], out)
  }
  out
}

script_input_names <- function(nms, n) {
  if (is.null(nms)) {
    nms <- character(n)
  }
  unnamed <- !nzchar(nms) | grepl("^[0-9]+$", nms)
  nms[unnamed] <- paste0(".arg", seq_len(sum(unnamed)))
  nms
}

#' The inputs of a request, by the names the script reads them by
#'
#' @param dots `list(...)` of a request: the results in link order, named by
#'   their links' inputs.
#' @return As `sb_inputs()` gives them: `data` first (`NULL` with no input),
#'   then each input under its own name, with the `alias` attribute.
#' @noRd
script_request_inputs <- function(dots) {
  if (!length(dots)) {
    return(list(data = NULL))
  }
  names(dots) <- script_input_names(names(dots), length(dots))
  sb_inputs(dots)
}

#' What the UI of a script block shows
#'
#' The request `view`. It reads every input and the whole state, so the
#' client asks again when either changes.
#'
#' @param ... The inputs, in link order.
#' @param script,values The state.
#' @return A list: `controls`, the controls of the grid, each with its kind,
#'   label, choices and current value; `sentence`, the sentence's HTML or
#'   `NULL`; `marks`, the editor's marks; `completions`; `status`, the
#'   editor footer's line, with `warn` set where it warns.
#' @noRd
script_view <- function(..., script = "", values = list()) {
  script <- cb_script_text(as.character(unlist(script)))
  if (!is.list(values)) {
    values <- as.list(values)
  }
  inputs <- script_request_inputs(list(...))
  parsed <- cb_parse(script)
  specs <- cb_specs(parsed, inputs = inputs, values = values)

  templates <- sb_sentence_templates(parsed$comments)
  face <- sb_face_templates(templates)
  slot_args <- sb_slot_arg_names(specs, face$templates)
  first <- sb_sentence_data(inputs[["data"]], script)
  sentence <- tryCatch(
    sb_sentence_ui(face$templates, specs, values, first, "sb-slot",
                   fallback = face$fallback),
    error = function(e) NULL
  )

  info <- sb_input_info(inputs)
  refs <- setdiff(names(inputs), "data")
  foreign <- sb_foreign_frames(script, unique(c("data", refs)),
                               sb_info_names(info))
  status <- sb_rest_label(specs, parsed, length(info), foreign, refs)

  list(
    controls = unname(lapply(
      Filter(function(s) cb_spec_ok(s) && !s$name %in% slot_args, specs),
      script_control
    )),
    sentence = if (!is.null(sentence)) as.character(sentence),
    marks = cb_editor_marks(specs),
    warnings = foreign,
    completions = sb_completions(info),
    status = list(
      text = as.character(status),
      warn = identical(attr(status, "kind"), "warn")
    )
  )
}

#' One control of the grid, as the UI module draws it
#' @noRd
script_control <- function(spec) {
  value <- cb_value(spec)
  multi <- identical(spec$kind, "select") && isTRUE(spec$multiple)
  list(
    name = spec$name,
    kind = spec$kind,
    label = cb_label(spec),
    multiple = multi,
    choices = if (identical(spec$kind, "select")) {
      as.list(as.character(spec$choices))
    },
    # What the control shows with no stored value: the script's own value.
    # The stored value comes from the state, in the browser.
    default = if (multi) {
      as.list(as.character(value))
    } else if (inherits(value, "Date")) {
      format(value)
    } else if (identical(spec$kind, "select")) {
      as.character(value)
    } else {
      value
    },
    min = spec$min,
    max = spec$max,
    step = spec$step,
    placeholder = spec$placeholder
  )
}

#' The family that shows a script's result
#'
#' A script returns anything. A data frame shows as a table, a plot as a
#' plot, and anything else as text, through core's families.
#' @noRd
script_output <- blockr.core::new_output_family(
  function(result, ...) {
    if (is.data.frame(result)) {
      return(blockr.core::table_output(result, ...))
    }
    if (inherits(result, c("ggplot", "captured_plot"))) {
      return(blockr.core::plot_output(result, ...))
    }
    blockr.core::text_output(result, ...)
  },
  "script_output",
  families = TRUE
)

#' @rdname new_script_block
#' @format NULL
#' @export
script_block <- blockr.core::new_block_class(
  "script_block",
  inputs = "...",
  expr = function(script = "n <- 6\n\nutils::head(data, n)", values = list()) {
    x <- new_script_call(script, values)
    # A script that does not parse, or has no result, cannot run: the block
    # reads invalid, with the reason.
    problem <- cb_problem(cb_parse(x$script))
    if (!is.null(problem)) {
      blockr.core::blockr_invalid(problem)
    }
    x
  },
  ui = blockr.core::js_module("js/script-block.js"),
  requests = list(
    view = script_view,
    # The scripts "Start from" offers, as list(label, hint, script).
    starters = function() sb_starters()
  ),
  output = script_output
)

#' Script block
#'
#' A block whose state is an ordinary R script. The script reads its inputs by
#' name and returns whatever its last statement evaluates to. A top-level
#' assignment of a plain value becomes a control on the block. See the
#' package README for the rules.
#'
#' @param script R code, a single string with embedded newlines or a
#'   character vector of lines.
#' @param values Named list of current control values.
#'
#' @block Script
#' @blockDescr Run an R script on any number of inputs, or on none
#' @blockCategory transform
#' @blockIcon braces
#' @blockKeywords script, code, r, custom
#' @export
new_script_block <- blockr.core::block_constructor(script_block)

#' @importFrom blockr.core block_eval
#' @export
block_eval.script_block <- function(x, expr, env, ...) {
  res <- eval_with_plot_capture(expr, env)
  if (inherits(res, "recordedplot")) {
    # Core draws a base plot from a recording and a function that draws it
    # again, at another size.
    rec <- res
    res <- utils::getFromNamespace("new_captured_plot", "blockr.core")(
      rec, function() grDevices::replayPlot(rec)
    )
  }
  res
}
