##===========================================================================
##
## Copyright (c) 2024-2026 Marco Colombo
##
## This program is free software: you can redistribute it and/or modify
## it under the terms of the GNU General Public License as published by
## the Free Software Foundation, either version 3 of the License, or
## (at your option) any later version.
##
## This program is distributed in the hope that it will be useful,
## but WITHOUT ANY WARRANTY; without even the implied warranty of
## MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
## GNU General Public License for more details.
##
## You should have received a copy of the GNU General Public License
## along with this program.  If not, see <http://www.gnu.org/licenses/>.
##
##===========================================================================

#' Get the names of the exported functions of a package
#'
#' This function extracts the exports from the namespace of the given package
#' via [getNamespaceExports] and discards non-fuzzable objects (non-functions
#' and functions with no arguments). The set of names returned can be further
#' restricted via the `ignore_names` and `ignore_deprecated` arguments.
#'
#' @param package Name of the package where functions are searched.
#' @param ignore_names Names of functions to ignore: these are removed from
#'        the names returned. This can be helpful, for example, to discard
#'        function aliases.
#' @param ignore_deprecated Whether deprecated functions should be ignored
#'        (`TRUE` by default).
#'
#' @return
#' A character vector of the names of the fuzzable functions exported from
#' the given package, with the `"package"` attribute set. This can be used
#' directly as the `funs` argument of [fuzz] without the need to specify the
#' `package` argument.
#'
#' @examples
#' ## get the fuzzable functions in the public interface of this package
#' funs <- get_exported_functions("CBTF")
#'
#' @seealso [fuzz]
#'
#' @export
get_exported_functions <- function(package, ignore_names = "",
                                   ignore_deprecated = TRUE) {
  validate_class(package, "character",
                 scalar = TRUE, remove_empty = TRUE)
  validate_class(ignore_names, "character")
  validate_class(ignore_deprecated, "logical", scalar = TRUE)
  funs <- tryCatch(sort(getNamespaceExports(package)),
                   error = function(e) e)
  inherits(funs, "condition") && fuzz_error(conditionMessage(funs))

  ## keep only fuzzable functions
  keep.idx <- vapply(funs, function(x) {
    is.function(check_fuzzable(x, package, ignore_deprecated))
  }, logical(1))
  sum(keep.idx) || fuzz_error("Package {.pkg {package}} contains no fuzzable functions")
  funs <- setdiff(funs[keep.idx], ignore_names)
  attr(funs, "package") <- package
  funs
}

#' Fuzz-test the specified functions
#'
#' The fuzzer calls each function in `funs` with the argument list provided in
#' `args` (each of its elements in turn modified by each object in `what`) and
#' records any errors or warnings that are thrown. If no error occurs within
#' the first `timeout` seconds, the execution of the function being fuzzed is
#' interrupted and the next one is started.
#'
#' @details
#' ## Multiple arguments
#'
#' A list of arguments to be passed to the functions being fuzzed can be
#' provided via the `args` argument. If this is left at its default of `NULL`,
#' only the first argument of each function is fuzzed.
#'
#' Internally, `args` is expanded into multiple lists, each differing by one
#' element: each element in the `args` list is modified in
#' turn by each object in `what` and the resulting list of arguments is then
#' passed to each function via `do.call()`. Thus, for example, if `args` has
#' length 3 and `what` has length 2, in general a total of 6 input lists will
#' be generated and tested. However, if the same argument list is generated
#' more than once, the duplicates are silently dropped, so the total number of
#' tests may be smaller than that.
#'
#' If arguments are named, they will be passed with their names to the fuzzed
#' functions. This allows to fuzz arguments out of order or arguments that are
#' passed via `...`. If a function doesn't have a formal argument of that name
#' and doesn't accept `...`, then the standard R behaviour is to return an
#' "unused argument" error. This is whitelisted by default in `fuzz()`, and the
#' corresponding result status is set to "OK".
#'
#' If more arguments are given than the number of formal arguments accepted by
#' a function, that function will produce a "SKIP" result.
#'
#' ## Fixed arguments
#'
#' It is possible to define arguments that should remain unchanged during
#' fuzzing by prefixing their names with `..`. These arguments will use the
#' values assigned in `args` without modification. For example, to ensure that
#' the argument `na.rm` is always set to `TRUE`, it should be specified as
#' `..na.rm = TRUE` in `args`.
#'
#' If all elements in `args` are fixed, `what` is ignored and all functions in
#' `funs` will be called with the provided `args` list. A similar behaviour can
#' be obtained by specifying no fixed arguments in `args` while setting
#' `what = NULL`.
#'
#' ## Parallel execution
#'
#' The implementation uses `mirai` as a backend to execute tasks asynchronously
#' in parallel worker processes. There are two main approaches to control
#' parallel execution:
#'
#' 1. Setting the `daemons` argument to an integer value (2 by default): this
#'    will start as many daemons as specified (and shut them down automatically
#'    at the end of the fuzz run). Note that there is no benefit in starting
#'    more daemons than the number of available cores.
#'
#' 2. Manually setting up the daemons before the start of the function: this
#'    can be accomplished via [mirai::daemons], which allows to specify remote
#'    daemons as well as local ones. This also avoids the cost of starting and
#'    closing daemons if `fuzz()` were to be called multiple times. It remains
#'    responsibility of the user to close the daemons when no longer in use.
#'    When active daemons are found, the `daemons` argument will be ignored.
#'    Refer to the original `mirai` documentation for a complete description of
#'    its arguments and behaviour.
#'
#' Note that by default, the daemons load the package being fuzzed as installed
#' when they start. This means that after any corrections are made to the
#' package, this must be reinstalled before the fuzzer can notice the changes.
#' However, this may not be the expected behaviour when the package is being
#' built with `devtools`. In this setting, it is recommended to start the
#' daemons manually, then run `mirai::everywhere(devtools::load_all())` after
#' any changes that need to be tested.
#'
#' ## Whitelisting
#'
#' In order to reduce the number of false positive results produced, this
#' function applies the following set of rules to establish if an error or
#' warning should be suppressed (whitelisting). By default, a result is
#' whitelisted if:
#'
#' * the message contains the text _"unused argument"_ (an unknown argument
#'   was passed to a function that does not accept `...`), _"unable to find
#'   an inherited method for function"_ (no matching S4 method signature was
#'   found) or _"is missing, with no default"_ (a required argument was left
#'   without a value).
#' * the message matches any of the regular expressions in `ignore_patterns`.
#'   In case of multiple warnings being captured, the result is whitelisted
#'   only if *all* warnings match any of the patterns.
#' * a warning is thrown and `ignore_warnings = TRUE` is set.
#'
#' If `options(CBTF.whitelist.by.call = TRUE)` is set, a result is also
#' whitelisted if:
#' * the error is raised directly in the body of the fuzzed function (e.g.
#'   from `stop()` or `cli::cli_abort()`); errors from nested calls are not
#'   whitelisted (unless the fuzzed function's call is passed along). This rule
#'   is not active by default because, depending on how the error is raised,
#'   it may not reliably distinguish input validation from a genuine defect.
#'
#' If `options(CBTF.whitelist.by.name = TRUE)` is set, a result is also
#' whitelisted if:
#' * the name of the fuzzed function appears in the message. This rule is not
#'   active by default as it may cause false negatives for short or generic
#'   function names.
#'
#' Whitelisted results are labelled "OK", but the original message is retained
#' in the `$msg` field (see the *Value* section), so it can still be inspected.
#'
#' Patterns can also be supplied through a `.cbtf` file in the current working
#' directory. Each non-empty line is treated as a regular expression and
#' appended to `ignore_patterns`; lines starting with `#` are ignored. This is
#' useful for sharing whitelist patterns across a project, or for applying
#' known false positives without passing them to every `fuzz()` call.
#'
#' *Note:* Whitelisting can also be applied post-hoc on the results of a fuzz
#' run using the [whitelist] function.
#'
#' ## Timeouts
#'
#' Long-running functions can slow down the progress of `fuzz()`, so by
#' default if a function does not produce an error within 2 seconds, it
#' will be stopped.
#'
#' A timed out function returns a `"SKIP"` result, with the corresponding
#' `$msg` field recording that a timeout was applied. All skipped tests
#' (either timed out or not executed for other reasons) can be shown using
#' `print(res, show = "skip")`.
#'
#' However, the default timeout may be too short (or perhaps too long) in
#' some applications. If desired, the maximum running time of a job (in
#' seconds) can be controlled via the `timeout` argument of `fuzz()`.
#'
#' ## Sandboxing
#'
#' Running the fuzzer can have the same side effects as the functions being
#' called (writing files, opening plot devices, making network calls, and so
#' on). To prevent those side effects from polluting the current working
#' directory, tests are run within a temporary directory.
#'
#' @param funs A character vector of function names to test. If the vector has
#'        a `"package"` attribute and no `package` argument is given, functions
#'        are loaded from the namespace specified in that attribute.
#' @param what A list of objects; each is used, in turn, to modify the list of
#'        arguments in `args` before calling each of the functions in `funs`.
#'        If no inputs are provided, a default set of inputs generated by
#'        [test_inputs] will be used. If set to `NULL`, then `args` must be
#'        specified, and all functions will be called with that exact list of
#'        arguments with no fuzzing occurring.
#' @param args A list of arguments to pass to the functions being fuzzed. Each
#'        element in the list is in turn replaced by each object in `what`,
#'        then each modified argument list is used to fuzz the functions in
#'        `funs`. If arguments are named, they will be passed with their names
#'        to the fuzzed functions. Any argument name may be prefixed by `..`
#'        to fix its value to the one provided by the user. If `args = NULL`
#'        (default), only the first argument of each function is fuzzed.
#' @param package Name of the package where functions are searched. If `NULL`
#'        (default), the function first checks the `"package"` attribute of
#'        `funs`, and if that is not set, names are searched in the global
#'        namespace.
#' @param listify_what Whether each input in `what` should also be tested
#'        in its listified version (`FALSE` by default). When set to `TRUE`,
#'        if `what` is `list(x = x)`, the function will operate as if it
#'        were `list(x = x, "list(x)" = list(x))`, for any input object `x`.
#' @param ignore_patterns One or more regular expressions to match against
#'        error and warning messages. The strings "unused argument",
#'        "unable to find an inherited method for function" and
#'        "is missing, with no default" are always ignored.
#' @param ignore_warnings Whether warnings should be ignored (`FALSE` by
#'        default).
#' @param daemons Number of daemons to use (2 by default). As many `mirai`
#'        daemons as specified will be started when entering the function and
#'        closed at the end, unless active daemons are already available, in
#'        which case the argument is ignored and the active daemons are used.
#' @param timeout Number of seconds (2 by default) after which the function
#'        being fuzzed is interrupted with result status set to "SKIP".
#'
#' @return
#' An object of class `cbtf` that stores the results obtained for each of the
#' functions tested. This contains the following fields:
#' \item{runs}{a data frame containing the following columns:\cr
#'       - `idx`: The index of the input tested.\cr
#'       - `res`: The result of the fuzz test, see below for the possible
#'         values.\cr
#'       - `msg`: The error or warning message returned by the function, if
#'         any.\cr
#'       - `fun`: The name of the function tested.\cr
#'       - `what`: The character representation of the input tested.\cr
#' }
#' \item{funs}{a vector of names of the functions tested.}
#' \item{args}{a named list of arguments, with names generated by deparsing
#'       the `args` argument if not already provided.}
#' \item{package}{a character string specifying the package name where
#'       function names were searched, or `NA` if none was provided.}
#' \item{ignore_patterns}{The value of the `ignore_patterns` argument,
#'       including the patterns found in the `.cbtf` file, if present.}
#' \item{ignore_warnings}{The value of the `ignore_warnings` argument.}
#'
#' The `res` column in the `$runs` data frame can contain the following values:
#' * **OK**: either no error or warning was produced (in which case, the `msg`
#'   entry is left blank), or it was whitelisted (in which case, the message
#'   received is stored in `msg`).
#' * **SKIP**: no test was run to completion, either because the given name
#'   cannot be found, or it doesn't correspond to a function, or the function
#'   accepts no arguments, or more arguments were provided than the function
#'   accepts, or the function execution timed out, or the test could not be
#'   completed because the worker process died or was otherwise interrupted;
#'   the exact reason is given in `msg`.
#' * **WARN**: a warning was thrown for which no whitelisting occurred and
#'   `ignore_warnings = FALSE`; its message is stored in `msg`.
#' * **FAIL**: an error was thrown for which no whitelisting occurred; its message
#'   is stored in `msg`.
#'
#' @examples
#' ## set up persistent background processes
#' mirai::daemons(2L)
#'
#' ## this should produce no errors
#' res <- fuzz(funs = c("list", "matrix", "mean"),
#'             what = test_inputs(c("numeric", "raw")))
#' summary(res)
#'
#' ## display all results even for successful tests
#' print(res, show = "all")
#'
#' ## this will catch an error (false positive)
#' fuzz(funs = "matrix", what = test_inputs("scalar"))
#'
#' ## apply a whitelist pattern to remove the false positive
#' fuzz(funs = "matrix", what = test_inputs("scalar"),
#'      ignore_patterns = "'data' must be of a vector type")
#'
#' ## specify multiple arguments to fuzz
#' fuzz("matrix", what = list(NA, NULL),
#'      args = list(data = 1:4, nrow = 2, dimnames = NULL))
#'
#' ## keep the `data` argument fixed
#' fuzz("matrix", what = list(NA, NULL),
#'      args = list(..data = 1:4, nrow = 2, dimnames = NULL))
#'
#' ## close the background processes
#' mirai::daemons(0L)
#'
#' @seealso [get_exported_functions], [test_inputs], [whitelist],
#' [summary.cbtf], [print.cbtf]
#'
#' @export
fuzz <- function(funs, what = test_inputs(), args = NULL,
                 package = NULL, listify_what = FALSE,
                 ignore_patterns = "", ignore_warnings = FALSE,
                 daemons = 2L, timeout = 2) {

  ## defuse the user inputs
  what.quo <- rlang::enquo(what)
  args.quo <- rlang::enquo(args)

  ## input validation
  validate_class(funs, "character", remove_empty = TRUE)
  validate_class(what, "list", null.ok = TRUE)
  validate_class(args, "list", null.ok = TRUE)
  is.null(what) && is.null(args) &&
    fuzz_error("{.arg what} and {.arg args} cannot be both NULL")
  if (is.null(package)) {
    package <- attr(funs, "package")
  } else {
    validate_class(package, "character", scalar = TRUE, remove_empty = TRUE)
  }
  validate_class(listify_what, "logical", scalar = TRUE)
  validate_class(ignore_patterns, "character")
  validate_regexp(ignore_patterns)
  validate_class(ignore_warnings, "logical", scalar = TRUE)
  validate_class(daemons, c("integer", "numeric"), scalar = TRUE, min = 1)
  validate_class(timeout, c("numeric", "integer"), scalar = TRUE, min = 0.5)

  ## remove empty strings
  funs <- funs[nchar(funs) > 0]

  ## cap the timeout so that converting to milliseconds won't overflow
  timeout <- min(timeout, 10000)

  ## start as many daemons as specified by the `daemons` argument, unless
  ## there are still live daemons
  if (!mirai::daemons_set() || (mirai::info()[["connections"]] %||% 0) == 0) {
    on.exit(mirai::daemons(0L), add = TRUE)
    mirai::daemons(n = daemons)
  }

  ## preserve the original argument names, as names(args) will be overwritten
  ## by get_element_names() with deparsed display labels
  keys <- names(args)

  ## assign display labels to `what` and `args` from the quoted expressions
  if (!is.null(what))
    names(what) <- get_element_names(what.quo, use_names = TRUE)
  if (!is.null(args)) {
    names(args) <- get_element_names(args.quo, use_names = FALSE)
  }

  ## expand the set of inputs with their listified version
  if (listify_what)
    what <- append_listified(what)

  ## expand the set of inputs according to the arguments provided
  what <- modify_args(what, args, keys)

  ## append whitelist patterns from a .cbtf file, if present
  ignore_patterns <- unique(c(ignore_patterns, read_cbtf_file()))
  if (length(ignore_patterns) > 1)
    ignore_patterns <- setdiff(ignore_patterns, "")

  ## join all regular expression patterns
  joined_patterns <- paste0(c(ignore_patterns,
                              "unused argument",
                              "unable to find an inherited method for function",
                              "is missing, with no default"),
                            collapse = "|")
  joined_patterns <- gsub("^\\|", "", joined_patterns) # remove extra |

  ## start fuzzing
  cli::cli_alert_info(c("Fuzzing {length(funs)} function{?s} ",
                        "with {length(what)} input{?s} ",
                        "(using {mirai::info()[['connections']]} daemon{?s})"))
  if (is.null(package))
    cli::cli_alert_info(c("Functions will be searched in the global namespace ",
                          "as {.arg package} was not specified"))

  ## ensure that we always show some progress
  if (is.null(getOption("cli.progress_show_after"))) {
    opt <- options(cli.progress_show_after = 0.1)
    on.exit(options(opt), add = TRUE)
  }

  ## create the queue
  queue <- setup_queue(funs, what, timeout = timeout,
                       package, joined_patterns, ignore_warnings)

  ## fuzz the functions asynchronously
  runs <- queue$process()

  ## report function names that could not be found
  not.found <- grep("Object not found in the .* namespace",
                    runs$msg[runs$idx == 1])
  if (length(not.found) > 0) {
    cli::cli_alert_warning("Function name{?s} not found: {.code {funs[not.found]}}")
  }

  ## returned object
  structure(list(runs = runs,
                 funs = funs,
                 package = package %||% NA,
                 ignore_patterns = ignore_patterns,
                 ignore_warnings = ignore_warnings),
            class = "cbtf")
}

#' Apply additional whitelist patterns to the results of a fuzz run
#'
#' This allows for post-hoc whitelisting of results according to the patterns
#' specified.
#'
#' @param object An object of class `cbtf`.
#' @param patterns One or more strings containing regular expressions to
#'        match the errors to whitelist.
#'
#' @return
#' An object of class `cbtf` with the additional whitelist patterns applied.
#'
#' @examples
#'
#' ## this reports a false positive result
#' (res <- fuzz(funs = "matrix", what = test_inputs("scalar")))
#'
#' ## with whitelisting, we can remove that
#' whitelist(res, "must be of a vector type")
#'
#' @seealso [fuzz]
#'
#' @export
whitelist <- function(object, patterns) {
  validate_class(object, "cbtf")
  validate_class(patterns, "character", remove_empty = TRUE)
  validate_regexp(patterns)

  ## join all regular expression patterns
  joined_patterns <- paste0(patterns, collapse = "|")
  joined_patterns <- gsub("^\\|", "", joined_patterns) # remove extra |

  ## apply the new whitelist patterns to errors and warnings
  object$runs$res[grepl(joined_patterns, object$runs$msg) &
                  object$runs$res != "SKIP"] <- "OK"
  object$ignore_patterns <- setdiff(c(object$ignore_patterns, patterns), "")
  object
}
