##===========================================================================
##
## Copyright (c) 2025-2026 Marco Colombo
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

#' Results summary from a fuzz run
#'
#' Reports some summary statistics from the results of a run of [fuzz].
#'
#' The use of unicode icons in the output messages can be disabled by setting
#' `options(cli.unicode = FALSE)`.
#'
#' @param object An object of class `cbtf`.
#' @param show A character vector representing the subset of results to be
#'        printed, any of `"fail"`, `"warn"`, `"skip"`, `"ok"`, `"all"` and
#'        `"none"`.
#' @param ... Further arguments passed to or from other methods.
#'        These are currently ignored.
#'
#' @return
#' A list with the following elements is returned invisibly:
#' \item{messages}{A data frame of unique messages with their counts, restricted
#'       to the result statuses selected by `show`. It contains the columns
#'       `num` (the number of times the message was received), `res` (the result
#'       status) and `msg` (the message itself).}
#' \item{summary_table}{A tabulation of the results by function and status.}
#'
#' @examples
#' res <- fuzz(funs = c("list", "matrix", "mean"),
#'             what = test_inputs(c("numeric", "raw")))
#' summary(res)
#' summary(res, show = "all")
#'
#' @seealso [print.cbtf]
#'
#' @export
summary.cbtf <- function(object, show = c("fail", "warn"), ...) {
  validate_class(show, "character")
  show <- tolower(unique(show))
  if ("none" %in% show)
    show <- ""
  else if ("all" %in% show)
    show <- c("fail", "warn", "skip", "ok")

  df <- object$runs
  cli::cli_text("Fuzzed {length(object$funs)} function{?s} ",
                "on {length(unique(df$idx))} input{?s}: ")
  tbl <- table(df$fun,
               factor(df$res, levels = c("FAIL", "WARN", "SKIP", "OK")))

  ## summarize messages, if any
  sub <- df[nzchar(df$msg) & tolower(df$res) %in% show, c("res", "msg")]
  if (nrow(sub) > 0) {
    sub <- stats::aggregate(num ~ res + msg, transform(sub, num = 1), sum)
    sub$res <- factor(sub$res, levels = c("FAIL", "WARN", "SKIP", "OK"))
    sub <- sub[order(sub$res, -sub$num), c("num", "res", "msg")]
    sub$res <- as.character(sub$res)
    rownames(sub) <- NULL

    msg <- strtrim(sub$msg, max(cli::console_width() - 15, 20, na.rm = TRUE))
    res.size <- nchar(tocolour("FAIL")) # include ANSI formatting, if present
    cat(sprintf("\nUnique messages%s:\n",
                ifelse(all(c("fail", "warn", "skip", "ok") %in% show), "",
                       " (use `show = \"all\"` to see the complete list)")))
    cat("   num  res   msg\n")
    cat(sprintf(" %5d  %-*s  %s",
                sub$num, res.size, tocolour(sub$res), msg),
        sep = "\n")
  } else {
    sub <- data.frame(num = numeric(), res = character(), msg = character())
  }

  cat("\n", compute_summary_stats(object, verbose = FALSE), "\n", sep = "")
  invisible(list(messages = sub, summary_table = tbl))
}

#' Print the results from a fuzz run
#'
#' This formats the results from a fuzz run with colours and prints them to
#' the terminal. By default, only tests labelled as `"FAIL"` or `"WARN"` are
#' displayed, but this can be controlled via the `show` argument.
#'
#' The use of unicode icons in the output messages can be disabled by setting
#' `options(cli.unicode = FALSE)`.
#'
#' @param x An object of class `cbtf`.
#' @param show A character vector representing the subset of results to be
#'        printed, any of "fail", "warn", "skip", "ok", "all" and "none".
#' @param group Either `"input"` to show results grouped by test input
#'        (default), or `"function"` to show them grouped by function name.
#' @param hide_what Whether the column of inputs should be hidden when
#'        `group = "function"` (`FALSE` by default).
#' @param ... Further arguments passed to or from other methods.
#'        These are currently ignored.
#'
#' @return
#' No return value, called for side effects.
#'
#' @examples
#' res <- fuzz(funs = c("list", "matrix", "mean"),
#'             what = test_inputs(c("numeric", "raw")))
#' print(res)
#' print(res, show = "all")
#' print(res, show = "none")
#' print(res, group = "function")
#'
#' @seealso [summary.cbtf]
#'
#' @export
print.cbtf <- function(x, show = c("fail", "warn"), group = "input",
                       hide_what = FALSE, ...) {
  validate_class(show, "character")
  validate_class(group, "character", scalar = TRUE,
                 choices = c("input", "function"))
  show <- tolower(show)
  if (length(x) == 0) {
    cli::cli_alert_warning(c("The object contains no results, probably because ",
                             "a {.code subset()} pattern matched no elements"))
    return(invisible())
  }
  if ("none" %in% show) {
    cat(compute_summary_stats(x, verbose = FALSE), "\n")
    return(invisible())
  }
  if ("all" %in% show)
    show <- c("fail", "warn", "skip", "ok")
  summary.stats <- compute_summary_stats(x)
  res.size <- nchar(tocolour("FAIL")) # include ANSI formatting, if present

  df <- x$runs[tolower(x$runs$res) %in% show, ]
  if (group == "function") {
    validate_class(hide_what, "logical", scalar = TRUE)
    if (hide_what)
      df$what <- ""
    fmt.string <- paste0(" %*s  %-*s", if (hide_what) "" else " | ", "%s\n")
    for (fun in x$funs) {
      sub <- df[df$fun == fun, , drop = FALSE]
      if (nrow(sub) == 0) next
      cli::cli_h3("Function {.strong {.code {fun}}}:")
      msg.size <- max(nchar(sub$msg), 30)
      cat(sprintf(fmt.string,
                  res.size, tocolour(sub$res), msg.size, sub$msg, sub$what),
          sep = "")
    }
  } else {
    max.name <- max(c(0, nchar(x$funs))) + 1
    for (idx in unique(x$runs$idx)) {
      sub <- df[df$idx == idx, , drop = FALSE]
      if (nrow(sub) == 0) next
      cli::cli_h3("Test input [[{idx}]]: {.strong {sub$what[1]}}")
      cat(sprintf("%*s  %*s  %s\n",
                  max.name, sub$fun, res.size, tocolour(sub$res), sub$msg),
          sep = "")
    }
  }
  cat("\n", summary.stats, "\n")
}

#' Filter a `cbtf` object
#'
#' This filters the rows of the `$runs` data frame by applying a regular
#' expression to the messages or to the function names, then prints the
#' filtered result and returns it invisibly.
#'
#' @param x An object of class `cbtf`.
#' @param msg_patterns Regular expression patterns to be applied to the `msg`
#'        column. If `NULL` (default), all messages are reported.
#' @param fun_patterns Regular expression patterns to be applied to the `fun`
#'        column. If `NULL` (default), all functions are reported.
#' @param ... Arguments passed to [print.cbtf].
#'
#' @return
#' The filtered `cbtf` object is printed and returned invisibly.
#'
#' @export
subset.cbtf <- function(x, msg_patterns = NULL, fun_patterns = NULL, ...) {
  validate_class(x, "cbtf")
  validate_class(msg_patterns, "character", null.ok = TRUE,
                 remove_empty = TRUE)
  validate_class(fun_patterns, "character", null.ok = TRUE,
                 remove_empty = TRUE)

  if (!is.null(msg_patterns))
    msg_patterns <- paste0(validate_regexp(msg_patterns), collapse = "|")
  if (!is.null(fun_patterns))
    fun_patterns <- paste0(validate_regexp(fun_patterns), collapse = "|")

  if (!is.null(msg_patterns))
    x$runs <- x$runs[grepl(msg_patterns, x$runs$msg), ]
  if (!is.null(fun_patterns))
    x$runs <- x$runs[grepl(fun_patterns, x$runs$fun), ]
  if (length(x) > 0)
    print(x, ...)
  invisible(x)
}

#' Extract the results for a specific test input
#'
#' This extracts the raw results for a single test input by its position,
#' returning the corresponding rows from the `$runs` data frame.
#'
#' @param x An object of class `cbtf`.
#' @param i An index between 1 and the number of test inputs used.
#'
#' @return
#' If the index is valid, a data frame containing the following columns:
#' \item{res}{One of "OK", "FAIL", "WARN" or "SKIP" for each combination of
#'       function and input tested (see the *Value* section in [fuzz]).}
#' \item{msg}{The message received in case of error, warning or skip,
#'       or an empty string if no failure occurred.}
#' \item{fun}{The name of the tested function.}
#' \item{"what"}{The character representation of the input tested.}
#' For an invalid index, it returns `NULL`.
#'
#' @examples
#' res <- fuzz(funs = c("list", "matrix", "mean"),
#'             what = test_inputs(c("numeric", "raw")))
#' res[[6]]
#'
#' @export
`[[.cbtf` <- function(x, i) {
  sub <- x$runs[x$runs$idx == i, -1]
  nrow(sub) > 0 || return(NULL)
  rownames(sub) <- NULL
  sub
}

#' Compute the number of tests performed
#'
#' This returns the total number of tests as the product of the number of
#' inputs used and the number of functions tested.
#'
#' @param x An object of class `cbtf`.
#'
#' @return
#' An integer corresponding to the number of tests performed in a run.
#'
#' @examples
#' res <- fuzz(funs = c("list", "matrix", "mean"),
#'             what = test_inputs(c("numeric", "raw")))
#' length(res)
#'
#' @export
length.cbtf <- function(x) {
  nrow(x$runs)
}
