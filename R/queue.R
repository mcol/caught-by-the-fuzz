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

setup_queue <- function(funs, what, timeout,
                        package, ignore_patterns, ignore_warnings) {
  n_tasks <- length(funs) * length(what)
  daemons <- mirai::info()[["connections"]]
  daemons > 0 || fuzz_error(paste("No live daemons available to run the tests,",
                                  "restart them with {.code mirai::daemons()}"),
                            call = sys.call(-1))

  results <- vector(mode = "list", length = n_tasks)
  running <- list()
  current <- 0L
  finishd <- 0L
  message <- ""
  char <- names(what)

  ## silence note raised by R CMD check
  old.dir <- NULL

  ## fuzzing engine
  fuzzer <- quote({
    fun <- check_fuzzable(name, package, ignore_deprecated = FALSE, length(what))
    is.character(fun) && return(data.frame(res = "SKIP", msg = fun))

    ## check whether a condition is raised directly by the function being fuzzed
    raised_by_fun <- function(cond) {
      is.null(cond) && return(FALSE)
      is.primitive(fun) && return(FALSE)
      call <- conditionCall(cond)
      is.call(call) && identical(call[[1L]], fun)
    }

    whitelist_and_label <- function(label, cond = NULL) {
      msg <- if (is.null(cond)) unique(warnings) else conditionMessage(cond)[1]
      res <- if ((label == "WARN" && ignore_warnings) ||
                 is.null(msg) ||
                 option.call && raised_by_fun(cond) ||
                 option.name && all(grepl(name, msg, fixed = TRUE)) ||
                 all(grepl(ignore_patterns, msg))) {
               "OK"
             } else {
               label
             }
      data.frame(res = res, msg = paste(msg, collapse = " | "))
    }

    warnings <- NULL
    tryCatch(
        withCallingHandlers({
          do.call(fun, what)
          whitelist_and_label("WARN")
        }, warning = function(w) {
          warnings <<- c(warnings, trimws(conditionMessage(w)))
        }),
        error = function(e) {
          whitelist_and_label("FAIL", e)
        })
  })

  ## create a temporary directory
  sandbox <- tempfile("cbtf-sandbox")
  dir.create(sandbox, showWarnings = FALSE)

  ## common data to export to the daemons
  ## for performance reasons, we pass only the functions we need
  env <- sapply(funs, function(x) .GlobalEnv[[x]])
  env[vapply(env, is.null, logical(1))] <- NULL
  env <- as.environment(env)
  list2env(list(package = package,
                ignore_patterns = ignore_patterns,
                ignore_warnings = ignore_warnings,
                check_fuzzable = check_fuzzable,
                sandbox = sandbox,
                option.call = isTRUE(getOption("CBTF.whitelist.by.call")),
                option.name = isTRUE(getOption("CBTF.whitelist.by.name")),
                fuzzer = fuzzer), envir = env)

  ## record each daemon's original working directory, then move to the sandbox
  mirai::everywhere({
    old.dir <<- getwd()
    setwd(sandbox)
  }, env)

  ## Run tasks and collect the results
  process <- function() {
    on.exit({
      ## restore the original working directory and remove the sandbox
      ## after all daemons have moved out of the sandbox and back into old.dir
      if ((mirai::info()[["connections"]] %||% 0) > 0)
        mirai::everywhere(setwd(old.dir))[]

      unlink(sandbox, recursive = TRUE, force = TRUE)
    }, add = TRUE)

    cli::cli_progress_bar(format = paste(
                              "{cli::pb_spin} Test input: {cli::pb_bar}|",
                              "{.timestamp {cli::pb_current}/{cli::pb_total}}",
                              " {.strong {message}}"),
                          auto_terminate = FALSE,
                          total = length(what))

    ## process all the tasks
    tic <- Sys.time()
    while (TRUE) {
      more <- run_tasks()
      cli::cli_progress_update(set = finishd)
      if (!more) break
    }
    elapsed <- difftime(Sys.time(), tic, units = "secs")
    elapsed <- if (elapsed < 1) paste0(round(elapsed * 1000), "ms")
               else paste0(round(elapsed, 1), "s")
    cli::cli_progress_done()
    cli::cli_alert_info("{n_tasks} tests run  {.timestamp {elapsed}}")

    collect_results()
  }

  ## Start running a task
  run_tasks <- function() {
    while (length(running) < daemons && current < n_tasks) {
      fidx <- current %% length(funs) + 1L
      widx <- current %/% length(funs) + 1L
      args <- list(name = funs[[fidx]],
                   what = what[[widx]],
                   char = char[[widx]])
      running[[length(running) + 1]] <<- list(index = current,
                                              mirai = mirai::mirai(eval(fuzzer),
                                                                   .args = args,
                                                                   .timeout = timeout * 1000))
      current <<- current + 1L
    }

    get_tasks()
  }

  ## Get the results from a task
  get_tasks <- function() {
    ## return early if no more tasks are running
    length(running) || return(current < n_tasks)

    ## wait until the first task completion
    mirai::race_mirai(lapply(running, `[[`, "mirai"))

    ## collect the completed runs
    done <- vapply(running, function(r) !mirai::unresolved(r$mirai), logical(1))
    for (r in running[done]) {
      res <- r$mirai$data
      if (mirai::is_error_value(res))
        res <- classify_error_value(res, timeout)
      results[[r$index + 1L]] <<- res
    }
    running[done] <<- NULL

    ## show the input being processed next, or the last one if we are done
    next.idx <- if (length(running)) {
      min(vapply(running, `[[`, integer(1), "index"))
    } else {
      current
    }
    finishd <<- min(next.idx %/% length(funs) + 1L, length(what))
    message <<- char[[finishd]]

    length(running) || current < n_tasks
  }

  ## Collect the final results
  collect_results <- function() {
    n.funs <- length(funs)
    cbind(idx = rep(seq_along(what), each = n.funs),
          do.call(rbind, results),
          fun = rep(funs, length(what)),
          what = rep(char, each = n.funs))
  }

  environment()
}
