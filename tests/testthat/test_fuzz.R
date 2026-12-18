## remove local binding generated further down with `assign()`
withr::defer(rm(list = intersect(c(".local_fun.", ".local_s4_fun."),
                                 ls(envir = .GlobalEnv, all.names = TRUE)),
                envir = .GlobalEnv))

test_that("input validation", {
  testthat::skip_on_cran()

  expect_error(fuzz(NA, NULL),
               "`funs` should be of class <character>")
  expect_error(fuzz(NULL, NULL),
               "`funs` should be of class <character>")
  expect_error(fuzz(what = NA),
               "`funs` should be of class <character>")
  expect_error(fuzz(character(0), NULL),
               "`funs` is an empty <character>")
  expect_error(fuzz("list", list()),
               "`what` is an empty <list>")
  expect_error(fuzz("median", args = c(NA, TRUE)),
               "`args` should be of class <list>")
  expect_error(fuzz("median", what = NULL, args = NULL),
               "`what` and `args` cannot be both NULL")
  expect_error(fuzz("list", package = letters),
               "`package` should be a single <character> value")
  expect_error(fuzz("list", package = ""),
               "`package` is an empty <character>")
  expect_error(fuzz("list", listify_what = NULL),
               "`listify_what` should be of class <logical>")
  expect_error(fuzz("list", listify_what = c(TRUE, FALSE)),
               "`listify_what` should be a single <logical> value")
  expect_error(fuzz("list", ignore_patterns = TRUE),
               "`ignore_patterns` should be of class <character>")
  expect_error(fuzz("list", ignore_patterns = "[a-"),
               "`ignore_patterns` contains an invalid regular expression")
  expect_error(fuzz("list", list(NA), ignore_warnings = NA),
               "`ignore_warnings` should be of class <logical>")
  expect_error(fuzz("list", list(NA), ignore_warnings = c(TRUE, FALSE)),
               "`ignore_warnings` should be a single <logical> value")
  expect_error(fuzz("list", list(NA), daemons = NA_integer_),
               "`daemons` should be of class <integer/numeric>")
  expect_error(fuzz("list", list(NA), daemons = c(2, 3)),
               "`daemons` should be a single <numeric> value")
  expect_error(fuzz("list", list(NA), daemons = 0),
               "`daemons` should be at least 1")
  expect_error(fuzz("list", list(NA), timeout = NA_integer_),
               "`timeout` should be of class <numeric/integer>")
  expect_error(fuzz("list", list(NA), timeout = c(2, 3)),
               "`timeout` should be a single <numeric> value")
  expect_error(fuzz("list", list(NA), timeout = 0),
               "`timeout` should be at least 0.5")
})

test_that("check skipped functions", {
  testthat::skip_on_cran()

  SW({
  expect_skip_reason(fuzz("Sys.Date", list(NULL)),
                     "Doesn't accept arguments")
  expect_skip_reason(fuzz("iris", list(NULL)),
                     "Not a function")
  expect_skip_reason(fuzz(".not.found.", list(NULL)),
                     "Object not found in the global namespace")
  expect_skip_reason(fuzz(".not.found.", list(NULL), package = "CBTF"),
                     "Object not found in the 'CBTF' namespace")
  expect_message(fuzz(".not_found_", list(NULL)),
                 "Function name not found: `\\.not_found_`")
  expect_message(fuzz(c(".not_found_1", ".not_found_2"), list(NULL)),
                 "Function names not found: `\\.not_found_1` and `\\.not_found_2`")

  ## must use `assign` otherwise the name cannot be found by the `get` call
  assign(".local_fun.", envir = .GlobalEnv,
         function(val) readline("Test"))
  expect_pass_message(fuzz(".local_fun.", list(NULL)))
  })
})

test_that("check object returned", {
  testthat::skip_on_cran()

  funs <- c("list", "data.frame", "+")
  SW({
  expect_message(res <- fuzz(funs, list(NULL)),
                 "Functions will be searched in the global namespace")
  })
  expect_s3_class(res,
                  "cbtf")
  expect_named(res,
               c("runs", "funs", "package", "ignore_patterns", "ignore_warnings"))
  expect_length(res,
                length(funs))
  expect_s3_class(res[[1]],
                  "data.frame")
  expect_named(res$runs,
               c("idx", "res", "msg", "fun", "what"))
  expect_equal(nrow(res[[1]]),
               length(funs))
  expect_equal(res[[1]]$res,
               c("OK", "OK", "FAIL"))
  expect_equal(res[[1]]$msg,
               c("", "", "invalid argument to unary operator"))
  expect_equal(res$package,
               NA)
  expect_equal(res$ignore_patterns,
               "")

  SW({
  res <- fuzz("ls", list(NA))
  })
  expect_fuzz_result(res,
                     "FAIL", "invalid object for 'as.environment'")

  SW({
  res <- fuzz("median", list(letters))
  })
  expect_fuzz_result(res,
                     "WARN", "argument is not numeric or logical: returning NA")

  ## no matching S4 method signature
  methods::setGeneric(".local_s4_fun.", function(x) standardGeneric(".local_s4_fun."))
  methods::setMethod(".local_s4_fun.", signature(x = "numeric"), function(x) x * 2)
  assign(".local_s4_fun.", get(".local_s4_fun."), envir = .GlobalEnv)
  SW({
  res <- fuzz(".local_s4_fun.", what = list("string"))
  })
  expect_equal(res$runs$res, "OK")
  expect_match(res$runs$msg,
               "unable to find an inherited method for function", fixed = TRUE)

  ## newline in warnings
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) {
           warning("warning\n")
           arg
         })
  SW({
  res <- fuzz(".local_fun.", list(1))
  })
  expect_fuzz_result(res,
                     "WARN", "warning")

  ## multiple warnings
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) {
           warning("first warning")
           warning("second warning")
           arg
         })
  SW({
  res <- fuzz(".local_fun.", list(1))
  })
  expect_fuzz_result(res,
                     "WARN", "first warning | second warning")
  SW({
  res <- fuzz(".local_fun.", list(1), ignore_patterns = "second")
  })
  expect_fuzz_result(res,
                     "WARN", "first warning | second warning")
  expect_equal(res$ignore_patterns,
               "second")
  SW({
  res <- fuzz(".local_fun.", list(1), ignore_patterns = "warning")
  })
  expect_fuzz_result(res,
                     "OK", "first warning | second warning")

  ## duplicated warnings
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) {
           warning("warning message")
           warning("warning message")
           arg
         })
  SW({
  res <- fuzz(".local_fun.", list(1))
  })
  expect_fuzz_result(res,
                     "WARN", "warning message")

  ## ignore warnings
  SW({
  res <- fuzz("ls", list(NA), ignore_warnings = TRUE)
  })
  expect_fuzz_result(res,
                     "FAIL", "invalid object for 'as.environment'")

  SW({
  res <- fuzz("median", list(letters), ignore_warnings = TRUE)
  })
  expect_fuzz_result(res,
                     "OK", "argument is not numeric or logical: returning NA")

  ## timeout
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) Sys.sleep(10))
  SW({
  res <- fuzz(".local_fun.", list(NA))
  })
  expect_fuzz_result(res,
                     "SKIP", "Timed out after 2 seconds")

  SW({
  res <- fuzz(".local_fun.", list(NA), timeout = 3.6)
  })
  expect_fuzz_result(res,
                     "SKIP", "Timed out after 3.6 seconds")

  ## no timeouts
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) Sys.sleep(1))
  SW({
  res <- fuzz(rep(".local_fun.", 5), list(NA))
  })
  ## Windows CI produces: "" "Timed out after 2 seconds" "" "" ""
  if (.Platform$OS.type != "windows") {
  expect_fuzz_result(res,
                     rep("OK", 5), rep("", 5))
  }

  ## in case of both error and warning, we should report the error
  SW({
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) {
           warning("a warning")
           stop("an error", call. = FALSE)
         })
  res <- fuzz(".local_fun.", list(NA))
  })
  expect_fuzz_result(res,
                     "FAIL", "an error")

  ## check that we store the package attribute correctly
  funs <- structure(c("list", "data.frame"), package = "packagename")
  SW({
  res <- fuzz(funs, list(NULL))
  })
  expect_equal(res$package,
               "packagename")

  ## check that we don't generate spurious lists
  SW({
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) {
           is.list(arg) && stop("spurious list generated", call. = FALSE)
         })
  res <- fuzz(".local_fun.", list(NULL))
  })
  expect_fuzz_result(res,
                     "OK", "")

  ## check that we don't pollute the working directory
  SW({
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) {
           write.csv(data.frame(x = arg), "sandbox.csv")
           arg
         })
  res <- fuzz(".local_fun.", list(1))
  })
  expect_fuzz_result(res, "OK", "")
  expect_false(file.exists("sandbox.csv"))

  ## check that sandboxing works when fuzz() starts the daemons
  SW({
  mirai::daemons(0L)
  res <- fuzz(".local_fun.", list(1), daemons = 2L)
  start_local_daemons()
  })
  expect_fuzz_result(res, "OK", "")
  expect_false(file.exists("sandbox.csv"))

  ## test with the default inputs
  SW({
  res <- fuzz("list")
  })
  expect_length(res,
                length(test_inputs()))
  expect_equal(res$package,
               NA)
  SW({
  res <- fuzz("list", listify_what = TRUE)
  })
  expect_length(res,
                length(test_inputs()) * 2)

  ## NULL what
  SW({
  res <- fuzz("median", what = NULL, args = list(iris))
  })
  expect_length(res, 1)
  expect_fuzz_result(res,
                     "FAIL", "need numeric data")

  ## multiple arguments
  SW({
  res <- fuzz("median", what = list(NULL), args = list(1:5, TRUE))
  })
  expect_length(res, 2)

  SW({
  res <- fuzz("median", what = list(NULL, NA), args = list(x = 1:5, TRUE),
              listify_what = TRUE)
  })
  expect_length(res, 8)
  expect_equal(res$runs$what,
               c("x = NULL, TRUE", "x = NA, TRUE",
                 "x = list(NULL), TRUE", "x = list(NA), TRUE",
                 "x = 1:5, NULL", "x = 1:5, NA",
                 "x = 1:5, list(NULL)", "x = 1:5, list(NA)"))

  SW({
  res <- fuzz("+", what = list(NULL), args = list(1:5, 2, NA))
  })
  expect_fuzz_result(res,
                     rep("SKIP", 3), rep("Accepts only up to 2 arguments", 3))

  ## errors
  expect_snapshot(error = TRUE, fuzz())
  expect_snapshot(error = TRUE, fuzz("mean", what = NULL, args = NULL))
  expect_snapshot(error = TRUE, fuzz("mean", timeout = 0))
})

test_that("worker dying during a fuzz run", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  on.exit(start_local_daemons(), add = TRUE)
  assign(".local_fun.", envir = .GlobalEnv,
         value = function(arg) tools::pskill(Sys.getpid(), tools::SIGKILL))

  SW({
  res <- fuzz(".local_fun.", list(NA, NA))
  })
  expect_skip_reason(res, "CBTF: a mirai worker process died unexpectedly")
  expect_equal(res$runs$fun,
               rep(".local_fun.", 2))
  expect_true(mirai::daemons_set())
  expect_equal(mirai::info()[["connections"]], 0)

  ## a subsequent run starts a fresh pool instead of failing
  SW({
  res <- fuzz("sum", list(NA))
  })
  expect_equal(res$runs$res, "OK")
})

test_that("using a .cbtf file", {
  testthat::skip_on_cran()

  ## create a temporary .cbtf file
  withr::local_dir(withr::local_tempdir())
  writeLines(c("# whitelist patterns for this project",
               "",
               "is not numeric or logical",
               "# another comment",
               "another pattern"),
             con = ".cbtf")

  SW({
  res <- fuzz("median", list(letters))
  })
  expect_fuzz_result(res,
                     "OK", "argument is not numeric or logical: returning NA")
  expect_equal(res$ignore_patterns,
               c("is not numeric or logical", "another pattern"))

  SW({
  res <- fuzz("median", list(letters), ignore_patterns = "pattern")
  })
  expect_equal(res$ignore_patterns,
               c("pattern", "is not numeric or logical", "another pattern"))

  ## file containing invalid characters
  writeBin(charToRaw("is not numeric or logical\ncaf\xe9\n"), ".cbtf")
  SW({
  expect_warning(res <- fuzz("median", list(letters)),
                 "Ignored 1 invalid UTF-8 line in '.cbtf' file")
  })
  expect_equal(res$ignore_patterns,
               "is not numeric or logical")
  expect_fuzz_result(res,
                     "OK", "argument is not numeric or logical: returning NA")

  ## file containing invalid regular expressions
  withr::local_dir(withr::local_tempdir())
  writeLines(c("is not numeric or logical", "("), con = ".cbtf")
  SW({
  res <- fuzz("median", list(letters))
  })
  expect_equal(res$ignore_patterns,
               "is not numeric or logical")
})

test_that("check classes returned", {
  testthat::skip_on_cran()

  SW({
  expect_what(fuzz("list", list(NULL)),
              "NULL")
  expect_what(fuzz("list", list(NA)),
              "NA")
  expect_what(fuzz("list", list(`data.frame()` = data.frame())),
              "data.frame()")
  expect_what(fuzz("list", list(list())),
              "list()")
  expect_what(fuzz("list", list(1:3)),
              "1:3")
  expect_what(fuzz("list", list(NA, letters = letters)),
              c("NA", "letters"))
  what <- letters
  expect_what(fuzz("list", list(input = what)),
              "input")
  })
})

test_that("self fuzz", {
  testthat::skip_on_cran()

  ## start nested daemons
  mirai::everywhere(mirai::daemons(1, dispatcher = FALSE))

  withr::with_options(list(CBTF.whitelist.by.call = TRUE), {
  SW({
  res <- fuzz("fuzz", what = test_inputs(),
              args = list(funs = "list", what = list(NULL), args = NULL,
                          package = NULL, listify_what = FALSE,
                          ignore_patterns = "", ignore_warnings = FALSE,
                          daemons = 2L, timeout = 2))
  })
  expect_equal(unique(res$runs$res),
               "OK")
  expect_snapshot(res$runs)
  })

  ## shut down nested daemons
  mirai::everywhere(mirai::daemons(0))
})

test_that("optional whitelist rules", {
  testthat::skip_on_cran()

  ## function can be whitelisted by call
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) cli::cli_abort("input is not a valid {.cls character}"))
  withr::with_options(list(CBTF.whitelist.by.name = TRUE), SW({
    expect_fail_message(fuzz(".local_fun.", what = list(NA)))
  }))
  withr::with_options(list(CBTF.whitelist.by.call = TRUE), SW({
    expect_pass_message(fuzz(".local_fun.", what = list(NA)),
                        "input is not a valid <character>")
  }))

  ## function can be whitelisted by name
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) (function() stop("invalid input to .local_fun."))())
  withr::with_options(list(CBTF.whitelist.by.name = TRUE), SW({
    expect_pass_message(fuzz(".local_fun.", what = list(NA)),
                        "invalid input to .local_fun.")
  }))
  withr::with_options(list(CBTF.whitelist.by.call = TRUE), SW({
    expect_fail_message(fuzz(".local_fun.", what = list(NA)))
  }))

  ## function can be whitelisted by name and by call
  assign(".local_fun.", envir = .GlobalEnv,
         function(arg) stop("invalid input to .local_fun."))
  withr::with_options(list(CBTF.whitelist.by.name = TRUE), SW({
    expect_pass_message(fuzz(".local_fun.", what = list(NA)),
                        "invalid input to .local_fun.")
  }))
  withr::with_options(list(CBTF.whitelist.by.call = TRUE), SW({
    expect_pass_message(fuzz(".local_fun.", what = list(NA)),
                        "invalid input to .local_fun.")
  }))

  ## if the call is not forwarded, whitelisting doesn't happen
  assign(".local_fun.", function(arg) {
    helper <- function(arg) cli::cli_abort("throw error")
    helper(arg)
  }, envir = .GlobalEnv)
  withr::with_options(list(CBTF.whitelist.by.call = TRUE), SW({
    expect_fail_message(fuzz(".local_fun.", list(NA)))
  }))

  ## if the call is forwarded, whitelisting can happen
  assign(".local_fun.", function(arg) {
    helper <- function(arg) cli::cli_abort("throw error", call = sys.call(-1))
    helper(arg)
  }, envir = .GlobalEnv)
  withr::with_options(list(CBTF.whitelist.by.call = TRUE), SW({
    expect_pass_message(fuzz(".local_fun.", list(NA)),
                        "throw error")
  }))
})

test_that("errors not whitelisted by call", {
  testthat::skip_on_cran()

  not_whitelisted <- function(fun, what) {
    assign(".local_fun.", fun, envir = .GlobalEnv)
    withr::with_options(list(CBTF.whitelist.by.call = TRUE), SW({
    expect_fail_message(fuzz(".local_fun.", list(what)))
    }))
  }

  not_whitelisted(function(arg) (function() stop("nested"))(), NULL)
  not_whitelisted(function(arg) stop("no call", call. = FALSE), NULL)
  not_whitelisted(function(arg) ls(arg), NA)
  not_whitelisted(function(arg) matrix(1:3, nrow = arg), NA)
  not_whitelisted(function(arg) iris[, 120], NULL)
  not_whitelisted(function(arg) sum(arg), "a")
  not_whitelisted(sum, "a")
})

test_that("whitelist", {
  testthat::skip_on_cran()

  SW({
  res <- fuzz("numToInts")
  })
  expect_error(whitelist(NA, NA),
               "`object` should be of class <cbtf>")
  expect_error(whitelist(res, NA),
               "`patterns` should be of class <character>")
  expect_error(whitelist(res, ""),
               "`patterns` is an empty <character>")

  ## invalid regular expressions used to throw an error dumping the whole
  ## pattern, or "TRE pattern compilation error 'Out of memory'" for a huge one
  expect_error(whitelist(res, "[a-"),
               "`patterns` contains an invalid",
               fixed = TRUE)
  expect_error(whitelist(res, c("cannot be coerced", "(")),
               "`patterns` contains an invalid",
               fixed = TRUE)

  ignore_patterns <- c("cannot be coerced to type",
                       "imaginary parts discarded in coercion",
                       "NAs introduced by coercion")
  res.new <- whitelist(res, c("", ignore_patterns))
  SW({
  expect_pass_message(res.new)
  })
  expect_equal(res.new$ignore_patterns,
               ignore_patterns)

  ## skipped functions
  SW({
  res <- fuzz("nonexistent", what = list(NA))
  })
  expect_skip_reason(whitelist(res, "Object not found"),
                     "Object not found in the global namespace")

  ## errors
  expect_snapshot(error = TRUE, whitelist(res, NA))
  expect_snapshot(error = TRUE, whitelist(res, character(0)))
})

test_that("get_exported_functions", {
  testthat::skip_on_cran()

  expect_error(get_exported_functions(),
               "`package` should be of class <character>")
  expect_error(get_exported_functions(NA),
               "`package` should be of class <character>")
  expect_error(get_exported_functions(character(0)),
               "`package` is an empty <character>")
  expect_error(get_exported_functions("like this"),
               "there is no package called 'like this'")
  expect_error(get_exported_functions("datasets"),
               "Package datasets contains no fuzzable functions")
  expect_error(get_exported_functions("CBTF", NA),
               "`ignore_names` should be of class <character>")
  expect_error(get_exported_functions("CBTF", character(0)),
               "`ignore_names` is an empty <character>")
  expect_error(get_exported_functions("CBTF", "ignore", NA),
               "`ignore_deprecated` should be of class <logical>")
  expect_error(get_exported_functions("CBTF", "ignore", c(TRUE, FALSE)),
               "`ignore_deprecated` should be a single <logical> value")

  funs <- get_exported_functions("CBTF")
  expect_type(funs,
              "character")
  expect_equal(as.character(funs),
               c("fuzz",
                 "get_exported_functions",
                 "test_inputs",
                 "whitelist"))
  expect_equal(attr(funs, "package"),
               "CBTF")

  funs <- get_exported_functions("base")
  expect_false(".Device" %in% funs)
  expect_false("Sys.Date" %in% funs)

  withr::with_options(list(CBTF.whitelist.by.call = TRUE), SW({
  res <- fuzz("get_exported_functions", what = test_inputs(),
              args = list(package = "CBTF", ignore_names = "",
                          ignore_deprecated = TRUE))
  expect_equal(unique(res$runs$res),
               "OK")
  }))

  ## tested with mime 0.13
  skip_if_not_installed("mime")
  funs <- get_exported_functions("mime")
  expect_equal(as.character(funs),
               c("guess_type", "parse_multipart"))

  ## errors
  expect_snapshot(error = TRUE, get_exported_functions("nonexistent"))
  expect_snapshot(error = TRUE, get_exported_functions("CBTF", character(0)))
})

test_that("regression test", {
  testthat::skip_on_cran()

  ## don't use SW as that would suppress warnings
  capture.output(suppressMessages(
  expect_pass_message(fuzz("median", list(NA),
                           timeout = .Machine$integer.max))
  ))

  ## issue 27
  SW({
  expect_pass_message(fuzz(c("median", ""), list(NA)))
  })
})
