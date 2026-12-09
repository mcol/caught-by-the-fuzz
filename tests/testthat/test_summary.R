test_that("summary", {
  testthat::skip_on_cran()

  SW({
  res <- fuzz(c("Sys.Date", "median", "sum"), list(NA, letters))
  sum <- summary(res)
  })
  expect_type(sum,
              "list")
  expect_named(sum,
               c("messages", "summary_table"))
  expect_s3_class(sum$messages,
                  "data.frame")
  expect_named(sum$messages,
               c("num", "res", "msg"))
  expect_s3_class(sum$summary_table,
                  "table")
  expect_equal(dim(sum$summary_table),
               c(3L, 4L))
  expect_equal(as.vector(sum$summary_table["sum", ]),
               c(1L, 0L, 0L, 1L))

  expect_equal(sum$messages$res,
               c("FAIL", "WARN"))
  expect_equal(sum$messages$num,
               c(1, 1))
  SW({
  sum <- summary(res, show = "all")
  })
  expect_equal(sum$messages$res,
               c("FAIL", "WARN", "SKIP"))
  expect_equal(sum$messages$num,
               c(1, 1, 2))
  expect_equal(row.names(sum$messages),
               as.character(1:3))
  SW({
  sum <- summary(res, show = "none")
  })
  expect_equal(nrow(sum$messages),
               0)
  out <- SW({
  summary(res, show = c("fail", "warn", "skip", "ok", "bogus"))
  })
  expect_false(any(grepl("use `show = \"all\"`", out)))

  ## summary of unique messages
  SW({
  res <- fuzz(c("median", "Sys.Date"), list(NA, letters))
  })
  expect_snapshot(summary(res))
  expect_snapshot(summary(res, show = c("ok", "skip", "skip", "ok")))
  expect_snapshot(summary(res, show = "all"))
  expect_snapshot(summary(res, show = "none"))

  ## no failure and no warnings
  SW({
  res <- fuzz(c("median", "Sys.Date"), list(NA))
  })
  expect_snapshot(summary(res))

  ## errors
  expect_snapshot(error = TRUE, summary(res, show = list()))
})

test_that("print", {
  testthat::skip_on_cran()

  SW({
  expect_output(expect_pass_message(fuzz("list", list(NA, c(1, 2, 3)))),
                "OK 2")
  expect_output(expect_fail_message(fuzz("ls", list(NA, NA_character_))),
                "FAIL 2")

  ## no failures
  res <- fuzz("list", list(NA, c(1, 2, 3)))
  expect_snapshot(print(res))
  expect_snapshot(print(res, group = "function", show = "all"))

  ## with failures and skips
  res <- fuzz(c("list", "median", "Sys.Date"), list(NA), args = list(1:3, TRUE))

  ## empty object
  expect_message(print(subset(res, "no_matching_pattern")),
                 "The object contains no results, probably because")

  expect_error(print(res, show = NA),
               "`show` should be of class <character>")
  expect_snapshot(print(res))
  expect_snapshot(print(res, show = "all"))
  expect_snapshot(print(res, show = "skip"))
  expect_snapshot(print(res, show = "none"))
  expect_snapshot(print(res, group = "function", show = "all"))
  expect_snapshot(print(res, group = "function", hide_what = TRUE))
  withr::with_options(list(cli.unicode = TRUE),
                      expect_snapshot(print(res)))
  })

  ## errors
  expect_snapshot(error = TRUE, print(res, show = NA))
  expect_snapshot(error = TRUE, print(res, group = 1))
  expect_snapshot(error = TRUE, print(res, group = c("a", "b")))
  expect_snapshot(error = TRUE, print(res, group = "bad"))
  expect_snapshot(error = TRUE, print(res, group = "function", hide_what = NA))
  expect_snapshot(error = TRUE, print(res, group = "function", hide_what = c(TRUE, FALSE)))
})

test_that("subset", {
  testthat::skip_on_cran()

  SW({
  res <- fuzz(c("list", "median"), list(letters, 1:3))

  ## filter by message pattern
  expect_output(subset(res, msg_patterns = "argument"),
                "argument is not numeric or logical")

  ## filter by function pattern
  expect_output(subset(res, fun_patterns = "median"),
                "argument is not numeric or logical")

  ## combine both filters
  expect_output(subset(res, msg_patterns = "argument", fun_patterns = "median"),
                "argument is not numeric or logical")

  ## join patterns
  out <- capture.output(subset(res, fun_patterns = c("median", "list"),
                               show = "all"))
  expect_equal(grep("list", out),
               c(1, 3))
  expect_equal(grep("median", out),
               c(2, 4))

  ## group by function
  expect_output(subset(res, msg_patterns = "argument",
                       fun_patterns = "median", group = "function"),
                "argument is not numeric or logical")
  })

  ## no matching messages
  expect_silent(sub <- subset(res, msg_patterns = "xyz_no_match"))
  expect_length(sub, 0)

  expect_error(subset(res, msg_patterns = 123),
               "`msg_patterns` should be of class <character>")
  expect_error(subset(res, fun_patterns = 123),
               "`fun_patterns` should be of class <character>")

  ## invalid regular expressions used to throw an error dumping the whole
  ## pattern, or "TRE pattern compilation error 'Out of memory'" for a huge one
  expect_error(subset(res, msg_patterns = "[a-"),
               "`msg_patterns` contains an invalid",
               fixed = TRUE)
  expect_error(subset(res, fun_patterns = c("median", "(")),
               "`fun_patterns` contains an invalid",
               fixed = TRUE)

  ## errors
  expect_snapshot(error = TRUE, subset(res, msg_patterns = 123))
  expect_snapshot(error = TRUE, subset(res, fun_patterns = 123))
})

test_that("[[", {
  testthat::skip_on_cran()

  SW({
  res <- fuzz("list", list(NA, c(1, 2, 3)))
  expect_s3_class(res[[1]],
                  "data.frame")
  expect_equal(colnames(res[[1]]),
               c("res", "msg", "fun", "what"))
  expect_null(res[[0]])
  expect_null(res[[3]])
  expect_null(res[[10]])
  expect_null(res[["error"]])
  })
})
