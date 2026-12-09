# Results summary from a fuzz run

Reports some summary statistics from the results of a run of
[fuzz](https://mcol.github.io/caught-by-the-fuzz/reference/fuzz.md).

## Usage

``` r
# S3 method for class 'cbtf'
summary(object, show = c("fail", "warn"), ...)
```

## Arguments

- object:

  An object of class `cbtf`.

- show:

  A character vector representing the subset of results to be printed,
  any of `"fail"`, `"warn"`, `"skip"`, `"ok"`, `"all"` and `"none"`.

- ...:

  Further arguments passed to or from other methods. These are currently
  ignored.

## Value

A list with the following elements is returned invisibly:

- messages:

  A data frame of unique messages with their counts, restricted to the
  result statuses selected by `show`. It contains the columns `num` (the
  number of times the message was received), `res` (the result status)
  and `msg` (the message itself).

- summary_table:

  A tabulation of the results by function and status.

## Details

The use of unicode icons in the output messages can be disabled by
setting `options(cli.unicode = FALSE)`.

## See also

[print.cbtf](https://mcol.github.io/caught-by-the-fuzz/reference/print.cbtf.md)

## Examples

``` r
res <- fuzz(funs = c("list", "matrix", "mean"),
            what = test_inputs(c("numeric", "raw")))
#> ℹ Fuzzing 3 functions with 12 inputs (using 2 daemons)
#> ℹ Functions will be searched in the global namespace as `package` was not specified
#> ℹ 36 tests run  [15ms]
summary(res)
#> Fuzzed 3 functions on 12 inputs:
#> 
#> Unique messages (use `show = "all"` to see the complete list):
#>    num  res   msg
#>      4  WARN  argument is not numeric or logical: returning NA
#> 
#> [ FAIL 0 | WARN 4 | SKIP 0 | OK 32 ]
summary(res, show = "all")
#> Fuzzed 3 functions on 12 inputs:
#> 
#> Unique messages:
#>    num  res   msg
#>      4  WARN  argument is not numeric or logical: returning NA
#> 
#> [ FAIL 0 | WARN 4 | SKIP 0 | OK 32 ]
```
