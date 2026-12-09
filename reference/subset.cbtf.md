# Filter a `cbtf` object

This filters the rows of the `$runs` data frame by applying a regular
expression to the messages or to the function names, then prints the
filtered result and returns it invisibly.

## Usage

``` r
# S3 method for class 'cbtf'
subset(x, msg_patterns = NULL, fun_patterns = NULL, ...)
```

## Arguments

- x:

  An object of class `cbtf`.

- msg_patterns:

  Regular expression patterns to be applied to the `msg` column. If
  `NULL` (default), all messages are reported.

- fun_patterns:

  Regular expression patterns to be applied to the `fun` column. If
  `NULL` (default), all functions are reported.

- ...:

  Arguments passed to
  [print.cbtf](https://mcol.github.io/caught-by-the-fuzz/reference/print.cbtf.md).

## Value

The filtered `cbtf` object is printed and returned invisibly.
