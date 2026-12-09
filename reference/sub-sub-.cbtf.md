# Extract the results for a specific test input

This extracts the raw results for a single test input by its position,
returning the corresponding rows from the `$runs` data frame.

## Usage

``` r
# S3 method for class 'cbtf'
x[[i]]
```

## Arguments

- x:

  An object of class `cbtf`.

- i:

  An index between 1 and the number of test inputs used.

## Value

If the index is valid, a data frame containing the following columns:

- res:

  One of "OK", "FAIL", "WARN" or "SKIP" for each combination of function
  and input tested (see the *Value* section in
  [fuzz](https://mcol.github.io/caught-by-the-fuzz/reference/fuzz.md)).

- msg:

  The message received in case of error, warning or skip, or an empty
  string if no failure occurred.

- fun:

  The name of the tested function.

- "what":

  The character representation of the input tested.

For an invalid index, it returns `NULL`.

## Examples

``` r
res <- fuzz(funs = c("list", "matrix", "mean"),
            what = test_inputs(c("numeric", "raw")))
#> ℹ Fuzzing 3 functions with 12 inputs (using 2 daemons)
#> ℹ Functions will be searched in the global namespace as `package` was not specified
#> ℹ 36 tests run  [20ms]
res[[6]]
#>   res msg    fun    what
#> 1  OK       list c(0, 0)
#> 2  OK     matrix c(0, 0)
#> 3  OK       mean c(0, 0)
```
