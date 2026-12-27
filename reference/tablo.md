# Read and solve a model written in the TABLO language

TABLO is the language of GEMPACK, in which GTAP's models and many others
are written. These functions read such a file and solve the model in R.
They cover linear equations in percentage changes or changes, formulas,
updates, conditional sets, sums, `IF` conditions, and variables in
levels with equations that add them up. Statements for after the
simulation are skipped.

## Usage

``` r
tablo_read(path)

new_memory()

tablo_load(statements, files, memory = new_memory())

var_index(m, name, ...)

tablo_closure(m, exogenous, swaps = list())

tablo_solve(
  m,
  exogenous,
  shocks,
  steps = c(2, 4, 6),
  method = c("gragg", "euler"),
  verbose = FALSE,
  positive = FALSE
)

get_result(m, solution, name)

tablo_next_files(m, statements, files)
```

## Arguments

- path:

  Path of the model file (.tab)

- statements:

  Result of `tablo_read()`

- files:

  Named list of header arrays, one per logical file name in the model.
  [`HARr::read_har()`](https://rdrr.io/pkg/HARr/man/read_har.html) reads
  such files.

- memory:

  Result of `new_memory()`. Pass the same one for every year of a run to
  save time.

- m:

  Result of `tablo_load()`

- name:

  Name of a variable

- ...:

  One character vector of elements, or `NULL` for all, per dimension

- exogenous:

  For `tablo_closure()`, names of variables. For `tablo_solve()`, its
  result.

- swaps:

  List of pairs: `list(out = positions, into = positions)`

- shocks:

  `list(at = positions of the shocked variables, value = shocks)`

- steps:

  Number of steps in each pass. The passes are combined to remove the
  approximation error. With Gragg's method, use all even or all odd
  numbers.

- method:

  Gragg's method or Euler's

- verbose:

  Show each step

- positive:

  `TRUE` moves each level by its growth rate (in logarithms), so that no
  level can fall below zero within a step. Both ways approach the same
  result as the number of steps grows.

- solution:

  Result of `tablo_solve()`

## Value

- `tablo_read()`: the statements of the model.

- `tablo_load()`: an environment with the sets, the data and the
  equations.

- `new_memory()`: an empty environment that keeps work for the next
  year.

- `tablo_closure()` and `var_index()`: positions in the list of
  variables.

- `tablo_solve()`: a list with the solution `x`, an `error` estimate and
  each pass.

- `get_result()`: a number, or a vector or array with names.

- `tablo_next_files()`: the files, with the updated values.

## Details

The order is: `tablo_read()` reads the equations, `tablo_load()` adds
the data, `tablo_closure()` says which variables are given, and
`tablo_solve()` finds the others. `var_index()` gives the positions of a
variable in the solution, and `get_result()` its values.
`tablo_next_files()` gives the data for the next year of a dynamic
model.

`tablo_solve()` moves the levels in `m` to the new equilibrium, so load
the model again before another experiment.

## References

Harrison, W. J., and Pearson, K. R. (1996). Computing Solutions for
Large General Equilibrium Models Using GEMPACK. *Computational
Economics*, 9(2), 83-127.
[doi:10.1007/BF00123638](https://doi.org/10.1007/BF00123638)

## Examples

``` r
# Two markets with a demand and a supply curve
file <- tempfile(fileext = ".tab")
writeLines(c(
  'File GDATA; Set GOODS (food, cars);',
  'Coefficient (all,g,GOODS) SALES(g); Read SALES from file GDATA header "SALE";',
  'Variable (all,g,GOODS) p(g); Variable (all,g,GOODS) q(g); Variable (all,g,GOODS) tax(g);',
  'Update (all,g,GOODS) SALES(g) = p(g) * q(g);',
  'Equation DEMAND (all,g,GOODS) q(g) = -0.5 * [p(g) + tax(g)];',
  'Equation SUPPLY (all,g,GOODS) q(g) = 2 * p(g);'), file)
m <- tablo_load(tablo_read(file), list(GDATA = list(SALE = c(100, 50))))
given <- tablo_closure(m, "tax")
solution <- tablo_solve(m, given, list(at = var_index(m, "tax", "cars"), value = 10))
get_result(m, solution, "q")
#> goods
#>     food     cars 
#>  0.00000 -3.74065 
m$data$sales
#> [1] 100.00000  47.22091
```
