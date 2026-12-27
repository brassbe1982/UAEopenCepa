# Save a run, and load every saved run in a folder

Each run is one file, which holds everything that a report needs. The
scenarios that the app 'UAEopenCepApp' saves are the same files.

## Usage

``` r
save_run(run, folder)

load_runs(folder)
```

## Arguments

- run:

  Result of run_model()

- folder:

  Folder that holds the saved runs

## Value

`save_run()` gives the path of the file, invisibly. It stops when a run
with this name is already there. `load_runs()` gives a named list of
runs.

## Examples

``` r
folder <- tempfile("runs-")
save_run(example_result(), folder)
names(load_runs(folder))
#> [1] "Free trade between Alba and Boreal"
```
