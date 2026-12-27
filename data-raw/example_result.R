# Makes inst/extdata/example_result.rds, the run that example_result() gives.
# Run it from the package folder after a change to the model or the invented economy.
economy <- UAEopenCepa::example_dataset(years = 2025:2032)
quiet <- function(...) NULL
baseline <- UAEopenCepa::add_range(UAEopenCepa::run_baseline(economy, 2025:2032, progress = quiet), economy, quiet)
cuts <- rbind(UAEopenCepa::tariff_schedule("boreal", "alba", start = 2026, phase_in = 3),
              UAEopenCepa::tariff_schedule("alba", "boreal", start = 2026, phase_in = 3))
run <- UAEopenCepa::run_model(economy, baseline, cuts, "Free trade between Alba and Boreal", progress = quiet, range = TRUE,
                              about = "All tariffs between the two are removed in three equal steps from 2026.")
folder <- tempfile("run-")
file.copy(UAEopenCepa::save_run(run, folder), "inst/extdata/example_result.rds", overwrite = TRUE)
