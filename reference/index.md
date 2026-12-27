# Package index

## Start here

- [`example_dataset()`](https://brassbe1982.github.io/UAEopenCepa/reference/example_dataset.md)
  : A small invented economy, to try the package without GTAP data
- [`example_result()`](https://brassbe1982.github.io/UAEopenCepa/reference/example_result.md)
  : A run of the invented economy, to try reports and tables

## Run an agreement

- [`fdi_schedule()`](https://brassbe1982.github.io/UAEopenCepa/reference/tariff_schedule.md)
  [`tariff_schedule()`](https://brassbe1982.github.io/UAEopenCepa/reference/tariff_schedule.md)
  [`trade_cost_schedule()`](https://brassbe1982.github.io/UAEopenCepa/reference/tariff_schedule.md)
  : More investment between two countries, for investment chapters
- [`run_baseline()`](https://brassbe1982.github.io/UAEopenCepa/reference/run_baseline.md)
  : Run the baseline: growth with no agreement
- [`print(`*`<cepa_run>`*`)`](https://brassbe1982.github.io/UAEopenCepa/reference/run_model.md)
  [`run_model()`](https://brassbe1982.github.io/UAEopenCepa/reference/run_model.md)
  : Run a trade agreement and compare it with the baseline
- [`closure_choice()`](https://brassbe1982.github.io/UAEopenCepa/reference/closure_choice.md)
  : Choose what adjusts in the economy
- [`fdi_link()`](https://brassbe1982.github.io/UAEopenCepa/reference/fdi_link.md)
  : How trade agreements change FDI
- [`agreement_levels()`](https://brassbe1982.github.io/UAEopenCepa/reference/agreement_levels.md)
  : Build the four levels of an agreement, S1 to S4
- [`level_checks()`](https://brassbe1982.github.io/UAEopenCepa/reference/level_checks.md)
  : Check that the four levels of an agreement behave as they should

## Results and reports

- [`level_table()`](https://brassbe1982.github.io/UAEopenCepa/reference/result-tables.md)
  [`responses_table()`](https://brassbe1982.github.io/UAEopenCepa/reference/result-tables.md)
  [`sector_table()`](https://brassbe1982.github.io/UAEopenCepa/reference/result-tables.md)
  [`results_table()`](https://brassbe1982.github.io/UAEopenCepa/reference/result-tables.md)
  : Tables of one run's results
- [`write_report()`](https://brassbe1982.github.io/UAEopenCepa/reference/write_report.md)
  : Write a report about saved runs
- [`save_run()`](https://brassbe1982.github.io/UAEopenCepa/reference/save_run.md)
  [`load_runs()`](https://brassbe1982.github.io/UAEopenCepa/reference/save_run.md)
  : Save a run, and load every saved run in a folder

## How far results can be trusted

- [`add_range()`](https://brassbe1982.github.io/UAEopenCepa/reference/add_range.md)
  : Add what is needed for a range of results to GETAB-D's baseline
- [`parameter_sets()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
  [`solve_sets()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
  [`result_range()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
  : How wide the results are, given what is not known about the
  responses
- [`estimate_trade_response()`](https://brassbe1982.github.io/UAEopenCepa/reference/estimate_trade_response.md)
  [`estimate_investor_response()`](https://brassbe1982.github.io/UAEopenCepa/reference/estimate_trade_response.md)
  : Estimate how strongly trade and direct investors respond
- [`score_forecasts()`](https://brassbe1982.github.io/UAEopenCepa/reference/score_forecasts.md)
  : Score forecasts of trade or investment against what happened

## Real data

- [`save_source()`](https://brassbe1982.github.io/UAEopenCepa/reference/build_dataset.md)
  [`load_source()`](https://brassbe1982.github.io/UAEopenCepa/reference/build_dataset.md)
  [`build_dataset()`](https://brassbe1982.github.io/UAEopenCepa/reference/build_dataset.md)
  [`read_source()`](https://brassbe1982.github.io/UAEopenCepa/reference/build_dataset.md)
  : Build a GTAP-RD dataset from the full GTAP 10 data base
- [`build_gdyn_dataset()`](https://brassbe1982.github.io/UAEopenCepa/reference/build_gdyn_dataset.md)
  : Build a GDyn dataset next to a GTAP-RD dataset
- [`build_getabd_dataset()`](https://brassbe1982.github.io/UAEopenCepa/reference/build_getabd_dataset.md)
  : Build a GETAB-D dataset next to those of GTAP-RD and GDyn
- [`load_dataset()`](https://brassbe1982.github.io/UAEopenCepa/reference/load_dataset.md)
  : Load a GTAP-RD model and its data
- [`read_mapping()`](https://brassbe1982.github.io/UAEopenCepa/reference/read_mapping.md)
  : Read the mapping from GTAP's regions and sectors to the model's
- [`check_grouping()`](https://brassbe1982.github.io/UAEopenCepa/reference/check_grouping.md)
  : Check a user's own regions and sectors
- [`check_accounts()`](https://brassbe1982.github.io/UAEopenCepa/reference/check_accounts.md)
  : Check that a dataset's accounts balance
- [`growth_from_ssp()`](https://brassbe1982.github.io/UAEopenCepa/reference/growth_from_ssp.md)
  : Yearly growth rates from SSP projections, for a baseline
- [`correct_uae_oil()`](https://brassbe1982.github.io/UAEopenCepa/reference/correct_uae_oil.md)
  : Correct where the UAE's crude oil goes in the GTAP 10 data for 2014

## Published tariff schedules

- [`schedule_from_lines()`](https://brassbe1982.github.io/UAEopenCepa/reference/schedule_from_lines.md)
  [`sector_flows()`](https://brassbe1982.github.io/UAEopenCepa/reference/schedule_from_lines.md)
  : Turn a product-level tariff schedule into cuts for the model
- [`join_schedules()`](https://brassbe1982.github.io/UAEopenCepa/reference/join_schedules.md)
  : Join the cuts of several countries that are one region in the model
- [`convert_schedules()`](https://brassbe1982.github.io/UAEopenCepa/reference/convert_schedules.md)
  [`published_agreements()`](https://brassbe1982.github.io/UAEopenCepa/reference/convert_schedules.md)
  [`published_cuts()`](https://brassbe1982.github.io/UAEopenCepa/reference/convert_schedules.md)
  : Convert a scenario's changes to other regions and sectors

## The solver

Read and solve any model written in the TABLO language.

- [`tablo_read()`](https://brassbe1982.github.io/UAEopenCepa/reference/tablo.md)
  [`new_memory()`](https://brassbe1982.github.io/UAEopenCepa/reference/tablo.md)
  [`tablo_load()`](https://brassbe1982.github.io/UAEopenCepa/reference/tablo.md)
  [`var_index()`](https://brassbe1982.github.io/UAEopenCepa/reference/tablo.md)
  [`tablo_closure()`](https://brassbe1982.github.io/UAEopenCepa/reference/tablo.md)
  [`tablo_solve()`](https://brassbe1982.github.io/UAEopenCepa/reference/tablo.md)
  [`get_result()`](https://brassbe1982.github.io/UAEopenCepa/reference/tablo.md)
  [`tablo_next_files()`](https://brassbe1982.github.io/UAEopenCepa/reference/tablo.md)
  : Read and solve a model written in the TABLO language

## Background

- [`related_publications()`](https://brassbe1982.github.io/UAEopenCepa/reference/related_publications.md)
  : Related publications by the author
