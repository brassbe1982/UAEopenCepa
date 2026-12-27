# Small functions that the app 'UAEopenCepApp' shares with the reports

They give names, notes and formatted figures for a page or a table. They
can change without notice, so use the documented functions in your own
scripts.

## Usage

``` r
closure_rules(country = "UAE")

in_text(country)

CLOSURE_TITLES

closure_of(run)

method_name(run)

label(dataset, x)

run_dataset(runs)

mixed_data(runs)

own_grouping(dataset)

grouping_sentence(run)

series_names(runs)

and_list(x)

models_note(runs)

REGION_MEASURES

measure_info(id)

display(run, x)

run_regions(run)

agreement_regions(run)

format_effect(measure, percent, change)

format_amount(x, unit)

CHART_COLOURS

gdyn_from_source(source, mapping, dataset, baseline, statements)

mapping_of(x)

group_codes(labels, taken = character())

dataset_from_source(
  source,
  mapping,
  model,
  name,
  note = "",
  country = c(uae = "UAE")
)

LEVELS

services_of(x)

level_about(k, source, goods, services, investment, start, phase_in)

level_parts(schedules, services_here = services_of(NULL))

level_sets(runs)

LEVEL_MEASURES

level_effects(set, region, measures = LEVEL_MEASURES)

RESPONSES_NOTE

assets_note(runs, region, year)

with_the(place)

format_change(x)

fdi_notes(runs)

FDI_MISSING

FDI_CAUSES

causes_in(d)

shown_causes(d)

by_sector(run)

NO_SECTORS

fdi_totals(run, region, side, year, by = "partner", partners = NULL)

fdi_table(totals, names, first, basis = NULL)

fdi_basis(run, region, side, partners)

range_table(run, region, year)

run_id(name)

MODELS

has_own_fdi(x)

country_of(x)

model_name(x)

solutions_needed(
  dataset,
  schedules,
  years,
  link,
  closure = closure_choice(),
  range = FALSE
)

change_label(measure, cut)

split_schedules(schedules)

check_schedules(schedules, dataset, years)

without_tariff(dataset, changes)
```

## Format

An object of class `character` of length 3.

An object of class `character` of length 17.

An object of class `character` of length 4.

An object of class `data.frame` with 4 rows and 3 columns.

An object of class `character` of length 9.

An object of class `character` of length 1.

An object of class `character` of length 1.

An object of class `character` of length 4.

An object of class `character` of length 1.

An object of class `character` of length 3.

## Arguments

- baseline, basis, by, change, changes, closure, country, cut, d,
  dataset, first, goods, id, investment, k, labels, link, mapping,
  measure, measures, model, name, names, note, partners, percent,
  phase_in, place, range, region, run, runs, schedules, services,
  services_here, set, side, source, start, statements, taken, totals,
  unit, x, year, years:

  Runs, regions, years and texts, as in the functions for reports

## Value

Texts, formatted numbers, tables or parts of a run, as their names say
