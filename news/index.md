# Changelog

## UAEopenCepa 1.0.3

- The tests of reports are skipped where the suggested packages for
  reports are not installed.
- The examples of
  [`run_baseline()`](https://brassbe1982.github.io/UAEopenCepa/reference/run_baseline.md)
  and
  [`run_model()`](https://brassbe1982.github.io/UAEopenCepa/reference/run_model.md)
  are shorter.

## UAEopenCepa 1.0.2

- [`related_publications()`](https://brassbe1982.github.io/UAEopenCepa/reference/related_publications.md)
  lists related work by the author, with DOI links.
- [`build_getabd_dataset()`](https://brassbe1982.github.io/UAEopenCepa/reference/build_getabd_dataset.md)
  has the argument `receipts`: income from abroad that GTAP’s data leave
  out. Use it to compare a dataset with state-held assets fairly with
  one without them.
- [`solve_sets()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
  with more than one core failed with “object not found”. Corrected.

## UAEopenCepa 1.0.1

- [`method_name()`](https://brassbe1982.github.io/UAEopenCepa/reference/platform-helpers.md),
  [`label()`](https://brassbe1982.github.io/UAEopenCepa/reference/platform-helpers.md)
  and
  [`display()`](https://brassbe1982.github.io/UAEopenCepa/reference/platform-helpers.md)
  pass on an error from their arguments as it is. In a Shiny app, a
  screen that waited for a choice was reported as an error.

## UAEopenCepa 1.0.0

First release as a package of its own. Until version 0.21.0, its
functions were part of ‘cepaplatform’, together with the screens that
are now in ‘UAEopenCepApp’.

- The country under study is a setting. The United Arab Emirates is the
  supplied example.
- [`example_dataset()`](https://brassbe1982.github.io/UAEopenCepa/reference/example_dataset.md)
  gives a small invented economy, so that every main function can be
  tried without other data.
  [`example_result()`](https://brassbe1982.github.io/UAEopenCepa/reference/example_result.md)
  is a finished run of it.
- GETAB-D runs with or without migrant workers and state-held assets.
- [`estimate_trade_response()`](https://brassbe1982.github.io/UAEopenCepa/reference/estimate_trade_response.md)
  and
  [`estimate_investor_response()`](https://brassbe1982.github.io/UAEopenCepa/reference/estimate_trade_response.md)
  estimate how strongly trade and foreign investment respond to duties
  and taxes.
- [`parameter_sets()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md),
  [`solve_sets()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
  and
  [`result_range()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
  show how far results depend on uncertain responses.
- [`score_forecasts()`](https://brassbe1982.github.io/UAEopenCepa/reference/score_forecasts.md)
  compares forecasts with what happened.
- Results with the data of version 0.21.0 are the same as before, for
  all three models.
- In
  [`closure_choice()`](https://brassbe1982.github.io/UAEopenCepa/reference/closure_choice.md),
  `labour = "country"` replaces `"uae"`, which still works.
