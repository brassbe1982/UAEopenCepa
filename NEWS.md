# UAEopenCepa 1.0.3

* The tests of reports are skipped where the suggested packages for reports are not installed.
* The examples of `run_baseline()` and `run_model()` are shorter.

# UAEopenCepa 1.0.2

* `related_publications()` lists related work by the author, with DOI links.
* `build_getabd_dataset()` has the argument `receipts`: income from abroad that GTAP's data leave out.
  Use it to compare a dataset with state-held assets fairly with one without them.
* `solve_sets()` with more than one core failed with "object not found". Corrected.

# UAEopenCepa 1.0.1

* `method_name()`, `label()` and `display()` pass on an error from their arguments as it is. In a Shiny
  app, a screen that waited for a choice was reported as an error.

# UAEopenCepa 1.0.0

First release as a package of its own. Until version 0.21.0, its functions were part of
'cepaplatform', together with the screens that are now in 'UAEopenCepApp'.

* The country under study is a setting. The United Arab Emirates is the supplied example.
* `example_dataset()` gives a small invented economy, so that every main function can be tried
  without other data. `example_result()` is a finished run of it.
* GETAB-D runs with or without migrant workers and state-held assets.
* `estimate_trade_response()` and `estimate_investor_response()` estimate how strongly trade and
  foreign investment respond to duties and taxes.
* `parameter_sets()`, `solve_sets()` and `result_range()` show how far results depend on uncertain
  responses.
* `score_forecasts()` compares forecasts with what happened.
* Results with the data of version 0.21.0 are the same as before, for all three models.
* In `closure_choice()`, `labour = "country"` replaces `"uae"`, which still works.
