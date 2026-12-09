# GTLab NEWS

## 0.4.0 (unreleased)

### Bug fix: decision studies with one level of a facet

`gt_dstudy()` dropped every source that involves a facet when the decision study set that facet to one level
(for example one rater), because those sources then have no degrees of freedom; the coefficients came out too
high (1.000 for one rater with a fixed criteria facet). Sources now keep the status they had in the G study.
Decision studies with two or more levels of every facet were not affected.

### Real-data examples

Example 13 (32 essays scored by all 44 raters on four criteria) and example 14 (57 conference papers, 2 to 4 of
20 reviewers per paper) come from the R package immer (Robitzsch & Steinfeld; GPL >= 2); rebuild them with
`tests/make_examples_real.R`. When an example contains missing scores, the app ticks "Some scores are missing".

### Coefficients with missing scores: declared design and scores collected

With incomplete data, the results page, the warnings, the full report and the APA paragraph now give two
pairs of coefficients: one for the declared design (the numbers of levels in step 2) and one for the scores
actually collected (harmonic-mean numbers of observed levels; Brennan, 2001). When some facet of
generalization was observed, per object of measurement, at fewer than 75% of its declared levels (for example
2 of 8 raters per person), the paragraph leads with the coefficients for the scores collected and judges the
.80 benchmark on them, because the declared-design coefficients then describe a mean over levels that no one
received. In a simulation with 2 of 8 raters per person, the declared-design coefficients exceeded the
population values by .22 to .25 (`validation/simulation_sparse_raters.R`).

### Bootstrap with few raters

`gt_ci()` now resamples a crossed random facet with 2 to 4 levels when it is named in `facets` (in the app:
type PIR under Bootstrap in Advanced options). The automatic selection still uses facets with at least 5 levels.
In simulation with 2 to 4 raters, the default interval (persons and items) covered Phi in .85 to .955 of data
sets; resampling raters as well gave .95 to .97, with a conservative interval for E rho^2. The warning after
the analysis now suggests this.

### New validation

- `validation/simulation_raters.R`: coverage of the intervals with 2, 3 or 4 raters.
- `validation/simulation_sparse_raters.R`: Henderson's Method 1 and REML when raters are assigned.
- `validation/programs/04_agreement_check.R`: ICC and weighted kappa against the psych package.
- `validation/programs/output/phi_lambda/`: Phi(lambda) against GENOVA's DCUT option.

### Consistent function names

Every public function is now named `gt_<name>`; internal helpers start with a dot (`.gt_<name>`) and are
hidden from `ls()`. The old names still work: each warns once per session and calls the new function.

| Old name | New name |
|---|---|
| `agreement()` | `gt_agreement()` |
| `agreement_text()` | `gt_report_agreement()` |
| `apa_results()` | `gt_apa_results()` |
| `apa_facts()` | `gt_apa_facts()` |
| `llm_interpret()` | `gt_llm_interpret()` |
| `check_numbers()` | `gt_check_numbers()` |
| `check_statements()` | `gt_check_statements()` |
| `worker_interpret()` | `gt_worker_interpret()` |
| `grok_interpret()` | `gt_grok_interpret()` |
| `tidy_ai_text()` | `gt_tidy_ai_text()` |
| `read_scores()` | `gt_read_scores()` |
| `read_ss()` | `gt_read_ss()` |
| `read_wide_file()` | `gt_read_wide()` |
| `wide_to_long()` | `gt_wide_to_long()` |
| `build_report()` | `gt_report()` |
| `optimization_table()` | `gt_dstudy_table()` |
| `plot_optimization()` | `gt_plot_dstudy()` |
| `interpret_results()` | `gt_interpret()` |
| `citation_text()` | `gt_citation()` |

Internal helpers renamed (not for direct use): `ag_pick_rater` → `.gt_pick_rater`, `ag_icc` → `.gt_icc`, `ag_wkappa` → `.gt_wkappa`, `clean_lines` → `.gt_clean_lines`, `parse_universe` → `.gt_parse_universe`, `parse_design_text` → `.gt_parse_design_text`, `parse_options` → `.gt_parse_options`, `auto_options` → `.gt_auto_options`, `apa_design_phrase` → `.gt_apa_design_phrase`, `apa_estimator` → `.gt_apa_estimator`, `grok_prompt` → `.gt_llm_prompt`, `grok_post` → `.gt_llm_post`, `http_post_json` → `.gt_http_post_json`, `refs_plain` → `.gt_refs_plain`, `refs_html` → `.gt_refs_html`, `report_footer` → `.gt_report_footer`, `.apa_r` → `.gt_apa_r`, `.apa_v` → `.gt_apa_v`, `.src_name` → `.gt_src_name`, `.status` → `.gt_status`, `.f` → `.gt_fmt`, `gt_sources` → `.gt_sources`, `gt_norm_name` → `.gt_norm_name`, `gt_ss_raw` → `.gt_ss_raw`, `gt_ems` → `.gt_ems`, `gt_solve` → `.gt_solve`, `gt_whimbey` → `.gt_whimbey`, `gt_fpc` → `.gt_fpc`, `gt_cell_key` → `.gt_cell_key`, `gt_cnt` → `.gt_cnt`, `gt_effective_n` → `.gt_effective_n`.

### Other changes

* With missing scores, coefficients use the planned numbers of levels; `gt_gstudy(an, md, n_basis = "observed")` gives
  the coefficients of the incomplete scores (harmonic-mean numbers of levels), which the warnings also report.
* `gt_agreement(..., rater = )` names the rater facet explicitly; the app has a matching box under Advanced options.
* New validation: comparison with GENOVA, urGENOVA, GeneralizIT, lme4, and gtheory-app (`validation/programs/`),
  Henderson vs REML with Monte Carlo errors, ratio-bias check, bootstrap coverage with 500 resamples.
