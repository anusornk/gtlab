# GTLab NEWS

## 0.4.0 (2026-12-09)

### Results change for data with missing scores

**If some scores in your data are missing, GTLab 0.4.0 reports different coefficients from 0.3.x for the same
file.** Version 0.3.x computed the coefficients with the harmonic mean of the observed numbers of levels;
0.4.0 uses the planned numbers of levels declared in the design, so the coefficients describe the
measurement procedure as designed and are usually higher. The variance components are unchanged.
To obtain the 0.3.x values, use `gt_gstudy(an, md, n_basis = "observed")`; the report's warnings also give
them. Complete data give the same results as before.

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
