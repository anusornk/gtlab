# Validating GTLab against reference programs

GTLab re-implements the method of EduG; it uses no EduG code. Agreement with an independent program is the strongest evidence that the numbers are right, so please run these steps before you cite results.

## Step 1: let GTLab produce its numbers
    Rscript validation/run_validation.R
This writes `validation/gtlab_results.csv` (58 rows: 12 bundled examples, every source of variance) and `validation/reference_template.csv`.

## Step 2: run the same designs in a reference program
Use the data in `examples/<name>/data.txt` and the design in `examples/<name>/setup.txt` (facet names, labels, levels, universe sizes, measurement design).

| Reference program | Good for |
|---|---|
| EduG 6.1 (Windows) | all 12 examples, including fixed and finite facets and Coef_G |
| urGENOVA | random-effects variance components of crossed and nested designs |
| GENOVA / mGENOVA | balanced crossed designs |
| R `gtheory` (archived from CRAN on 2025-03-24; install from the CRAN archive) | variance components and D-study coefficients of random and mixed designs |

Copy the numbers into `reference_template.csv` (columns `ref_SS`, `ref_MS`, `ref_var_random`, `ref_var_corrected`, `ref_coef_rel`, `ref_coef_abs`; leave blank what the program does not report) and save it as `validation/reference_filled.csv`.

## Step 3: compare
    Rscript validation/compare.R          # tolerance 0.0005
    Rscript validation/compare.R 0.00005  # stricter
It lists every value that differs by more than the tolerance and ends with PASS or FAIL.

## What to expect
* Sums of squares, mean squares and random-model components should match to the printed precision.
* EduG's "corrected" components and Coef_G for fixed or finite facets follow the Cardinet convention; Brennan's mixed-model formulas coincide for the bundled examples (see the Brennan 2001 test in `tests/test_core.R`).
* If a number differs, send the example name, the source and both values; it is far more useful than "it looks different".

## Missing scores (REML and Henderson's Method 1)
No other G theory program has yet been run on incomplete data from these examples. The estimators are verified internally (`tests/test_unbalanced.R`): both equal the ANOVA estimates on complete data (REML when no ANOVA estimate is negative); REML agrees with a direct maximization of the restricted likelihood; and in 150 random designs with 5-70% of scores missing, REML reached the likelihood maximum in every case that could be fitted (`replication/replication.R`, Section 5.5). To cross-check externally, delete cells from a bundled example and fit the same random model with `lme4::lmer` (REML) or urGENOVA; REML estimates should agree closely, Henderson's Method 1 estimates only approximately, because they are different estimators.
