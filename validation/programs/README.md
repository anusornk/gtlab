# Comparison of GTLab with other G theory programs

This folder compares GTLab's numbers with five other programs on ten common data sets.

| Program | Version | What is compared |
|---|---|---|
| GENOVA (Brennan; CASMA, University of Iowa) | 3.1 (genova36.exe) | Variance components (complete data); coefficients, including fixed facets |
| urGENOVA (Brennan; CASMA) | 2.1 | Variance components, complete data and data with empty cells (Henderson-type analogous ANOVA) |
| GeneralizIT (Smith, Kline, and Kline 2025) | 0.1.2 (PyPI) | Variance components (ANOVA and Henderson's Method 1); coefficients |
| lme4 (Bates et al. 2015) | 1.1-35 | REML variance components |
| gtheory-app (Collares 2026) | 1.0.0 (Zenodo 10.5281/zenodo.20149608) | ANOVA columns (random, mixed, corrected); coefficients; REML through lme4 |

## Data sets

Built-in examples 01, 02, and 09 to 12 (complete data), and examples 09, 11, and 12 with 10% to 30% of
the scores deleted at random (`PIO_miss10` is the data set of Section 4.3 of the article). The seeds are
fixed in `01_make_inputs.R`.

## Steps

```
Rscript validation/programs/01_make_inputs.R          # data sets and control-card files
bash    validation/programs/02_run_genova.sh <dir>    # GENOVA and urGENOVA (Windows programs; wine on Linux/macOS)
python3 validation/programs/02_generalizit.py         # GeneralizIT (pip install generalizit)
Rscript validation/programs/03_compare.R <gtheory-app folder>
```

The output of GENOVA, urGENOVA, and GeneralizIT is kept in `output/`, so step 3 can be rerun without
those programs. `output/comparison.csv` lists every compared value; `output/comparison_summary.md`
gives the largest difference per data set and program; `output/comparison_condensed.md` is the table
used in the article.

## Results in brief

* Variance components agree to the precision each program prints: GENOVA 5e-8, urGENOVA 5e-6 (five
  decimals), GeneralizIT 5e-5 (four decimals), gtheory-app 6e-15, lme4 REML 1e-6.
* Coefficients agree, with fixed facets included, to 5e-6 with GENOVA and 4e-15 with gtheory-app. The
  one exception (4.3e-4, absolute coefficient of example 09) arises because GENOVA re-solves the
  expected-mean-square equations after setting the negative Items x Occasions estimate to zero, while
  GTLab sets negative estimates to zero only when it forms the error variances.
* GENOVA accepts one object of measurement, so the "SP/I" coefficients of example 12 are not compared.
* gtheory-app and GTLab book the highest-order term differently in the "mixed" and "corrected" columns
  when a facet is fixed (gtheory-app folds it into the interaction below it; GTLab keeps it apart), but
  the error variances and coefficients are identical.
* With one score per cell, gtheory-app 1.0.0 treats data with empty cells as balanced (its `is_balanced()`
  ignores empty cells) and prints balanced-data formulas in place of the REML values. The REML fit it
  makes with lme4 agrees with GTLab to 6e-5.
