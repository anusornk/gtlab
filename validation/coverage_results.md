# Coverage of 95 % bootstrap intervals for Coef_G (simulation, GTLab 0.2.0)

Model: P x I, both facets random; sigma2(p) = 1.0, sigma2(i) = 0.5, sigma2(pi,e) = 1.2; coefficients for the number of items in the study.
400 simulated data sets per row, 200 bootstrap resamples per data set, percentile intervals, seeds fixed. Script: `validation/coverage_simulation.R`.
The nominal level is 0.95; with 400 replications the Monte Carlo standard error is about 0.011.

| Persons x Items | True rel / abs | Relative: persons only | Relative: persons + items | Absolute: persons only | Absolute: persons + items |
|---|---|---|---|---|---|
| 30 x 6   | 0.833 / 0.779 | 0.895 | 0.940 | 0.845 | 0.943 |
| 50 x 10  | 0.893 / 0.855 | 0.920 | 0.943 | 0.855 | 0.915 |
| 100 x 20 | 0.943 / 0.922 | 0.935 | 0.932 | 0.868 | 0.917 |

Reading: resampling persons only leaves out the sampling variability of the items, so the absolute coefficient (which carries the item variance) is covered 85-87 % of the time instead of 95 %. Resampling persons and items together comes close to nominal for the relative coefficient and is clearly better, though still slightly low, for the absolute coefficient. Only one design (P x I, random) was simulated; other designs are not validated.
