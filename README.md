# wpgsd <img src="man/figures/logo.png" align="right" width="120" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/Merck/wpgsd/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Merck/wpgsd/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/Merck/wpgsd/branch/main/graph/badge.svg)](https://app.codecov.io/gh/Merck/wpgsd?branch=main)
<!-- badges: end -->

Weighted parametric group sequential design (WPGSD) allows one to take advantage
of the known correlation structure in constructing efficacy bounds to control
family-wise error rate (FWER) for a group sequential design. Here correlation
may be due to common observations in nested populations, due to common
observations in overlapping populations, or due to common observations
in the control arm.

## Installation

Install the development version from GitHub.

```r
# install.packages("remotes")
remotes::install_github("Merck/wpgsd")
```

The example below uses changes on the development branch for #55. Until
those changes are merged, run `R CMD INSTALL .` from that checkout.

## Comparing two doses with a common control

Suppose the control arm is twice the size of each dose arm. For planned
allocation 1:1:2, proportional accrual of null information gives a
same-look correlation of 1/3. List the doses in hypothesis order and
the control last in `allocation`. The diagonal entries of the event
table are dose-plus-control totals. The off-diagonal entries count
the shared control once per pair.

```r
library(wpgsd)
arms <- data.frame(
  Population = c("Dose 1", "Dose 2", "Control"),
  Interim = c(100, 100, 200), Final = c(200, 200, 400)
)
event <- generate_event_table_cc(arms, c("Dose 1 vs. Control", "Dose 2 vs. Control"))
corr <- generate_corr(event, type = "common_control", allocation = c(1, 1, 2))

# Equal alpha weights and full transfer to the remaining hypothesis.
w <- c(.5, .5)
m <- matrix(c(0, 1, 1, 0), 2)
spend <- c(.005, .025)
set.seed(55)
bounds <- generate_bounds(type = 1, k = 2, w = w, m = m, corr = corr, cum_alpha = spend)
obs <- data.frame(Analysis = 1:2, H1 = c(.004, .20), H2 = c(.50, .001))
closed_test(bounds, obs)
adjusted_seq_p(obs, w, m, corr, k = 2, type = 1, cum_alpha = spend)$adjusted
```

At interim, H1 crosses its singleton boundary but misses the joint
boundary. At final, H2 crosses both its singleton and the joint boundary.
Both hypotheses now meet the requirements for rejection. H1's adjusted
sequential p-value is 0.020 because its interim crossing still counts.

The interim has half the planned information and spends 20% of the
one-sided alpha. The graph weights `w` split alpha between hypotheses.
The allocation weights describe how participants are randomized.

## A shared control and nested biomarker populations

Open `vignette("shared-control-nested", package = "wpgsd")` for a
fictional trial using the 14 hypotheses and 18 arrows from
[Figure S1 of the KEYNOTE-048 appendix](https://ars.els-cdn.com/content/image/1-s2.0-S0140673619325917-mmc1.pdf#page=10).
The example uses `gMCPLite` with new alpha allocations and transfer
probabilities, simulates a cohort with `simtrial` and compares blockwise
WPGSD with weighted Bonferroni. Progression-free survival is tested once
at interim and overall survival at interim and final. The OS sample size
section uses `gsDesign2` to compare power for each population with the
probability of success in all three. All data are simulated.

## Choosing inputs

| Input | Interpretation |
| --- | --- |
| Overlapping or nested populations | Use `generate_corr(event)` with cumulative totals and all pairwise shared counts, including zeros. |
| Common control | Specify `type = "common_control"`. Omit `allocation` if relative arm information varies across analyses and supply cumulative null information by arm. |
| Correlations | Retain matrix labels or pass a `CorrelationMatrix` directly. For unlabeled matrices with multiple hypotheses and analyses, give `corr_order = "analysis"` or `"hypothesis"`. |
| Spending | Type 0 uses weighted Bonferroni, type 1 a fixed cumulative schedule, type 2 a common spending function and type 3 separate spending with parametric adjustment. |
| Inactive tests | Zero indicates no test. `NA` in a boundary table marks a hypothesis outside that intersection. |
| Observations | Supply finite nominal p-values for every hypothesis at every observed analysis, starting at 1. A missing observation is an error. |

## Scope

The shared-control model assumes independent arm increments. A fixed
allocation approximation for survival trials assumes comparable hazards
and follow-up under the null. Counts for mixed contrasts alone cannot
determine their signed correlations. For such designs supply an
independently derived, labeled correlation matrix. Validate the model
and numerical precision for the intended trial before using the results.

## References

Anderson, K. M., Guo, Z., Zhao, J., & Sun, L. Z. (2022).
A unified framework for weighted parametric group sequential design.
_Biometrical Journal_, 64(7), 1219--1239.

BibTeX entry:

```
@article{anderson2022unified,
  title     = {A unified framework for weighted parametric group sequential design},
  author    = {Anderson, Keaven M and Guo, Zifang and Zhao, Jing and Sun, Linda Z},
  journal   = {Biometrical Journal},
  volume    = {64},
  number    = {7},
  pages     = {1219--1239},
  year      = {2022},
  publisher = {Wiley Online Library}
}
```
