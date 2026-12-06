# HBOP2-FE: independent, self-contained implementation

This repository contains a new implementation of the aggregate-data HBOP2-FE model, derived from the manuscript equations. It runs using **R's standard library only**. There are no Git submodules, calls to another repository, external data downloads, package-install steps or machine-specific paths. Download this repository alone to reproduce it.

The implementation, calibration, simulation, tests and reporting code were written for this repository. Author-supplied manuscript fragments and reviewed reference numbers are included as text and fixed test data. See [independence and provenance](docs/independence.md). Mathematical methods and source data still require scholarly attribution.

## Run

Use R 4.4.1 and run these commands from this repository's root directory:

```sh
Rscript --vanilla scripts/check_independence.R
Rscript --vanilla tests/run_tests.R
Rscript --vanilla scripts/run_analysis.R
Rscript --vanilla scripts/verify_release.R
```

No package installation is required. Graphics output uses R's built-in PDF, SVG and Cairo PNG/TIFF devices. The default run uses **100,000 patient-level Bernoulli simulations per scenario-design combination**. A `--smoke` run uses 2,000, overwrites results, and is refused by the full release gate.

Open **results/report.html** locally after downloading and extracting the whole repository. Images use relative paths. [Chinese instructions](docs/start_zh.md) explain changes and PR review.

## Scientific settings

The primary completed ECA is 60/200 with planning null 0.30, gain 0.15, N=60 and looks 20/40/60. The case uses **174/637**, planning null exactly 174/637, gain 0.20 and candidate N=30/45/60. Case count correction and the exact-null planning convention are separate choices. The case is an illustrative planning exercise, not a patient-level reanalysis of KEYNOTE-042.

Each method is separately calibrated over 13,000 candidates. The default study contains 25 design objects, six primary and ten case scenarios, 12 cap/quality sensitivities and a tighter common-ceiling comparison. Calibration maximizes compatible power, then minimizes null E(N), maximizes null early futility, minimizes null early efficacy, then increases lambda/gamma/eta. Only ranking quantities are rounded to 12 decimals; feasibility uses the unrounded ceiling.

The new grid engine propagates all candidate state distributions in matrices and supports arbitrary increasing look schedules. Four-look and nonzero-margin behavior is tested; the default research study still uses three looks and margin zero. Scenarios are generated from their plan, including margin and gain. Clinical assumptions and plotting ranges must be reviewed when changing the configuration.

## Outputs

- **results/report.html**: complete report with nine figures and seven manuscript tables.
- **results/tables/**: full-precision results, decision rules, calibration and operating curves; seven CSV/LaTeX tables. LaTeX tables require `booktabs` and `graphicx`.
- **results/calibration/**: all candidates and feasibility flags for each design.
- **results/validation/**: numerical checks, independent MC comparisons, seeds, fixed manuscript-claim checks and machine-readable summary.
- **results/figures/**: font-embedded PDF, EPS/SVG, 300-dpi preview PNG and 1200-dpi LZW TIFF. Publication masters are 174 mm wide; the three-panel sensitivity figure is stacked to preserve lettering. Confirm final journal column size before typesetting.
- **results/figure_data/**: the source dataset for each figure. `Rscript --vanilla scripts/audit_figures.R` recomputes all curves and checks figure data, PDF font embedding and EPS output. Refresh the integrity manifest after re-rendering (`source("R/validation.R"); write_integrity_manifest()` in R).
- **results/analysis.rds**, **sessionInfo.txt**, **manifest.csv**: saved analysis, environment and file checksums.
- **manuscript/**: replacement LaTeX mapped to the original PDF sections, citations and a separate uncompleted extension protocol. The complete author LaTeX project is not included.

Validation uses analytical beta identities, reverse posterior integrals, exhaustive increment paths, sampled calibration-grid rows and independent patient simulation. Fixed reference numbers are stored in tests/reference_values.csv and are never regenerated from the result being checked. Seeds depend on design/scenario identifiers, not registry order; used seeds are checked for collisions.

MC probabilities use Bonferroni 99% family Clopper-Pearson intervals. Mean-N intervals use exact stopping-N variance with a normal approximation, so the family diagnostic is approximate. Failed diagnostics must be investigated; do not change seeds until they pass.

## Interpretation and limits

All repeated-trial results condition on the fixed, completed ECA. Higher compatible power can require more current patients. Neither method guarantees type I error control under historical-comparator drift. Equal ESS can yield identical posteriors, and unequal ESS can select identical integer policies. Zero borrowing leaves a random comparator prior; it is not the fixed-null method.

Patient-level PS estimation, new BOP2m/futility-only comparator studies, expanded primary baseline-rate/N/look experiments, delayed responses and enrollment overshoot remain outside the completed research. Numerical agreement does not establish clinical transportability or make the paper publication-ready by itself.

The code is MIT licensed. Author manuscript text and external publications retain their respective rights. No publication DOI or article acceptance is asserted.
