# Figure review: numeric fidelity and submission preparation

Reviewed 6 December 2026 against the independent full run. The original draft set required font embedding, larger final-size legends, stronger monochrome distinctions and clearer figure explanations. These changes are implemented in R/presentation.R and checked in scripts/audit_figures.R.

All nine figure datasets are saved under results/figure_data/. The audit compares them to the saved analysis and recalculates every operating curve from the decision policies. The current maximum discrepancy is zero at stored precision. All 49 reviewed manuscript reference numbers also pass; this is separate from the visual-format checks.

| Figure | What was checked | Interpretation boundary |
|---|---|---|
| 1 | Primary exact go and E(N) curves versus saved policies | More power also costs more patients; no efficiency dominance |
| 2 | Target-to-treatment truth transformations for nulls and alternatives | Fixed history and rules; no recalibration at each drift value |
| 3 | All 12 cap/quality inputs, six scenarios and equivalent ESS values | Discrete policies cause plateaus; segments are visual guides |
| 4 | Full-grid attainable pairs, feasibility and selected policies | Axes shared; duplicate pairs collapsed, full candidates retained |
| 5 | All six case count-rule rows, including endpoints | Only apply to a trial that is still ongoing |
| 6 | Case curves use 174/637 and the exact planning-null convention | Planning illustration, not a patient-level clinical reanalysis |
| 7 | Exact/MC standardized errors, all combinations and formal intervals | The dashed +/-3 guides are not the family pass threshold |
| 8 | All four nominal/common-ceiling comparisons | A shared ceiling does not imply identical achieved alpha |
| 9 | All six separately calibrated method/N candidates | Only N=30/45/60 evaluated; no global minimum-N claim |

The updated publication masters use nominal 174 mm width (Cairo PDF MediaBox approximately 173.92 mm). Text was inspected in the PDFs at approximately 8.8--11 pt at that size, and every PDF font resource is embedded. Sensitivity panels are stacked to preserve lettering. Scenario line/point types and decision-region hatching retain distinctions in monochrome. PDF/EPS/SVG are vector outputs; TIFF is RGB, 1200 dpi and LZW compressed. PNG is a 300 dpi preview.

The target journal's [Statistics in Biosciences submission guidelines](https://link.springer.com/journal/12561/submission-guidelines), checked on the review date, request embedded vector fonts, readable final-size lettering, meaningful monochrome distinctions and figure captions outside the artwork. EPS output is supplied in addition to PDF and SVG. A 174 mm master is a layout choice, not a guarantee of the final journal's column width: if a 119 mm figure is required, regenerate the layout at that width rather than simply shrinking these files below the minimum lettering size. Recheck final placement, numbering and captions in the complete author manuscript.

The figures accurately represent this implemented conditional fixed-ECA study. They do not establish external validity, comparator-drift error control, patient-level PS adjustment or completeness of the proposed broader research. Figures 1/2/5/8 are candidates for the main text; the remaining figures can support or supplement the narrative depending on space and reviewer priorities.
