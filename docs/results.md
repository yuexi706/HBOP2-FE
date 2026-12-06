# Independently generated results

Compatible primary error: 0.099412 vs 0.095683; power: 0.866070 vs 0.839265; alternative E(N): 51.07 vs 42.95 (HBOP2-FE vs fixed-null BOP2-FE). Greater power accompanies greater patient use; these results do not establish efficiency dominance.

At target nulls 0.35 and 0.40, primary HBOP2-FE go probabilities are 0.3260 and 0.6340. Fixed-null BOP2-FE also inflates. Calibration controls only the compatible null; it does not guarantee control under comparator drift.

With ECA 174/637, planning null exactly 174/637 and gain 0.20, N=60 errors are 0.088433 and 0.098930, powers 0.963203 and 0.960262, and alternative E(N) 33.91 and 32.25. The historical count correction and exact-null convention are separate changes from the source draft.

25 design objects, 186 scenario-design combinations, B=100,000 current trials each, 235 deterministic checks, 49 fixed manuscript claims and 1302 Monte Carlo metric comparisons passed. Probability intervals are Bonferroni 99% family Clopper-Pearson intervals. Mean-N intervals use a normal approximation with exact N variance, so the overall family diagnostic is approximate.

This is aggregate, fixed-ECA methodology. Priors are independent Beta(0.5,0.5); w=q*min(1,cap/n_h). The ECA informs the comparator only and is never resampled. Cap, q and case effect assumptions require clinical justification. Patient-level PS, new BOP2m/futility-only comparisons, expanded primary setting experiments, delayed outcomes and enrollment overshoot are not implemented research contributions. Numerical verification does not establish clinical transportability.
