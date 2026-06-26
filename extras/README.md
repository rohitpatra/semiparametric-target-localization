# extras/ — supporting code (not used for any chapter figure)

This material is kept for completeness and to aid future work. **None of it is
required to reproduce any figure or table** in the chapter.

### `cpp_estimators/`
A faster C++ implementation (via `Rcpp`) of the score / efficient-score
criteria and the profiled isotonic loss, plus an EDR/PLSE driver:

* `SSE.cpp`, `ESE.cpp` — simple-score and (smoothed) efficient-score criteria.
* `computeCrite.cpp` — shared criterion computation.
* `EDR-PLSE.R` — R driver that calls the compiled criteria.

These mirror the pure‑R routines in `R/estimators.R` but run much faster; they
were used for exploratory timing/efficiency comparisons.

### `tracking/`
Prototype code for the **moving‑target** extension discussed in the chapter's
concluding remarks (combining attenuation estimates across time points to track
a target). It is research‑in‑progress and not part of the published results.

* `TrackingFunctions.R`, `Functions.R` — estimator helpers for the time series.
* `Moving_data.R`, `Moving_dat_dim1.R` — simulation drivers.
