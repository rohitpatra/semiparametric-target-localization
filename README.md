# Semi-Parametric Target Localization in Distributed Systems

Reproducibility code for

> **R. K. Patra, M. Banerjee, and G. Michailidis.**
> *A Semi-Parametric Model for Target Localization in Distributed Systems.*

This repository contains the `R` code that implements the two tuning‑parameter‑free
estimators studied in the chapter — the **Simple Score Estimator (SSCE)** and the
**Least Squares Estimator (LSE)** — together with the scripts that reproduce every
numerical result (Figures 1.1–1.12 and Table 1.1).

The model is
```
Y = eta_0(|theta_0 - X|^2) + epsilon,
```
where `theta_0` is the unknown target location and `eta_0` is an unknown
**non‑increasing** signal‑attenuation function estimated by isotonic regression
(no bandwidth / tuning parameter). The SSCE locates the target as a *zero crossing*
of a profiled score; inference uses the `m`‑out‑of‑`n` bootstrap.

---

## Quick start

The code was written for `R` (≥ 4.0). Install the dependencies once:

```r
install.packages(c(
  "Iso",         # pool-adjacent-violators isotonic regression (pava)
  "simest",      # fastmerge() helper for tied indices
  "boot",        # bootstrap utilities
  "ggplot2", "reshape2", "gridExtra", "dplyr",  # figures
  "jpeg", "raster", "plot.matrix",              # CAVIAR image handling
  "foreach", "doParallel"                       # optional parallel image scan
))
```

**Run every script from the repository root** (paths are relative to it), e.g.

```sh
Rscript simulations/fig1.2-1.4_scaled_variance/04_plot_figures.R
```

Generated figures are written to `simulations/figures/` and `realdata/figures/`.
For visual comparison, the exact figures that appear in the published chapter are
kept in [`reference_figures/`](reference_figures/).

This repository **bundles the precomputed intermediate data** (small simulation
summaries and the seed‑7 real‑data results), so each figure can be redrawn in
seconds without rerunning the heavy Monte‑Carlo / bootstrap pipelines. Each
figure's "from scratch" pipeline is also included and documented below.

---

## What reproduces what

`R` = run directly (fast, uses bundled data). `↻` = full pipeline (slow; regenerates
the bundled intermediate first).

| Figure / Table | Run this (from repo root) | Source data |
|---|---|---|
| **Fig 1.1** — score & loss, 1‑D model | `Rscript simulations/fig1.1_loss_smoothness/fig1.1_loss_smoothness.R` | self‑contained |
| **Fig 1.2** — scaled variance, `eta_0 = 5+(1+t/5)^-3` | `Rscript simulations/fig1.2-1.4_scaled_variance/04_plot_figures.R` | `simulations/data/SumerizeddataCollectedfile_20May07.Rdata` |
| **Fig 1.3** — scaled variance, `eta_0 = 5+exp(-t/4)` | (same script) | `simulations/data/SumerizeddataCollectedfile_20Mar20.Rdata` |
| **Fig 1.4** — scaled variance, `eta_0 = 5+(1-t/10)·1` | (same script) | `simulations/data/SumerizeddataCollectedfile_20Mar20.Rdata` |
| **Fig 1.5** — bootstrap KDE of `theta_1` | `Rscript simulations/fig1.5_bootstrap_density/02_plot.R` | `simulations/data/BootTotalpoly2…n1200rep800seed4.RData` |
| **Fig 1.6** — empirical coverage, wild vs `m`‑of‑`n` | `Rscript simulations/fig1.6_coverage/03_plot.R` | `simulations/data/CompareBootTotalCollectedfile_20Aug{5,9}.Rdata` |
| **Table 1.1** — `n·var` of LSE vs SSCE | `simulations/table1.1_lse_vs_ssce/` (see folder note) | `simulations/data/SumerizedEmulCollectedfile_20May07.Rdata` |
| **Fig 1.7** — frame 1380 intensity (RGB) | `Rscript realdata/01_detect_and_images.R` | `realdata/data/Walk1/` frames |
| **Fig 1.8** — background estimate `b(X)` | (same script) | `realdata/data/Walk1/background/` frames |
| **Fig 1.9** — centered frame 1380 | (same script) | `realdata/data/Walk1/` frames |
| **Fig 1.10** — detection + profiled score heatmaps | `Rscript realdata/02_plot_detection.R` | `realdata/results/Sample_100DetectedWalk1380seed7.RData` |
| **Fig 1.11** — input image + attenuation fits | (same script) | same + `realdata/data/Walk1/Walk1380.jpg` |
| **Fig 1.12** — `m`‑of‑`n` confidence ellipses | `Rscript realdata/04_collect_and_ellipse.R` | `realdata/results/Sample_100_July15_1380replic200.Rdata` |

### Running a pipeline from scratch

Each multi‑step folder is numbered `01_… 02_… 03_… 04_…`; run them in order.
The `01_*`/`02_*`/`03_*` steps were executed on a cluster by sweeping the variable
`in_seed` over a grid (each script documents the sweep at its top); a single
`in_seed` is one replication batch. The committed `04_*` plotting step and the
bundled summaries let you skip straight to the figures.

* **Figs 1.2–1.4:** `01_run_simulation.R` → `02_collect.R` → `03_summarize.R` → `04_plot_figures.R`
* **Fig 1.5:** `01_run_bootstrap.R` → `02_plot.R`
* **Fig 1.6:** `01_run_coverage.R` → `02_collect.R` → `03_plot.R`
* **Table 1.1:** `01_run.R` → `02_collect.R` → `03_summarize.R`
* **Figs 1.7–1.12 (real data):** `01_detect_and_images.R` (writes the seed‑7 detection)
  → `02_plot_detection.R`; and `03_replication_detect.R` (×200 seeds) → `04_collect_and_ellipse.R`.

---

## Repository layout

```
R/                          core, reusable estimator code
  estimators.R              SSCE / LSE / NLSE optimizer (sensor.est), profiled loss,
                            wild + m-out-of-n bootstrap (Boot.Sensor)   [simulations]
  estimators_image.R        image grid score search (object_finder), sensor.optim/LSE [real data]
  datagen.R                 simulation data generator (attenuation/covariate/error grid)
simulations/
  fig1.1_loss_smoothness/   Figure 1.1
  fig1.2-1.4_scaled_variance/  Figures 1.2–1.4
  fig1.5_bootstrap_density/    Figure 1.5
  fig1.6_coverage/             Figure 1.6
  table1.1_lse_vs_ssce/        Table 1.1
  data/                     bundled simulation summaries (read by the plot steps)
  data/raw/                 per-replication outputs land here when you run 01_* (gitignored)
  figures/                  generated figures (gitignored)
realdata/
  data/Walk1/               CAVIAR "Walk1" frames (bundled — see realdata/data/README.md)
  results/                  bundled seed-7 detection + 200-replication aggregate
  figures/                  generated figures (gitignored)
  01_detect_and_images.R … 04_collect_and_ellipse.R
reference_figures/          the 12 figures exactly as they appear in the chapter
extras/                     NOT used for any chapter figure (kept for completeness):
  cpp_estimators/           a faster C++ score/efficient-score implementation
  tracking/                 prototype code for the moving-target extension
```

---

## Data provenance

The real‑data example uses the **"Walk1"** sequence from the
[CAVIAR project](http://homepages.inf.ed.ac.uk/rbf/CAVIAR/) (EC project
IST‑2001‑37540), wide‑angle CCTV footage of the INRIA Labs lobby in Grenoble.

The frames were originally distributed at
`http://groups.inf.ed.ac.uk/vision/CAVIAR/CAVIARDATA1/Walk1/Walk1_jpg.tar.gz`,
**which is no longer reachable.** To keep the analysis fully reproducible, the
frames needed for this chapter are bundled in
[`realdata/data/Walk1/`](realdata/data/Walk1/) (the empty‑lobby background frames
in `background/`, and the analyzed frame `Walk1380.jpg`). See
[`realdata/data/README.md`](realdata/data/README.md) for attribution and terms.

---

## Notes & known limitations

* **Real‑data seed.** The chapter's real‑data figures use a `100×100` random
  subsample drawn with **seed 7**; `realdata/01_detect_and_images.R` sets
  `in_seed <- 7` so its saved detection matches the bundled `…seed7.RData`
  consumed by the downstream plots.
* **Table 1.1.** As committed, the emulation pipeline sweeps the noise standard
  deviation at fixed `n`, whereas Table 1.1 reports `n·var` across sample sizes
  `500…15000` at `sd = 0.1`. The published numbers were read from the summary
  after reparameterizing the sweep to sample size; the numeric routines are
  unchanged. See `simulations/table1.1_lse_vs_ssce/`.
* **Runtime.** The per‑pixel score search (real data) and the 800‑replication
  bootstraps are minutes‑to‑hours jobs; this is why the intermediate results are
  bundled.

---

## Citation

```bibtex
@incollection{patra_semiparametric_localization,
  author    = {Patra, Rohit K. and Banerjee, Moulinath and Michailidis, George},
  title     = {A Semi-Parametric Model for Target Localization in Distributed Systems},
  booktitle = {(book title)},
  publisher = {(publisher)},
  year      = {(year)}
}
```

## License

Code in this repository is released under the MIT License (see [LICENSE](LICENSE)).
The bundled CAVIAR frames are © the CAVIAR project and are redistributed for
research reproducibility under the project's terms; see
[`realdata/data/README.md`](realdata/data/README.md).
