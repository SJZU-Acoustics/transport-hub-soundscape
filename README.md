R code for reproducing the statistical analyses, figures and tables in [“Acoustic and Sound-Source Factors Associated with Perceived Pleasantness and Eventfulness in Transport-Hub Soundscapes”](https://www.mdpi.com/2075-5309/17/1/8) by Bin Wang, Lingling Zhang and Yuan Zhang, *Buildings* 17(1), 8 (2027). DOI [10.3390/buildings0004699441](https://doi.org/10.3390/buildings0004699441).

## Requirements

- R 4.5+ (developed and verified on R 4.5.3)

- CRAN packages: `tidyverse`, `readxl`, `patchwork`, `lme4`, `lmerTest`, `performance`, `psych`, `emmeans`

- Install:

  ```r
  install.packages(c("tidyverse", "readxl", "patchwork", "lme4", "lmerTest",
                     "performance", "psych", "emmeans"))
  ```

- No non-standard hardware is required. The original display items (A01–A15) take about one to two minutes on a normal desktop. The four modules added at revision (A17–A20) fit several thousand mixed models and take about two to three minutes more (a complete run took 3.7 minutes on an Apple M3 MacBook Air). A12, A17, A18 and A20 use `parallel::mclapply`, so they run single-threaded on Windows and are correspondingly slower there.

## Data

The analysis reads a single input: the Mendeley Data workbook
`P34_transport_hub_soundscape_data.xlsx`.

1. Download it from Mendeley Data, **DOI [10.17632/jyzgj67fjb](https://doi.org/10.17632/jyzgj67fjb)** (CC BY 4.0).
2. Place the `.xlsx` file in the `data/` folder (see `data/README.md`).

The workbook holds the analysis-ready chain of the listening experiment: the 2,116 observation-level ratings of 36 transport-hub recordings by 59 listeners on the eight ISO/TS 12913-2 attributes with their ISO-P/ISO-E coordinates, the participant roster, the 36-recording table of 24 ArtemiS acoustic indicators across the energy, psychoacoustic and temporal layers, the one-second indicator series, and the sound-source pick counts and shares with their three-class aggregation.

The 36 audio excerpts themselves are not part of the deposit. Every indicator used by the models is deposited, so nothing here needs the audio.

## File structure

- `run_all.R` — master script: runs every analysis module, then builds every manuscript display item.
- `code/load_data.R` — single data entry: maps each analysis table to its workbook sheet and reads it with `col_types = "text"` plus a CSV round-trip, so column types match the working pipeline exactly.
- `code/helpers.R` — shared data entry, the four indicator-layer definitions, and the crossed random-intercept model helpers used by every module.
- `code/a*.R` — the analysis modules: descriptives (A01), attribute reliability (A02), one-way ANOVA and post-hoc contrasts (A03), indicator–perception correlations (A04), null-model variance decomposition (A05), the adopted specifications and everything reported about them (A11), the exhaustive one-indicator-per-layer model grid (A12), the dimension-level anatomy of the adopted driver sets (A13), the pre-specified moderation and curvature tests (A14), leave-one-recording-out cross-validation (A15), the disjoint-listener-panel and compositional-form checks of the source shares (A17), the validation-scheme sensitivity, site hold-out, recording-deletion and grid checks (A18), the interval estimates for fixed effects, interaction terms and variance shares (A19), and the checks of the block design of the playback (A20).
- `code/build_figures.R` — Figures 1–5 and Supplementary Figures S1–S3.
- `code/build_tables.R` — Tables 1–3 and Supplementary Tables S1–S15 (LaTeX fragments).

## Usage

From the repository root:

```bash
Rscript run_all.R
```

Outputs are written to:

- `output/figures/` — Figures 1–5 and Supplementary Figures S1–S3 (PNG, 600 dpi)
- `output/tables/` — Tables 1–3 and Supplementary Tables S1–S15 (LaTeX fragments; `tab*.tex` main, `si_*.tex` supplementary; Table S10 is built from `si_order.tex` and `si_block_design.tex`)
- `output/<analysis id>/` — the full regenerated result tables of each analysis module

To keep the console log alongside the outputs:

```bash
Rscript run_all.R 2>&1 | tee output/run_log.txt
```

`output/` is produced at run time and is safe to delete. It also holds `_workbook_cache/`, the extracted workbook sheets; delete it to force a fresh read.

## Verification

Run against the deposited workbook, this pipeline reproduces the manuscript's display items **byte-identically**: all 8 figures and all 19 LaTeX table fragments match the values in the paper exactly. The original modules contain nothing random. Three of the revision modules draw random listener splits (A17), site resamples (A18) and parametric-bootstrap samples (A19) under fixed seeds set in the scripts, and the bootstrap runs serially, so their outputs also regenerate exactly. A20 enumerates all 720 block orders and draws nothing at random.

Workbook cells are capped at 15 significant digits, so the unrounded full-precision columns of a few module result tables differ from the working pipeline in their last digits. The largest such difference is 2.2e-5 on a Satterthwaite degrees-of-freedom value of about 32 (relative 7e-7), which propagates from a ~1e-15 input perturbation through the numerical derivatives of that estimator; every reported quantity is printed to far fewer digits and none of them moves.

## Notes

- Every module reads the deposited tables through `code/helpers.R` and writes only into its own `output/` folder. A18 also reads the A12 grid and the A15 summary, and A19 reads the A14 test table, so those three run after the modules they depend on; the others can be run individually and in any order.
- The two adopted models are crossed random-intercept models with listener and recording intercepts, fitted by ML for model comparison (AIC, likelihood-ratio tests) and by REML for the reported coefficients and variance components, with Satterthwaite degrees of freedom.
- The main models are built by a single-pass ordered screen over the four layers. A12 re-derives the optimum without that path dependence by fitting all 1,512 one-indicator-per-layer combinations per outcome; the two grid optima are reported as rows of Supplementary Table S3.
- A02 computes the attribute reliabilities in both orientations. The manuscript reports Cronbach's alpha and ICC(2,1) from the listener-as-case layout and the ICC(2,57) figures from its transpose, which is the inter-rater reliability of a recording's mean.
- False-discovery-rate control (Benjamini–Hochberg) is applied within the declared families of A13 and A14 and to the two second-share tests of A17; the correlation screen of Figure 3 is descriptive and carries no significance marks.
- The automatic screens of A18 are fixed rules (AIC plus a 1-df likelihood-ratio test at 0.05, or AIC alone for the temporal layer) applied inside every training fold. They do not reproduce the judgement-based choices of the original screen; they measure how much the selection step conditions the cross-validated prediction.

## License

Code in this repository is released under the MIT License (see `LICENSE`). The input data are archived separately under CC BY 4.0 at Mendeley Data (DOI as above).
