# Selective birthweight recording in the Nigeria Demographic and Health Surveys

This repository reproduces the corrected four-round analysis of numeric birthweight recording and low birthweight among live births in the 0–23 months preceding the Nigeria Demographic and Health Surveys. The working analysis uses 74 state-by-residence strata in 2008. Commit b97d6c050a8ef740e5fed3c33c69c71144b1167b preserves the earlier implementation using 12 variance groups. Survey records, cluster identifiers, weights, fitted models, boundary archives and outputs remain in the authorised analysis environment.

## Inputs and software

Obtain authorised access to the Nigeria 2008, 2013, 2018 and 2024 children’s (KR) SPSS recodes through [The DHS Program](https://dhsprogram.com/data/available-datasets.cfm). Preserve each file’s original row order. Within an input directory, keep exactly one matching KR file per year under `data/unpacked/<year>/`. The source files used were NGKR53FL.SAV, NGKR6AFL.SAV, NGKR7BFL.SAV and NGKR8BFL.sav, respectively. SPSS file discovery is case-insensitive.

For map rendering and the optional spatial smoother, provide the wave-specific zipped subnational boundaries in the input directory under `shape files/`. The expected filenames begin with `Nigeria 2008 DHS`, `Nigeria 2013 DHS`, `Nigeria 2018 DHS` and `Nigeria 2024 DHS`. Each archive must include the 37 `shstate` units.

The completed run used R 4.6.1, glmnet 5.2, survey 4.5, data.table 1.18.6.1, haven 2.6.0, Matrix 1.7-6, jsonlite 2.0.0, INLA 26.08.07, ggplot2 4.0.4, sf 1.1-3, spdep 1.4-3, ggrepel 0.9.8, svglite 2.2.2 and ragg 1.5.2. The scripts use tidyselect, a Cairo-capable R graphics build and Python 3 (standard library). Follow the [R-INLA installation instructions](https://www.r-inla.org/download-install) for the spatial smoother.

## Re-estimating 2008 intervals in the original project

Source `run_2008_intervals.R` from Positron. The runner uses the original five folds and 1,000 bootstrap replicates, writes 2008 outputs into a fresh SAP output directory, and prints its path. It reads state (`sstate`) and residence (`v025`) for every 2008 KR record before restricting to an analysis domain. The same 74 strata feed direct and bootstrap interval estimation. The runner also updates the 2008 spatial fits that use the revised sampling variances.

## Running the four-round analysis

Run from the repository root in a fresh shell. Set `DHS_PROJECT_ROOT` to the input directory, or use the checkout itself when authorised inputs are present there. The first command restores the original randomised five-fold assignments locally. The small randomisation file supplies only the randomly assigned labels in first-appearance order and a file checksum per round. It contains no cluster or zone identifiers. The restoration script reads only the two required design columns, combines the labels with the local survey frame, and verifies the exact original per-round file digest before saving any assignment. A different recode version or ordering that changes these assignments is rejected.

```sh
export DHS_PROJECT_ROOT="/path/to/authorised/input-directory"
Rscript folds/restore.R "$DHS_PROJECT_ROOT" results/folds
Rscript analysis/03_birthweight_selection.R --mode=audit --output=results/audit
Rscript analysis/03_birthweight_selection.R --mode=run --bootstrap=1000 --spatial=true --fold-source=results/folds --output=results/corrected
```

The corrected analysis uses a decreasing penalty path ending at 0.001, validates the requested ridge solution against the numerical criteria, and refits the recording and outcome models in each stratified cluster bootstrap replicate. The seed is 20261203, with a round-specific offset for bootstrap evaluation. Outputs include survey-weighted recording coverage and complete-case estimates, cross-fitted adjusted national and state estimates, sensitivity analyses under alternative recording probability truncation and missingness assumptions, identification bounds, ridge fit diagnostics and state interval release flags. The run writes `INFERENCE_HOLD.txt` when some summaries fail the specified release checks. Keep individual failures visible and use the term-specific release column in the saved tables. Keep model objects, local fold files, bootstrap matrices and survey-linked outputs inside the authorised environment.

## Rendering the article figures from aggregate results

The figure scripts read saved aggregate estimates. They do not read birth records, fold assignments, fitted objects or bootstrap draws. Both scripts additionally use cowplot. From the repository root, supply the directory containing the corrected estimates and an output directory. The map script also requires the directory containing the four survey-specific DHS boundary ZIP files.

```sh
Rscript figures/recording_maps.R results/corrected "$DHS_PROJECT_ROOT/shape files" results/figures
Rscript figures/national_sensitivity.R results/corrected results/figures
```

The first command reads `recording_prevalence.csv` and writes `Figure_1.pdf`, `Figure_1.png` and the four-page `Supplementary_Figures.pdf`. Each year uses the same scale for birthweight recording. Each supplementary panel labels all 36 states and the Federal Capital Territory and gives the direct prevalence and interval where estimable. The map script uses the accompanying stratum support table to identify the variance design used for 2008. The second command reads the four `selection_estimates_YEAR.csv` tables and writes `Figure_2.pdf` and `Figure_2.png`. Figure 2 displays model-dependent national odds scenarios alongside unrestricted bounds.
