# Computational Models Gone Rogue

Code accompanying the manuscript *Computational Models Gone Rogue*.

## Overview

This repository contains the R code used to generate simulated datasets, fit computational models in Stan, perform posterior predictive checks (PPC), and generate analysis reports and figures reported in the manuscript.

## Reproducing the Results

Each simulation case has a dedicated end-to-end execution script in the root directory that runs from data simulation through model fitting, PPC/analysis, and report rendering:

* `run_case_1.R`: Case 1 (full feedback, diminishing learning rate, increasing choice determinism).
* `run_case_2.R`: Case 2 (partial feedback, diminishing learning rate, fixed choice determinism).
* `run_case_2_extras.R`: Case 2 full-observation controls (random, opposing, and non-hierarchical).
* `run_case_1b.R`: Case 1b (decaying observation count under full feedback).
* `run_case_2b.R`: Case 2b (decaying observation count under partial feedback).

To run all five cases sequentially with progress logging, execute:

`source("run_all.R")`

Rendered HTML reports are saved to `4. Results/` (e.g. `case_1_report.html`, `case_2_report.html`, etc.).

## Repository Structure

### Root Directory

* `Gone Rogue.Rproj`: RStudio project file for the repository.
* `run_case_1.R`, `run_case_2.R`, `run_case_2_extras.R`, `run_case_1b.R`, `run_case_2b.R`: Dedicated run scripts for each case.
* `run_all.R`: Sequentially executes all five dedicated run scripts.

### 1. Data Simulation

* `models.R`: Generative computational models (`Case_1`, `Case_2`, `Case_1b`, `Case_2b`, `Case_2_full_observation`).
* `functions.R`: Task simulation function `simulate_data`.
* `Simulated Data/`: Output directory for generated CSV datasets.

### 2. Model Fitting

* `setup.R`: Stan setup code and helper functions (`fetch_stan_data`, `fit_and_save`, `fit_and_bridge`).
* `Stan Models/`: Stan model specifications.
* `Fit Models/`: Saved Stan model fits and bridge-sampling RDS objects.

### 3. PPC

* `PPC1.R`: Posterior predictive checks for Case 1.
* `PPC2.R`: Choice-level posterior predictive checks for Case 2.
* `PPC2_PEs_and_updates.R`: Simulates trial-by-trial prediction errors and Q-value updates for Case 2.
* `RDS files/`: Saved simulation and PPC outputs.

### 4. Results

* `reports/`: Dedicated R Markdown reports for each case (`case_1_report.Rmd`, `case_2_report.Rmd`, `case_2_extras_report.Rmd`, `case_1b_report.Rmd`, `case_2b_report.Rmd`).
* `Figures/`: High-resolution figures exported during report rendering.
* HTML reports are generated here upon execution.
