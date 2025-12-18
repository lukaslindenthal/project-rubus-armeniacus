## Rubus armeniacus – Project Code

This repository contains the R scripts used to analyse occurrence patterns of *Rubus armeniacus* and its companion vegetation in the study area (grid-based sampling design).

### Repository structure

- `data/`  
  Input datasets (CSV)
- `scripts/`  
  Analysis scripts and small helper functions
- `outputs/`  
  Figures and exported tables created by the scripts

### Data inputs

FOr the analysis to run it expects the following files in `data/`:

- `RubusArmeniacus_data_complete.csv`  
  Main dataset used for the occurrence analysis (presence/absence + predictors).
- `RubusArmeniacus_data_species.csv` (or similarly named species file)  
  Species list per plot (comma-separated), used for companion species summaries and PERMANOVA.

### Scripts

#### `scripts/Rubus_analysis.R`
Main analysis of the project on *R. armeniacus*:
- cleans predictors (e.g., converts “Klasse 1–5” to ordered factors),
- creates descriptive summaries and simple presence/absence plots,
- produces dotplots with confidence intervals,
- fits a logistic regression (binomial GLM).

Outputs are written to `outputs/` (PNG figures).

#### `scripts/Rubus_analysis_species.R`
Companion species analysis for plots with *R. armeniacus*:
- converts the raw species column to long format,
- computes companion species frequencies and exports barplots,
- builds a community matrix and runs PERMANOVA (Jaccard, presence/absence),
- runs dispersion checks (`betadisper`) to support interpretation.

Outputs are written to `outputs/` (PNG figures)

#### `scripts/functions.R`
Small helper functions shared across scripts  
Both analysis scripts load this file via:

```r
source("scripts/functions.R")
