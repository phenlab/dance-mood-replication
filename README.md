# Dance Mood Replication Pipeline
### Manuscript: Frontiers in Psychology MS1719704
*Mood changes of children and adolescents in dance classes: a prospective repeated-measures study*

## Overview
This repository contains the fully reproducible R analysis pipeline for the above manuscript, built on deidentified participant data.

## Structure
- `scripts/` — R scripts 00–08, run in sequence via `run_all.R`
- `data_deid/` — Deidentified input data
- `renv.lock` — Package versions for reproducibility

## Usage
Open RStudio, set working directory to project root, then:
```r
source("scripts/run_all.R")
```

## Requirements
R 4.5.2. Packages managed via renv.lock.

## Data Availability
Raw data are not publicly available due to IRB restrictions. 
Deidentified data are provided here to support pipeline reproducibility.
