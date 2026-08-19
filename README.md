# Area-level deprivation and referral-to-first-contact waiting times for suspected autism in England, 2025: an ecological study of routinely collected NHS data

[![Code: MIT](https://img.shields.io/badge/code-MIT-blue.svg)](LICENSE)
[![Data: OGL v3](https://img.shields.io/badge/data-OGL%20v3-brightgreen.svg)](data-raw/README.md#data-licensing)

> **Code and data use different licences.** The [MIT licence](LICENSE) covers
> only the original R code. The source data are not redistributed here; they
> remain subject to the Open Government Licence and their providers'
> attribution requirements. Reuse of generated data-derived outputs must also
> comply with those terms. GitHub's licence label describes the code licence,
> not the data licence. See the [source-data guide](data-raw/README.md) for
> details.

This repository contains the R code supporting an ecological study of 106
Sub-Integrated Care Board (Sub-ICB) Locations in England. The primary analysis
examines the association between area deprivation and the published median time
from referral for suspected autism to the first recorded attended care contact.
Secondary analyses examine child and adult waiting times, three all-age
open-referral outcomes, and six age-stratified open-referral outcomes during
2025. Child and adult prolonged-referral proportions use complete-case rounded
ASD16c/ASD16b and ASD16e/ASD16d ratios; four contact outcomes use published
ASD19e–h percentages. Disclosure-scenario and complete-panel analyses assess
the sensitivity of the age-stratified results. Joint child/adult models formally
compare the deprivation slopes for waiting time and the three open-referral
concepts, with nominal and Holm-adjusted interaction P values reported.

The study uses four non-overlapping quarterly waiting-time periods and 12
monthly open-referral cross-sections. It compares areas rather than individuals and
does not estimate individual socioeconomic inequalities or time to autism
diagnosis.

## Data and access

The analysis requires 12 publicly available aggregate files. These contain no
participant-level records and are excluded from Git. They comprise:

- six NHS England Autism Waiting Time Statistics CSV files covering the
  2024–25 and 2025–26 releases
- three Sub-ICB deprivation and geography CSV files from the
  [IMD 2025 Sub-ICB scores repository](https://github.com/SIRSAZOFDUCK/IMD2025_subICB_scores/tree/main)
- three Office for National Statistics population, ethnicity and rural–urban
  files

Follow [`data-raw/README.md`](data-raw/README.md) to download the fixed source
editions and place them under `data-raw/` using the required filenames and
directory structure. That guide records the source links and SHA-256 hash for
every input. `R/00_analysis_settings.R` stops before reading the data if a file
is absent or its hash differs from the edition used for this study.

No synthetic or example dataset is supplied. Complete numerical reproduction
therefore requires the 12 source files described in the guide. Code
availability does not override the providers' terms.

When reusing the source data or derived outputs, retain the required
attributions:

> Contains information from NHS England, licenced under the current version of
> the Open Government Licence.

> Contains public sector information licensed under the Open Government
> Licence v3.0. Source: Ministry of Housing, Communities and Local Government,
> English Indices of Deprivation 2025. © Crown copyright.

> Source: Office for National Statistics licensed under the Open Government
> Licence v.3.0.

The Sub-ICB deprivation scores are an independent derivation, not an official
MHCLG statistic. See the companion repository's
[data licence](https://github.com/SIRSAZOFDUCK/IMD2025_subICB_scores/blob/main/DATA_LICENCE.md)
for its full reuse conditions.

## Repository structure

```text
analysis_main.R          Runs the complete analysis in the required order
R/                       Numbered stages and shared model functions
data-raw/README.md       Explains how to obtain and place the 12 source files
LICENSE                  Applies the MIT licence to the original R code
renv.lock                Records the R and package environment
renv/activate.R          Activates the project-local package library
```

The entry point runs `R/00_analysis_settings.R` through
`R/09_tables_and_figures.R` in order. Stages 00–03 check and prepare the inputs;
stages 04–08 produce descriptive results, models, sensitivity analyses and
diagnostics; `R/06_age_slope_comparisons.R` performs the formal age-interaction
tests; and stage 09 creates the manuscript tables and publication figures. The two
unnumbered files in `R/` contain functions shared by the waiting-time and
open-referral models.

The analysis creates `data-derived/`, `logs/` and `output/` locally. Source
data, generated data, logs and outputs are all excluded from version control.

## Software requirements

The recorded analysis environment uses R 4.6.1. Exact package versions are in
`renv.lock`; a manually maintained package list is therefore unnecessary.
Restoring the environment requires an internet connection to download the
recorded packages.

RStudio is optional. The commands below use `Rscript` in a terminal.

## Reproducing the analysis

1. Download or clone the repository.
2. Obtain and place all 12 inputs exactly as described in
   [`data-raw/README.md`](data-raw/README.md).
3. In RStudio, open **Tools > Terminal > New Terminal**. Start in the directory
   containing the downloaded repository, then copy and paste this complete
   block into the **RStudio Terminal**, not the R Console:

```bash
git clone https://github.com/SIRSAZOFDUCK/2026Luckraft.git
cd 2026Luckraft
Rscript -e 'source("renv/activate.R"); renv::restore()'
Rscript analysis_main.R
```

If you already have the repository, open a terminal in its root directory and run the final two commands.

The run stops at the first failed source, analytical or output check. Successful
completion ends with `Analysis complete`. Results are written to `output/`,
reproducible intermediate datasets to `data-derived/`, and provenance,
sample-flow and model-check records to `logs/`.

Run the analysis in a fresh clone or check the generated directories before
reuse: the scripts create missing directories but do not delete files left by
an earlier run.

## Outputs and manuscript mapping

Generated filenames retain their pipeline numbering, which is not always the
same as their final position in the paper. The mapping below follows the current
manuscript display order.

### Main manuscript

| Manuscript item | Script | Generated file |
|---|---|---|
| Table 1: area characteristics | `R/09_tables_and_figures.R` | `output/table1_manuscript.csv` |
| Figure 1: observed waiting time | `R/09_tables_and_figures.R` | `output/figures/figure2_raw_waiting_time.png` and `output/figures/figure2_raw_waiting_time.pdf` |
| Table 2: primary and secondary age-specific waiting-time models | `R/09_tables_and_figures.R` | `output/table2_waiting_time_models.csv` |
| Figure 2: continuous predicted waiting time across the observed IMD range | `R/05_waiting_time_models.R` and `R/09_tables_and_figures.R` | `output/figures/figure3_predicted_waiting_time.png`, `output/figures/figure3_predicted_waiting_time.pdf`, `output/figures/figure3_predicted_waiting_time_source.csv`, and `output/figures/figure3_predicted_waiting_time_imd_rug.csv` |
| Table 3: all-age and age-stratified open-referral models | `R/09_tables_and_figures.R` | `output/table3_backlog_models.csv` |

### Additional generated candidate figures

| Candidate item | Script | Generated file |
|---|---|---|
| Waiting-time main-effects forest plot | `R/09_tables_and_figures.R` | `output/figures/figure4_waiting_time_forest.png`, `output/figures/figure4_waiting_time_forest.pdf`, and `output/figures/figure4_waiting_time_forest_source.csv` |
| Recorded open-referral outcomes forest plot | `R/09_tables_and_figures.R` | `output/figures/figure5_open_referral_forest.png`, `output/figures/figure5_open_referral_forest.pdf`, and `output/figures/figure5_open_referral_forest_source.csv` |

### Supplementary material

| Manuscript item | Script | Generated file |
|---|---|---|
| Table S1: sensitivity analyses, including age-stratified rounded-count 0/2/4, complete-case and balanced-panel checks | `R/09_tables_and_figures.R` | `output/table4_sensitivity_analyses.csv` |
| Table S2: missingness comparison for waiting-time and open-referral panels | `R/09_tables_and_figures.R` | `output/table_s1_missingness_comparison.csv` |
| Table S3: contacted-referral counts | `R/09_tables_and_figures.R` | `output/table_s2_contact_count_summary.csv` |
| Table S4: national context, including published age-stratified ASD19e–h percentages | `R/09_tables_and_figures.R` | `output/table_s3_national_context.csv` |
| Table S5: formal child-versus-adult deprivation-slope comparisons | `R/06_age_slope_comparisons.R` and `R/09_tables_and_figures.R` | `output/table_s5_age_slope_comparisons.csv`; complete numerical results are in `output/age_slope_comparison_results.csv` |
| Figure S1: availability of all 12 modelled outcomes | `R/09_tables_and_figures.R` | `output/figures/figure1_outcome_availability.png`, `output/figures/figure1_outcome_availability.pdf`, and `output/figures/figure1_outcome_availability_source.csv` |
| Figure S2: residuals versus fitted values | `R/08_model_diagnostics.R` | `output/diagnostics/primary_residuals_vs_fitted.png` |
| Figure S3: residual Q-Q plot | `R/08_model_diagnostics.R` | `output/diagnostics/primary_qq.png` |
| Figure S4: functional-form assessment | `R/08_model_diagnostics.R` | `output/diagnostics/primary_functional_form.png` |
| Figure S5: cluster-level influence | `R/08_model_diagnostics.R` | `output/diagnostics/primary_cluster_dfbeta.png` |
| Figure S6: observed versus fitted values for nine central open-referral outcomes | `R/08_model_diagnostics.R` | `output/diagnostics/backlog_observed_vs_fitted.png` |
| Figure S7: adjusted-model covariate correlations | `R/08_model_diagnostics.R` | `output/diagnostics/adjusted_covariate_correlations.png` |
| Figure S8: child-to-adult comparison of deprivation slopes | `R/06_age_slope_comparisons.R` and `R/09_tables_and_figures.R` | `output/figures/figure_s8_age_slope_comparisons.png`, `output/figures/figure_s8_age_slope_comparisons.pdf`, and `output/figures/figure_s8_age_slope_comparisons_source.csv` |

The CSV files are the authoritative table outputs. The R pipeline does not
create formatted `.xlsx` publication workbooks; those presentation copies must
be produced and checked against the CSV files separately if required for
submission.

## Authors

**Ben Luckraft** and **Saran Shantikumar**, University of Warwick.
August 2026

The R code was reviewed, cross-checked and reorganised into a clear sequence of scripts with assistance from [Claude Code](https://claude.com/claude-code) (Anthropic) and [Codex](https://openai.com/codex/) (OpenAI). Codex was also used to expand the code comments in plain English and to draft and structure this README.

Saran Shantikumar is the guarantor for this repository and reviewed and approved the final code, data outputs and documentation before release.
