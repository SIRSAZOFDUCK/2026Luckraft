# Source data required for the analysis

The Git repository does not include the source data. They are publicly
available aggregate files, but each user must obtain them from the named
provider and follow the provider's licence and attribution requirements.

Place the files below inside a local copy of this `data-raw/` directory
without changing their filenames. The analysis uses only repository-relative
paths and stops before reading the data if a file is missing or its SHA-256
hash differs from the fixed version used for the study.

## Required directory layout

```text
data-raw/
├── README.md
├── nhs-awts/
│   ├── 2024-25/
│   │   ├── AutismStats_Apr2024_Mar2025_SubICB.csv
│   │   ├── AutismStats_Apr2024_Mar2025_England_v1.csv
│   │   └── AutismStatsDQ_Apr2024_Mar2025.csv
│   └── 2025-26/
│       ├── AutismStats_Apr2025_Mar2026_SubICB.csv
│       ├── AutismStats_Apr2025_Mar2026_England_v1.csv
│       └── AutismStatsDQ_Apr2025_Mar2026.csv
├── imd-subicb/
│   ├── lookup_lsoa21_sicbl25.csv
│   ├── imd2025_subicb2025_scores_wide.csv
│   └── population_denominators_subicb.csv
└── covariates/
    ├── ons_lsoa_population_syoa_2022_2024.xlsx
    ├── ons_census2021_TS021_ethnicity_lsoa.csv
    └── ons_ruc2021_supplementary_tables.xlsx
```

## NHS Autism Waiting Time Statistics

Download and extract both NHS England releases:

- [Autism Statistics, April 2024 to March 2025](https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2024-to-march-2025)
- [Autism Statistics, April 2025 to March 2026](https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2025-to-march-2026)

Copy the Sub-ICB, England and data-quality CSV files from each release into the
corresponding `nhs-awts/2024-25/` or `nhs-awts/2025-26/` directory shown
above.

## Sub-ICB deprivation and geography

The independently calculated Sub-ICB deprivation data are available from the
[IMD 2025 Sub-ICB scores repository](https://github.com/SIRSAZOFDUCK/IMD2025_subICB_scores/tree/main).
For this fixed analysis, download the two completed files from the public
repository commit used when the analysis was prepared:

- [`imd2025_subicb2025_scores_wide.csv`](https://github.com/SIRSAZOFDUCK/IMD2025_subICB_scores/blob/5e02ecbbd14929ad214d09e4d809925eea1eb2df/data/imd2025_subicb2025_scores_wide.csv)
- [`population_denominators_subicb.csv`](https://github.com/SIRSAZOFDUCK/IMD2025_subICB_scores/blob/5e02ecbbd14929ad214d09e4d809925eea1eb2df/data/population_denominators_subicb.csv)

The analysis also requires `lookup_lsoa21_sicbl25.csv`, which assigns every
2021 LSOA to its 2025 Sub-ICB and parent ICB. The companion repository's
calculation scripts obtain this lookup from the ONS Open Geography Portal and
save it under that repository's `data-raw/` directory. Follow its
reproduction instructions, then copy the resulting file into
`data-raw/imd-subicb/` here. Its
[source record](https://github.com/SIRSAZOFDUCK/IMD2025_subICB_scores/blob/5e02ecbbd14929ad214d09e4d809925eea1eb2df/PROVENANCE.md)
records the ONS service and selected fields.

## ONS area covariates

| Local filename | Provider and source |
|---|---|
| `ons_lsoa_population_syoa_2022_2024.xlsx` | [ONS LSOA population estimates, mid-2022 revised to mid-2024](https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/datasets/lowersuperoutputareamidyearpopulationestimates) |
| `ons_census2021_TS021_ethnicity_lsoa.csv` | [ONS Census 2021 TS021, version 3](https://www.ons.gov.uk/datasets/TS021/editions/2021/versions/3), using the [LSOA filter output](https://api.beta.ons.gov.uk/v1/filter-outputs/03af4411-22d9-4975-b80b-4afb6becf02a) |
| `ons_ruc2021_supplementary_tables.xlsx` | [ONS 2021 Rural–Urban Classification supplementary tables](https://www.ons.gov.uk/methodology/geography/geographicalproducts/ruralurbanclassifications/2021ruralurbanclassification) |

Place these three files in `data-raw/covariates/`.

## Fixed file hashes

These are the exact files used for the analysis. Script
`R/00_analysis_settings.R` checks the complete hashes before any source data
are read.

| Relative file | SHA-256 |
|---|---|
| `nhs-awts/2024-25/AutismStats_Apr2024_Mar2025_SubICB.csv` | `aa365397cc105585b71abbfde51641843cb2e7949ada2d9c6a6515035c11fdd6` |
| `nhs-awts/2024-25/AutismStats_Apr2024_Mar2025_England_v1.csv` | `dd9af11edcf55398525c6d39940b29186c53d9f2afee2a834d30423490028da3` |
| `nhs-awts/2024-25/AutismStatsDQ_Apr2024_Mar2025.csv` | `837b05a8976802f5dd4dd92bfb037e35f09618166ab2775bfff4ba3737302c44` |
| `nhs-awts/2025-26/AutismStats_Apr2025_Mar2026_SubICB.csv` | `c3ee6a776dc197d3f62a80f8bbc8e6b76496038d40c64f38935972af05f5cc98` |
| `nhs-awts/2025-26/AutismStats_Apr2025_Mar2026_England_v1.csv` | `ca5622c736439ed894527e7248b9dbc112e3e15824464792c3ddff7e6048775a` |
| `nhs-awts/2025-26/AutismStatsDQ_Apr2025_Mar2026.csv` | `63a7b50d6613d3fd50b7295fe85feefa713917e905ac6413a5447df6e7c51f41` |
| `imd-subicb/lookup_lsoa21_sicbl25.csv` | `253cdb35426d55dde81f68ee63d182e2274b85088e053af8ceb40755d9d6dffd` |
| `imd-subicb/imd2025_subicb2025_scores_wide.csv` | `0da3435f5532bf8873ef936752852ca57e20b9b5a69a0846c067a5053bf6d5e8` |
| `imd-subicb/population_denominators_subicb.csv` | `2b5ea4a7d1def61b15fbe2e60ae3cf201f33aefc4b1f9ab4dc568dc01d109140` |
| `covariates/ons_lsoa_population_syoa_2022_2024.xlsx` | `2a59e9332112639ff37552641193aedaf14ff10db99d12e034505959eabd8909` |
| `covariates/ons_census2021_TS021_ethnicity_lsoa.csv` | `ff1fbc864cffd20bc4ef38b36fe25351410ffd01e1c1b0def869e975d450a5a8` |
| `covariates/ons_ruc2021_supplementary_tables.xlsx` | `bb19be3e628da4351887863ac310145ee476025438d982aeffc2443140454b36` |

If a provider has replaced a file with a revised edition, do not bypass the
hash check. Obtain the recorded edition or document and validate any proposed
source update before rerunning the published analysis.

## Data licensing

These files are not covered by any licence applied to the analysis code. NHS
England, ONS, MHCLG and the Sub-ICB deprivation repository provide the relevant
data terms and required attribution. Code availability does not override those
terms.
