# Load the packages and message settings shared by all analysis stages.
suppressPackageStartupMessages({  # Keeps package startup messages out of the analysis output
  library(dplyr)  # Provides data transformations, joins, and summaries
  library(readr)  # Provides explicit CSV input and output
  library(tibble)  # Provides compact metadata and result tables
  library(purrr)  # Provides repeated file, provenance, and model operations
  library(digest)  # Provides SHA-256 source-file hashes
  library(stringr)  # Provides controlled text cleaning and checks
})  # Finishes loading the shared analysis packages

# Suppress routine dplyr grouping notices in the run output.
options(dplyr.summarise.inform = FALSE)  # Keeps dplyr grouping messages out of the analysis output

# Define the shared check that stops the analysis when a requirement fails.
assert_true <- function(condition, message) {  # Defines a check with a specific failure explanation
  if (!isTRUE(condition)) stop(message, call. = FALSE)  # Stops when the requirement is not exactly true
}  # Finishes defining the shared analysis check


# Resolve the analysis folder used for all project-relative paths.
project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)  # Identifies the active analysis directory

# Locate the unpublished source files placed inside the local repository copy.
raw_data_dir <- file.path(project_dir, "data-raw")  # Uses the portable source-data layout described in data-raw/README.md

# Record the output folders and fixed analytical settings.
config <- list(  # Collects the settings used by later analysis stages
  derived_dir = file.path(project_dir, "data-derived"),  # Stores reproducible intermediate datasets
  output_dir = file.path(project_dir, "output"),  # Stores analysis results, tables, and figures
  log_dir = file.path(project_dir, "logs"),  # Stores source details and analysis checks
  quarter_ends = as.Date(c(  # Fixes the four quarterly waiting-time observations
    "2025-03-31", "2025-06-30",  # Records the March and June quarter ends
    "2025-09-30", "2025-12-31"  # Records the September and December quarter ends
  )),  # Finishes recording the 2025 quarter ends
  required_metrics = c(  # Lists the NHS metrics retained during data preparation
    "ASD16", "ASD16a", "ASD16b", "ASD16c", "ASD16d", "ASD16e",  # Records all-age, child, and adult open-referral counts
    "ASD18", "ASD18a", "ASD18b", "ASD18e", "ASD18f", "ASD18g", "ASD18h",  # Records all-age and age-stratified contact counts
    "ASD19", "ASD19a", "ASD19b", "ASD19e", "ASD19f", "ASD19g", "ASD19h",  # Records published contact percentages used as checks or secondary outcomes
    "ASD25", "ASD25a", "ASD25b",  # Records all-age and age-stratified waiting-time medians
    "ASD26", "ASD26a", "ASD26b"  # Records the ASD26 metric codes
  ),  # Finishes listing the required NHS metrics
  suppression_values = c(lower = 0, midpoint = 2, upper = 4),  # Fixes the suppressed-count sensitivity assignments
  minimum_age_areas = 70L,  # Requires at least 70 areas for each age-specific model
  abrupt_relative_threshold = 0.25,  # Flags changes greater than 25% when the absolute threshold is also exceeded
  abrupt_absolute_threshold = 250  # Flags changes greater than 250 when the relative threshold is also exceeded
)  # Finishes recording the shared analysis settings

# Create the folders used for generated datasets, results, and checks.
walk(  # Creates each generated-data folder in turn
  c(config$derived_dir, config$output_dir, config$log_dir),  # Lists the three folders required by later stages
  ~ dir.create(.x, recursive = TRUE, showWarnings = FALSE)  # Creates missing folders while retaining existing contents
)  # Finishes creating the generated-data folders


# List every fixed source with its publisher and expected hash.
source_files <- tribble(  # Creates the source register checked before any data are read
  ~source_id, ~purpose, ~publisher, ~release, ~path, ~source_url, ~expected_sha256,  # Names the seven recorded source details
  "awts_2024_25_subicb", "January-March 2025 sub-ICB outcomes", "NHS England", "Autism Statistics April 2024 to March 2025", file.path(raw_data_dir, "nhs-awts", "2024-25", "AutismStats_Apr2024_Mar2025_SubICB.csv"), "https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2024-to-march-2025", "aa365397cc105585b71abbfde51641843cb2e7949ada2d9c6a6515035c11fdd6",  # Registers the January-March sub-ICB outcomes
  "awts_2025_26_subicb", "April-December 2025 sub-ICB outcomes", "NHS England", "Autism Statistics April 2025 to March 2026", file.path(raw_data_dir, "nhs-awts", "2025-26", "AutismStats_Apr2025_Mar2026_SubICB.csv"), "https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2025-to-march-2026", "c3ee6a776dc197d3f62a80f8bbc8e6b76496038d40c64f38935972af05f5cc98",  # Registers the April-December sub-ICB outcomes
  "awts_2024_25_england", "January-March 2025 national reconciliation", "NHS England", "Autism Statistics April 2024 to March 2025", file.path(raw_data_dir, "nhs-awts", "2024-25", "AutismStats_Apr2024_Mar2025_England_v1.csv"), "https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2024-to-march-2025", "dd9af11edcf55398525c6d39940b29186c53d9f2afee2a834d30423490028da3",  # Registers the January-March England totals
  "awts_2025_26_england", "April-December 2025 national reconciliation", "NHS England", "Autism Statistics April 2025 to March 2026", file.path(raw_data_dir, "nhs-awts", "2025-26", "AutismStats_Apr2025_Mar2026_England_v1.csv"), "https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2025-to-march-2026", "ca5622c736439ed894527e7248b9dbc112e3e15824464792c3ddff7e6048775a",  # Registers the April-December England totals
  "awts_2024_25_dq", "January-March 2025 data-quality context", "NHS England", "Autism Statistics April 2024 to March 2025", file.path(raw_data_dir, "nhs-awts", "2024-25", "AutismStatsDQ_Apr2024_Mar2025.csv"), "https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2024-to-march-2025/data-quality", "837b05a8976802f5dd4dd92bfb037e35f09618166ab2775bfff4ba3737302c44",  # Registers the January-March national data-quality file
  "awts_2025_26_dq", "April-December 2025 data-quality context", "NHS England", "Autism Statistics April 2025 to March 2026", file.path(raw_data_dir, "nhs-awts", "2025-26", "AutismStatsDQ_Apr2025_Mar2026.csv"), "https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2025-to-march-2026/data-quality", "63a7b50d6613d3fd50b7295fe85feefa713917e905ac6413a5447df6e7c51f41",  # Registers the April-December national data-quality file
  "lookup_lsoa_subicb_2025", "LSOA-to-sub-ICB and parent-ICB linkage", "Office for National Statistics geography", "2025 boundaries", file.path(raw_data_dir, "imd-subicb", "lookup_lsoa21_sicbl25.csv"), "https://geoportal.statistics.gov.uk/", "253cdb35426d55dde81f68ee63d182e2274b85088e053af8ceb40755d9d6dffd",  # Registers the 2025 LSOA-to-sub-ICB lookup
  "imd_subicb_2025", "Overall and income-domain deprivation exposures", "IMD2025 Sub-ICB scores repository", "2025 sub-ICB aggregation, commit 5e02ecb", file.path(raw_data_dir, "imd-subicb", "imd2025_subicb2025_scores_wide.csv"), "https://github.com/SIRSAZOFDUCK/IMD2025_subICB_scores/blob/5e02ecbbd14929ad214d09e4d809925eea1eb2df/data/imd2025_subicb2025_scores_wide.csv", "0da3435f5532bf8873ef936752852ca57e20b9b5a69a0846c067a5053bf6d5e8",  # Registers the aggregated deprivation exposures
  "imd_subicb_denominator_2025", "Population used to aggregate deprivation", "IMD2025 Sub-ICB scores repository", "2025 sub-ICB geography, commit 5e02ecb", file.path(raw_data_dir, "imd-subicb", "population_denominators_subicb.csv"), "https://github.com/SIRSAZOFDUCK/IMD2025_subICB_scores/blob/5e02ecbbd14929ad214d09e4d809925eea1eb2df/data/population_denominators_subicb.csv", "2b5ea4a7d1def61b15fbe2e60ae3cf201f33aefc4b1f9ab4dc568dc01d109140",  # Registers the deprivation weighting population
  "population_lsoa_2024", "Population denominator plus age and sex", "Office for National Statistics", "Mid-2022 revised to mid-2024 LSOA estimates", file.path(raw_data_dir, "covariates", "ons_lsoa_population_syoa_2022_2024.xlsx"), "https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/datasets/lowersuperoutputareamidyearpopulationestimates", "2a59e9332112639ff37552641193aedaf14ff10db99d12e034505959eabd8909",  # Registers the LSOA population workbook
  "ethnicity_lsoa_2021", "Ethnic-group composition", "Office for National Statistics", "Census 2021 TS021 version 3", file.path(raw_data_dir, "covariates", "ons_census2021_TS021_ethnicity_lsoa.csv"), "https://www.ons.gov.uk/datasets/TS021/editions/2021/versions/3", "ff1fbc864cffd20bc4ef38b36fe25351410ffd01e1c1b0def869e975d450a5a8",  # Registers the LSOA ethnicity table
  "rural_urban_lsoa_2021", "Urban population composition", "Office for National Statistics", "2021 Rural-Urban Classification", file.path(raw_data_dir, "covariates", "ons_ruc2021_supplementary_tables.xlsx"), "https://www.ons.gov.uk/methodology/geography/geographicalproducts/ruralurbanclassifications/2021ruralurbanclassification", "bb19be3e628da4351887863ac310145ee476025438d982aeffc2443140454b36"  # Registers the LSOA rural-urban workbook
)  # Finishes creating the fixed-source register
# Check the registered sources and record the exact files used by this run.
assert_true(  # Checks that downstream source lookups cannot return multiple files
  !anyDuplicated(source_files$source_id),  # Requires one row for each source identifier
  "Every registered source must have a unique source_id."  # Explains a duplicated source identifier
)  # Finishes checking the source identifiers

# Check every registered source path once.
source_exists <- file.exists(source_files$path)  # Checks every registered source path once

# Stop and name any registered sources that are missing.
assert_true(  # Stops before reading data when any registered source is absent
  all(source_exists),  # Requires every source file to be present
  paste(  # Builds a message listing all missing files
    "Missing source files:",  # Introduces the missing-file list
    paste(  # Combines the missing paths into one readable message
      source_files$path[!source_exists],  # Selects only paths that were not found
      collapse = "; "  # Separates multiple missing paths
    )  # Finishes the missing-path list
  )  # Finishes the missing-file message
)  # Finishes checking source-file availability

# Add observed file details and hashes to the source register.
source_file_details <- source_files %>%  # Starts with the registered source information
  mutate(  # Adds the observed file details for this run
    size_bytes = file.size(path),  # Records each source file's size
    modified_utc = format(  # Records each source file's modification time in UTC
      file.mtime(path),  # Reads the modification time from the file system
      tz = "UTC",  # Converts the recorded time to UTC
      usetz = TRUE  # Includes the time-zone label in the saved value
    ),  # Finishes recording the modification time
    observed_sha256 = map_chr(  # Calculates one SHA-256 hash per source file
      path,  # Supplies the registered source paths
      ~ digest(.x, algo = "sha256", file = TRUE, serialize = FALSE)  # Hashes the unchanged file bytes
    ),  # Finishes calculating the source hashes
    hash_matches = observed_sha256 == expected_sha256  # Compares observed and registered hashes
  )  # Finishes adding the observed source details

# Require every observed source hash to match its registered hash.
assert_true(  # Stops when any source differs from its registered contents
  all(source_file_details$hash_matches),  # Requires every observed hash to match
  paste(  # Builds a message identifying every mismatched source
    "Source file hash mismatch:",  # Introduces the mismatched-source list
    paste(  # Combines the mismatched identifiers
      source_file_details$source_id[!source_file_details$hash_matches],  # Selects sources with different hashes
      collapse = ", "  # Separates multiple source identifiers
    )  # Finishes the mismatched-source list
  )  # Finishes the hash-mismatch message
)  # Finishes checking the registered source contents

# Save the source provenance for this run.
write_csv(  # Saves the complete source provenance for this run
  source_file_details,  # Records the registered and observed source details
  file.path(config$log_dir, "source_file_details.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing metadata as blank fields
)  # Finishes saving the source provenance

# Return the single registered path for a named source
source_path <- function(requested_source_id) {  # Defines the shared source-file lookup
  matched_path <- source_file_details$path[  # Selects paths with the requested identifier
    source_file_details$source_id == requested_source_id  # Matches the registered source identifier
  ]  # Finishes selecting the registered path
  assert_true(  # Requires one unambiguous source-file match
    length(matched_path) == 1L,  # Rejects missing or duplicated source identifiers
    paste("Expected one registered source path for", requested_source_id)  # Names the invalid identifier
  )  # Finishes checking the source-file match
  matched_path  # Returns the verified source-file path
}  # Finishes defining the source-file lookup

# Check and record the R environment used for this analysis run.
required_packages <- c(  # Lists the packages required across all analysis stages
  "renv", "dplyr", "readr", "readxl", "tidyr",  # Records environment and data-preparation packages
  "lubridate", "digest", "sandwich", "clubSandwich",  # Records date, provenance, and inference packages
  "ggplot2", "ggsci", "purrr", "stringr", "tibble", "scales"  # Records figure and data-handling packages
)  # Finishes listing the required packages

# Check whether every required package is installed.
packages_available <- map_lgl(required_packages, requireNamespace, quietly = TRUE)  # Checks every required package

# Stop and list any required packages that are unavailable.
assert_true(  # Stops when the recorded R environment has not been restored
  all(packages_available),  # Requires every listed package to be installed
  paste(  # Builds a message listing the missing packages
    "Missing required R packages:",  # Introduces the missing-package list
    paste(required_packages[!packages_available], collapse = ", "),  # Lists every unavailable package
    "Restore the renv environment before running the analysis."  # Gives the required corrective action
  )  # Finishes the missing-package message
)  # Finishes checking package availability

# Record the installed version of every required package.
package_versions <- tibble(  # Creates a machine-readable package record
  package = required_packages,  # Records each required package name
  version = map_chr(required_packages, ~ as.character(packageVersion(.x)))  # Records each installed version
)  # Finishes the package-version table

# Save the installed package versions for this run.
write_csv(  # Saves the installed package versions
  package_versions,  # Uses the machine-readable package record
  file.path(config$log_dir, "package_versions.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as blank fields
)  # Finishes saving the package versions

# Capture the complete R session information.
session_text <- capture.output(sessionInfo())  # Records R, the platform, locale, and loaded packages

# Save the captured R session information.
writeLines(  # Saves the complete R session record
  session_text,  # Uses the captured session information
  file.path(config$log_dir, "session_info.txt")  # Uses the analysis log directory
)  # Finishes saving the R session record

# Document every retained AWTS code used by the analysis.
metric_codebook <- tribble(  # Creates the plain-English metric reference saved with the run
  ~metric, ~role, ~analysis_use,  # Names the code, measurement type, and analytical use fields
  "ASD11", "count", "National open-referral count from data-quality files; context only",  # Describes the national open-referral total
  "ASD17", "count", "National people with more than one open referral; contextual multiple-referral indicator",  # Describes the national multiple-referral count
  "ASD16", "count", "All open suspected-autism referrals; backlog denominator and demand context",  # Describes the all-open-referral count
  "ASD16a", "count", "Open referrals lasting at least 13 weeks; backlog numerator and denominator",  # Describes the prolonged-open-referral count
  "ASD16b", "count", "All open child suspected-autism referrals; rounded denominator for the secondary child prolonged-referral outcome",  # Describes the child all-open-referral denominator
  "ASD16c", "count", "Child open referrals lasting at least 13 weeks; rounded numerator for the secondary child prolonged-referral outcome and denominator for child contact outcomes",  # Describes the child prolonged-open-referral count
  "ASD16d", "count", "All open adult suspected-autism referrals; rounded denominator for the secondary adult prolonged-referral outcome",  # Describes the adult all-open-referral denominator
  "ASD16e", "count", "Adult open referrals lasting at least 13 weeks; rounded numerator for the secondary adult prolonged-referral outcome and denominator for adult contact outcomes",  # Describes the adult prolonged-open-referral count
  "ASD18", "count", "Published contact-related count used for quality checks only",  # Describes the contact-related check count
  "ASD18a", "count", "Late first appointment count; backlog numerator",  # Describes the late-first-appointment count
  "ASD18b", "count", "No qualifying contact count; backlog numerator",  # Describes the no-qualifying-contact count
  "ASD18e", "count", "Child late-first-appointment count; rounded input for secondary sensitivity analyses",  # Describes the child late-contact count
  "ASD18f", "count", "Child no-qualifying-contact count; rounded input for secondary sensitivity analyses",  # Describes the child no-contact count
  "ASD18g", "count", "Adult late-first-appointment count; rounded input for secondary sensitivity analyses",  # Describes the adult late-contact count
  "ASD18h", "count", "Adult no-qualifying-contact count; rounded input for secondary sensitivity analyses",  # Describes the adult no-contact count
  "ASD19", "percentage", "Published percentage used to reconcile ASD18-related components",  # Describes the overall published percentage check
  "ASD19a", "percentage", "Published percentage used to reconcile ASD18a/ASD16a",  # Describes the late-contact percentage check
  "ASD19b", "percentage", "Published percentage used to reconcile ASD18b/ASD16a",  # Describes the no-contact percentage check
  "ASD19e", "percentage", "Published child late-first-appointment percentage; secondary age-stratified outcome",  # Describes the child late-contact secondary outcome
  "ASD19f", "percentage", "Published child no-qualifying-contact percentage; secondary age-stratified outcome",  # Describes the child no-contact secondary outcome
  "ASD19g", "percentage", "Published adult late-first-appointment percentage; secondary age-stratified outcome",  # Describes the adult late-contact secondary outcome
  "ASD19h", "percentage", "Published adult no-qualifying-contact percentage; secondary age-stratified outcome",  # Describes the adult no-contact secondary outcome
  "ASD25", "days", "Primary quarterly median referral-to-first-contact waiting time",  # Describes the all-age waiting-time outcome
  "ASD25a", "days", "Child quarterly median referral-to-first-contact waiting time",  # Describes the child waiting-time outcome
  "ASD25b", "days", "Adult quarterly median referral-to-first-contact waiting time",  # Describes the adult waiting-time outcome
  "ASD26", "count", "Contacted-referral count underlying the all-age ASD25 median",  # Describes the all-age waiting-time weight
  "ASD26a", "count", "Contacted-referral count underlying the child ASD25a median",  # Describes the child waiting-time weight
  "ASD26b", "count", "Contacted-referral count underlying the adult ASD25b median"  # Describes the adult waiting-time weight
)  # Finishes creating the metric reference

# Save the metric definitions next to the source file details.
write_csv(  # Saves the metric reference as a machine-readable log
  metric_codebook,  # Uses the documented metric definitions
  file.path(config$log_dir, "metric_codebook.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing fields as blanks
)  # Finishes saving the metric reference

# Announce successful completion for the stage log.
message("Analysis settings and source files verified")  # Reports successful completion in the run log
