# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths, source records, and checks available

# Load the spreadsheet reader used for the two ONS workbooks.
suppressPackageStartupMessages(library(readxl))  # Reads the population and Rural-Urban Excel worksheets

# Standardise a complete area exposure across all sub-ICBs.
standardise_complete <- function(values) {  # Defines the shared mean-zero, unit-SD calculation
  assert_true(!anyNA(values), "Cannot standardise an incomplete exposure.")  # Rejects missing exposure values before scaling
  (values - mean(values)) / sd(values)  # Centres values on their mean and divides by their standard deviation
}  # Finishes the exposure standardisation function

# Read only the geography fields required to link LSOAs, sub-ICBs, and ICBs.
lookup <- read_csv(  # Reads the fixed 2025 LSOA-to-sub-ICB lookup
  source_path("lookup_lsoa_subicb_2025"),  # Uses the verified geography source
  col_types = cols(.default = col_character()),  # Preserves all geographic identifiers as text
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes the published lookup to the field selection
  transmute(  # Gives the six required geography fields consistent names
    lsoa21cd = LSOA21CD,  # Retains the 2021 LSOA code
    sicbl_code = SICBL25CD,  # Retains the full 2025 sub-ICB code
    sicbl_code_hcode = SICBL25CDH,  # Retains the short sub-ICB code used by AWTS
    sicbl_name = SICBL25NM,  # Retains the published sub-ICB name
    icb_code = ICB25CD,  # Retains the parent ICB code
    icb_name = ICB25NM  # Retains the parent ICB name
  )  # Finishes selecting the geography fields

# Require one lookup row per English LSOA.
assert_true(  # Checks the LSOA key before any joins
  nrow(lookup) == n_distinct(lookup$lsoa21cd),  # Requires every LSOA code to appear once
  "The geography lookup contains duplicate LSOAs."  # Explains a duplicated LSOA key
)  # Finishes checking the LSOA key

# Require a one-to-one relationship between full and short sub-ICB codes.
assert_true(  # Checks both coverage and pairing of the two code systems
  n_distinct(lookup$sicbl_code) == n_distinct(lookup$sicbl_code_hcode) &&  # Requires equal numbers of full and short codes
    nrow(distinct(lookup, sicbl_code, sicbl_code_hcode)) == n_distinct(lookup$sicbl_code),  # Requires one short code per full code
  "Full sub-ICB codes and short codes are not one-to-one."  # Explains inconsistent sub-ICB codes
)  # Finishes checking sub-ICB code agreement

# Read the mid-2024 population worksheet used for population, age, and sex measures.
population_raw <- read_excel(  # Imports the published LSOA population table
  source_path("population_lsoa_2024"),  # Uses the verified population workbook
  sheet = "Mid-2024 LSOA 2021",  # Selects the required mid-2024 worksheet
  skip = 3,  # Skips the three title rows above the column headings
  .name_repair = "unique"  # Makes repeated workbook headings unambiguous
)  # Finishes importing the population worksheet

# Define the expected single-year age columns for each sex.
female_age_columns <- paste0("F", 0:90)  # Lists female ages 0 to 90 and over

# List the expected male single-year age fields.
male_age_columns <- paste0("M", 0:90)  # Lists male ages 0 to 90 and over

# List the age-sex fields contributing to the under-18 count.
under18_columns <- c(paste0("F", 0:17), paste0("M", 0:17))  # Lists both-sex ages contributing to the under-18 count

# Require the complete population fields used by the analysis.
assert_true(  # Checks the workbook structure before calculating counts
  all(c("LSOA 2021 Code", "Total", female_age_columns, male_age_columns) %in% names(population_raw)),  # Requires the LSOA, total, and all age-sex columns
  "The population workbook lacks the expected LSOA, total, or age-sex columns."  # Explains an unexpected workbook structure
)  # Finishes checking the population fields

# Calculate the LSOA population components needed for sub-ICB covariates.
population_lsoa <- population_raw %>%  # Starts with the published LSOA population rows
  transmute(  # Derives population totals from the required workbook columns
    lsoa21cd = `LSOA 2021 Code`,  # Retains the LSOA join code
    total_population = as.numeric(Total),  # Retains the published all-age population
    female_population = rowSums(pick(all_of(female_age_columns))),  # Sums all female age columns
    under18_population = rowSums(pick(all_of(under18_columns))),  # Sums female and male ages 0 to 17
    age_sex_population = rowSums(pick(all_of(c(female_age_columns, male_age_columns))))  # Sums all age-sex columns for reconciliation
  )  # Finishes deriving LSOA population components

# Require one valid population record per source LSOA.
assert_true(  # Checks the population key and values
  nrow(population_lsoa) == n_distinct(population_lsoa$lsoa21cd) &&  # Requires each source LSOA to appear once
    !anyNA(population_lsoa) &&  # Rejects missing codes or population counts
    all(population_lsoa$total_population > 0),  # Requires a positive population denominator
  "The population workbook contains duplicate LSOAs or invalid population values."  # Explains invalid source population records
)  # Finishes checking population records

# Require the age-sex counts to reproduce the published total.
assert_true(  # Reconciles the detailed age-sex fields with the source total
  all(population_lsoa$age_sex_population == population_lsoa$total_population),  # Requires exact agreement within every LSOA
  "Population age-sex counts do not reconcile to the published total."  # Explains a population reconciliation failure
)  # Finishes reconciling population totals

# Discard the reconciliation total once its check is complete.
population_lsoa <- population_lsoa %>%  # Starts with the checked LSOA population records
  select(-age_sex_population)  # Removes the temporary age-sex reconciliation total

# Read only the Census ethnicity fields required for counts and their codebook.
ethnicity_raw <- read_csv(  # Imports the fixed Census 2021 TS021 extract
  source_path("ethnicity_lsoa_2021"),  # Uses the verified ethnicity source
  col_types = cols_only(  # Skips the unused published LSOA name
    `Lower layer Super Output Areas Code` = col_character(),  # Reads the LSOA join code as text
    `Ethnic group (20 categories) Code` = col_integer(),  # Reads the published ethnicity code as an integer
    `Ethnic group (20 categories)` = col_character(),  # Reads the published ethnicity label
    Observation = col_double()  # Reads the published count
  ),  # Finishes defining the required ethnicity columns
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes the required Census fields to the renaming step
  transmute(  # Gives the required Census fields concise names
    lsoa21cd = `Lower layer Super Output Areas Code`,  # Renames the LSOA join code
    ethnicity_code = `Ethnic group (20 categories) Code`,  # Renames the published category code
    ethnicity_label = `Ethnic group (20 categories)`,  # Renames the published category label
    ethnicity_count = Observation  # Renames the published count
  )  # Finishes renaming the ethnicity fields

# Record the publisher's ethnicity codes and labels used in the derivation.
ethnicity_codebook <- ethnicity_raw %>%  # Starts with all LSOA-category records
  distinct(ethnicity_code, ethnicity_label) %>%  # Retains each published code-label pair once
  arrange(ethnicity_code)  # Orders the codebook by the published code

# Require the complete TS021 code set, including the non-category minus-eight code.
assert_true(  # Checks the fixed Census category structure
  setequal(ethnicity_codebook$ethnicity_code, c(-8L, 1:19)),  # Requires the expected 20 published codes
  "The TS021 ethnicity code set is not the expected 20 categories."  # Explains an unexpected category set
)  # Finishes checking the ethnicity codes

# Save the ethnicity code definitions used in this run.
write_csv(  # Writes the publisher code map to the analysis log
  ethnicity_codebook,  # Supplies the unique ethnicity code-label pairs
  file.path(config$log_dir, "ethnicity_codebook.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving the ethnicity codebook

# Aggregate classified, White, and non-White counts within each LSOA.
ethnicity_lsoa <- ethnicity_raw %>%  # Starts with published LSOA-category counts
  group_by(lsoa21cd) %>%  # Forms one group for each LSOA
  summarise(  # Calculates the denominator and non-White numerator
    category_rows = n(),  # Counts published rows within the LSOA
    category_codes = n_distinct(ethnicity_code),  # Counts distinct published codes within the LSOA
    classified_population = sum(ethnicity_count[ethnicity_code %in% 1:19]),  # Sums all classified ethnicity categories
    white_population = sum(ethnicity_count[ethnicity_code %in% 13:17]),  # Sums the five White categories
    nonwhite_population = sum(ethnicity_count[ethnicity_code %in% c(1:12, 18:19)]),  # Sums all categories other than White
    .groups = "drop"  # Returns an ungrouped LSOA table
  )  # Finishes aggregating LSOA ethnicity counts

# Require one row for each of the 20 published codes within every LSOA.
assert_true(  # Checks the within-LSOA category structure
  all(ethnicity_lsoa$category_rows == 20L & ethnicity_lsoa$category_codes == 20L),  # Rejects missing or duplicated category codes
  "TS021 does not contain one row for each of 20 codes within every LSOA."  # Explains an incomplete LSOA category set
)  # Finishes checking within-LSOA ethnicity codes

# Require White and non-White counts to partition the classified population.
assert_true(  # Reconciles the ethnicity numerator and denominator components
  all(ethnicity_lsoa$classified_population == ethnicity_lsoa$white_population + ethnicity_lsoa$nonwhite_population),  # Requires exact agreement within each LSOA
  "White and non-White Census counts do not partition the classified population."  # Explains an ethnicity reconciliation failure
)  # Finishes reconciling ethnicity counts

# Retain only the ethnicity components needed after validation.
ethnicity_lsoa <- ethnicity_lsoa %>%  # Starts with the checked LSOA ethnicity records
  select(lsoa21cd, classified_population, nonwhite_population)  # Keeps the join key, denominator, and numerator

# Read the LSOA Rural-Urban flag used to calculate urban population share.
rural_urban_lsoa <- read_excel(  # Imports the fixed 2021 Rural-Urban Classification table
  source_path("rural_urban_lsoa_2021"),  # Uses the verified Rural-Urban workbook
  sheet = "Table 1B",  # Selects the LSOA classification table
  skip = 2,  # Skips the two title rows above the headings
  .name_repair = "unique"  # Makes repeated workbook headings unambiguous
) %>%  # Passes the worksheet to the required-field selection
  transmute(  # Retains only the LSOA code and published binary flag
    lsoa21cd = LSOA21CD,  # Retains the LSOA join code
    rural_urban_flag = `Rural Urban flag`,  # Retains the published Rural or Urban label
    urban = rural_urban_flag == "Urban"  # Converts the published label to an urban indicator
  )  # Finishes selecting the Rural-Urban fields

# Require one documented Rural-Urban flag per source LSOA.
assert_true(  # Checks the Rural-Urban key and allowed labels
  nrow(rural_urban_lsoa) == n_distinct(rural_urban_lsoa$lsoa21cd) &&  # Requires each source LSOA to appear once
    setequal(unique(rural_urban_lsoa$rural_urban_flag), c("Rural", "Urban")),  # Allows only the two documented labels
  "The Rural-Urban workbook contains duplicate LSOAs or unexpected flags."  # Explains invalid Rural-Urban records
)  # Finishes checking the Rural-Urban source

# Discard the text flag after deriving its binary indicator.
rural_urban_lsoa <- rural_urban_lsoa %>%  # Starts with the checked Rural-Urban records
  select(lsoa21cd, urban)  # Retains only the join key and urban indicator

# Join the required source components to the fixed analytical geography.
lsoa_components <- lookup %>%  # Starts with one row per analytical LSOA
  left_join(population_lsoa, by = "lsoa21cd", relationship = "one-to-one") %>%  # Adds one population record per LSOA
  left_join(ethnicity_lsoa, by = "lsoa21cd", relationship = "one-to-one") %>%  # Adds one ethnicity record per LSOA
  left_join(rural_urban_lsoa, by = "lsoa21cd", relationship = "one-to-one")  # Adds one Rural-Urban record per LSOA

# Require complete population, ethnicity, and Rural-Urban coverage.
assert_true(  # Checks all source links in the combined LSOA table
  !anyNA(select(lsoa_components, total_population, female_population, under18_population, classified_population, nonwhite_population, urban)),  # Rejects an unmatched or incomplete LSOA source record
  "One or more analytical LSOAs lack a required covariate component."  # Explains incomplete LSOA covariate linkage
)  # Finishes checking source coverage

# Convert the urban indicator to a population-weighted numerator.
lsoa_components <- lsoa_components %>%  # Starts with the complete LSOA source table
  mutate(urban_population = total_population * as.integer(urban))  # Assigns each LSOA population to Urban or zero

# Aggregate source counts before calculating sub-ICB percentages.
subicb_components <- lsoa_components %>%  # Starts with complete LSOA component counts
  group_by(sicbl_code, sicbl_code_hcode, sicbl_name, icb_code, icb_name) %>%  # Groups LSOAs within each 2025 sub-ICB
  summarise(  # Sums the counts used as sub-ICB numerators and denominators
    lsoa_count = n(),  # Counts LSOAs contributing to the sub-ICB
    resident_population = sum(total_population),  # Sums the resident population denominator
    under18_population = sum(under18_population),  # Sums residents aged under 18
    female_population = sum(female_population),  # Sums female residents
    ethnicity_classified_population = sum(classified_population),  # Sums residents with a classified ethnicity
    nonwhite_population = sum(nonwhite_population),  # Sums residents in categories other than White
    urban_population = sum(urban_population),  # Sums residents living in Urban LSOAs
    .groups = "drop"  # Returns an ungrouped sub-ICB table
  ) %>%  # Passes aggregated counts to the percentage calculations
  mutate(  # Calculates each sub-ICB composition measure
    pct_under18 = 100 * under18_population / resident_population,  # Calculates the percentage aged under 18
    pct_female = 100 * female_population / resident_population,  # Calculates the percentage female
    pct_nonwhite = 100 * nonwhite_population / ethnicity_classified_population,  # Calculates the percentage in categories other than White
    pct_urban = 100 * urban_population / resident_population  # Calculates the percentage living in Urban LSOAs
  )  # Finishes calculating sub-ICB percentages

# Require aggregation to preserve the complete resident population.
assert_true(  # Reconciles LSOA and sub-ICB population totals
  sum(subicb_components$resident_population) == sum(lsoa_components$total_population),  # Requires exact equality before and after aggregation
  "Resident population changed during sub-ICB aggregation."  # Explains an aggregation reconciliation failure
)  # Finishes reconciling resident population

# Require one aggregated row for every sub-ICB in the lookup.
assert_true(  # Checks the coverage of the sub-ICB aggregation
  nrow(subicb_components) == n_distinct(lookup$sicbl_code),  # Requires every lookup sub-ICB to be represented once
  "Sub-ICB covariate aggregation does not cover every lookup area."  # Explains incomplete sub-ICB coverage
)  # Finishes checking the sub-ICB aggregation

# Read only the overall and income deprivation fields used by the analysis.
exposure <- read_csv(  # Imports the validated 2025 sub-ICB deprivation file
  source_path("imd_subicb_2025"),  # Uses the verified deprivation source
  col_types = cols_only(  # Skips deprivation domains and names not used in this analysis
    sicbl_code = col_character(),  # Reads the full sub-ICB join code
    sicbl_code_hcode = col_character(),  # Reads the short sub-ICB code for agreement checks
    icb_code = col_character(),  # Reads the parent ICB code for agreement checks
    imd = col_character(),  # Reads the overall IMD score before strict numeric parsing
    income = col_character()  # Reads the income-domain score before strict numeric parsing
  ),  # Finishes defining the required deprivation fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes the required fields to numeric conversion
  transmute(  # Gives comparison codes distinct names and parses both exposures
    sicbl_code,  # Retains the stable full sub-ICB join code
    exposure_hcode = sicbl_code_hcode,  # Renames the short code for source agreement checks
    exposure_icb_code = icb_code,  # Renames the parent ICB code for source agreement checks
    imd = parse_double(imd),  # Parses the overall IMD score
    income = parse_double(income)  # Parses the income-domain score
  )  # Finishes preparing the deprivation records

# Require one complete deprivation record for every analytical sub-ICB.
assert_true(  # Checks deprivation keys, coverage, and numeric values
  nrow(exposure) == n_distinct(exposure$sicbl_code) &&  # Requires one row per full sub-ICB code
    setequal(exposure$sicbl_code, subicb_components$sicbl_code) &&  # Requires the same areas as the population aggregation
    !anyNA(select(exposure, imd, income)),  # Rejects missing or unparsed exposure values
  "The deprivation exposure file is incomplete or contains invalid scores."  # Explains invalid deprivation records
)  # Finishes checking deprivation records

# Read the population denominator used to aggregate the deprivation scores.
imd_denominator <- read_csv(  # Imports the separate sub-ICB denominator file
  source_path("imd_subicb_denominator_2025"),  # Uses the verified denominator source
  col_types = cols_only(  # Skips the unused published sub-ICB name
    sicbl_vintage = col_character(),  # Reads the geography vintage
    sicbl_code = col_character(),  # Reads the full sub-ICB join code
    denominator = col_character(),  # Reads the denominator type
    population = col_character()  # Reads the population before strict numeric parsing
  ),  # Finishes defining the required denominator fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes the source rows to the required-denominator filter
  filter(sicbl_vintage == "2025", denominator == "total") %>%  # Selects the total-population denominator for the 2025 geography
  transmute(  # Retains the join code and parsed denominator
    sicbl_code,  # Retains the full sub-ICB join code
    imd_weighting_population = parse_double(population)  # Parses the published aggregation population
  )  # Finishes preparing deprivation denominators

# Require one positive deprivation denominator for every exposure area.
assert_true(  # Checks denominator keys, coverage, and values
  nrow(imd_denominator) == n_distinct(imd_denominator$sicbl_code) &&  # Requires one denominator per sub-ICB
    setequal(imd_denominator$sicbl_code, exposure$sicbl_code) &&  # Requires the same areas as the exposure file
    !anyNA(imd_denominator$imd_weighting_population) &&  # Rejects missing or unparsed denominators
    all(imd_denominator$imd_weighting_population > 0),  # Requires positive aggregation populations
  "The IMD aggregation denominator is incomplete or invalid."  # Explains invalid deprivation denominators
)  # Finishes checking deprivation denominators

# Join deprivation scores and their denominator to the sub-ICB covariates.
subicb_covariates <- subicb_components %>%  # Starts with aggregated population covariates
  left_join(exposure, by = "sicbl_code", relationship = "one-to-one") %>%  # Adds one deprivation record per sub-ICB
  left_join(imd_denominator, by = "sicbl_code", relationship = "one-to-one")  # Adds one deprivation denominator per sub-ICB

# Require geography codes to agree between lookup and deprivation sources.
assert_true(  # Checks the two identifiers retained from the deprivation source
  all(subicb_covariates$sicbl_code_hcode == subicb_covariates$exposure_hcode) &&  # Requires matching short sub-ICB codes
    all(subicb_covariates$icb_code == subicb_covariates$exposure_icb_code),  # Requires matching parent ICB codes
  "The deprivation geography codes disagree with the LSOA lookup."  # Explains inconsistent source geography
)  # Finishes checking geography-code agreement

# Standardise deprivation and assign deterministic IMD quintiles before outcome exclusions.
subicb_covariates <- subicb_covariates %>%  # Starts with all 2025 sub-ICB covariates
  mutate(  # Standardises both deprivation exposures across the complete area set
    imd_sd = standardise_complete(imd),  # Expresses overall IMD in sub-ICB standard deviations
    income_sd = standardise_complete(income)  # Expresses income deprivation in sub-ICB standard deviations
  ) %>%  # Passes standardised records to deterministic ordering
  arrange(imd, sicbl_code) %>%  # Orders areas by IMD and then full code to resolve ties
  mutate(imd_quintile = ntile(row_number(), 5L)) %>%  # Splits the ordered 106 areas into five groups
  arrange(sicbl_code_hcode)  # Restores short-code order for saved data

# Require complete final covariates and percentages between zero and 100.
assert_true(  # Checks all covariates that enter later analysis
  !anyNA(select(subicb_covariates, resident_population, pct_under18, pct_female, pct_nonwhite, pct_urban, imd, imd_sd, income, income_sd, imd_quintile)) &&  # Rejects incomplete analytical covariates
    all(as.matrix(select(subicb_covariates, pct_under18, pct_female, pct_nonwhite, pct_urban)) >= 0) &&  # Requires nonnegative composition percentages
    all(as.matrix(select(subicb_covariates, pct_under18, pct_female, pct_nonwhite, pct_urban)) <= 100),  # Requires composition percentages no greater than 100
  "Final sub-ICB covariates are incomplete or outside valid ranges."  # Explains invalid analytical covariates
)  # Finishes checking analytical covariates

# Require both standardised exposures to have mean zero and standard deviation one.
assert_true(  # Checks the reference distribution used by model coefficients
  abs(mean(subicb_covariates$imd_sd)) < 1e-12 &&  # Requires the standardised IMD mean to be zero within tolerance
    abs(sd(subicb_covariates$imd_sd) - 1) < 1e-12 &&  # Requires the standardised IMD standard deviation to be one
    abs(mean(subicb_covariates$income_sd)) < 1e-12 &&  # Requires the standardised income mean to be zero within tolerance
    abs(sd(subicb_covariates$income_sd) - 1) < 1e-12,  # Requires the standardised income standard deviation to be one
  "Exposure standardisation did not produce mean zero and standard deviation one."  # Explains a scaling failure
)  # Finishes checking exposure standardisation

# Retain only identifiers and covariates used by downstream analysis.
subicb_covariates_output <- subicb_covariates %>%  # Starts with the fully checked sub-ICB records
  select(  # Removes validated source components that no later analysis uses
    sicbl_code_hcode,  # Retains the short sub-ICB join and clustering code
    icb_code,  # Retains the parent ICB clustering code
    resident_population,  # Retains the population denominator and descriptive measure
    pct_under18,  # Retains age composition for adjustment
    pct_female,  # Retains sex composition for adjustment
    pct_nonwhite,  # Retains ethnicity composition for adjustment
    pct_urban,  # Retains urban composition for adjustment
    imd,  # Retains overall IMD for descriptions and missingness comparisons
    imd_sd,  # Retains standardised IMD for primary models
    income,  # Retains income deprivation for missingness comparisons
    income_sd,  # Retains standardised income deprivation for sensitivity models
    imd_quintile  # Retains deprivation groups for descriptive summaries
  )  # Finishes selecting downstream covariates

# Save one analytical covariate record per sub-ICB.
write_csv(  # Writes the checked fixed covariate table
  subicb_covariates_output,  # Supplies only fields used by later stages
  file.path(config$derived_dir, "subicb_covariates_2025.csv"),  # Uses the derived-data directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving the sub-ICB covariates

# Document each analytical covariate's unit, date, and derivation.
covariate_codebook <- tribble(  # Creates the covariate metadata table
  ~variable, ~unit, ~reference_year, ~derivation,  # Names the metadata fields
  "resident_population", "people", "mid-2024", "Sum ONS LSOA Total within 2025 sub-ICB",  # Documents resident population
  "pct_under18", "percentage points", "mid-2024", "100 times ages 0-17 divided by resident population",  # Documents age composition
  "pct_female", "percentage points", "mid-2024", "100 times all female ages divided by resident population",  # Documents sex composition
  "pct_nonwhite", "percentage points", "Census 2021", "100 times TS021 codes 1-12 and 18-19 divided by codes 1-19",  # Documents ethnicity composition
  "pct_urban", "percentage points", "RUC 2021 with mid-2024 weights", "100 times population in Urban LSOAs divided by resident population",  # Documents urban composition
  "imd", "IMD average score", "IoD 2025", "Validated population-weighted sub-ICB score",  # Documents the unscaled IMD exposure
  "imd_sd", "sub-ICB standard deviations", "IoD 2025", "IMD centred and scaled across all 106 areas",  # Documents the primary scaled exposure
  "income", "income-domain average score", "IoD 2025", "Validated population-weighted sub-ICB score",  # Documents the unscaled income exposure
  "income_sd", "sub-ICB standard deviations", "IoD 2025", "Income score centred and scaled across all 106 areas",  # Documents the sensitivity exposure
  "imd_quintile", "quintile 1-5", "IoD 2025", "Deterministic rank by IMD then long code, split into five groups"  # Documents the descriptive deprivation groups
)  # Finishes documenting analytical covariates

# Save the covariate derivation details.
write_csv(  # Writes covariate metadata to the analysis log
  covariate_codebook,  # Supplies the variable definitions
  file.path(config$log_dir, "covariate_codebook.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving covariate metadata

# Record how source dates align with the calendar-2025 outcomes.
temporal_alignment <- tribble(  # Creates the source-date limitation table
  ~variable_group, ~reference_date, ~analytical_role, ~known_limitation,  # Names the temporal-alignment fields
  "AWTS outcomes", "calendar 2025", "Area-quarter outcomes", "Routine aggregate service data",  # Documents the outcome period
  "Resident population, age and sex", "mid-2024", "Denominator and composition adjustment", "Closest complete estimate preceding 2025",  # Documents population timing
  "Ethnicity", "Census Day 2021", "Composition adjustment", "May not represent 2025 composition",  # Documents ethnicity timing
  "Rural-Urban Classification", "2021", "Composition adjustment", "Settlement classification may change",  # Documents settlement timing
  "Deprivation", "IoD 2025 using published denominator", "Primary area exposure", "Area-level relative measure"  # Documents deprivation timing
)  # Finishes recording temporal alignment

# Save the temporal-alignment information for reporting limitations.
write_csv(  # Writes source timing to the analysis log
  temporal_alignment,  # Supplies the source-date limitation records
  file.path(config$log_dir, "temporal_alignment.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving temporal alignment

# Confirm that the area-covariate stage completed.
message("Area covariate preparation complete")  # Reports successful completion in the run log
