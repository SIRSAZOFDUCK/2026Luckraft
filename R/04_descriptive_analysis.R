# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths, thresholds, and checks available

# Summarise one continuous variable within optional strata.
summarise_continuous <- function(data, variable, groups = character()) {  # Defines the common descriptive summary
  data %>%  # Starts with the supplied analytical records
    group_by(across(all_of(groups))) %>%  # Applies only the requested grouping fields
    summarise(  # Calculates counts and distributional summaries without hypothesis tests
      variable = variable,  # Records the summarised variable name
      n_available = sum(!is.na(.data[[variable]])),  # Counts observed values
      n_missing = sum(is.na(.data[[variable]])),  # Counts missing values
      mean = mean(.data[[variable]], na.rm = TRUE),  # Calculates the arithmetic mean
      sd = sd(.data[[variable]], na.rm = TRUE),  # Calculates the standard deviation
      median = median(.data[[variable]], na.rm = TRUE),  # Calculates the median
      q1 = quantile(.data[[variable]], 0.25, na.rm = TRUE),  # Calculates the first quartile
      q3 = quantile(.data[[variable]], 0.75, na.rm = TRUE),  # Calculates the third quartile
      minimum = min(.data[[variable]], na.rm = TRUE),  # Records the minimum
      maximum = max(.data[[variable]], na.rm = TRUE),  # Records the maximum
      .groups = "drop"  # Returns an ungrouped summary table
    )  # Finishes the continuous summary
}  # Finishes defining the descriptive summary function

# Read the verified quarterly waiting-time dataset.
analysis_data <- read_csv(  # Imports one row per sub-ICB and quarter
  file.path(config$derived_dir, "analysis_area_quarter.csv"),  # Uses the verified quarterly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads the date explicitly and infers remaining analytical types
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes quarterly records to factor restoration
  mutate(  # Restores the intended reporting order
    quarter = factor(quarter, levels = c("March", "June", "September", "December")),  # Orders the four quarter-end labels chronologically
    imd_quintile = factor(imd_quintile, levels = 1:5, labels = paste("Quintile", 1:5))  # Labels deprivation quintiles from least to most deprived score order
  )  # Finishes restoring quarterly factors

# Read the verified monthly backlog dataset.
backlog_data <- read_csv(  # Imports one row per sub-ICB and month
  file.path(config$derived_dir, "analysis_area_month.csv"),  # Uses the verified monthly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads the date explicitly and infers remaining analytical types
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes monthly records to factor restoration
  mutate(  # Restores the intended reporting order
    month = factor(month, levels = month.name),  # Orders month labels from January to December
    imd_quintile = factor(imd_quintile, levels = 1:5, labels = paste("Quintile", 1:5))  # Applies the same deprivation labels as the quarterly data
  )  # Finishes restoring monthly factors

# Reduce fixed characteristics to one record per sub-ICB.
area_characteristics <- analysis_data %>%  # Starts with four repeated quarter records per area
  distinct(  # Retains the area key and characteristics actually summarised below
    sicbl_code_hcode, imd_quintile, resident_population,  # Retains area identity, deprivation group, and population
    pct_under18, pct_female, pct_nonwhite, pct_urban,  # Retains the four composition percentages
    imd, income  # Retains the two unscaled deprivation scores
  )  # Finishes reducing fixed area characteristics

# Require one fixed characteristic record for each analytical area.
assert_true(  # Checks that characteristics do not vary across quarters
  nrow(area_characteristics) == 106L,  # Requires one row for every sub-ICB
  "Area characteristics vary unexpectedly across quarters."  # Explains an invalid fixed-area table
)  # Finishes checking fixed area characteristics

# List the seven area characteristics reported in Table 1.
characteristic_variables <- c(  # Sets the stable output order
  "resident_population", "pct_under18", "pct_female", "pct_nonwhite",  # Lists population, age, sex, and ethnicity measures
  "pct_urban", "imd", "income"  # Lists settlement and deprivation measures
)  # Finishes listing Table 1 characteristics

# Summarise each characteristic across all 106 areas.
characteristics_overall <- map_dfr(  # Applies the same distributional summary to all seven variables
  characteristic_variables,  # Supplies the ordered characteristic names
  ~ summarise_continuous(area_characteristics, .x) %>%  # Summarises one variable across all areas
    mutate(stratum = "All areas", .before = 1)  # Labels the overall summary
)  # Finishes the overall characteristic summaries

# Summarise each characteristic within deprivation quintiles.
characteristics_by_quintile <- map_dfr(  # Applies quintile-specific summaries to all seven variables
  characteristic_variables,  # Supplies the ordered characteristic names
  ~ summarise_continuous(area_characteristics, .x, "imd_quintile") %>%  # Summarises one variable within each quintile
    rename(stratum = imd_quintile) %>%  # Gives the grouping field the common output name
    mutate(stratum = as.character(stratum))  # Saves readable quintile labels as text
)  # Finishes the quintile-specific characteristic summaries

# Combine overall and quintile-specific area descriptions.
table1_characteristics <- bind_rows(  # Stacks summaries without changing their order
  characteristics_overall, characteristics_by_quintile  # Supplies overall results followed by quintile results
) %>%  # Passes the combined summaries to column ordering
  select(stratum, variable, everything())  # Places the stratum and variable identifiers first

# Save the tidy numerical source for manuscript Table 1.
write_csv(  # Writes the complete area-characteristic summaries
  table1_characteristics,  # Supplies overall and quintile-specific statistics
  file.path(config$output_dir, "table1_characteristics_by_quintile.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the Table 1 source

# Express all nine monthly open-referral proportions as percentages for description.
backlog_data <- backlog_data %>%  # Starts with proportions on the zero-to-one scale
  mutate(  # Creates percentage-scale descriptive outcomes
    prolonged_percentage = 100 * prolonged_proportion,  # Converts prolonged backlog to percentage points
    child_prolonged_percentage = 100 * child_prolonged_proportion_complete_case,  # Converts the child prolonged-referral share to percentage points
    adult_prolonged_percentage = 100 * adult_prolonged_proportion_complete_case,  # Converts the adult prolonged-referral share to percentage points
    late_percentage_s2 = 100 * late_proportion_s2,  # Converts the midpoint late-contact scenario to percentage points
    no_contact_percentage_s2 = 100 * no_contact_proportion_s2,  # Converts the midpoint no-contact scenario to percentage points
    child_late_published_percentage = 100 * child_late_published_proportion,  # Restores the published child late-contact percentage scale
    child_no_contact_published_percentage = 100 * child_no_contact_published_proportion,  # Restores the published child no-contact percentage scale
    adult_late_published_percentage = 100 * adult_late_published_proportion,  # Restores the published adult late-contact percentage scale
    adult_no_contact_published_percentage = 100 * adult_no_contact_published_proportion  # Restores the published adult no-contact percentage scale
  )  # Finishes creating descriptive backlog percentages

# List the three quarterly waiting-time outcomes.
waiting_variables <- c("asd25", "asd25_child", "asd25_adult")  # Sets all-age, child, and adult summary order

# List the ten monthly open-referral and recorded-demand measures.
backlog_variables <- c(  # Sets the monthly descriptive output order
  "prolonged_percentage", "child_prolonged_percentage", "adult_prolonged_percentage",  # Lists prolonged-referral shares for all ages, children, and adults
  "late_percentage_s2", "child_late_published_percentage", "adult_late_published_percentage",  # Lists all-age and age-stratified late-contact outcomes
  "no_contact_percentage_s2", "child_no_contact_published_percentage", "adult_no_contact_published_percentage",  # Lists all-age and age-stratified no-contact outcomes
  "open_referrals_per_100k"  # Lists population-standardised open referrals
)  # Finishes listing monthly measures

# Summarise each waiting-time outcome across all area-quarters.
waiting_overall <- map_dfr(  # Applies the common summary to all three waiting outcomes
  waiting_variables,  # Supplies the ordered waiting-time variable names
  ~ summarise_continuous(analysis_data, .x) %>%  # Summarises one outcome across all area-quarters
    mutate(  # Adds the time basis and overall stratum labels
      time_basis = "Four non-overlapping quarters",  # Records the quarterly observation basis
      stratification = "Overall",  # Records the absence of subgrouping
      stratum = "All area-quarters",  # Labels the overall quarterly records
      .before = 1  # Places context fields before summary statistics
    )  # Finishes labelling the overall waiting-time summary
)  # Finishes overall waiting-time summaries

# Summarise each waiting-time outcome by quarter.
waiting_by_quarter <- map_dfr(  # Applies quarter-specific summaries to all waiting outcomes
  waiting_variables,  # Supplies the ordered waiting-time variable names
  ~ summarise_continuous(analysis_data, .x, "quarter") %>%  # Summarises one outcome within each quarter
    transmute(  # Adds common output fields and removes the original factor column
      time_basis = "Four non-overlapping quarters",  # Records the quarterly observation basis
      stratification = "Quarter",  # Identifies calendar-quarter stratification
      stratum = as.character(quarter),  # Saves the chronological quarter label
      across(-quarter)  # Retains all calculated summary fields
    )  # Finishes formatting quarter-specific summaries
)  # Finishes waiting-time summaries by quarter

# Summarise each waiting-time outcome by deprivation quintile.
waiting_by_quintile <- map_dfr(  # Applies quintile-specific summaries to all waiting outcomes
  waiting_variables,  # Supplies the ordered waiting-time variable names
  ~ summarise_continuous(analysis_data, .x, "imd_quintile") %>%  # Summarises one outcome within each deprivation quintile
    transmute(  # Adds common output fields and removes the original factor column
      time_basis = "Four non-overlapping quarters",  # Records the quarterly observation basis
      stratification = "IMD quintile",  # Identifies deprivation stratification
      stratum = as.character(imd_quintile),  # Saves the labelled quintile
      across(-imd_quintile)  # Retains all calculated summary fields
    )  # Finishes formatting quintile-specific waiting-time summaries
)  # Finishes waiting-time summaries by deprivation quintile

# Summarise each backlog measure across all area-months.
backlog_overall <- map_dfr(  # Applies the common summary to all four monthly measures
  backlog_variables,  # Supplies the ordered backlog variable names
  ~ summarise_continuous(backlog_data, .x) %>%  # Summarises one measure across all area-months
    mutate(  # Adds the time basis and overall stratum labels
      time_basis = "Twelve monthly cross-sections",  # Records the monthly observation basis
      stratification = "Overall",  # Records the absence of subgrouping
      stratum = "All area-months",  # Labels the overall monthly records
      .before = 1  # Places context fields before summary statistics
    )  # Finishes labelling the overall backlog summary
)  # Finishes overall backlog summaries

# Summarise each backlog measure by reporting month.
backlog_by_month <- map_dfr(  # Applies month-specific summaries to all four measures
  backlog_variables,  # Supplies the ordered backlog variable names
  ~ summarise_continuous(backlog_data, .x, "month") %>%  # Summarises one measure within each calendar month
    transmute(  # Adds common output fields and removes the original factor column
      time_basis = "Twelve monthly cross-sections",  # Records the monthly observation basis
      stratification = "Month",  # Identifies calendar-month stratification
      stratum = as.character(month),  # Saves the chronological month label
      across(-month)  # Retains all calculated summary fields
    )  # Finishes formatting month-specific backlog summaries
)  # Finishes backlog summaries by month

# Summarise each backlog measure by deprivation quintile.
backlog_by_quintile <- map_dfr(  # Applies quintile-specific summaries to all four measures
  backlog_variables,  # Supplies the ordered backlog variable names
  ~ summarise_continuous(backlog_data, .x, "imd_quintile") %>%  # Summarises one measure within each deprivation quintile
    transmute(  # Adds common output fields and removes the original factor column
      time_basis = "Twelve monthly cross-sections",  # Records the monthly observation basis
      stratification = "IMD quintile",  # Identifies deprivation stratification
      stratum = as.character(imd_quintile),  # Saves the labelled quintile
      across(-imd_quintile)  # Retains all calculated summary fields
    )  # Finishes formatting quintile-specific backlog summaries
)  # Finishes backlog summaries by deprivation quintile

# Combine all outcome summaries while retaining each native time basis.
descriptive_outcomes <- bind_rows(  # Stacks waiting-time and backlog results
  waiting_overall, waiting_by_quarter, waiting_by_quintile,  # Supplies all quarterly waiting-time summaries
  backlog_overall, backlog_by_month, backlog_by_quintile  # Supplies all monthly backlog summaries
)  # Finishes combining outcome descriptions

# Require every planned outcome across overall, period, and deprivation summaries.
assert_true(  # Checks the complete descriptive result structure
  nrow(descriptive_outcomes) == 210L &&  # Requires 30 quarterly waiting-time and 180 monthly open-referral summaries
    n_distinct(descriptive_outcomes$variable) == 13L,  # Requires three waiting-time and ten monthly measures
  "Descriptive outcome output is incomplete."  # Explains a missing outcome or stratum
)  # Finishes checking descriptive outcomes

# Save the tidy descriptive outcome results.
write_csv(  # Writes all outcome-level summary statistics
  descriptive_outcomes,  # Supplies overall, period-specific, and quintile-specific results
  file.path(config$output_dir, "descriptive_outcomes.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing statistics as empty fields
)  # Finishes saving descriptive outcomes

# Pair each waiting-time median with its contacted-referral count.
contact_count_specifications <- tribble(  # Defines the three information-volume summaries
  ~outcome, ~outcome_variable, ~count_variable,  # Names each specification field
  "All-age ASD25", "asd25", "asd26",  # Pairs the all-age median and contacted-referral count
  "Child ASD25", "asd25_child", "asd26_child",  # Pairs the child median and contacted-referral count
  "Adult ASD25", "asd25_adult", "asd26_adult"  # Pairs the adult median and contacted-referral count
)  # Finishes defining median-count pairs

# Collect contacted-referral counts for every observed median.
median_contact_counts <- pmap_dfr(  # Applies the same selection to all three outcomes
  contact_count_specifications,  # Supplies the median-count specifications
  function(outcome, outcome_variable, count_variable) {  # Selects records for one outcome
    analysis_data %>%  # Starts with all area-quarter records
      filter(!is.na(.data[[outcome_variable]])) %>%  # Retains only published medians
      transmute(  # Keeps only fields required by the count summary
        outcome = outcome,  # Records the outcome label
        contacted_referrals = .data[[count_variable]]  # Retrieves its information-volume count
      )  # Finishes selecting observed-median counts
  }  # Finishes processing one waiting-time outcome
)  # Finishes collecting contacted-referral counts

# Require a positive contacted-referral count for every observed median.
assert_true(  # Checks the information-volume records before summarising them
  !anyNA(median_contact_counts$contacted_referrals) && all(median_contact_counts$contacted_referrals > 0),  # Rejects missing, zero, or negative counts
  "Median-to-contact-count descriptive records are incomplete."  # Explains invalid contacted-referral records
)  # Finishes checking contacted-referral counts

# Summarise the information volume underlying each waiting-time outcome.
contact_count_summary <- median_contact_counts %>%  # Starts with one count per observed median
  group_by(outcome) %>%  # Forms all-age, child, and adult groups
  summarise(  # Calculates distributional and low-volume summaries
    observed_medians = n(),  # Counts published medians
    minimum = min(contacted_referrals),  # Records the smallest contributing count
    q1 = quantile(contacted_referrals, 0.25),  # Calculates the first quartile of contributing counts
    median = median(contacted_referrals),  # Calculates the median contributing count
    q3 = quantile(contacted_referrals, 0.75),  # Calculates the third quartile of contributing counts
    maximum = max(contacted_referrals),  # Records the largest contributing count
    medians_with_10_or_fewer = sum(contacted_referrals <= 10),  # Counts medians based on at most 10 referrals
    medians_with_25_or_fewer = sum(contacted_referrals <= 25),  # Counts medians based on at most 25 referrals
    medians_with_50_or_fewer = sum(contacted_referrals <= 50),  # Counts medians based on at most 50 referrals
    .groups = "drop"  # Returns an ungrouped three-row table
  )  # Finishes summarising contacted-referral counts

# Require one complete information-volume summary for each outcome.
assert_true(  # Checks the three expected summary rows
  nrow(contact_count_summary) == 3L && !anyNA(contact_count_summary),  # Requires complete all-age, child, and adult summaries
  "Contact-count summary is incomplete."  # Explains an invalid information-volume summary
)  # Finishes checking contact-count summaries

# Save the numerical source for the supplementary contact-count table.
write_csv(  # Writes one row per waiting-time outcome
  contact_count_summary,  # Supplies count distributions and low-volume frequencies
  file.path(config$output_dir, "contact_count_summary.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing statistics as empty fields
)  # Finishes saving contact-count summaries

# Count how many periods each area contributes for one outcome.
count_contributions <- function(data, variable, outcome_name, expected_periods, time_basis) {  # Defines an area-level availability table
  area_counts <- data %>%  # Starts with repeated area-period records
    group_by(sicbl_code_hcode) %>%  # Forms one group per sub-ICB
    summarise(  # Counts observed periods within each area
      observed_periods = sum(!is.na(.data[[variable]])),  # Counts nonmissing outcome values
      .groups = "drop"  # Returns an ungrouped area-level table
    )  # Finishes counting periods within areas
  tibble(observed_periods = 0:expected_periods) %>%  # Creates every possible contribution count
    left_join(  # Adds the number of areas with each observed-period count
      count(area_counts, observed_periods, name = "areas"),  # Tabulates areas by their contribution count
      by = "observed_periods",  # Joins on the possible count
      relationship = "one-to-one"  # Requires one tabulated row per contribution count
    ) %>%  # Passes the complete count scale to missing-value replacement
    mutate(  # Labels the table and restores empty categories
      areas = coalesce(areas, 0L),  # Replaces absent contribution categories with zero areas
      outcome = outcome_name,  # Records the outcome label
      time_basis = time_basis,  # Records whether periods are months or quarters
      .before = 1  # Places context fields before counts
    )  # Finishes formatting contribution counts
}  # Finishes defining the contribution-count function

# Count area contributions for outcomes affected by missingness or suppression.
outcome_contributions <- bind_rows(  # Stacks 12 outcome-specific availability tables
  count_contributions(analysis_data, "asd25", "ASD25", 4L, "Quarter"),  # Counts all-age quarterly contributions
  count_contributions(analysis_data, "asd25_child", "ASD25 child", 4L, "Quarter"),  # Counts child quarterly contributions
  count_contributions(analysis_data, "asd25_adult", "ASD25 adult", 4L, "Quarter"),  # Counts adult quarterly contributions
  count_contributions(backlog_data, "late_proportion_complete_case", "Late contact complete case", 12L, "Month"),  # Counts complete-case late-contact months
  count_contributions(backlog_data, "prolonged_proportion", "Prolonged backlog", 12L, "Month"),  # Counts prolonged-backlog months
  count_contributions(backlog_data, "child_prolonged_proportion_complete_case", "Child prolonged open referral", 12L, "Month"),  # Counts complete-case child prolonged-referral months
  count_contributions(backlog_data, "adult_prolonged_proportion_complete_case", "Adult prolonged open referral", 12L, "Month"),  # Counts complete-case adult prolonged-referral months
  count_contributions(backlog_data, "no_contact_proportion_complete_case", "No contact complete case", 12L, "Month"),  # Counts complete-case no-contact months
  count_contributions(backlog_data, "child_late_published_proportion", "Child late contact", 12L, "Month"),  # Counts published child late-contact months
  count_contributions(backlog_data, "child_no_contact_published_proportion", "Child no contact", 12L, "Month"),  # Counts published child no-contact months
  count_contributions(backlog_data, "adult_late_published_proportion", "Adult late contact", 12L, "Month"),  # Counts published adult late-contact months
  count_contributions(backlog_data, "adult_no_contact_published_proportion", "Adult no contact", 12L, "Month")  # Counts published adult no-contact months
)  # Finishes combining contribution counts

# Require every outcome contribution table to account for all 106 areas.
assert_true(  # Checks the area totals after adding zero-count categories
  nrow(outcome_contributions) == 132L &&  # Requires 15 quarterly plus 117 monthly contribution-count rows
    n_distinct(outcome_contributions$outcome) == 12L &&  # Requires all 12 outcomes
    all(outcome_contributions %>% group_by(outcome) %>% summarise(total = sum(areas)) %>% pull(total) == 106L),  # Requires 106 areas for each outcome
  "Outcome contribution counts do not sum to 106 areas."  # Explains an incomplete availability table
)  # Finishes checking contribution counts

# Save outcome-specific repeated-measure availability.
write_csv(  # Writes all possible contribution counts for each outcome
  outcome_contributions,  # Supplies outcome, time basis, observed periods, and area counts
  file.path(config$log_dir, "outcome_contribution_counts.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving contribution counts

# Calculate a standardised difference without a hypothesis test.
standardised_difference <- function(complete_values, incomplete_values) {  # Defines the complete-minus-incomplete comparison
  pooled_sd <- sqrt((var(complete_values) + var(incomplete_values)) / 2)  # Calculates the pooled within-group standard deviation
  if_else(  # Handles an undefined or zero pooled standard deviation
    is.na(pooled_sd) | pooled_sd == 0,  # Identifies comparisons that cannot be standardised
    NA_real_,  # Returns missing when standardisation is not possible
    (mean(complete_values) - mean(incomplete_values)) / pooled_sd  # Expresses the signed mean difference in pooled-SD units
  )  # Finishes calculating the standardised difference
}  # Finishes defining the standardised-difference function

# Compare complete and incomplete area panels for one outcome.
build_missingness_comparison <- function(data, outcome_name, outcome_variable, denominator_variable, expected_periods) {  # Defines one area-level missingness comparison
  area_data <- data %>%  # Starts with repeated area-period records
    group_by(sicbl_code_hcode) %>%  # Forms one group per sub-ICB
    summarise(  # Reduces each area to completeness and three comparison characteristics
      complete_panel = sum(!is.na(.data[[outcome_variable]])) == expected_periods,  # Marks areas observed in every expected period
      imd = first(imd),  # Retains the fixed overall IMD score
      resident_population = first(resident_population),  # Retains the fixed resident population
      mean_relevant_caseload = mean(.data[[denominator_variable]], na.rm = TRUE),  # Averages the relevant caseload across analysed periods
      .groups = "drop"  # Returns an ungrouped area-level table
    )  # Finishes reducing repeated records
  comparison_variables <- c("imd", "resident_population", "mean_relevant_caseload")  # Lists the three prespecified comparison characteristics
  map_dfr(  # Calculates complete-versus-incomplete summaries for each characteristic
    comparison_variables,  # Supplies the three characteristic names
    function(variable) {  # Compares one characteristic
      complete_values <- area_data %>% filter(complete_panel) %>% pull(all_of(variable))  # Selects values from complete area panels
      incomplete_values <- area_data %>% filter(!complete_panel) %>% pull(all_of(variable))  # Selects values from incomplete area panels
      tibble(  # Returns transparent group summaries and their standardised difference
        outcome = outcome_name,  # Records the outcome label
        variable = variable,  # Records the compared characteristic
        complete_areas = length(complete_values),  # Counts complete area panels
        incomplete_areas = length(incomplete_values),  # Counts incomplete area panels
        complete_mean = mean(complete_values),  # Calculates the complete-panel mean
        incomplete_mean = mean(incomplete_values),  # Calculates the incomplete-panel mean
        complete_median = median(complete_values),  # Calculates the complete-panel median
        incomplete_median = median(incomplete_values),  # Calculates the incomplete-panel median
        standardised_difference = standardised_difference(complete_values, incomplete_values)  # Calculates the signed standardised difference
      )  # Finishes the characteristic comparison
    }  # Finishes comparing one characteristic
  )  # Finishes all characteristics for one outcome
}  # Finishes defining the missingness-comparison function

# Compare complete and incomplete panels for ten reported outcomes.
missingness_comparison <- bind_rows(  # Stacks three quarterly and seven monthly comparisons
  build_missingness_comparison(analysis_data, "ASD25", "asd25", "ASD16", 4L),  # Compares all-age waiting-time panels
  build_missingness_comparison(analysis_data, "ASD25 child", "asd25_child", "ASD16", 4L),  # Compares child waiting-time panels
  build_missingness_comparison(analysis_data, "ASD25 adult", "asd25_adult", "ASD16", 4L),  # Compares adult waiting-time panels
  build_missingness_comparison(backlog_data, "Child prolonged open referral", "child_prolonged_proportion_complete_case", "ASD16b", 12L),  # Compares child prolonged-referral panels
  build_missingness_comparison(backlog_data, "Adult prolonged open referral", "adult_prolonged_proportion_complete_case", "ASD16d", 12L),  # Compares adult prolonged-referral panels
  build_missingness_comparison(backlog_data, "Late contact complete case", "late_proportion_complete_case", "ASD16a", 12L),  # Compares complete-case all-age late-contact panels
  build_missingness_comparison(backlog_data, "Child late contact", "child_late_published_proportion", "ASD16c", 12L),  # Compares published child late-contact panels
  build_missingness_comparison(backlog_data, "Child no contact", "child_no_contact_published_proportion", "ASD16c", 12L),  # Compares published child no-contact panels
  build_missingness_comparison(backlog_data, "Adult late contact", "adult_late_published_proportion", "ASD16e", 12L),  # Compares published adult late-contact panels
  build_missingness_comparison(backlog_data, "Adult no contact", "adult_no_contact_published_proportion", "ASD16e", 12L)  # Compares published adult no-contact panels
)  # Finishes combining missingness comparisons

# Require three characteristics for each of the ten missingness comparisons.
assert_true(  # Checks comparison count and area reconciliation
  nrow(missingness_comparison) == 30L &&  # Requires ten outcomes by three characteristics
    n_distinct(missingness_comparison$outcome) == 10L &&  # Requires all planned outcome comparisons
    all(missingness_comparison$complete_areas + missingness_comparison$incomplete_areas == 106L),  # Requires all areas in each comparison
  "Missingness comparisons do not contain ten complete outcome summaries."  # Explains an incomplete missingness output
)  # Finishes checking missingness comparisons

# Record exact complete-panel counts for all six age-stratified outcomes.
age_missingness_expected <- tribble(  # Creates one fixed row per secondary age outcome
  ~outcome, ~expected_complete_areas, ~expected_incomplete_areas,  # Names outcome and panel-count fields
  "Child prolonged open referral", 101L, 5L,  # Records child prolonged-referral panel completeness
  "Adult prolonged open referral", 104L, 2L,  # Records adult prolonged-referral panel completeness
  "Child late contact", 80L, 26L,  # Records child late-contact panel completeness
  "Child no contact", 90L, 16L,  # Records child no-contact panel completeness
  "Adult late contact", 85L, 21L,  # Records adult late-contact panel completeness
  "Adult no contact", 100L, 6L  # Records adult no-contact panel completeness
)  # Finishes recording age-stratified panel completeness

# Reconcile observed age-specific panel counts with the frozen calendar-2025 data.
age_missingness_check <- missingness_comparison %>%  # Starts with all ten outcome comparisons
  filter(outcome %in% age_missingness_expected$outcome) %>%  # Retains all six age-specific outcomes
  distinct(outcome, complete_areas, incomplete_areas) %>%  # Reduces repeated characteristic rows to one sample row
  left_join(age_missingness_expected, by = "outcome", relationship = "one-to-one")  # Adds exact expected panel counts

# Stop if age-stratified panel completeness changes unexpectedly.
assert_true(  # Checks all six age-stratified panels
  nrow(age_missingness_check) == 6L &&  # Requires all six age-stratified outcomes
    all(age_missingness_check$complete_areas == age_missingness_check$expected_complete_areas) &&  # Requires exact complete-area counts
    all(age_missingness_check$incomplete_areas == age_missingness_check$expected_incomplete_areas),  # Requires exact incomplete-area counts
  "Age-stratified complete-panel counts changed unexpectedly."  # Explains a missingness sample mismatch
)  # Finishes checking age-stratified panel completeness

# Save missingness comparisons without inferential p values.
write_csv(  # Writes three characteristic rows per outcome
  missingness_comparison,  # Supplies group sizes, means, medians, and standardised differences
  file.path(config$log_dir, "missingness_comparison.csv"),  # Uses the analysis log directory
  na = ""  # Writes undefined comparisons as empty fields
)  # Finishes saving missingness comparisons

# Read the national main-publication metrics used for pathway context.
england_context_main <- read_csv(  # Imports the calendar-2025 England outcome panel
  file.path(config$derived_dir, "england_2025_long.csv"),  # Uses the verified national derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads month ends explicitly and infers values
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes national metrics to the context selection
  filter(metric %in% c("ASD16", "ASD16a", "ASD18b", "ASD19b", "ASD19e", "ASD19f", "ASD19g", "ASD19h")) %>%  # Retains all-age pathway context plus four age-stratified percentages
  select(reporting_period_end, metric, england_value) %>%  # Retains month, metric, and national value
  tidyr::pivot_wider(names_from = metric, values_from = england_value)  # Creates one national row per month

# Read national referral-multiplicity metrics from the data-quality files.
england_context_dq <- read_csv(  # Imports the calendar-2025 national data-quality panel
  file.path(config$derived_dir, "england_dq_2025_long.csv"),  # Uses the verified national context data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads month ends explicitly and infers values
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes the two retained data-quality metrics to reshaping
  select(reporting_period_end, metric, england_value) %>%  # Retains month, metric, and national value
  tidyr::pivot_wider(names_from = metric, values_from = england_value)  # Creates one national context row per month

# Read the published unknown-area ASD16 component from reconciliation results.
unknown_context <- read_csv(  # Imports national-to-sub-ICB reconciliation evidence
  file.path(config$log_dir, "england_reconciliation.csv"),  # Uses the verified reconciliation log
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads month ends explicitly and infers values
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes reconciliation records to the ASD16 selection
  filter(metric == "ASD16") %>%  # Retains open-referral reconciliation only
  select(reporting_period_end, unknown_value)  # Retains the month and published unknown-area value

# Join the three national context sources by month and derive pathway indicators.
national_context_2025 <- england_context_main %>%  # Starts with the main national publication metrics
  left_join(england_context_dq, by = "reporting_period_end", relationship = "one-to-one") %>%  # Adds ASD11 and ASD17 context once per month
  left_join(unknown_context, by = "reporting_period_end", relationship = "one-to-one") %>%  # Adds the unknown-area ASD16 component once per month
  transmute(  # Creates clearly named national counts, percentages, and reconciliations
    reporting_period_end,  # Retains the month end
    open_referrals_asd11 = ASD11,  # Records national open suspected-autism referrals
    people_open_referral_asd16 = ASD16,  # Records people with an open suspected-autism referral
    people_multiple_open_referrals_asd17 = ASD17,  # Records people with more than one open referral
    multiple_referral_indicator_percent = 100 * ASD17 / ASD16,  # Expresses multiple referrals relative to people with open referrals
    referrals_minus_people = ASD11 - ASD16,  # Calculates referrals in excess of people
    minimum_referrals_implied_by_asd17 = ASD16 + ASD17,  # Calculates the minimum referrals implied by multiple-referral people
    asd11_minimum_identity_gap = ASD11 - (ASD16 + ASD17),  # Calculates the residual after the minimum-referral identity
    asd11_asd16_asd17_reconciled = ASD11 >= ASD16 + ASD17,  # Checks that referral counts meet the implied minimum
    people_open_13_plus_weeks_asd16a = ASD16a,  # Records people whose referral has been open at least 13 weeks
    people_no_recorded_contact_asd18b = ASD18b,  # Records people without a qualifying contact
    no_recorded_contact_percent = 100 * ASD18b / ASD16a,  # Calculates the no-contact percentage from counts
    published_no_recorded_contact_percent_asd19b = ASD19b,  # Retains the published no-contact percentage for reconciliation
    published_child_late_percent_asd19e = ASD19e,  # Retains the national published child late-contact percentage
    published_child_no_contact_percent_asd19f = ASD19f,  # Retains the national published child no-contact percentage
    published_adult_late_percent_asd19g = ASD19g,  # Retains the national published adult late-contact percentage
    published_adult_no_contact_percent_asd19h = ASD19h,  # Retains the national published adult no-contact percentage
    unknown_people_open_referral_asd16 = unknown_value,  # Records the unknown-area open-referral count
    unknown_caseload_share_percent = 100 * unknown_value / ASD16  # Expresses the unknown-area count as a national share
  ) %>%  # Passes derived national context to chronological ordering
  arrange(reporting_period_end)  # Orders the 12 monthly records

# Require one complete national context record for every month in 2025.
assert_true(  # Checks monthly coverage and completeness
  nrow(national_context_2025) == 12L &&  # Requires 12 calendar months
    n_distinct(national_context_2025$reporting_period_end) == 12L &&  # Requires one record per month end
    !anyNA(national_context_2025),  # Rejects any missing national context field
  "National pathway context is incomplete."  # Explains an incomplete national table
)  # Finishes checking national context coverage

# Protect the four published December age-stratified percentages used for national context.
december_age_context <- national_context_2025 %>%  # Starts with the checked 12-month national table
  filter(reporting_period_end == as.Date("2025-12-31"))  # Retains the December 2025 record

# Stop if a source or reshaping change alters the fixed December published values.
assert_true(  # Checks the four age-stratified national percentages
  nrow(december_age_context) == 1L &&  # Requires exactly one December record
    between(december_age_context$published_child_late_percent_asd19e, 13.8, 14.0) &&  # Protects published child late contact before display rounding
    between(december_age_context$published_child_no_contact_percent_asd19f, 83.0, 83.2) &&  # Protects published child no contact before display rounding
    between(december_age_context$published_adult_late_percent_asd19g, 9.5, 9.7) &&  # Protects published adult late contact before display rounding
    between(december_age_context$published_adult_no_contact_percent_asd19h, 86.7, 86.9),  # Protects published adult no contact before display rounding
  "December 2025 national ASD19e-h percentages changed unexpectedly."  # Explains a national age-outcome mismatch
)  # Finishes checking December age-stratified context

# Require national component counts to remain within their denominators.
assert_true(  # Checks three published count relationships
  all(national_context_2025$people_multiple_open_referrals_asd17 <= national_context_2025$people_open_referral_asd16) &&  # Checks people with multiple referrals against all people with referrals
    all(national_context_2025$people_no_recorded_contact_asd18b <= national_context_2025$people_open_13_plus_weeks_asd16a) &&  # Checks no-contact people against the 13-week denominator
    all(national_context_2025$unknown_people_open_referral_asd16 <= national_context_2025$people_open_referral_asd16),  # Checks the unknown-area component against the national total
  "A national context count exceeds its relevant denominator."  # Explains an impossible national count relationship
)  # Finishes checking national component counts

# Reconcile the calculated and published no-contact percentages after rounding.
assert_true(  # Checks all 12 monthly percentage pairs
  all(abs(national_context_2025$no_recorded_contact_percent - national_context_2025$published_no_recorded_contact_percent_asd19b) <= 0.11),  # Allows the documented rounding tolerance
  "Calculated and published national ASD19b percentages disagree."  # Explains a national percentage reconciliation failure
)  # Finishes reconciling no-contact percentages

# Save the monthly national pathway context and reconciliation fields.
write_csv(  # Writes one complete context record per month
  national_context_2025,  # Supplies national counts, percentages, and identity checks
  file.path(config$output_dir, "national_context_2025.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving national context

# Read the verified long AWTS panel for the caseload-stability restriction.
awts_monthly <- read_csv(  # Imports all retained area-month metrics from stage 01
  file.path(config$derived_dir, "awts_2025_long.csv"),  # Uses the verified long derived data
  col_types = cols(  # Fixes types needed for ASD16 change calculations
    reporting_period_end = col_date(),  # Reads month ends as dates
    metric_value_numeric = col_double(),  # Reads visible counts as numbers
    is_suppressed = col_logical(),  # Reads the disclosure-control flag
    is_blank = col_logical(),  # Reads the source-blank flag
    .default = col_character()  # Preserves area codes, names, and metric identifiers as text
  ),  # Finishes defining the long-data input types
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading the long AWTS panel

# Select identifiable monthly ASD16 caseload counts.
asd16_monthly <- awts_monthly %>%  # Starts with all retained area-month metrics
  filter(metric == "ASD16", sicbl_code_hcode != "UNKNOWN") %>%  # Retains open-referral counts for the 106 analytical areas
  arrange(sicbl_code_hcode, reporting_period_end)  # Orders each area's months chronologically

# Require a visible ASD16 count for every area-month.
assert_true(  # Checks the caseload series before calculating changes
  nrow(asd16_monthly) == 106L * 12L &&  # Requires 1,272 analytical area-months
    !any(asd16_monthly$is_suppressed | asd16_monthly$is_blank) &&  # Rejects suppressed or blank caseload counts
    !anyNA(asd16_monthly$metric_value_numeric),  # Rejects any missing ASD16 count
  "Monthly ASD16 is incomplete for abrupt-change screening."  # Explains an invalid caseload series
)  # Finishes checking monthly ASD16 counts

# Calculate consecutive absolute and relative caseload changes within areas.
asd16_changes <- asd16_monthly %>%  # Starts with the complete ordered ASD16 series
  transmute(  # Retains only fields needed for event review
    reporting_period_end, sicbl_code_hcode, subicb_name,  # Retains event month and area identification
    current_asd16 = metric_value_numeric  # Gives the current open-referral count a clear name
  ) %>%  # Passes the reduced monthly counts to within-area calculations
  group_by(sicbl_code_hcode) %>%  # Calculates changes separately within each sub-ICB
  mutate(  # Compares every month with its preceding month
    previous_reporting_period_end = lag(reporting_period_end),  # Records the preceding month end
    previous_asd16 = lag(current_asd16),  # Records the preceding open-referral count
    absolute_change = current_asd16 - previous_asd16,  # Calculates the signed change in people
    absolute_change_magnitude = abs(absolute_change),  # Calculates the absolute change in people
    relative_change_magnitude = absolute_change_magnitude / previous_asd16,  # Calculates the absolute proportional change
    abrupt_change = !is.na(previous_asd16) & previous_asd16 > 0 &  # Requires an observed positive preceding count
      relative_change_magnitude > config$abrupt_relative_threshold &  # Applies the prespecified relative threshold
      absolute_change_magnitude > config$abrupt_absolute_threshold  # Applies the prespecified absolute threshold
  ) %>%  # Passes within-area changes to group removal
  ungroup()  # Restores an ungrouped event table

# Record release-specific notices that coincided with flagged 2025 months.
abrupt_notice_context <- tribble(  # Creates the two national notice records
  ~reporting_period_end, ~notice_provider, ~notice_context, ~notice_url,  # Names the notice fields
  as.Date("2025-02-28"), "Psych UK Limited (DQT)",  # Records the February provider and month
  "NHS England reported a February 2025 national ASD16 peak after a single provider submission and a subsequent March fall",  # Summarises the February release notice
  "https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2024-to-march-2025/data-quality",  # Records the February notice source
  as.Date("2025-12-31"), "The Owl Centre (8K891)",  # Records the December provider and month
  "NHS England reported a December 2025 national ASD16 increase after this provider began flowing suspected-autism referrals",  # Summarises the December release notice
  "https://digital.nhs.uk/data-and-information/publications/statistical/autism-statistics/april-2025-to-march-2026/data-quality"  # Records the December notice source
)  # Finishes recording coincident national notices

# Retain every event meeting both analyst-defined caseload thresholds.
abrupt_asd16_flags <- asd16_changes %>%  # Starts with all consecutive monthly changes
  filter(abrupt_change) %>%  # Retains events exceeding both prespecified thresholds
  left_join(abrupt_notice_context, by = "reporting_period_end", relationship = "many-to-one") %>%  # Adds any notice that occurred in the same month
  mutate(  # Makes notice timing and attribution explicit for every event
    notice_timing = if_else(  # Classifies temporal correspondence with a release notice
      !is.na(notice_provider),  # Identifies months with a documented notice
      "Coincided with a release-specific provider notice",  # Labels temporal correspondence
      "No coincident release-specific provider notice"  # Labels months without a matching notice
    ),  # Finishes classifying notice timing
    notice_provider = coalesce(notice_provider, ""),  # Replaces absent provider names with empty text
    notice_context = coalesce(  # Supplies context for events without a documented notice
      notice_context,  # Retains the published notice summary when available
      "No provider-specific ASD16 notice was identified for this month in the two annual Autism Statistics releases"  # States that no month-specific notice was found
    ),  # Finishes completing notice context
    notice_url = coalesce(notice_url, ""),  # Replaces absent notice links with empty text
    notice_attribution = if_else(  # Separates timing from provider-to-area attribution
      nzchar(notice_provider),  # Identifies events coinciding with a named national notice
      "Temporal correspondence only; provider-to-sub-ICB attribution was unavailable",  # Avoids assigning a national provider notice to a specific area
      "No release-specific provider attribution"  # Records the absence of a relevant notice
    ),  # Finishes stating notice attribution
    threshold_basis = paste0(  # Records the exact analyst-defined rule
      "Prespecified analyst-defined ad hoc rule: absolute monthly change >",  # Introduces the relative threshold
      100 * config$abrupt_relative_threshold, "% and >",  # Inserts the percentage threshold
      config$abrupt_absolute_threshold,  # Inserts the people-count threshold
      " people; not an NHS data-quality threshold"  # Distinguishes the rule from publisher criteria
    )  # Finishes recording the threshold rule
  ) %>%  # Passes flagged events to the review-focused field selection
  select(  # Removes constant metric and disclosure fields already checked above
    reporting_period_end, sicbl_code_hcode, subicb_name,  # Retains event month and area identification
    previous_reporting_period_end, previous_asd16, current_asd16,  # Retains the two compared periods and counts
    absolute_change, absolute_change_magnitude, relative_change_magnitude,  # Retains signed, absolute, and relative change measures
    notice_provider, notice_context, notice_url, notice_timing, notice_attribution,  # Retains notice evidence and its interpretation
    threshold_basis  # Retains the exact flagging rule
  )  # Finishes selecting abrupt-change evidence

# Save event-level caseload changes and notice-timing evidence.
write_csv(  # Writes one row per threshold-exceeding area-month
  abrupt_asd16_flags,  # Supplies caseload changes and contextual notice fields
  file.path(config$log_dir, "abrupt_asd16_flags.csv"),  # Uses the analysis log directory
  na = ""  # Writes absent notice fields as empty values
)  # Finishes saving abrupt-change evidence

# Reduce flagged events to the alternative-population exclusion list.
abrupt_flagged_areas <- abrupt_asd16_flags %>%  # Starts with all threshold-exceeding events
  group_by(sicbl_code_hcode, subicb_name) %>%  # Groups repeated events within each flagged sub-ICB
  summarise(  # Describes the number and timing of flagged events
    flagged_events = n(),  # Counts all flagged months in the area
    first_flagged_month = min(reporting_period_end),  # Records the first flagged month
    last_flagged_month = max(reporting_period_end),  # Records the last flagged month
    notice_coincident_events = sum(notice_timing == "Coincided with a release-specific provider notice"),  # Counts events sharing a month with a national notice
    other_flagged_events = flagged_events - notice_coincident_events,  # Counts events without a coincident notice
    .groups = "drop"  # Returns an ungrouped area-level table
  ) %>%  # Passes flagged areas to stable ordering
  arrange(sicbl_code_hcode)  # Orders the exclusion list by short sub-ICB code

# Save the machine-readable caseload-stability exclusion list.
write_csv(  # Writes one row per flagged area
  abrupt_flagged_areas,  # Supplies event counts, dates, and notice correspondence
  file.path(config$derived_dir, "abrupt_flagged_areas.csv"),  # Uses the derived-data directory for sensitivity analysis
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the exclusion list

# Describe retained and excluded areas as distinct analysis populations.
abrupt_population_summary <- analysis_data %>%  # Starts with the primary quarterly analytical records
  group_by(sicbl_code_hcode) %>%  # Forms one group per sub-ICB
  summarise(  # Reduces each area to primary observations and fixed characteristics
    primary_observations = sum(!is.na(asd25)),  # Counts observed primary waiting-time outcomes
    imd = first(imd),  # Retains the fixed overall IMD score
    resident_population = first(resident_population),  # Retains the fixed resident population
    .groups = "drop"  # Returns an ungrouped area-level table
  ) %>%  # Passes area summaries to population classification
  mutate(  # Labels areas by the caseload-stability rule
    analysis_population = if_else(  # Tests membership in the flagged-area list
      sicbl_code_hcode %in% abrupt_flagged_areas$sicbl_code_hcode,  # Identifies areas excluded by the sensitivity restriction
      "Excluded by caseload-stability rule",  # Labels excluded areas
      "Retained by caseload-stability rule"  # Labels retained areas
    )  # Finishes classifying analysis populations
  ) %>%  # Passes classified areas to group summaries
  group_by(analysis_population) %>%  # Forms retained and excluded groups
  summarise(  # Describes the size and characteristics of each group
    areas = n(),  # Counts sub-ICBs
    primary_observations = sum(primary_observations),  # Counts observed primary area-quarters
    mean_imd = mean(imd),  # Calculates mean overall IMD
    median_imd = median(imd),  # Calculates median overall IMD
    mean_resident_population = mean(resident_population),  # Calculates mean resident population
    median_resident_population = median(resident_population),  # Calculates median resident population
    .groups = "drop"  # Returns an ungrouped two-row table
  ) %>%  # Passes population summaries to reporting order
  arrange(match(analysis_population, c("Retained by caseload-stability rule", "Excluded by caseload-stability rule")))  # Places the retained group before the excluded group

# Require retained and excluded groups to cover the full analysis population.
assert_true(  # Reconciles the population summary with the primary data and exclusion list
  sum(abrupt_population_summary$areas) == n_distinct(analysis_data$sicbl_code_hcode) &&  # Requires all 106 primary areas
    abrupt_population_summary$areas[abrupt_population_summary$analysis_population == "Excluded by caseload-stability rule"] == nrow(abrupt_flagged_areas),  # Requires one excluded group member per flagged area
  "Caseload-stability population summary did not reconcile."  # Explains an inconsistent restriction summary
)  # Finishes reconciling analysis populations

# Save a concise caseload-stability population summary for reporting.
write_csv(  # Writes retained and excluded population characteristics
  abrupt_population_summary,  # Supplies area counts, primary observations, IMD, and population summaries
  file.path(config$output_dir, "abrupt_caseload_restriction_summary.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the restriction summary

# Confirm that the descriptive-analysis stage completed.
message("Descriptive analyses complete")  # Reports successful completion in the run log
