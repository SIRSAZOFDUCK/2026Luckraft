# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths, thresholds, and checks available

# Load the reshaping functions used to create area-period datasets.
suppressPackageStartupMessages(library(tidyr))  # Provides the long-to-wide and table-crossing functions

# Read the verified calendar-2025 AWTS panel with explicit core types.
awts_long <- read_csv(  # Imports the long sub-ICB outcome dataset from stage 01
  file.path(config$derived_dir, "awts_2025_long.csv"),  # Uses the verified derived-data location
  col_types = cols(  # Fixes types for dates, values, and disclosure flags
    reporting_period_end = col_date(),  # Reads each month end as a date
    is_quarter_end = col_logical(),  # Reads the quarter-end indicator
    metric_value_numeric = col_double(),  # Reads visible metric values as numbers
    is_suppressed = col_logical(),  # Reads the disclosure-control indicator
    is_blank = col_logical(),  # Reads the source-blank indicator
    .default = col_character()  # Preserves codes, names, and metric identifiers as text
  ),  # Finishes defining the AWTS input types
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading the long AWTS panel

# Restrict the panel to the 106 identifiable analytical areas.
awts_month <- awts_long %>%  # Starts with all published areas, including the unknown-area row
  filter(sicbl_code_hcode != "UNKNOWN")  # Removes the national unknown-area record

# Require one long record per area, month, and required metric.
assert_true(  # Checks the expected long-data size before reshaping
  nrow(awts_month) == 106L * 12L * length(config$required_metrics),  # Requires 106 areas, 12 months, and every retained metric
  "Monthly AWTS rows do not match 106 areas by 12 months by required metrics."  # Explains an incomplete long panel
)  # Finishes checking the long monthly grain

# Reshape visible metric values to one row per area-month.
numeric_wide <- awts_month %>%  # Starts with the checked long monthly panel
  select(reporting_period_end, is_quarter_end, sicbl_code_hcode, subicb_name, metric, metric_value_numeric) %>%  # Retains the area-month identifiers and numeric values
  pivot_wider(names_from = metric, values_from = metric_value_numeric)  # Creates one numeric column for each retained metric

# Reshape suppression indicators with a clear metric-specific prefix.
suppression_wide <- awts_month %>%  # Starts with the checked long monthly panel
  select(reporting_period_end, sicbl_code_hcode, metric, is_suppressed) %>%  # Retains keys and suppression flags
  pivot_wider(names_from = metric, values_from = is_suppressed, names_prefix = "suppressed_")  # Creates one suppression column per metric

# Reshape source-blank indicators with a clear metric-specific prefix.
blank_wide <- awts_month %>%  # Starts with the checked long monthly panel
  select(reporting_period_end, sicbl_code_hcode, metric, is_blank) %>%  # Retains keys and blank flags
  pivot_wider(names_from = metric, values_from = is_blank, names_prefix = "blank_")  # Creates one blank column per metric

# Combine numeric values and disclosure flags at the area-month level.
area_month <- numeric_wide %>%  # Starts with one numeric record per area-month
  left_join(  # Adds the matching suppression flags
    suppression_wide,  # Supplies one suppression record per area-month
    by = c("reporting_period_end", "sicbl_code_hcode"),  # Joins on the area-month key
    relationship = "one-to-one"  # Rejects duplicated area-month records in either table
  ) %>%  # Passes values and suppression flags to the next join
  left_join(  # Adds the matching source-blank flags
    blank_wide,  # Supplies one blank record per area-month
    by = c("reporting_period_end", "sicbl_code_hcode"),  # Joins on the area-month key
    relationship = "one-to-one"  # Rejects duplicated area-month records in either table
  )  # Finishes combining monthly values and disclosure flags

# Require one record for every expected area-month.
assert_true(  # Checks the wide monthly panel size and area coverage
  nrow(area_month) == 106L * 12L && n_distinct(area_month$sicbl_code_hcode) == 106L,  # Requires 1,272 rows across 106 areas
  "The AWTS reshape did not produce 1,272 records across 106 areas."  # Explains an invalid area-month panel
)  # Finishes checking the wide monthly panel

# Read the fixed sub-ICB covariates prepared in stage 02.
subicb_covariates <- read_csv(  # Imports one checked covariate row per sub-ICB
  file.path(config$derived_dir, "subicb_covariates_2025.csv"),  # Uses the verified derived-data location
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading the area covariates

# Add one fixed covariate record to every area-month.
area_month <- area_month %>%  # Starts with the wide AWTS area-month panel
  left_join(  # Adds population, composition, and deprivation measures
    subicb_covariates,  # Supplies one covariate record per short sub-ICB code
    by = "sicbl_code_hcode",  # Joins on the short code shared with AWTS
    relationship = "many-to-one"  # Requires one covariate match for each repeated area
  )  # Finishes linking fixed covariates

# Require complete geography, population, and deprivation linkage.
assert_true(  # Checks every covariate used by later analysis
  !anyNA(select(area_month, icb_code, resident_population, imd, imd_sd, income, income_sd, pct_under18, pct_female, pct_nonwhite, pct_urban)),  # Rejects an unmatched or incomplete area record
  "One or more area-months failed covariate linkage."  # Explains incomplete covariate linkage
)  # Finishes checking area covariates

# Require each linked area to contribute all 12 calendar months.
assert_true(  # Checks the repeated monthly structure within areas
  all(count(area_month, sicbl_code_hcode)[["n"]] == 12L),  # Requires exactly 12 records for every sub-ICB
  "A linked sub-ICB does not contribute 12 monthly records."  # Explains an incomplete within-area panel
)  # Finishes checking monthly area coverage

# Add chronological month fields and clearly named waiting-time measures.
area_month <- area_month %>%  # Starts with the linked area-month panel
  mutate(  # Creates period labels and direct aliases for modelled waiting-time fields
    month_index = as.integer(format(reporting_period_end, "%m")),  # Records the calendar month number
    month = factor(month_index, levels = 1:12, labels = month.name),  # Creates chronological month labels
    asd25 = ASD25,  # Renames the all-age median waiting time
    asd25_child = ASD25a,  # Renames the child median waiting time
    asd25_adult = ASD25b,  # Renames the adult median waiting time
    asd26 = ASD26,  # Renames the all-age contacted-referral count
    asd26_child = ASD26a,  # Renames the child contacted-referral count
    asd26_adult = ASD26b  # Renames the adult contacted-referral count
  )  # Finishes adding period and waiting-time fields

# Require observed and positive monthly backlog denominators.
assert_true(  # Checks the two counts used as backlog denominators
  !any(area_month$suppressed_ASD16 | area_month$blank_ASD16 | area_month$suppressed_ASD16a | area_month$blank_ASD16a) &&  # Rejects suppressed or blank denominator counts
    all(area_month$ASD16 > 0) && all(area_month$ASD16a > 0),  # Requires both denominator counts to be positive
  "A required backlog denominator is suppressed, blank, or nonpositive."  # Explains an invalid backlog denominator
)  # Finishes checking backlog denominators

# Require missing ASD18a and ASD18b counts to be explicitly suppressed.
assert_true(  # Checks disclosure flags for the two modelled contact numerators
  all(!is.na(area_month$ASD18a) | area_month$suppressed_ASD18a) &&  # Requires a suppression flag whenever ASD18a is missing
    all(!is.na(area_month$ASD18b) | area_month$suppressed_ASD18b) &&  # Requires a suppression flag whenever ASD18b is missing
    !any(area_month$blank_ASD18a | area_month$blank_ASD18b),  # Rejects unexplained source blanks in either numerator
  "A monthly ASD18a or ASD18b value is missing without suppression."  # Explains an unclassified missing numerator
)  # Finishes checking numerator disclosure flags

# Require each visible backlog component to remain within its denominator.
assert_true(  # Checks published count relationships before deriving proportions
  all(area_month$ASD16a <= area_month$ASD16) &&  # Requires 13-week referrals not to exceed all open referrals
    all(area_month$ASD18[!area_month$suppressed_ASD18] <= area_month$ASD16a[!area_month$suppressed_ASD18]) &&  # Checks visible ASD18 counts against ASD16a
    all(area_month$ASD18a[!area_month$suppressed_ASD18a] <= area_month$ASD16a[!area_month$suppressed_ASD18a]) &&  # Checks visible ASD18a counts against ASD16a
    all(area_month$ASD18b[!area_month$suppressed_ASD18b] <= area_month$ASD16a[!area_month$suppressed_ASD18b]),  # Checks visible ASD18b counts against ASD16a
  "A published backlog numerator exceeds its denominator."  # Explains an impossible published count relationship
)  # Finishes checking backlog components

# Require the three prespecified suppressed-count assignments.
assert_true(  # Checks both the names and values promised in the analysis methods
  identical(names(config$suppression_values), c("lower", "midpoint", "upper")) &&  # Requires clear lower, midpoint, and upper labels
    identical(as.numeric(config$suppression_values), c(0, 2, 4)),  # Requires assignments of zero, two, and four people
  "Suppression scenarios must be lower 0, midpoint 2, and upper 4."  # Explains an altered suppression specification
)  # Finishes checking suppressed-count assignments

# Store the three suppressed-count values with short analytical names.
suppression_lower <- unname(config$suppression_values[["lower"]])  # Retrieves the lower assignment of zero

# Store the midpoint suppressed-count assignment.
suppression_midpoint <- unname(config$suppression_values[["midpoint"]])  # Retrieves the midpoint assignment of two

# Store the upper suppressed-count assignment.
suppression_upper <- unname(config$suppression_values[["upper"]])  # Retrieves the upper assignment of four

# Describe the suppressed-count assignments for the sample-flow log.
suppression_description <- sprintf(  # Builds the exact handling statement used for scenario rows
  "Suppressed numerators assigned %s, %s or %s",  # States the three assignments in ascending order
  suppression_lower, suppression_midpoint, suppression_upper  # Inserts the configured values
)  # Finishes describing the suppression scenarios

# Derive monthly backlog outcomes under complete-case and disclosure-compatible scenarios.
area_month <- area_month %>%  # Starts with checked monthly counts and covariates
  mutate(  # Creates all prespecified backlog numerators, denominators, and proportions
    prolonged_numerator = ASD16a,  # Uses open referrals lasting at least 13 weeks as the prolonged numerator
    prolonged_denominator = ASD16,  # Uses all open referrals as the prolonged denominator
    prolonged_proportion = prolonged_numerator / prolonged_denominator,  # Calculates the prolonged backlog share
    late_numerator_complete_case = if_else(suppressed_ASD18a, NA_real_, ASD18a),  # Leaves suppressed late-contact counts missing
    late_numerator_s0 = if_else(suppressed_ASD18a, suppression_lower, ASD18a),  # Assigns zero to suppressed late-contact counts
    late_numerator_s2 = if_else(suppressed_ASD18a, suppression_midpoint, ASD18a),  # Assigns two to suppressed late-contact counts
    late_numerator_s4 = if_else(suppressed_ASD18a, suppression_upper, ASD18a),  # Assigns four to suppressed late-contact counts
    late_denominator = ASD16a,  # Uses referrals open at least 13 weeks as the late-contact denominator
    late_proportion_complete_case = late_numerator_complete_case / late_denominator,  # Calculates the complete-case late-contact share
    late_proportion_s0 = late_numerator_s0 / late_denominator,  # Calculates the lower-bound late-contact share
    late_proportion_s2 = late_numerator_s2 / late_denominator,  # Calculates the midpoint late-contact share
    late_proportion_s4 = late_numerator_s4 / late_denominator,  # Calculates the upper-bound late-contact share
    no_contact_numerator_complete_case = if_else(suppressed_ASD18b, NA_real_, ASD18b),  # Leaves suppressed no-contact counts missing
    no_contact_numerator_s0 = if_else(suppressed_ASD18b, suppression_lower, ASD18b),  # Assigns zero to suppressed no-contact counts
    no_contact_numerator_s2 = if_else(suppressed_ASD18b, suppression_midpoint, ASD18b),  # Assigns two to suppressed no-contact counts
    no_contact_numerator_s4 = if_else(suppressed_ASD18b, suppression_upper, ASD18b),  # Assigns four to suppressed no-contact counts
    no_contact_denominator = ASD16a,  # Uses referrals open at least 13 weeks as the no-contact denominator
    no_contact_proportion_complete_case = no_contact_numerator_complete_case / no_contact_denominator,  # Calculates the complete-case no-contact share
    no_contact_proportion_s0 = no_contact_numerator_s0 / no_contact_denominator,  # Calculates the lower-bound no-contact share
    no_contact_proportion_s2 = no_contact_numerator_s2 / no_contact_denominator,  # Calculates the midpoint no-contact share
    no_contact_proportion_s4 = no_contact_numerator_s4 / no_contact_denominator,  # Calculates the upper-bound no-contact share
    open_referrals_per_100k = 100000 * ASD16 / resident_population,  # Standardises open referrals to the resident population
    complete_case_prolonged = !suppressed_ASD16a & !suppressed_ASD16,  # Marks observed prolonged-backlog records
    complete_case_late = !suppressed_ASD18a & !suppressed_ASD16a,  # Marks observed late-contact records
    complete_case_no_contact = !suppressed_ASD18b & !suppressed_ASD16a,  # Marks observed no-contact records
    late_scenarios_available = !is.na(late_proportion_s0) & !is.na(late_proportion_s2) & !is.na(late_proportion_s4),  # Marks records available in all late-contact scenarios
    no_contact_scenarios_available = !is.na(no_contact_proportion_s0) & !is.na(no_contact_proportion_s2) & !is.na(no_contact_proportion_s4)  # Marks records available in all no-contact scenarios
  )  # Finishes deriving monthly backlog outcomes

# Require every scenario numerator to remain within its disclosure-compatible denominator.
assert_true(  # Checks all six substituted numerators
  all(area_month$late_numerator_s0 <= area_month$late_denominator) &&  # Checks the zero late-contact assignment
    all(area_month$late_numerator_s2 <= area_month$late_denominator) &&  # Checks the midpoint late-contact assignment
    all(area_month$late_numerator_s4 <= area_month$late_denominator) &&  # Checks the upper late-contact assignment
    all(area_month$no_contact_numerator_s0 <= area_month$no_contact_denominator) &&  # Checks the zero no-contact assignment
    all(area_month$no_contact_numerator_s2 <= area_month$no_contact_denominator) &&  # Checks the midpoint no-contact assignment
    all(area_month$no_contact_numerator_s4 <= area_month$no_contact_denominator),  # Checks the upper no-contact assignment
  "A suppressed-count assignment exceeds its denominator."  # Explains an impossible disclosure scenario
)  # Finishes checking scenario numerators

# Collect every derived backlog proportion for a common range check.
derived_proportions <- c(  # Lists complete-case and scenario proportions
  "prolonged_proportion",  # Includes the prolonged backlog share
  "late_proportion_complete_case",  # Includes complete-case late contact
  "late_proportion_s0", "late_proportion_s2", "late_proportion_s4",  # Includes all late-contact scenarios
  "no_contact_proportion_complete_case",  # Includes complete-case no contact
  "no_contact_proportion_s0", "no_contact_proportion_s2", "no_contact_proportion_s4"  # Includes all no-contact scenarios
)  # Finishes listing derived proportions

# Flatten the derived proportions for one missing-aware range check.
proportion_values <- unlist(select(area_month, all_of(derived_proportions)))  # Combines all proportion values while retaining missing records

# Require every observed derived proportion to lie between zero and one.
assert_true(  # Checks the mathematical range of all backlog outcomes
  all(proportion_values[!is.na(proportion_values)] >= 0 & proportion_values[!is.na(proportion_values)] <= 1),  # Allows missing complete-case values but no impossible observed values
  "A derived backlog proportion is outside zero to one."  # Explains an invalid derived proportion
)  # Finishes checking backlog proportion ranges

# Mark areas with complete 12-month records for each backlog handling rule.
area_month <- area_month %>%  # Starts with monthly outcome availability flags
  group_by(sicbl_code_hcode) %>%  # Evaluates completeness separately within each sub-ICB
  mutate(  # Repeats each area-level balance result across its 12 records
    balanced_prolonged = sum(complete_case_prolonged) == 12L,  # Marks areas with 12 observed prolonged-backlog records
    balanced_late_complete_case = sum(complete_case_late) == 12L,  # Marks areas with 12 observed late-contact records
    balanced_late_scenarios = sum(late_scenarios_available) == 12L,  # Marks areas available in every late-contact scenario month
    balanced_no_contact_complete_case = sum(complete_case_no_contact) == 12L,  # Marks areas with 12 observed no-contact records
    balanced_no_contact_scenarios = sum(no_contact_scenarios_available) == 12L  # Marks areas available in every no-contact scenario month
  ) %>%  # Passes the flagged panel to group removal
  ungroup()  # Restores an ungrouped area-month table

# Select the four non-overlapping quarter ends and mark complete waiting-time panels.
area_quarter <- area_month %>%  # Starts with the fully derived monthly panel
  filter(is_quarter_end) %>%  # Retains March, June, September, and December
  mutate(  # Creates the chronological quarter label
    quarter = factor(  # Converts matched quarter positions to a labelled factor
      match(reporting_period_end, config$quarter_ends),  # Matches each date to the four configured quarter ends
      levels = 1:4,  # Fixes the chronological factor order
      labels = c("March", "June", "September", "December")  # Gives each quarter its month-end label
    )  # Finishes creating the quarter factor
  ) %>%  # Passes quarter-labelled records to area-level completeness checks
  group_by(sicbl_code_hcode) %>%  # Evaluates waiting-time completeness within each sub-ICB
  mutate(  # Repeats each area-level four-quarter result across its records
    balanced_asd25 = sum(!is.na(asd25)) == 4L,  # Marks complete all-age waiting-time panels
    balanced_asd25_child = sum(!is.na(asd25_child)) == 4L,  # Marks complete child waiting-time panels
    balanced_asd25_adult = sum(!is.na(asd25_adult)) == 4L  # Marks complete adult waiting-time panels
  ) %>%  # Passes the flagged panel to group removal
  ungroup()  # Restores an ungrouped area-quarter table

# Require 424 valid records across the four configured quarter ends.
assert_true(  # Checks quarterly size, area coverage, and date matching
  nrow(area_quarter) == 106L * 4L &&  # Requires four records for each of 106 areas
    n_distinct(area_quarter$sicbl_code_hcode) == 106L &&  # Requires all analytical areas
    !anyNA(area_quarter$quarter),  # Requires every selected date to match a configured quarter
  "The quarter-end subset did not produce 424 valid area-quarter records."  # Explains an invalid quarterly panel
)  # Finishes checking the area-quarter grain

# Pair each published waiting-time median with its contacted-referral count.
median_count_pairs <- tribble(  # Defines the three information-volume checks
  ~outcome, ~median_variable, ~count_variable, ~suppressed_count_variable,  # Names the check fields
  "ASD25", "asd25", "asd26", "suppressed_ASD26",  # Pairs the all-age median and count
  "ASD25 child", "asd25_child", "asd26_child", "suppressed_ASD26a",  # Pairs the child median and count
  "ASD25 adult", "asd25_adult", "asd26_adult", "suppressed_ASD26b"  # Pairs the adult median and count
)  # Finishes defining median-count pairs

# Summarise count availability for every observed waiting-time median.
median_count_checks <- pmap_dfr(  # Applies the same check to each median-count pair
  median_count_pairs,  # Supplies the three defined outcome pairs
  function(outcome, median_variable, count_variable, suppressed_count_variable) {  # Checks one waiting-time outcome
    observed_median <- !is.na(area_quarter[[median_variable]])  # Marks area-quarters with a published median
    tibble(  # Returns count-availability evidence for this outcome
      outcome = outcome,  # Records the waiting-time outcome name
      observed_medians = sum(observed_median),  # Counts published medians
      count_available = sum(observed_median & !is.na(area_quarter[[count_variable]])),  # Counts observed medians with a visible contacted-referral count
      count_suppressed = sum(observed_median & area_quarter[[suppressed_count_variable]]),  # Counts observed medians with a suppressed count
      nonpositive_counts = sum(observed_median & area_quarter[[count_variable]] <= 0, na.rm = TRUE)  # Counts invalid zero or negative information volumes
    )  # Finishes the outcome-specific count summary
  }  # Finishes checking one median-count pair
)  # Finishes checking all three waiting-time outcomes

# Require a visible positive contacted-referral count for every observed median.
assert_true(  # Checks the information-volume source for modelled medians
  all(median_count_checks$observed_medians == median_count_checks$count_available) &&  # Requires a count beside every observed median
    all(median_count_checks$count_suppressed == 0L) &&  # Rejects suppressed counts beside observed medians
    all(median_count_checks$nonpositive_counts == 0L),  # Rejects zero or negative counts
  "An observed ASD25-family median lacks a positive ASD26-family count."  # Explains an invalid median-count pair
)  # Finishes checking contacted-referral counts

# Return the lowest count compatible with nearest-five rounding.
rounded_count_lower <- function(value) {  # Defines the lower endpoint used in reconciliation
  pmax(5, value - 2)  # Subtracts two while enforcing the minimum published unsuppressed count
}  # Finishes calculating the lower rounded-count endpoint

# Return the highest count compatible with nearest-five rounding.
rounded_count_upper <- function(value) {  # Defines the upper endpoint used in reconciliation
  value + 2  # Adds two to the published nearest-five count
}  # Finishes calculating the upper rounded-count endpoint

# Compare one count-derived percentage with its published percentage.
build_rounding_check <- function(data, numerator, denominator, percentage, suppressed_numerator, suppressed_percentage, outcome_name) {  # Defines one publisher-rounding check
  check_data <- data %>%  # Starts with the monthly analytical records
    transmute(  # Retains and renames only fields required by the check
      reporting_period_end,  # Retains the month end
      sicbl_code_hcode,  # Retains the sub-ICB identifier
      outcome = outcome_name,  # Records the numerator-denominator comparison
      numerator = .data[[numerator]],  # Retrieves the selected published numerator
      denominator = .data[[denominator]],  # Retrieves the selected published denominator
      published_percentage = .data[[percentage]],  # Retrieves the selected published percentage
      numerator_suppressed = .data[[suppressed_numerator]],  # Retrieves the numerator disclosure flag
      percentage_suppressed = .data[[suppressed_percentage]]  # Retrieves the percentage disclosure flag
    )  # Finishes selecting rounding-check fields
  check_data %>%  # Starts with the selected count and percentage fields
    mutate(  # Derives compatible count and percentage intervals
      eligible = !numerator_suppressed & !percentage_suppressed & !is.na(numerator) & !is.na(denominator) & !is.na(published_percentage),  # Restricts the comparison to visible complete values
      numerator_lower = if_else(eligible, rounded_count_lower(numerator), NA_real_),  # Calculates the lowest compatible numerator
      numerator_upper = if_else(eligible, rounded_count_upper(numerator), NA_real_),  # Calculates the highest compatible numerator
      denominator_lower = if_else(eligible, rounded_count_lower(denominator), NA_real_),  # Calculates the lowest compatible denominator
      denominator_upper = if_else(eligible, rounded_count_upper(denominator), NA_real_),  # Calculates the highest compatible denominator
      derived_percentage_lower = 100 * numerator_lower / denominator_upper,  # Calculates the lowest compatible derived percentage
      derived_percentage_upper = pmin(100, 100 * numerator_upper / denominator_lower),  # Calculates the highest compatible derived percentage
      published_percentage_lower = pmax(0, published_percentage - 0.5),  # Allows the published integer percentage to round down by half a point
      published_percentage_upper = pmin(100, published_percentage + 0.5),  # Allows the published integer percentage to round up by half a point
      compatible = if_else(  # Tests overlap between derived and published intervals
        eligible,  # Performs the test only for visible complete records
        derived_percentage_upper >= published_percentage_lower & derived_percentage_lower <= published_percentage_upper,  # Requires the two intervals to overlap
        NA  # Leaves ineligible records unclassified
      )  # Finishes testing interval compatibility
    )  # Finishes deriving rounding compatibility
}  # Finishes the publisher-rounding function

# Check the ASD18-to-ASD16a percentage against published ASD19.
rounding_asd18 <- build_rounding_check(  # Builds the broad contact-related reconciliation
  area_month, "ASD18", "ASD16a", "ASD19",  # Supplies the published count and percentage fields
  "suppressed_ASD18", "suppressed_ASD19", "ASD18 / ASD16a"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18 against ASD19

# Check the ASD18a-to-ASD16a percentage against published ASD19a.
rounding_asd18a <- build_rounding_check(  # Builds the late-contact reconciliation
  area_month, "ASD18a", "ASD16a", "ASD19a",  # Supplies the published count and percentage fields
  "suppressed_ASD18a", "suppressed_ASD19a", "ASD18a / ASD16a"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18a against ASD19a

# Check the ASD18b-to-ASD16a percentage against published ASD19b.
rounding_asd18b <- build_rounding_check(  # Builds the no-contact reconciliation
  area_month, "ASD18b", "ASD16a", "ASD19b",  # Supplies the published count and percentage fields
  "suppressed_ASD18b", "suppressed_ASD19b", "ASD18b / ASD16a"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18b against ASD19b

# Combine all three count-to-percentage reconciliation results.
rounding_compatibility <- bind_rows(  # Stacks the checks without changing their order
  rounding_asd18, rounding_asd18a, rounding_asd18b  # Supplies broad, late, and no-contact results
)  # Finishes combining rounding checks

# Require every eligible count-derived interval to overlap its published interval.
assert_true(  # Checks all visible publisher percentages
  all(rounding_compatibility$compatible[rounding_compatibility$eligible]),  # Requires compatibility wherever the comparison is possible
  "A component-derived proportion conflicts with publisher rounding."  # Explains a count-percentage reconciliation failure
)  # Finishes checking rounding compatibility

# Save detailed evidence from the publisher-rounding checks.
write_csv(  # Writes one row per area-month and checked component
  rounding_compatibility,  # Supplies all eligibility, interval, and compatibility fields
  file.path(config$log_dir, "rounding_compatibility.csv"),  # Uses the analysis log directory
  na = ""  # Writes ineligible interval fields as empty values
)  # Finishes saving rounding evidence

# Retain only fields used by later monthly backlog analyses.
analysis_area_month <- area_month %>%  # Starts with the complete checked area-month table
  select(  # Removes waiting-time, raw disclosure, and temporary balance fields not used downstream
    reporting_period_end, is_quarter_end,  # Retains month timing and quarter-end selection fields
    sicbl_code_hcode, subicb_name, icb_code,  # Retains area identification and clustering fields
    resident_population, pct_under18, pct_female, pct_nonwhite, pct_urban,  # Retains population and composition covariates
    imd, imd_sd, income, income_sd, imd_quintile,  # Retains deprivation measures used in descriptions and models
    month_index, month,  # Retains numeric and labelled calendar month fields
    ASD16a,  # Retains the relevant caseload for late-contact missingness comparisons
    prolonged_numerator, prolonged_denominator, prolonged_proportion,  # Retains the prolonged-backlog model fields
    late_numerator_complete_case, late_numerator_s0, late_numerator_s2, late_numerator_s4, late_denominator,  # Retains all late-contact numerators and their denominator
    late_proportion_complete_case, late_proportion_s0, late_proportion_s2, late_proportion_s4,  # Retains all late-contact outcome variants
    no_contact_numerator_complete_case, no_contact_numerator_s0, no_contact_numerator_s2, no_contact_numerator_s4, no_contact_denominator,  # Retains all no-contact numerators and their denominator
    no_contact_proportion_complete_case, no_contact_proportion_s0, no_contact_proportion_s2, no_contact_proportion_s4,  # Retains all no-contact outcome variants
    open_referrals_per_100k,  # Retains the population-standardised backlog descriptor
    balanced_late_complete_case, balanced_no_contact_complete_case  # Retains the two balance flags used in sensitivity analyses
  ) %>%  # Passes the downstream monthly fields to stable ordering
  arrange(sicbl_code_hcode, reporting_period_end)  # Orders records by area and month

# Save the monthly dataset used by backlog models and diagnostics.
write_csv(  # Writes the reduced area-month analytical source
  analysis_area_month,  # Supplies only fields used after this stage
  file.path(config$derived_dir, "analysis_area_month.csv"),  # Uses the derived-data directory
  na = ""  # Writes missing complete-case outcomes as empty values
)  # Finishes saving the monthly analysis dataset

# Retain only fields used by later quarterly waiting-time analyses.
analysis_area_quarter <- area_quarter %>%  # Starts with the complete checked area-quarter table
  select(  # Removes monthly backlog, raw disclosure, and redundant period fields
    reporting_period_end, quarter,  # Retains the quarter date and chronological label
    sicbl_code_hcode, subicb_name, icb_code,  # Retains area identification and clustering fields
    resident_population, pct_under18, pct_female, pct_nonwhite, pct_urban,  # Retains population and composition covariates
    imd, imd_sd, income, income_sd, imd_quintile,  # Retains deprivation measures used in descriptions and models
    ASD16,  # Retains the relevant caseload for waiting-time missingness comparisons
    asd25, asd25_child, asd25_adult,  # Retains the three published median waiting-time outcomes
    asd26, asd26_child, asd26_adult,  # Retains their contacted-referral information volumes
    balanced_asd25, balanced_asd25_child, balanced_asd25_adult  # Retains complete-panel flags used in sensitivity analyses
  ) %>%  # Passes the downstream quarterly fields to stable ordering
  arrange(sicbl_code_hcode, reporting_period_end)  # Orders records by area and quarter

# Save the quarterly dataset used by waiting-time models and figures.
write_csv(  # Writes the reduced area-quarter analytical source
  analysis_area_quarter,  # Supplies only fields used after this stage
  file.path(config$derived_dir, "analysis_area_quarter.csv"),  # Uses the derived-data directory
  na = ""  # Writes suppressed median outcomes as empty values
)  # Finishes saving the quarterly analysis dataset

# Summarise suppression and missingness in each outcome's native time unit.
suppression_missingness <- bind_rows(  # Stacks quarterly waiting-time and monthly backlog summaries
  area_quarter %>% transmute(reporting_period_end, time_basis = "Quarter", outcome = "ASD25", suppressed = suppressed_ASD25, missing = is.na(asd25)),  # Summarises all-age waiting-time availability
  area_quarter %>% transmute(reporting_period_end, time_basis = "Quarter", outcome = "ASD25 child", suppressed = suppressed_ASD25a, missing = is.na(asd25_child)),  # Summarises child waiting-time availability
  area_quarter %>% transmute(reporting_period_end, time_basis = "Quarter", outcome = "ASD25 adult", suppressed = suppressed_ASD25b, missing = is.na(asd25_adult)),  # Summarises adult waiting-time availability
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Prolonged backlog", suppressed = !complete_case_prolonged, missing = !complete_case_prolonged),  # Summarises prolonged-backlog completeness
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Late contact", suppressed = !complete_case_late, missing = !complete_case_late),  # Summarises late-contact complete cases
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "No contact", suppressed = !complete_case_no_contact, missing = !complete_case_no_contact)  # Summarises no-contact complete cases
) %>%  # Passes record-level availability to period-outcome aggregation
  group_by(reporting_period_end, time_basis, outcome) %>%  # Groups records within each outcome period
  summarise(  # Counts eligible, suppressed, missing, and usable area-periods
    eligible_area_periods = n(),  # Counts all 106 areas in the period
    suppressed_area_periods = sum(suppressed),  # Counts disclosure-controlled area-periods
    missing_area_periods = sum(missing),  # Counts area-periods excluded as missing
    usable_area_periods = sum(!missing),  # Counts area-periods available for complete-case analysis
    .groups = "drop"  # Returns an ungrouped summary table
  )  # Finishes summarising suppression and missingness

# Save outcome-specific missingness counts for reporting.
write_csv(  # Writes one row per outcome period
  suppression_missingness,  # Supplies eligible, missing, and usable counts
  file.path(config$log_dir, "suppression_missingness.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving suppression and missingness

# Record observations, contributing areas, and balanced panels for every planned outcome.
model_sample_flow <- tribble(  # Creates the prespecified model-sample table
  ~outcome, ~time_basis, ~eligible_area_periods, ~usable_area_periods, ~contributing_areas, ~balanced_areas, ~handling,  # Names the sample-flow fields
  "ASD25", "Four non-overlapping quarters", nrow(area_quarter),  # Identifies the all-age quarterly outcome and eligible records
  sum(!is.na(area_quarter$asd25)),  # Counts usable all-age area-quarters
  n_distinct(area_quarter$sicbl_code_hcode[!is.na(area_quarter$asd25)]),  # Counts areas contributing an all-age median
  n_distinct(area_quarter$sicbl_code_hcode[area_quarter$balanced_asd25]),  # Counts complete all-age panels
  "Suppressed medians remain missing",  # Records all-age missing-value handling
  "ASD25 child", "Four non-overlapping quarters", nrow(area_quarter),  # Identifies the child quarterly outcome and eligible records
  sum(!is.na(area_quarter$asd25_child)),  # Counts usable child area-quarters
  n_distinct(area_quarter$sicbl_code_hcode[!is.na(area_quarter$asd25_child)]),  # Counts areas contributing a child median
  n_distinct(area_quarter$sicbl_code_hcode[area_quarter$balanced_asd25_child]),  # Counts complete child panels
  "Suppressed medians remain missing",  # Records child missing-value handling
  "ASD25 adult", "Four non-overlapping quarters", nrow(area_quarter),  # Identifies the adult quarterly outcome and eligible records
  sum(!is.na(area_quarter$asd25_adult)),  # Counts usable adult area-quarters
  n_distinct(area_quarter$sicbl_code_hcode[!is.na(area_quarter$asd25_adult)]),  # Counts areas contributing an adult median
  n_distinct(area_quarter$sicbl_code_hcode[area_quarter$balanced_asd25_adult]),  # Counts complete adult panels
  "Suppressed medians remain missing",  # Records adult missing-value handling
  "Prolonged backlog", "Twelve monthly cross-sections", nrow(area_month),  # Identifies the prolonged monthly outcome and eligible records
  sum(area_month$complete_case_prolonged),  # Counts usable prolonged-backlog area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_prolonged]),  # Counts contributing prolonged-backlog areas
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_prolonged]),  # Counts complete prolonged-backlog panels
  "Complete observed counts",  # Records prolonged-backlog handling
  "Late contact complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies complete-case late contact and eligible records
  sum(area_month$complete_case_late),  # Counts usable complete-case late-contact area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_late]),  # Counts areas contributing complete-case late contact
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_late_complete_case]),  # Counts complete late-contact panels
  "Outcome-specific complete case",  # Records complete-case late-contact handling
  "Late contact scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies late-contact scenarios and eligible records
  sum(area_month$late_scenarios_available),  # Counts area-months available under all late-contact assignments
  n_distinct(area_month$sicbl_code_hcode[area_month$late_scenarios_available]),  # Counts areas contributing to late-contact scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_late_scenarios]),  # Counts complete late-contact scenario panels
  suppression_description,  # Records the late-contact suppressed-count assignments
  "No contact complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies complete-case no contact and eligible records
  sum(area_month$complete_case_no_contact),  # Counts usable complete-case no-contact area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_no_contact]),  # Counts areas contributing complete-case no contact
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_no_contact_complete_case]),  # Counts complete no-contact panels
  "Outcome-specific complete case",  # Records complete-case no-contact handling
  "No contact scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies no-contact scenarios and eligible records
  sum(area_month$no_contact_scenarios_available),  # Counts area-months available under all no-contact assignments
  n_distinct(area_month$sicbl_code_hcode[area_month$no_contact_scenarios_available]),  # Counts areas contributing to no-contact scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_no_contact_scenarios]),  # Counts complete no-contact scenario panels
  suppression_description  # Records the no-contact suppressed-count assignments
)  # Finishes recording model-sample flow

# Save the prespecified model-sample flow.
write_csv(  # Writes one row per planned outcome handling rule
  model_sample_flow,  # Supplies eligible records, usable records, and area counts
  file.path(config$log_dir, "model_sample_flow.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving model-sample flow

# Document each derived outcome and its denominator or missing-value rule.
outcome_codebook <- tribble(  # Creates the outcome metadata table
  ~variable, ~unit, ~numerator_or_source, ~denominator_or_handling,  # Names the outcome metadata fields
  "asd25", "median days", "Published ASD25", "Suppressed medians missing",  # Documents all-age waiting time
  "asd25_child", "median days", "Published ASD25a", "Suppressed medians missing",  # Documents child waiting time
  "asd25_adult", "median days", "Published ASD25b", "Suppressed medians missing",  # Documents adult waiting time
  "asd26", "contacted referrals", "Published ASD26", "Information-volume descriptor and sensitivity weight",  # Documents all-age contacted-referral count
  "asd26_child", "contacted referrals", "Published ASD26a", "Information-volume descriptor and sensitivity weight",  # Documents child contacted-referral count
  "asd26_adult", "contacted referrals", "Published ASD26b", "Information-volume descriptor and sensitivity weight",  # Documents adult contacted-referral count
  "prolonged_proportion", "proportion", "ASD16a", "ASD16",  # Documents prolonged backlog
  "late_proportion_complete_case", "proportion", "Observed ASD18a", "ASD16a",  # Documents complete-case late contact
  "late_proportion_s0", "proportion", "ASD18a with suppressed values set to 0", "ASD16a",  # Documents the lower late-contact scenario
  "late_proportion_s2", "proportion", "ASD18a with suppressed values set to 2", "ASD16a",  # Documents the midpoint late-contact scenario
  "late_proportion_s4", "proportion", "ASD18a with suppressed values set to 4", "ASD16a",  # Documents the upper late-contact scenario
  "no_contact_proportion_complete_case", "proportion", "Observed ASD18b", "ASD16a",  # Documents complete-case no contact
  "no_contact_proportion_s0", "proportion", "ASD18b with suppressed values set to 0", "ASD16a",  # Documents the lower no-contact scenario
  "no_contact_proportion_s2", "proportion", "ASD18b with suppressed values set to 2", "ASD16a",  # Documents the midpoint no-contact scenario
  "no_contact_proportion_s4", "proportion", "ASD18b with suppressed values set to 4", "ASD16a",  # Documents the upper no-contact scenario
  "open_referrals_per_100k", "people per 100,000 residents", "ASD16", "Mid-2024 resident population"  # Documents population-standardised open referrals
)  # Finishes documenting derived outcomes

# Save the outcome derivation details.
write_csv(  # Writes outcome metadata to the analysis log
  outcome_codebook,  # Supplies source, numerator, denominator, and handling definitions
  file.path(config$log_dir, "outcome_codebook.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving outcome metadata

# Confirm that monthly and quarterly dataset preparation completed.
message("Monthly and quarterly analysis data prepared")  # Reports successful completion in the run log
