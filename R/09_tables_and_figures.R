# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths and checks available

# Load plotting, reshaping, and labelling functions used for manuscript outputs.
suppressPackageStartupMessages({  # Keeps package attachment messages out of the run log
  library(ggplot2)  # Builds and exports manuscript figures
  library(ggsci)  # Provides the fixed Nature Publishing Group colour palette
  library(tidyr)  # Reshapes manuscript tables and availability data
  library(scales)  # Formats counts and axes with readable separators
})  # Finishes loading output packages

# Create the directory used for main manuscript figures.
figure_dir <- file.path(config$output_dir, "figures")  # Sets the main figure location

# Create the manuscript figure directory when it is absent.
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)  # Creates the figure directory when absent

# Define a consistent high-contrast theme for manuscript figures.
scientific_theme <- theme_bw(base_size = 12) +  # Starts with a white-background 12-point theme
  theme(  # Applies the shared manuscript typography and grid settings
    plot.title = element_text(face = "plain", colour = "black"),  # Keeps plot titles plain and black
    plot.subtitle = element_text(face = "plain", colour = "black"),  # Keeps subtitles legible and black
    axis.title.x = element_text(colour = "black", margin = margin(t = 10)),  # Adds space above the horizontal-axis title
    axis.title.y = element_text(colour = "black", margin = margin(r = 10)),  # Adds space beside the vertical-axis title
    axis.text = element_text(colour = "black"),  # Prints all tick labels in black
    legend.title = element_text(colour = "black"),  # Prints legend titles in black
    legend.text = element_text(colour = "black"),  # Prints legend entries in black
    strip.text = element_text(colour = "black", face = "plain"),  # Keeps facet labels plain and black
    strip.background = element_rect(fill = "white", colour = "black"),  # Uses white facet strips with black borders
    panel.grid.minor = element_blank(),  # Removes minor gridlines
    panel.grid.major.x = element_blank(),  # Removes vertical major gridlines
    panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3)  # Retains faint horizontal reading guides
  )  # Finishes the common manuscript theme

# Give Table 1 variables public-health labels in reporting order.
characteristic_labels <- c(  # Maps analytical field names to manuscript labels
  resident_population = "Resident population",  # Labels the population denominator
  pct_under18 = "Residents aged under 18 (%)",  # Labels age composition
  pct_female = "Female residents (%)",  # Labels sex composition
  pct_nonwhite = "Residents from ethnic groups other than White (%)",  # Labels ethnicity composition
  pct_urban = "Residents in urban LSOAs (%)",  # Labels settlement composition
  imd = "Overall IMD average score",  # Labels overall deprivation
  income = "Income-domain average score"  # Labels income deprivation
)  # Finishes defining Table 1 labels

# Read the verified tidy source for Table 1.
table1_source <- read_csv(  # Imports overall and quintile-specific characteristic summaries
  file.path(config$output_dir, "table1_characteristics_by_quintile.csv"),  # Uses the stage 04 numerical output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading the Table 1 source

# Format medians and interquartile ranges for Table 1.
table1_formatted <- table1_source %>%  # Starts with unrounded numerical summaries
  mutate(  # Creates labels and display strings
    characteristic = recode(variable, !!!characteristic_labels),  # Replaces field names with public-health labels
    display = if_else(  # Applies count or one-decimal formatting by variable type
      variable == "resident_population",  # Identifies the whole-person population count
      paste0(comma(round(median)), " [", comma(round(q1)), ", ", comma(round(q3)), "]"),  # Formats population median and IQR as rounded counts
      sprintf("%.1f [%.1f, %.1f]", median, q1, q3)  # Formats percentages and scores to one decimal place
    )  # Finishes formatting Table 1 values
  ) %>%  # Passes labelled summaries to the manuscript layout
  select(characteristic, stratum, display) %>%  # Retains the characteristic, stratum, and display value
  pivot_wider(names_from = stratum, values_from = display) %>%  # Creates one column per overall or quintile stratum
  mutate(characteristic = factor(characteristic, levels = unname(characteristic_labels))) %>%  # Restores the planned characteristic order
  arrange(characteristic) %>%  # Orders the seven rows
  mutate(characteristic = as.character(characteristic))  # Saves labels as plain text

# Require seven complete Table 1 rows.
assert_true(  # Checks row count and formatted values
  nrow(table1_formatted) == 7L && !anyNA(table1_formatted),  # Requires every planned characteristic and stratum
  "Formatted Table 1 is incomplete."  # Explains an invalid Table 1
)  # Finishes checking Table 1

# Save manuscript-ready Table 1.
write_csv(  # Writes the seven characteristic rows
  table1_formatted,  # Supplies median-IQR displays by overall and quintile strata
  file.path(config$output_dir, "table1_manuscript.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving Table 1

# Read the verified primary waiting-time model results.
primary_results <- read_csv(  # Imports the four primary and age-specific effect rows
  file.path(config$output_dir, "primary_waiting_time_results.csv"),  # Uses the stage 05 numerical output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading primary model results

# Give primary and age-specific models clear manuscript labels.
primary_model_labels <- c(  # Maps stable model identifiers to reporting labels
  asd25_unadjusted = "Primary ASD25: unadjusted",  # Labels the primary unadjusted model
  asd25_adjusted = "Primary ASD25: population-composition adjusted",  # Labels the adjusted primary model
  asd25_child_unadjusted = "Children aged 0-17: unadjusted",  # Labels the child model
  asd25_adult_unadjusted = "Adults aged 18 or older: unadjusted"  # Labels the adult model
)  # Finishes defining Table 2 model labels

# Format primary model estimates for Table 2.
table2_formatted <- primary_results %>%  # Starts with unrounded robust model results
  transmute(  # Creates the manuscript fields and interpretation
    model = recode(model_id, !!!primary_model_labels),  # Replaces model identifiers with reporting labels
    effect = sprintf("%.1f%% (95%% CI %.1f to %.1f)", percent_difference, percent_conf_low, percent_conf_high),  # Formats percentage differences and intervals
    sub_icbs = areas,  # Records contributing sub-ICBs
    area_quarter_records = observations,  # Records fitted area-quarter observations
    parent_icbs,  # Retains contributing parent ICBs
    interpretation = paste(  # States the estimand in plain language
      "Percentage difference in recorded median referral-to-first-contact",  # Describes the recorded waiting-time outcome
      "time plus 1 day among referrals reaching first contact in the",  # States the transformation and included referral population
      "quarter, per 1-SD higher overall IMD"  # States the exposure contrast and time basis
    )  # Finishes the interpretation text
  )  # Finishes formatting Table 2

# Require all four prespecified Table 2 rows.
assert_true(  # Checks row count and formatted values
  nrow(table2_formatted) == 4L && !anyNA(table2_formatted),  # Requires both primary and both age-specific models
  "Formatted Table 2 is incomplete."  # Explains an invalid Table 2
)  # Finishes checking Table 2

# Save manuscript-ready Table 2.
write_csv(  # Writes one row per primary or age-specific model
  table2_formatted,  # Supplies formatted effects, samples, and interpretation
  file.path(config$output_dir, "table2_waiting_time_models.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving Table 2

# Read all verified backlog model results.
backlog_results <- read_csv(  # Imports the 36 main backlog model rows
  file.path(config$output_dir, "backlog_model_results.csv"),  # Uses the stage 06 numerical output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading backlog model results

# Select equal-area estimates that define the 18 main Table 3 rows.
table3_equal_area <- backlog_results %>%  # Starts with all weighting and adjustment choices
  filter(model_weighting == "Equal-area fractional logit")  # Retains all nine outcomes under both adjustment sets

# Select paired person-count estimates for the three central outcomes.
table3_person_weighted <- backlog_results %>%  # Starts with all backlog model results
  filter(  # Retains six central person-count-weighted models
    model_weighting == "Person-count-weighted quasibinomial",  # Selects grouped-count weighting
    specification_id %in% c("prolonged", "late_s2", "no_contact_s2")  # Selects prolonged backlog and midpoint contact scenarios
  ) %>%  # Passes paired models to concise field formatting
  transmute(  # Creates person-count fields for joining to equal-area rows
    specification_id, specification,  # Retains outcome and adjustment keys
    person_weighted_effect = sprintf("%.2f percentage points (95%% CI %.2f to %.2f)", average_difference_pp, conf_low_pp, conf_high_pp),  # Formats the person-count marginal difference
    person_weighted_observations = observations,  # Records fitted area-month observations
    person_weighted_areas = areas,  # Records contributing sub-ICBs
    person_weighted_denominator = denominator_total  # Records the summed person-month denominator
  )  # Finishes formatting person-count comparison fields

# Pair weighting approaches while retaining all suppression analyses.
table3_formatted <- table3_equal_area %>%  # Starts with the 18 equal-area model rows
  left_join(  # Adds a person-count comparison for the six central rows
    table3_person_weighted,  # Supplies central outcomes under both adjustment sets
    by = c("specification_id", "specification"),  # Joins on outcome definition and adjustment set
    relationship = "one-to-one"  # Requires at most one paired weighting row per equal-area model
  ) %>%  # Passes paired results to planned ordering
  mutate(  # Creates explicit outcome and adjustment order fields
    specification_order = match(  # Orders central, suppression, and complete-case variants
      specification_id,  # Uses the stable backlog specification identifier
      c(  # Lists the nine reporting positions
        "prolonged", "late_s2", "late_s0", "late_s4", "late_complete_case",  # Orders prolonged and late-contact variants
        "no_contact_s2", "no_contact_s0", "no_contact_s4", "no_contact_complete_case"  # Orders no-contact variants
      )  # Finishes the specification order
    ),  # Finishes matching specification positions
    adjustment_order = match(specification, c("Unadjusted", "Adjusted"))  # Places unadjusted before adjusted within outcome
  ) %>%  # Passes order fields to row sorting
  arrange(specification_order, adjustment_order) %>%  # Applies the planned Table 3 order
  transmute(  # Creates the manuscript fields
    outcome, time_basis, suppression_handling, specification,  # Retains outcome definition and handling
    equal_area_effect = sprintf("%.2f percentage points (95%% CI %.2f to %.2f)", average_difference_pp, conf_low_pp, conf_high_pp),  # Formats the main equal-area effect
    person_count_weighted_effect = person_weighted_effect,  # Adds the paired person-count effect when applicable
    sub_icbs = areas,  # Records contributing sub-ICBs
    area_month_records = observations,  # Records fitted area-month observations
    denominator_person_month_records = denominator_total,  # Records summed monthly denominators
    warnings  # Retains any nonfatal equal-area fitting warnings
  )  # Finishes formatting Table 3

# Require nine backlog variants under two adjustment specifications.
assert_true(  # Checks the 18 equal-area Table 3 rows
  nrow(table3_formatted) == 18L,  # Requires nine outcomes by two adjustment sets
  "Formatted Table 3 does not contain 18 equal-area models."  # Explains an incomplete Table 3
)  # Finishes checking Table 3 row count

# Require paired weighting estimates for both specifications of three central outcomes.
assert_true(  # Checks nonmissing person-count comparisons
  sum(!is.na(table3_formatted$person_count_weighted_effect)) == 6L,  # Requires three outcomes by two adjustment sets
  "Formatted Table 3 does not contain six paired weighting results."  # Explains missing paired estimates
)  # Finishes checking paired Table 3 effects

# Confirm paired weighting approaches used the same analytical records.
paired_table3_check <- table3_equal_area %>%  # Starts with all equal-area model samples
  inner_join(  # Retains the six models with person-count counterparts
    table3_person_weighted,  # Supplies paired person-count sample summaries
    by = c("specification_id", "specification"),  # Joins on outcome definition and adjustment set
    relationship = "one-to-one"  # Requires one row from each weighting approach per pair
  )  # Finishes pairing Table 3 samples

# Require paired Table 3 models to use identical analytical records.
assert_true(  # Checks observations, areas, and denominator totals across paired models
  all(paired_table3_check$observations == paired_table3_check$person_weighted_observations) &&  # Requires equal fitted record counts
    all(paired_table3_check$areas == paired_table3_check$person_weighted_areas) &&  # Requires equal contributing area counts
    all(paired_table3_check$denominator_total == paired_table3_check$person_weighted_denominator),  # Requires equal summed denominators
  "Paired Table 3 weighting approaches used different samples."  # Explains mismatched paired samples
)  # Finishes checking paired Table 3 samples

# Save manuscript-ready Table 3.
write_csv(  # Writes all 18 equal-area rows with six paired estimates
  table3_formatted,  # Supplies formatted effects, samples, handling, and warnings
  file.path(config$output_dir, "table3_backlog_models.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes inapplicable person-count estimates as empty fields
)  # Finishes saving Table 3

# Read verified primary waiting-time sensitivity results.
primary_sensitivity <- read_csv(  # Imports all 14 primary sensitivity rows
  file.path(config$output_dir, "primary_sensitivity_results.csv"),  # Uses the stage 07 waiting-time output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading primary sensitivities

# Format waiting-time sensitivities with their correct effect units.
primary_sensitivity_table <- primary_sensitivity %>%  # Starts with unrounded waiting-time sensitivity results
  transmute(  # Creates the common sensitivity-table fields
    analysis = case_when(  # Classifies all-age and age-specific analyses
      outcome == "asd25_child" ~ "Child waiting time",  # Labels child sensitivities
      outcome == "asd25_adult" ~ "Adult waiting time",  # Labels adult sensitivities
      TRUE ~ "Primary waiting time"  # Labels all remaining primary sensitivities
    ),  # Finishes classifying waiting-time analyses
    outcome, sensitivity, exposure,  # Retains outcome, altered choice, and exposure
    effect = if_else(  # Applies percentage or day formatting according to outcome scale
      effect_unit == "Percent difference",  # Identifies log-scale results converted to percentages
      sprintf("%.1f%% (95%% CI %.1f to %.1f)", effect_estimate, effect_conf_low, effect_conf_high),  # Formats percentage differences
      sprintf("%.1f days (95%% CI %.1f to %.1f)", effect_estimate, effect_conf_low, effect_conf_high)  # Formats untransformed day differences
    ),  # Finishes formatting waiting-time effects
    time_basis = "Four non-overlapping quarters",  # Records the waiting-time observation basis
    sub_icbs = areas,  # Records contributing sub-ICBs
    area_period_records = observations,  # Records fitted area-quarter observations
    model_weighting,  # Retains equal-area or contacted-referral weighting
    suppression_handling = NA_character_  # Leaves backlog-only suppression handling blank
  )  # Finishes formatting waiting-time sensitivities

# Read verified backlog sensitivity results.
backlog_sensitivity <- read_csv(  # Imports all 32 backlog sensitivity rows
  file.path(config$output_dir, "backlog_sensitivity_results.csv"),  # Uses the stage 07 backlog output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading backlog sensitivities

# Format backlog sensitivities in percentage points.
backlog_sensitivity_table <- backlog_sensitivity %>%  # Starts with unrounded backlog sensitivity results
  transmute(  # Creates the common sensitivity-table fields
    analysis = "Backlog proportion",  # Labels the analysis family
    outcome, sensitivity, exposure,  # Retains outcome, altered choice, and exposure
    effect = sprintf("%.2f percentage points (95%% CI %.2f to %.2f)", average_difference_pp, conf_low_pp, conf_high_pp),  # Formats marginal differences and intervals
    time_basis,  # Retains monthly, quarter-end, or cross-sectional timing
    sub_icbs = areas,  # Records contributing sub-ICBs
    area_period_records = observations,  # Records fitted area-period observations
    model_weighting, suppression_handling  # Retains estimator and disclosure handling
  )  # Finishes formatting backlog sensitivities

# Combine primary and backlog sensitivity rows.
table4_formatted <- bind_rows(  # Stacks both analysis families
  primary_sensitivity_table, backlog_sensitivity_table  # Supplies all 46 sensitivity results
)  # Finishes combining the sensitivity table

# Require every sensitivity estimate to reach Table 4.
assert_true(  # Checks row preservation across formatting
  nrow(table4_formatted) == nrow(primary_sensitivity) + nrow(backlog_sensitivity),  # Requires all waiting-time and backlog sensitivity rows
  "Formatted sensitivity table lost one or more results."  # Explains an incomplete sensitivity table
)  # Finishes checking Table 4

# Save the manuscript and supplement sensitivity table.
write_csv(  # Writes all waiting-time and backlog sensitivity rows
  table4_formatted,  # Supplies analysis labels, formatted effects, samples, and handling
  file.path(config$output_dir, "table4_sensitivity_analyses.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes inapplicable suppression handling as empty fields
)  # Finishes saving Table 4

# Read the verified area-level missingness comparison.
missingness_source <- read_csv(  # Imports complete-versus-incomplete panel summaries
  file.path(config$log_dir, "missingness_comparison.csv"),  # Uses the stage 04 analysis log
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading missingness comparisons

# Give missingness characteristics public-health labels.
missingness_labels <- c(  # Maps analytical field names to manuscript labels
  imd = "Overall IMD average score",  # Labels deprivation
  resident_population = "Resident population",  # Labels area population
  mean_relevant_caseload = "Mean relevant caseload across analysed periods"  # Labels the outcome-specific denominator
)  # Finishes defining missingness labels

# Format the supplementary missingness comparison.
table_s1_missingness <- missingness_source %>%  # Starts with unrounded complete-versus-incomplete summaries
  transmute(  # Creates labelled and rounded supplementary fields
    outcome,  # Retains the outcome label
    characteristic = recode(variable, !!!missingness_labels),  # Replaces field names with public-health labels
    unit = recode(variable, imd = "IMD score", resident_population = "residents", mean_relevant_caseload = "people"),  # Records each characteristic's unit
    complete_panel_areas = complete_areas,  # Records complete area panels
    incomplete_panel_areas = incomplete_areas,  # Records incomplete area panels
    complete_panel_mean = if_else(variable == "imd", round(complete_mean, 1), round(complete_mean)),  # Formats complete-panel means by unit
    incomplete_panel_mean = if_else(variable == "imd", round(incomplete_mean, 1), round(incomplete_mean)),  # Formats incomplete-panel means by unit
    complete_panel_median = if_else(variable == "imd", round(complete_median, 1), round(complete_median)),  # Formats complete-panel medians by unit
    incomplete_panel_median = if_else(variable == "imd", round(incomplete_median, 1), round(incomplete_median)),  # Formats incomplete-panel medians by unit
    standardised_difference_complete_minus_incomplete = round(standardised_difference, 2),  # Formats the signed standardised difference
    absolute_standardised_difference = round(abs(standardised_difference), 2)  # Formats the unsigned standardised difference
  )  # Finishes formatting the missingness table

# Require three characteristics for each of four outcomes.
assert_true(  # Checks row count, area reconciliation, and completeness
  nrow(table_s1_missingness) == 12L &&  # Requires four outcomes by three characteristics
    all(table_s1_missingness$complete_panel_areas + table_s1_missingness$incomplete_panel_areas == 106L) &&  # Requires all areas in every comparison
    !anyNA(table_s1_missingness),  # Rejects missing formatted values
  "Supplementary missingness table is incomplete."  # Explains an invalid supplementary table
)  # Finishes checking supplementary missingness

# Save the manuscript-ready supplementary missingness table.
write_csv(  # Writes 12 complete-versus-incomplete comparison rows
  table_s1_missingness,  # Supplies labels, group sizes, summaries, and standardised differences
  file.path(config$output_dir, "table_s1_missingness_comparison.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving supplementary missingness

# Read the verified contacted-referral count summaries.
contact_count_source <- read_csv(  # Imports three information-volume summary rows
  file.path(config$output_dir, "contact_count_summary.csv"),  # Uses the stage 04 numerical output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading contacted-referral summaries

# Set the clinical reporting order for all-age and age-specific medians.
contact_count_order <- c("All-age ASD25", "Child ASD25", "Adult ASD25")  # Places all-age before child and adult outcomes

# Format the supplementary information-volume table.
table_s2_contact_counts <- contact_count_source %>%  # Starts with numerical count distributions
  mutate(outcome = factor(outcome, levels = contact_count_order)) %>%  # Applies the planned clinical order
  arrange(outcome) %>%  # Orders the three outcome rows
  transmute(  # Creates readable count distribution and low-volume fields
    outcome = as.character(outcome),  # Saves the ordered outcome label as text
    observed_medians,  # Retains the number of published medians
    contacted_referrals_median_iqr = sprintf("%s [%s, %s]", comma(median), comma(q1), comma(q3)),  # Formats median and IQR counts
    contacted_referrals_range = sprintf("%s to %s", comma(minimum), comma(maximum)),  # Formats the count range
    medians_with_10_or_fewer = sprintf("%d (%.1f%%)", medians_with_10_or_fewer, 100 * medians_with_10_or_fewer / observed_medians),  # Formats frequency and percentage at 10 or fewer
    medians_with_25_or_fewer = sprintf("%d (%.1f%%)", medians_with_25_or_fewer, 100 * medians_with_25_or_fewer / observed_medians),  # Formats frequency and percentage at 25 or fewer
    medians_with_50_or_fewer = sprintf("%d (%.1f%%)", medians_with_50_or_fewer, 100 * medians_with_50_or_fewer / observed_medians)  # Formats frequency and percentage at 50 or fewer
  )  # Finishes formatting contacted-referral counts

# Require all three waiting-time information-volume rows.
assert_true(  # Checks order and completeness
  nrow(table_s2_contact_counts) == 3L &&  # Requires all-age, child, and adult rows
    identical(table_s2_contact_counts$outcome, contact_count_order) &&  # Requires the planned reporting order
    !anyNA(table_s2_contact_counts),  # Rejects missing formatted values
  "Supplementary contacted-referral count table is incomplete."  # Explains an invalid supplementary table
)  # Finishes checking contacted-referral summaries

# Save the manuscript-ready contacted-referral count table.
write_csv(  # Writes the three information-volume rows
  table_s2_contact_counts,  # Supplies counts, median-IQR, range, and low-volume frequencies
  file.path(config$output_dir, "table_s2_contact_count_summary.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving contacted-referral summaries

# Read the verified monthly national pathway context.
national_context_source <- read_csv(  # Imports national counts, percentages, and reconciliation fields
  file.path(config$output_dir, "national_context_2025.csv"),  # Uses the stage 04 numerical output
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads month ends explicitly and infers remaining fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading national context

# Create a concise numeric supplementary national-context table.
table_s3_national_context <- national_context_source %>%  # Starts with complete monthly national context
  transmute(  # Selects reporting fields and applies manuscript rounding
    month = format(reporting_period_end, "%B %Y"),  # Formats the reporting month and year
    open_referrals_asd11,  # Retains national open suspected-autism referrals
    people_with_open_referral_asd16 = people_open_referral_asd16,  # Renames people with an open referral
    people_with_multiple_open_referrals_asd17 = people_multiple_open_referrals_asd17,  # Renames people with multiple open referrals
    multiple_referral_indicator_percent = round(multiple_referral_indicator_percent, 1),  # Rounds the multiple-referral indicator to one decimal
    people_open_13_plus_weeks_asd16a,  # Retains people with referrals open at least 13 weeks
    people_no_recorded_contact_asd18b,  # Retains people without a qualifying contact
    no_recorded_contact_percent = round(no_recorded_contact_percent, 1),  # Rounds the no-contact percentage to one decimal
    unknown_people_open_referral_asd16,  # Retains the unknown-area open-referral count
    unknown_caseload_share_percent = round(unknown_caseload_share_percent, 2),  # Rounds the unknown share to two decimals
    asd11_asd16_asd17_reconciled  # Retains the national referral-person identity check
  )  # Finishes formatting national context

# Require one complete national-context row for every month.
assert_true(  # Checks monthly coverage and formatted values
  nrow(table_s3_national_context) == 12L && !anyNA(table_s3_national_context),  # Requires 12 complete calendar months
  "Supplementary national-context table is incomplete."  # Explains an invalid supplementary table
)  # Finishes checking national context

# Save the manuscript-ready national-context table.
write_csv(  # Writes one row per calendar month
  table_s3_national_context,  # Supplies counts, percentages, unknown coverage, and reconciliation
  file.path(config$output_dir, "table_s3_national_context.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving national context

# Read model-sample flow and summarise suppression for Figure 1.
model_flow <- read_csv(  # Imports planned eligible, usable, and balanced sample counts
  file.path(config$log_dir, "model_sample_flow.csv"),  # Uses the stage 03 sample-flow log
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading model-sample flow

# Summarise suppression and missingness for each modelled outcome.
suppression_flow <- read_csv(  # Imports period-specific suppression and missingness counts
  file.path(config$log_dir, "suppression_missingness.csv"),  # Uses the stage 03 availability log
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes period-specific counts to outcome aggregation
  group_by(outcome) %>%  # Forms one group per waiting-time or backlog outcome
  summarise(  # Sums unavailable area-periods over the calendar year
    suppressed = sum(suppressed_area_periods),  # Counts NHS-suppressed records
    missing = sum(missing_area_periods),  # Counts all missing records
    .groups = "drop"  # Returns an ungrouped outcome table
  ) %>%  # Passes aggregated counts to label alignment
  mutate(  # Matches complete-case backlog labels used by model flow
    outcome = recode(outcome, "Late contact" = "Late contact complete case", "No contact" = "No contact complete case")  # Aligns the two contact outcome names
  )  # Finishes aligning availability labels

# Select one availability definition for each substantive outcome.
figure1_data <- model_flow %>%  # Starts with all complete-case and scenario sample-flow rows
  filter(!outcome %in% c("Late contact scenarios", "No contact scenarios")) %>%  # Removes duplicate disclosure-scenario availability rows
  transmute(  # Creates the counts needed for the availability display
    outcome,  # Retains the substantive outcome label
    eligible = eligible_area_periods,  # Records all possible area-periods
    usable = usable_area_periods,  # Records usable area-periods
    not_usable = eligible_area_periods - usable_area_periods  # Calculates unavailable area-periods
  ) %>%  # Passes model-flow counts to suppression alignment
  left_join(  # Adds explicitly suppressed and missing counts
    suppression_flow,  # Supplies one availability summary per substantive outcome
    by = "outcome",  # Joins on the aligned outcome label
    relationship = "one-to-one"  # Requires one suppression record for each plotted outcome
  )  # Finishes assembling Figure 1 counts

# Require every unavailable value in Figure 1 to be explicitly suppressed.
assert_true(  # Checks that no unclassified missing category is concealed
  all(figure1_data$not_usable == figure1_data$suppressed) &&  # Requires unavailable counts to equal suppressed counts
    all(figure1_data$missing == figure1_data$suppressed),  # Requires all missing records to be suppressed
  paste("Figure 1 contains unavailable values not explained by", "suppression; add a separate category before release.")  # Explains the required remedy
)  # Finishes checking Figure 1 availability categories

# Reshape availability counts and express them as percentages.
figure1_plot_data <- figure1_data %>%  # Starts with eligible, usable, and suppressed counts
  select(outcome, eligible, usable, suppressed) %>%  # Retains fields used by the stacked bars
  pivot_longer(c(usable, suppressed), names_to = "availability", values_to = "area_periods") %>%  # Stacks usable and suppressed counts
  mutate(  # Creates plotted factors and percentages
    availability = factor(availability, levels = c("usable", "suppressed"), labels = c("Usable", "NHS-suppressed")),  # Labels and orders the two availability categories
    outcome = factor(outcome, levels = rev(unique(outcome))),  # Reverses outcome order for horizontal plotting
    availability_percent = 100 * area_periods / eligible  # Converts counts to a common percentage scale
  )  # Finishes preparing Figure 1 bars

# Build one count label for each Figure 1 outcome.
figure1_labels <- figure1_data %>%  # Starts with outcome-level availability counts
  mutate(  # Aligns labels with plotted order and combines counts
    outcome = factor(outcome, levels = levels(figure1_plot_data$outcome)),  # Uses the same reversed outcome levels as the bars
    count_label = sprintf("%s/%s usable; %s suppressed", comma(usable), comma(eligible), comma(suppressed))  # Formats usable, eligible, and suppressed counts
  )  # Finishes preparing Figure 1 labels

# Build the stacked outcome-availability figure.
figure1 <- ggplot(  # Starts a horizontal 100-percent stacked bar chart
  figure1_plot_data,  # Supplies one usable and one suppressed row per outcome
  aes(x = outcome, y = availability_percent, fill = availability)  # Maps outcome, percentage, and availability category
) +  # Passes the base plot to bar, label, scale, and theme layers
  geom_col(width = 0.72) +  # Draws stacked availability bars
  geom_text(  # Adds count labels at the middle of each bar
    data = figure1_labels,  # Supplies one label per outcome
    aes(x = outcome, y = 50, label = count_label),  # Centres labels at 50 percent
    inherit.aes = FALSE, colour = "black", size = 3.2  # Uses fixed black label text without inherited bar aesthetics
  ) +  # Passes labels to coordinate and scale layers
  coord_flip() +  # Places outcome labels on the vertical axis
  scale_x_discrete(labels = c(  # Replaces short outcome codes with descriptive multiline labels
    "ASD25" = "Overall recorded median time\nto first contact (ASD25)",  # Labels the all-age waiting outcome
    "ASD25 child" = "Child recorded median time\nto first contact (ASD25a)",  # Labels the child waiting outcome
    "ASD25 adult" = "Adult recorded median time\nto first contact (ASD25b)",  # Labels the adult waiting outcome
    "Prolonged backlog" = "Open referrals lasting 13+ weeks\n(ASD16a/ASD16)",  # Labels prolonged backlog
    "Late contact complete case" = paste0("Late first appointment among 13+ week referrals\n", "(ASD18a/ASD16a; complete-case)"),  # Labels complete-case late contact
    "No contact complete case" = paste0("No recorded qualifying contact among 13+ week referrals\n", "(ASD18b/ASD16a)")  # Labels complete-case no contact
  )) +  # Finishes the outcome-label map
  scale_fill_npg(limits = c("NHS-suppressed", "Usable"), breaks = c("Usable", "NHS-suppressed")) +  # Uses fixed colours and legend order
  labs(  # Labels the availability figure
    title = "Availability of modelled outcomes",  # States the figure purpose
    subtitle = paste0("Quarterly ASD25 and monthly backlog records;\n", "no values were unavailable for other reasons"),  # States time bases and category completeness
    x = NULL,  # Omits a redundant outcome-axis title
    y = "Available observations (%)",  # Labels the percentage scale
    fill = NULL  # Omits a redundant legend title
  ) +  # Passes labels to the shared theme
  scientific_theme +  # Applies the common manuscript styling
  theme(legend.position = "bottom")  # Places the availability legend below the plot

# Save Figure 1 in raster and vector formats.
ggsave(file.path(figure_dir, "figure1_outcome_availability.png"), figure1, width = 8, height = 5.5, dpi = 300)  # Exports the 300-dpi PNG

# Save a vector copy of the outcome-availability figure.
ggsave(file.path(figure_dir, "figure1_outcome_availability.pdf"), figure1, width = 8, height = 5.5)  # Exports the vector PDF

# Read only fields required for the raw waiting-time figure.
analysis_data <- read_csv(  # Imports the verified quarterly analytical data
  file.path(config$derived_dir, "analysis_area_quarter.csv"),  # Uses the stage 03 quarterly dataset
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers analytical fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes quarterly records to figure-specific field selection
  transmute(  # Retains deprivation, outcome, and chronological quarter only
    imd_sd, asd25,  # Retains standardised IMD and recorded median waiting days
    quarter = factor(quarter, levels = c("March", "June", "September", "December"))  # Orders the four facets chronologically
  )  # Finishes preparing Figure 2 data

# Build the raw waiting-time versus deprivation figure.
figure2 <- analysis_data %>%  # Starts with the three figure-specific fields
  filter(!is.na(asd25)) %>%  # Retains area-quarters with a published primary median
  ggplot(aes(x = imd_sd, y = asd25, colour = quarter)) +  # Maps deprivation, waiting days, and quarter
  geom_point(alpha = 0.58, size = 1.7) +  # Draws one semi-transparent point per observed area-quarter
  facet_wrap(~ quarter, nrow = 2) +  # Creates four quarter panels in two rows
  scale_color_npg(guide = "none") +  # Uses fixed quarter colours without a redundant legend
  scale_y_continuous(labels = label_comma()) +  # Formats waiting-day tick labels with separators
  labs(  # Labels the raw waiting-time figure
    title = "Recorded referral-to-first-contact time and deprivation",  # States the displayed relationship
    subtitle = paste("Area-quarter medians among referrals reaching a", "recorded first attended contact"),  # States the included referral population
    x = "Overall IMD (SD units)",  # Labels standardised deprivation
    y = "Recorded median time (days)"  # Labels the waiting-time outcome
  ) +  # Passes labels to the shared theme
  scientific_theme  # Applies the common manuscript styling

# Save Figure 2 in raster and vector formats.
ggsave(file.path(figure_dir, "figure2_raw_waiting_time.png"), figure2, width = 8, height = 6, dpi = 300)  # Exports the 300-dpi PNG

# Save a vector copy of the raw waiting-time figure.
ggsave(file.path(figure_dir, "figure2_raw_waiting_time.pdf"), figure2, width = 8, height = 6)  # Exports the vector PDF

# Read only fields required for the model-based waiting-time figure.
prediction_data <- read_csv(  # Imports verified equal-quarter primary predictions
  file.path(config$output_dir, "primary_waiting_time_predictions.csv"),  # Uses the stage 05 numerical output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes prediction records to figure-specific preparation
  transmute(  # Retains prediction values and creates display factors
    predicted_days, conf_low, conf_high,  # Retains predicted waiting days and confidence limits
    model_label = factor(  # Labels and orders the two primary specifications
      model_id,  # Uses the stable model identifier
      levels = c("asd25_unadjusted", "asd25_adjusted"),  # Places quarter-adjusted before composition-adjusted
      labels = c("Quarter-adjusted only", "Population-composition adjusted")  # Gives the two models readable labels
    ),  # Finishes creating the model factor
    deprivation_label = factor(  # Labels and orders the three fixed IMD values
      imd_sd,  # Uses standardised deprivation values minus one, zero, and plus one
      levels = c(-1, 0, 1),  # Orders lower, mean, and higher deprivation
      labels = c(  # Creates multiline descriptions of fixed IMD values
        "Lower deprivation\n(IMD fixed at mean - 1 SD)",  # Labels minus one SD
        "Mean deprivation\n(IMD fixed at mean)",  # Labels the mean
        "Higher deprivation\n(IMD fixed at mean + 1 SD)"  # Labels plus one SD
      )  # Finishes the deprivation labels
    )  # Finishes creating the deprivation factor
  )  # Finishes preparing Figure 3 data

# Set a common dodge width for Figure 3 estimates and intervals.
prediction_dodge <- position_dodge(width = 0.36)  # Aligns points and confidence intervals within each IMD category

# Build the model-based absolute waiting-time figure.
figure3 <- ggplot(  # Starts the predicted waiting-day comparison
  prediction_data,  # Supplies six predictions from two primary models
  aes(x = deprivation_label, y = predicted_days, colour = model_label, group = model_label)  # Maps fixed IMD values, predicted days, and model
) +  # Passes the base plot to interval, point, scale, and label layers
  geom_errorbar(aes(ymin = conf_low, ymax = conf_high), width = 0.12, linewidth = 0.8, position = prediction_dodge) +  # Draws 95% confidence intervals
  geom_point(size = 3, position = prediction_dodge) +  # Draws predicted waiting-day points
  scale_color_npg() +  # Uses fixed contrasting model colours
  scale_y_continuous(labels = label_comma()) +  # Formats waiting-day tick labels with separators
  labs(  # Labels the prediction figure
    title = "Predicted first-contact time for a typical sub-ICB",  # States the absolute prediction purpose
    subtitle = paste0("Quarter-adjusted and population-composition-adjusted ", "models;\nthree fixed IMD values, not groups of sub-ICBs"),  # Distinguishes counterfactual values from observed groups
    x = NULL,  # Omits a redundant deprivation-axis title
    y = "Predicted recorded median (days)\nfor a typical sub-ICB",  # Labels the predicted waiting-time scale
    colour = "Model"  # Labels the model legend
  ) +  # Passes labels to the shared theme
  scientific_theme +  # Applies the common manuscript styling
  theme(legend.position = "bottom")  # Places the model legend below the plot

# Save Figure 3 in raster and vector formats.
ggsave(file.path(figure_dir, "figure3_predicted_waiting_time.png"), figure3, width = 8, height = 5.5, dpi = 300)  # Exports the 300-dpi PNG

# Save a vector copy of the predicted waiting-time figure.
ggsave(file.path(figure_dir, "figure3_predicted_waiting_time.pdf"), figure3, width = 8, height = 5.5)  # Exports the vector PDF

# List every expected manuscript table and figure.
manuscript_files <- c(  # Combines seven CSV tables and six figure files
  file.path(  # Builds paths for manuscript tables
    config$output_dir,  # Supplies the common output directory
    c(  # Lists the seven expected CSV filenames
      "table1_manuscript.csv", "table2_waiting_time_models.csv",  # Lists the first two main tables
      "table3_backlog_models.csv", "table4_sensitivity_analyses.csv",  # Lists backlog and sensitivity tables
      "table_s1_missingness_comparison.csv", "table_s2_contact_count_summary.csv",  # Lists missingness and information-volume supplements
      "table_s3_national_context.csv"  # Lists the national-context supplement
    )  # Finishes listing manuscript tables
  ),  # Finishes building table paths
  file.path(  # Builds paths for raster and vector figures
    figure_dir,  # Supplies the main figure directory
    c(  # Lists the six expected figure filenames
      "figure1_outcome_availability.png", "figure1_outcome_availability.pdf",  # Lists Figure 1 formats
      "figure2_raw_waiting_time.png", "figure2_raw_waiting_time.pdf",  # Lists Figure 2 formats
      "figure3_predicted_waiting_time.png", "figure3_predicted_waiting_time.pdf"  # Lists Figure 3 formats
    )  # Finishes listing manuscript figures
  )  # Finishes building figure paths
)  # Finishes listing manuscript files

# Require every manuscript table and figure to exist and contain data.
assert_true(  # Checks all 13 expected output files
  all(file.exists(manuscript_files)) && all(file.size(manuscript_files) > 0),  # Requires each file to exist and contain bytes
  "One or more manuscript tables or figures were not created."  # Explains a missing or empty manuscript output
)  # Finishes checking manuscript files

# Confirm that manuscript tables and figures completed.
message("Manuscript tables and figures complete")  # Reports successful completion in the run log
