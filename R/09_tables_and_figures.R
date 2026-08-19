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

# Define a compact theme for the two model-based result figures.
publication_figure_theme <- function(base_size = 9) {  # Allows small, consistent adjustments at the final output size
  theme_minimal(base_size = base_size, base_family = "sans") +  # Starts with a clean sans-serif theme
    theme(  # Applies typography, spacing, and restrained grid lines
      panel.grid.minor = element_blank(),  # Removes minor grid lines
      panel.grid.major.x = element_blank(),  # Removes vertical grid lines behind estimates
      plot.title = element_text(face = "bold", size = base_size + 2, margin = margin(b = 4)),  # Gives the title clear hierarchy
      plot.subtitle = element_text(size = base_size, margin = margin(b = 8)),  # Separates the subtitle from the panels
      strip.text = element_text(face = "bold", size = base_size + 0.5, margin = margin(t = 5, b = 5)),  # Makes panel labels readable
      axis.title.x = element_text(margin = margin(t = 9)),  # Adds space above the horizontal-axis title
      axis.title.y = element_text(margin = margin(r = 9)),  # Adds space beside the vertical-axis title
      plot.caption = element_text(size = base_size - 1, colour = "#4D4D4D", hjust = 0, lineheight = 1.08, margin = margin(t = 9)),  # Keeps methodological notes readable
      plot.caption.position = "plot",  # Aligns the caption to the whole figure
      plot.title.position = "plot",  # Aligns the title to the whole figure
      legend.position = "bottom",  # Places the legend below the panels
      legend.title = element_blank(),  # Removes a redundant legend heading
      plot.margin = margin(8, 10, 8, 8)  # Prevents labels from touching the output boundary
    )  # Finishes the publication-figure theme
}  # Finishes defining the publication-figure theme

# Fix a colourblind-safe blue and orange comparison across both new figures.
comparison_colours <- c(  # Maps model labels to accessible line and point colours
  "Period-adjusted only" = "#0072B2",  # Uses blue for period-adjusted estimates
  "Quarter-adjusted only" = "#0072B2",  # Uses the same blue wording for quarterly predictions
  "Population-composition adjusted" = "#D55E00"  # Uses orange for composition-adjusted estimates
)  # Finishes the comparison colour map

# Use lighter related colours for the prediction confidence bands.
comparison_fills <- c(  # Maps prediction-panel labels to ribbon fills
  "Quarter-adjusted only" = "#56B4E9",  # Uses light blue under the quarter-adjusted line
  "Population-composition adjusted" = "#E69F00"  # Uses light orange under the adjusted line
)  # Finishes the prediction ribbon map

# Use one blue-orange pair for all-age estimates and one green-red pair for age subgroups.
forest_colours <- c(  # Maps the four forest legend entries to accessible colours
  "All ages: Period-adjusted only" = "#0072B2",  # Uses blue for period-adjusted all-age estimates
  "All ages: Population-composition adjusted" = "#D55E00",  # Uses orange for adjusted all-age estimates
  "Age subgroup: Period-adjusted only" = "#009E73",  # Uses green for period-adjusted child and adult estimates
  "Age subgroup: Population-composition adjusted" = "#B2182B"  # Uses red, rather than pink, for adjusted child and adult estimates
)  # Finishes the four-colour forest map

# Use pale versions of the same age and availability groupings in Figure 1.
availability_colours <- c(  # Maps the four availability legend entries to pale fills
  "All ages: Usable" = "#B9DDF2",  # Uses pale blue with strong contrast against black count labels
  "All ages: NHS-suppressed" = "#F0A45B",  # Uses pale orange for suppressed all-age records
  "Age subgroup: Usable" = "#BFE3D7",  # Uses pale green for usable child and adult records
  "Age subgroup: NHS-suppressed" = "#E98F80"  # Uses pale red for suppressed child and adult records
)  # Finishes the four-colour availability map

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
primary_results <- read_csv(  # Imports the six primary and secondary age-specific effect rows
  file.path(config$output_dir, "primary_waiting_time_results.csv"),  # Uses the stage 05 numerical output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading primary model results

# Give primary and age-specific models clear manuscript labels.
primary_model_labels <- c(  # Maps stable model identifiers to reporting labels
  asd25_unadjusted = "Primary ASD25: quarter-adjusted",  # Labels the primary period-adjusted model
  asd25_adjusted = "Primary ASD25: population-composition adjusted",  # Labels the adjusted primary model
  asd25_child_unadjusted = "Children aged 0-17 (secondary): quarter-adjusted",  # Labels the child period-adjusted model
  asd25_child_adjusted = "Children aged 0-17 (secondary): population-composition adjusted",  # Labels the adjusted child model
  asd25_adult_unadjusted = "Adults aged 18 or older (secondary): quarter-adjusted",  # Labels the adult period-adjusted model
  asd25_adult_adjusted = "Adults aged 18 or older (secondary): population-composition adjusted"  # Labels the adjusted adult model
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

# Require all six prespecified Table 2 rows in the planned reporting order.
assert_true(  # Checks row count and formatted values
  nrow(table2_formatted) == 6L &&  # Requires two all-age and four age-specific rows
    identical(primary_results$model_id, names(primary_model_labels)) &&  # Requires the planned model order and labels
    !anyNA(table2_formatted),  # Requires complete formatted values
  "Formatted Table 2 is incomplete."  # Explains an invalid Table 2
)  # Finishes checking Table 2

# Save manuscript-ready Table 2.
write_csv(  # Writes one row per primary or age-specific model
  table2_formatted,  # Supplies formatted effects, samples, and interpretation
  file.path(config$output_dir, "table2_waiting_time_models.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving Table 2

# Read all verified backlog model results.
backlog_results <- read_csv(  # Imports the 48 main open-referral model rows
  file.path(config$output_dir, "backlog_model_results.csv"),  # Uses the stage 06 numerical output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading backlog model results

# Select equal-area estimates that define the 30 main Table 3 rows.
table3_equal_area <- backlog_results %>%  # Starts with all weighting and adjustment choices
  filter(model_weighting == "Equal-area fractional logit")  # Retains all 15 outcomes under both adjustment sets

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
table3_formatted <- table3_equal_area %>%  # Starts with the 30 equal-area model rows
  left_join(  # Adds a person-count comparison for the six central rows
    table3_person_weighted,  # Supplies central outcomes under both adjustment sets
    by = c("specification_id", "specification"),  # Joins on outcome definition and adjustment set
    relationship = "one-to-one"  # Requires at most one paired weighting row per equal-area model
  ) %>%  # Passes paired results to planned ordering
  mutate(  # Creates explicit outcome and adjustment order fields
    specification_order = match(  # Orders central, suppression, and complete-case variants
      specification_id,  # Uses the stable backlog specification identifier
      c(  # Lists the 15 reporting positions
        "prolonged", "late_s2", "late_s0", "late_s4", "late_complete_case",  # Orders prolonged and late-contact variants
        "no_contact_s2", "no_contact_s0", "no_contact_s4", "no_contact_complete_case",  # Orders no-contact variants
        "child_prolonged", "child_late_published", "child_no_contact_published",  # Orders child secondary outcomes
        "adult_prolonged", "adult_late_published", "adult_no_contact_published"  # Orders adult secondary outcomes
      )  # Finishes the specification order
    ),  # Finishes matching specification positions
    adjustment_order = match(specification, c("Unadjusted", "Adjusted"))  # Places unadjusted before adjusted within outcome
  ) %>%  # Passes order fields to row sorting
  arrange(specification_order, adjustment_order) %>%  # Applies the planned Table 3 order
  transmute(  # Creates the manuscript fields
    outcome,  # Retains the public-health outcome label first
    analysis_role = if_else(grepl("^Ages", outcome), "Secondary age-stratified analysis", "Secondary all-age open-referral analysis"),  # Distinguishes all-age and age-stratified secondary analyses
    time_basis, suppression_handling, specification,  # Retains outcome timing and handling
    equal_area_effect = sprintf("%.2f percentage points (95%% CI %.2f to %.2f)", average_difference_pp, conf_low_pp, conf_high_pp),  # Formats the main equal-area effect
    person_count_weighted_effect = person_weighted_effect,  # Adds the paired person-count effect when applicable
    sub_icbs = areas,  # Records contributing sub-ICBs
    area_month_records = observations,  # Records fitted area-month observations
    denominator_person_month_records = if_else(specification_id %in% c("child_late_published", "child_no_contact_published", "adult_late_published", "adult_no_contact_published"), NA_real_, denominator_total),  # Leaves rounded age-specific component totals blank because they did not define the published percentage response
    warnings  # Retains any nonfatal equal-area fitting warnings
  )  # Finishes formatting Table 3

# Require 15 open-referral variants under two adjustment specifications.
assert_true(  # Checks the 30 equal-area Table 3 rows
  nrow(table3_formatted) == 30L,  # Requires 15 outcomes by two adjustment sets
  "Formatted Table 3 does not contain 30 equal-area models."  # Explains an incomplete Table 3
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
write_csv(  # Writes all 30 equal-area rows with six paired estimates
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
backlog_sensitivity <- read_csv(  # Imports all 66 open-referral sensitivity rows
  file.path(config$output_dir, "backlog_sensitivity_results.csv"),  # Uses the stage 07 backlog output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading backlog sensitivities

# Format backlog sensitivities in percentage points.
backlog_sensitivity_table <- backlog_sensitivity %>%  # Starts with unrounded backlog sensitivity results
  transmute(  # Creates the common sensitivity-table fields
    analysis = if_else(grepl("^Ages", outcome), "Secondary age-stratified open-referral proportion", "All-age open-referral proportion"),  # Distinguishes age-stratified secondary outcomes from all-age analyses
    outcome, sensitivity, exposure,  # Retains outcome, altered choice, and exposure
    effect = sprintf("%.2f percentage points (95%% CI %.2f to %.2f)", average_difference_pp, conf_low_pp, conf_high_pp),  # Formats marginal differences and intervals
    time_basis,  # Retains monthly, quarter-end, or cross-sectional timing
    sub_icbs = areas,  # Records contributing sub-ICBs
    area_period_records = observations,  # Records fitted area-period observations
    model_weighting, suppression_handling  # Retains estimator and disclosure handling
  )  # Finishes formatting backlog sensitivities

# Combine primary and backlog sensitivity rows in a stable reader-facing order.
table4_formatted <- bind_rows(  # Stacks both analysis families
  primary_sensitivity_table, backlog_sensitivity_table  # Supplies all 80 sensitivity results
) %>%  # Passes combined rows to deterministic ordering
  mutate(  # Creates temporary analysis and outcome order fields
    analysis_order = match(  # Places waiting-time before all-age and age-stratified backlog analyses
      analysis, c("Primary waiting time", "Child waiting time", "Adult waiting time", "All-age open-referral proportion", "Secondary age-stratified open-referral proportion")  # Lists the planned analysis-family order
    ),  # Finishes assigning analysis order
    outcome_order = match(  # Places outcomes in their clinical reporting order
      outcome, c(  # Lists waiting-time, all-age backlog, child, and adult outcomes
        "asd25", "asd25_child", "asd25_adult",  # Orders waiting-time outcomes
        "Prolonged open-referral burden", "Late first appointment", "No recorded qualifying contact",  # Orders all-age backlog outcomes
        "Ages 0-17: open referrals lasting at least 13 weeks", "Ages 0-17: late first appointment", "Ages 0-17: no recorded qualifying contact",  # Orders child open-referral outcomes
        "Ages 18+: open referrals lasting at least 13 weeks", "Ages 18+: late first appointment", "Ages 18+: no recorded qualifying contact"  # Orders adult open-referral outcomes
      )  # Finishes listing outcome order
    )  # Finishes assigning outcome order
  ) %>%  # Passes ordered keys to row sorting
  arrange(analysis_order, outcome_order, sensitivity, suppression_handling, model_weighting) %>%  # Applies deterministic reporting order
  select(-analysis_order, -outcome_order)  # Removes temporary ordering fields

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
    outcome = recode(  # Expands age-stratified labels and marks their secondary role
      outcome,  # Starts with the stored short outcome label
      "Child prolonged open referral" = "Ages 0-17: referrals open at least 13 weeks (secondary)",  # Labels the child prolonged-referral comparison
      "Adult prolonged open referral" = "Ages 18+: referrals open at least 13 weeks (secondary)",  # Labels the adult prolonged-referral comparison
      "Child late contact" = "Ages 0-17: late first appointment (secondary)",  # Labels the child late-contact comparison
      "Child no contact" = "Ages 0-17: no recorded qualifying contact (secondary)",  # Labels the child no-contact comparison
      "Adult late contact" = "Ages 18+: late first appointment (secondary)",  # Labels the adult late-contact comparison
      "Adult no contact" = "Ages 18+: no recorded qualifying contact (secondary)"  # Labels the adult no-contact comparison
    ),  # Finishes expanding age-stratified outcome labels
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

# Require three characteristics for each of ten outcomes.
assert_true(  # Checks row count, area reconciliation, and completeness
  nrow(table_s1_missingness) == 30L &&  # Requires ten outcomes by three characteristics
    all(table_s1_missingness$complete_panel_areas + table_s1_missingness$incomplete_panel_areas == 106L) &&  # Requires all areas in every comparison
    !anyNA(table_s1_missingness),  # Rejects missing formatted values
  "Supplementary missingness table is incomplete."  # Explains an invalid supplementary table
)  # Finishes checking supplementary missingness

# Save the manuscript-ready supplementary missingness table.
write_csv(  # Writes 30 complete-versus-incomplete comparison rows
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
    child_late_first_appointment_percent_asd19e = round(published_child_late_percent_asd19e, 1),  # Adds the published child late-contact percentage
    child_no_recorded_contact_percent_asd19f = round(published_child_no_contact_percent_asd19f, 1),  # Adds the published child no-contact percentage
    adult_late_first_appointment_percent_asd19g = round(published_adult_late_percent_asd19g, 1),  # Adds the published adult late-contact percentage
    adult_no_recorded_contact_percent_asd19h = round(published_adult_no_contact_percent_asd19h, 1),  # Adds the published adult no-contact percentage
    unknown_people_open_referral_asd16,  # Retains the unknown-area open-referral count
    unknown_caseload_share_percent = round(unknown_caseload_share_percent, 2),  # Rounds the unknown share to two decimals
    asd11_asd16_asd17_reconciled  # Retains the national referral-person identity check
  )  # Finishes formatting national context

# Require one complete national-context row for every month.
assert_true(  # Checks monthly coverage and formatted values
  nrow(table_s3_national_context) == 12L && !anyNA(table_s3_national_context),  # Requires 12 complete calendar months
  "Supplementary national-context table is incomplete."  # Explains an invalid supplementary table
)  # Finishes checking national context

# Protect the four December values displayed in the supplementary national table.
table_s3_december <- table_s3_national_context %>%  # Starts with the formatted 12-month table
  filter(month == "December 2025")  # Retains the final calendar month

# Stop if formatting or source changes alter a published age-stratified percentage.
assert_true(  # Checks December table values after display rounding
  nrow(table_s3_december) == 1L &&  # Requires one December row
    table_s3_december$child_late_first_appointment_percent_asd19e == 13.9 &&  # Protects child late contact
    table_s3_december$child_no_recorded_contact_percent_asd19f == 83.1 &&  # Protects child no contact
    table_s3_december$adult_late_first_appointment_percent_asd19g == 9.6 &&  # Protects adult late contact
    table_s3_december$adult_no_recorded_contact_percent_asd19h == 86.8,  # Protects adult no contact
  "Supplementary national-context ASD19e-h values changed unexpectedly."  # Explains a changed published value
)  # Finishes checking age-stratified national context

# Save the manuscript-ready national-context table.
write_csv(  # Writes one row per calendar month
  table_s3_national_context,  # Supplies counts, percentages, unknown coverage, and reconciliation
  file.path(config$output_dir, "table_s3_national_context.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving national context

# Read the verified child-versus-adult deprivation-slope comparisons.
age_slope_comparisons <- read_csv(  # Imports four indicators under two adjustment specifications
  file.path(config$output_dir, "age_slope_comparison_results.csv"),  # Uses the formal interaction result file from stage 06
  show_col_types = FALSE,  # Keeps the run output free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading formal age-slope comparisons

# Format the formal interaction tests as Supplementary Table S5.
table_s5_age_slope_comparisons <- age_slope_comparisons %>%  # Starts with unrounded joint-model results
  transmute(  # Creates concise manuscript-facing effect, uncertainty, P-value, and sample fields
    outcome,  # Retains the reader-facing outcome name
    specification,  # Retains period-only or population-composition adjustment
    child_effect = if_else(  # Formats the child effect in its outcome-specific unit
      model_family == "OLS log(days + 1)",  # Identifies the waiting-time result
      sprintf("%.1f%%", child_response_effect),  # Formats waiting time as a percentage difference
      sprintf("%.2f percentage points", child_response_effect)  # Formats open-referral effects as percentage points
    ),  # Finishes formatting the child effect
    adult_effect = if_else(  # Formats the adult effect in its outcome-specific unit
      model_family == "OLS log(days + 1)",  # Identifies the waiting-time result
      sprintf("%.1f%%", adult_response_effect),  # Formats waiting time as a percentage difference
      sprintf("%.2f percentage points", adult_response_effect)  # Formats open-referral effects as percentage points
    ),  # Finishes formatting the adult effect
    child_minus_adult_response_contrast = if_else(  # Formats the interpretable response-scale contrast and interval
      model_family == "OLS log(days + 1)",  # Identifies the waiting-time result
      sprintf(  # Formats its percentage-point contrast
        "%.1f percentage points (95%% CI %.1f to %.1f)",  # Sets one-decimal waiting-time precision
        child_minus_adult_response_effect, response_conf_low, response_conf_high  # Supplies the contrast and interval
      ),  # Finishes formatting the waiting-time response contrast
      sprintf(  # Formats the open-referral marginal contrast
        "%.2f percentage points (95%% CI %.2f to %.2f)",  # Sets two-decimal open-referral precision
        child_minus_adult_response_effect, response_conf_low, response_conf_high  # Supplies the contrast and interval
      )  # Finishes formatting the open-referral response contrast
    ),  # Finishes selecting response-scale formatting
    formal_interaction_scale = formal_test_scale,  # States the link scale used for the formal test
    child_to_adult_effect_ratio = sprintf(  # Formats the exponentiated interaction and interval
      "%.2f (95%% CI %.2f to %.2f)",  # Uses two-decimal ratio precision
      child_to_adult_effect_ratio, effect_ratio_conf_low, effect_ratio_conf_high  # Supplies the ratio and limits
    ),  # Finishes formatting the formal interaction ratio
    interaction_p_value = round(interaction_p_value, 4),  # Rounds the nominal two-sided P value
    holm_adjusted_p_value = round(interaction_p_holm, 4),  # Rounds the within-specification Holm P value
    child_area_period_records = child_records,  # Records fitted child area-quarters or area-months
    adult_area_period_records = adult_records,  # Records fitted adult area-quarters or area-months
    child_sub_icbs = child_areas,  # Records contributing child sub-ICBs
    adult_sub_icbs = adult_areas,  # Records contributing adult sub-ICBs
    joint_sub_icbs = joint_areas  # Records sub-ICBs contributing to the joint model
  )  # Finishes formatting Supplementary Table S5

# Require four indicators under both adjustment specifications.
assert_true(  # Checks the formatted interaction table
  nrow(table_s5_age_slope_comparisons) == 8L && !anyNA(table_s5_age_slope_comparisons),  # Requires eight complete rows
  "Supplementary age-slope comparison table is incomplete."  # Explains an invalid Table S5
)  # Finishes checking Supplementary Table S5

# Save the manuscript-ready formal interaction table.
write_csv(  # Writes one row per indicator and adjustment specification
  table_s5_age_slope_comparisons,  # Supplies formatted effects, tests, and fitted samples
  file.path(config$output_dir, "table_s5_age_slope_comparisons.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving Supplementary Table S5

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
    outcome = recode(  # Aligns suppression summaries with sample-flow outcome labels
      outcome,  # Starts with the short availability label
      "Late contact" = "Late contact complete case",  # Aligns all-age late contact
      "No contact" = "No contact complete case",  # Aligns all-age no contact
      "Child prolonged open referral" = "Child prolonged open referral complete case",  # Aligns child prolonged-referral availability
      "Adult prolonged open referral" = "Adult prolonged open referral complete case",  # Aligns adult prolonged-referral availability
      "Child late contact" = "Child late contact complete case",  # Aligns child late contact
      "Child no contact" = "Child no contact complete case",  # Aligns child no contact
      "Adult late contact" = "Adult late contact complete case",  # Aligns adult late contact
      "Adult no contact" = "Adult no contact complete case"  # Aligns adult no contact
    )  # Finishes aligning availability labels
  )  # Finishes aligning availability labels

# Set the grouped top-to-bottom order for all 12 availability outcomes.
figure1_top_to_bottom <- c(  # Lists the 12 substantive outcomes without display gaps
  "time_all", "time_child", "time_adult",  # Groups all three waiting-time rows
  "prolonged_all", "prolonged_child", "prolonged_adult",  # Groups all prolonged-referral rows by age
  "late_all", "late_child", "late_adult",  # Groups all late-first-appointment rows by age
  "no_contact_all", "no_contact_child", "no_contact_adult"  # Groups all no-contact rows by age
)  # Finishes the substantive outcome order

# Add blank rows between the four outcome families.
figure1_axis_top_to_bottom <- c(  # Lists plotted rows including three visual separators
  "time_all", "time_child", "time_adult", "spacer_time",  # Places one gap after waiting-time outcomes
  "prolonged_all", "prolonged_child", "prolonged_adult", "spacer_prolonged",  # Places one gap after prolonged-referral outcomes
  "late_all", "late_child", "late_adult", "spacer_late",  # Places one gap after late-first-appointment outcomes
  "no_contact_all", "no_contact_child", "no_contact_adult"  # Places no-contact outcomes last
)  # Finishes the availability-axis order

# Give every availability row a full outcome and age label.
figure1_display_labels <- c(  # Maps plotting keys to reader-facing labels
  time_all = "Recorded referral-to-first-contact time\nAll ages (ASD25)",  # Labels the all-age waiting-time row
  time_child = "Recorded referral-to-first-contact time\nAges 0–17 (ASD25a; secondary)",  # Labels the child waiting-time row
  time_adult = "Recorded referral-to-first-contact time\nAges 18+ (ASD25b; secondary)",  # Labels the adult waiting-time row
  spacer_time = "",  # Leaves a blank row after waiting-time outcomes
  prolonged_all = "Open referrals lasting at least 13 weeks\nAll ages (ASD16a/ASD16)",  # Labels the prolonged-referral row
  prolonged_child = "Open referrals lasting at least 13 weeks\nAges 0–17 (ASD16c/ASD16b; secondary)",  # Labels the child prolonged-referral row
  prolonged_adult = "Open referrals lasting at least 13 weeks\nAges 18+ (ASD16e/ASD16d; secondary)",  # Labels the adult prolonged-referral row
  spacer_prolonged = "",  # Leaves a blank row after prolonged-referral outcomes
  late_all = "Late first appointment\nAll ages (ASD18a/ASD16a; complete case)",  # Labels the all-age late-first-appointment row
  late_child = "Late first appointment\nAges 0–17 (published ASD19e; secondary)",  # Labels the child late-first-appointment row
  late_adult = "Late first appointment\nAges 18+ (published ASD19g; secondary)",  # Labels the adult late-first-appointment row
  spacer_late = "",  # Leaves a blank row after late-first-appointment outcomes
  no_contact_all = "No recorded qualifying care-contact appointment\nAll ages (ASD18b/ASD16a; complete case)",  # Labels the all-age no-contact row
  no_contact_child = "No recorded qualifying care-contact appointment\nAges 0–17 (published ASD19f; secondary)",  # Labels the child no-contact row
  no_contact_adult = "No recorded qualifying care-contact appointment\nAges 18+ (published ASD19h; secondary)"  # Labels the adult no-contact row
)  # Finishes the availability display labels

# Select one availability definition for each substantive outcome.
figure1_data <- model_flow %>%  # Starts with all complete-case and scenario sample-flow rows
  filter(!grepl(" scenarios$", outcome)) %>%  # Removes all duplicate disclosure-scenario availability rows
  transmute(  # Creates the counts needed for the availability display
    outcome,  # Retains the substantive outcome label
    time_basis,  # Retains whether each outcome is reported by quarter or month
    eligible = eligible_area_periods,  # Records all possible area-periods
    usable = usable_area_periods,  # Records usable area-periods
    not_usable = eligible_area_periods - usable_area_periods  # Calculates unavailable area-periods
  ) %>%  # Passes model-flow counts to suppression alignment
  left_join(  # Adds explicitly suppressed and missing counts
    suppression_flow,  # Supplies one availability summary per substantive outcome
    by = "outcome",  # Joins on the aligned outcome label
    relationship = "one-to-one"  # Requires one suppression record for each plotted outcome
  ) %>%  # Passes complete availability counts to display classification
  mutate(  # Adds the analysis hierarchy, outcome family, age group, and display position
    analysis_role = case_when(  # Records the hierarchy for every displayed outcome
      outcome == "ASD25" ~ "Primary analysis",  # Identifies the sole primary outcome
      grepl("^(ASD25 child|ASD25 adult|Child|Adult)", outcome) ~ "Secondary age-stratified analysis",  # Identifies age-stratified secondary outcomes
      TRUE ~ "Secondary all-age open-referral analysis"  # Identifies all-age open-referral secondary outcomes
    ),  # Finishes assigning analysis roles
    outcome_family = case_when(  # Groups rows by the clinical measure shown
      outcome %in% c("ASD25", "ASD25 child", "ASD25 adult") ~ "Recorded referral-to-first-contact time",  # Groups all three waiting-time rows
      outcome %in% c("Prolonged backlog", "Child prolonged open referral complete case", "Adult prolonged open referral complete case") ~ "Open referrals lasting at least 13 weeks",  # Groups all prolonged-referral rows
      grepl("late contact complete case$", outcome, ignore.case = TRUE) ~ "Late first appointment",  # Groups all late-first-appointment rows
      grepl("no contact complete case$", outcome, ignore.case = TRUE) ~ "No recorded qualifying care-contact appointment"  # Groups all no-contact rows
    ),  # Finishes classifying outcome families
    age_group = case_when(  # Identifies whether each row is all-age, child, or adult
      grepl("child", outcome, ignore.case = TRUE) ~ "Ages 0–17",  # Marks child outcomes
      grepl("adult", outcome, ignore.case = TRUE) ~ "Ages 18+",  # Marks adult outcomes
      TRUE ~ "All ages"  # Marks all remaining outcomes as all-age
    ),  # Finishes classifying age groups
    display_key = case_when(  # Maps stored outcome names to grouped plotting keys
      outcome == "ASD25" ~ "time_all",  # Maps all-age waiting time
      outcome == "ASD25 child" ~ "time_child",  # Maps child waiting time
      outcome == "ASD25 adult" ~ "time_adult",  # Maps adult waiting time
      outcome == "Prolonged backlog" ~ "prolonged_all",  # Maps prolonged referrals
      outcome == "Child prolonged open referral complete case" ~ "prolonged_child",  # Maps child prolonged referrals
      outcome == "Adult prolonged open referral complete case" ~ "prolonged_adult",  # Maps adult prolonged referrals
      outcome == "Late contact complete case" ~ "late_all",  # Maps all-age late first appointment
      outcome == "Child late contact complete case" ~ "late_child",  # Maps child late first appointment
      outcome == "Adult late contact complete case" ~ "late_adult",  # Maps adult late first appointment
      outcome == "No contact complete case" ~ "no_contact_all",  # Maps all-age no recorded contact
      outcome == "Child no contact complete case" ~ "no_contact_child",  # Maps child no recorded contact
      outcome == "Adult no contact complete case" ~ "no_contact_adult"  # Maps adult no recorded contact
    ),  # Finishes assigning plotting keys
    display_order = match(display_key, figure1_top_to_bottom)  # Records the substantive top-to-bottom position
  )  # Finishes assembling and classifying Figure 1 counts

# Require every unavailable value in Figure 1 to be explicitly suppressed.
assert_true(  # Checks that no unclassified missing category is concealed
  all(figure1_data$not_usable == figure1_data$suppressed) &&  # Requires unavailable counts to equal suppressed counts
    all(figure1_data$missing == figure1_data$suppressed) &&  # Requires all missing records to be suppressed
    nrow(figure1_data) == 12L &&  # Requires the 12 planned substantive outcomes
    setequal(figure1_data$display_order, seq_len(12L)) &&  # Requires every grouped display position once
    !anyNA(figure1_data %>% select(analysis_role, outcome_family, age_group, display_key, display_order)),  # Rejects unclassified outcomes
  paste("Figure 1 contains unavailable values not explained by", "suppression; add a separate category before release.")  # Explains the required remedy
)  # Finishes checking Figure 1 availability categories

# Reshape availability counts and express them as percentages.
figure1_plot_data <- figure1_data %>%  # Starts with eligible, usable, and suppressed counts
  select(outcome, analysis_role, time_basis, eligible, usable, suppressed, outcome_family, age_group, display_key, display_order) %>%  # Retains counts and grouped display fields
  pivot_longer(c(usable, suppressed), names_to = "availability", values_to = "area_periods") %>%  # Stacks usable and suppressed counts
  mutate(  # Creates plotted factors and percentages
    availability = factor(availability, levels = c("usable", "suppressed"), labels = c("Usable", "NHS-suppressed")),  # Labels and orders the two availability categories
    display_key = factor(display_key, levels = rev(figure1_axis_top_to_bottom)),  # Adds the planned outcome-family gaps to the axis
    availability_percent = 100 * area_periods / eligible,  # Converts counts to a common percentage scale
    colour_key = factor(  # Collapses child and adult outcomes into one age-subgroup colour pair
      paste(if_else(age_group == "All ages", "All ages", "Age subgroup"), availability, sep = ": "),  # Builds the four reader-facing legend labels
      levels = names(availability_colours)  # Uses the fixed legend order from the colour map
    )  # Finishes creating the availability colour key
  )  # Finishes preparing Figure 1 bars

# Build one count label for each Figure 1 outcome.
figure1_labels <- figure1_data %>%  # Starts with outcome-level availability counts
  mutate(  # Aligns labels with plotted order and combines counts
    display_key = factor(display_key, levels = rev(figure1_axis_top_to_bottom)),  # Uses the same grouped outcome order as the bars
    count_label = sprintf("%s/%s usable; %s suppressed", comma(usable), comma(eligible), comma(suppressed))  # Formats usable, eligible, and suppressed counts
  )  # Finishes preparing Figure 1 labels

# Save the exact counts and percentages used for both segments of each bar.
figure1_source <- figure1_plot_data %>%  # Starts with the long-form plotted data
  left_join(  # Restores the outcome-level usable and suppressed counts on both segment rows
    figure1_data %>% select(outcome, usable, suppressed),  # Supplies one count record for each outcome
    by = "outcome",  # Joins on the stored outcome name
    relationship = "many-to-one"  # Requires one outcome-level count record for each pair of plotted segments
  ) %>%  # Passes complete counts to source-data labelling
  mutate(  # Adds exact display labels and stores factor fields as ordinary text
    display_label = unname(figure1_display_labels[as.character(display_key)]),  # Records the plotted reader-facing label
    across(c(display_key, availability, colour_key), as.character)  # Converts plotted factors to plain source-data fields
  ) %>%  # Passes complete source rows to final field ordering
  select(  # Retains everything needed to reconstruct the grouped bars
    outcome, outcome_family, age_group, display_order, display_key, display_label,  # Retains grouping, age, order, and label fields
    time_basis, eligible, usable, suppressed, analysis_role,  # Retains timing, counts, and analysis hierarchy
    availability, colour_key, area_periods, availability_percent  # Retains segment labels, colours, counts, and percentages
  ) %>%  # Passes complete source rows to deterministic sorting
  arrange(display_order, match(availability, c("Usable", "NHS-suppressed")))  # Orders outcomes and usable-before-suppressed rows exactly as plotted

# Require two complete availability categories for each of the 12 outcomes.
assert_true(  # Checks the exact Figure 1 source before writing or plotting
  nrow(figure1_source) == 24L &&  # Requires 12 outcomes by two availability categories
    n_distinct(figure1_source$outcome) == 12L &&  # Requires all 12 planned outcomes
    n_distinct(figure1_source$colour_key) == 4L &&  # Requires the four simplified legend categories
    identical(  # Requires four all-age and eight age-subgroup rows for each availability status
      as.integer(table(factor(figure1_source$colour_key, levels = names(availability_colours)))),  # Counts source rows in legend order
      c(4L, 4L, 8L, 8L)  # Records expected all-age and age-subgroup legend-key counts
    ) &&  # Finishes checking exact availability colour-key counts
    !anyNA(figure1_source) &&  # Rejects missing counts, categories, or percentages
    all(figure1_source$area_periods >= 0) &&  # Rejects negative segment counts
    all(figure1_source$availability_percent >= 0) &&  # Rejects negative percentages
    all(figure1_source$availability_percent <= 100) &&  # Rejects percentages above 100
    all(abs(figure1_source %>% group_by(outcome) %>% summarise(total = sum(availability_percent), .groups = "drop") %>% pull(total) - 100) < 1e-10),  # Requires each full bar to equal 100%
  "Figure 1 source data are invalid or incomplete."  # Explains invalid availability source data
)  # Finishes checking Figure 1 source data

# Record the exact calendar-2025 availability and hierarchy expected for every displayed outcome.
figure1_expected <- tribble(  # Creates one fixed row per substantive outcome
  ~outcome, ~analysis_role, ~eligible, ~usable, ~suppressed,  # Names the outcome, hierarchy, and count fields
  "ASD25", "Primary analysis", 424L, 412L, 12L,  # Records all-age waiting-time availability
  "ASD25 child", "Secondary age-stratified analysis", 424L, 337L, 87L,  # Records child waiting-time availability
  "ASD25 adult", "Secondary age-stratified analysis", 424L, 398L, 26L,  # Records adult waiting-time availability
  "Prolonged backlog", "Secondary all-age open-referral analysis", 1272L, 1272L, 0L,  # Records prolonged-referral availability
  "Child prolonged open referral complete case", "Secondary age-stratified analysis", 1272L, 1261L, 11L,  # Records child prolonged-referral availability
  "Adult prolonged open referral complete case", "Secondary age-stratified analysis", 1272L, 1268L, 4L,  # Records adult prolonged-referral availability
  "Late contact complete case", "Secondary all-age open-referral analysis", 1272L, 1248L, 24L,  # Records all-age late-contact availability
  "No contact complete case", "Secondary all-age open-referral analysis", 1272L, 1271L, 1L,  # Records all-age no-contact availability
  "Child late contact complete case", "Secondary age-stratified analysis", 1272L, 1040L, 232L,  # Records published child late-contact availability
  "Child no contact complete case", "Secondary age-stratified analysis", 1272L, 1195L, 77L,  # Records published child no-contact availability
  "Adult late contact complete case", "Secondary age-stratified analysis", 1272L, 1151L, 121L,  # Records published adult late-contact availability
  "Adult no contact complete case", "Secondary age-stratified analysis", 1272L, 1254L, 18L  # Records published adult no-contact availability
)  # Finishes recording expected availability

# Compare one outcome-level record from the plotted source with fixed expectations.
figure1_outcome_check <- figure1_source %>%  # Starts with two availability-category rows per outcome
  distinct(outcome, analysis_role, eligible, usable, suppressed) %>%  # Reduces each outcome to one count record
  right_join(figure1_expected, by = "outcome", suffix = c("_observed", "_expected"), relationship = "one-to-one")  # Adds the fixed expected hierarchy and counts

# Stop if any count or analysis-role label differs from the fixed source data.
assert_true(  # Checks all 12 Figure 1 outcomes exactly
  nrow(figure1_outcome_check) == 12L &&  # Requires every expected outcome once
    all(figure1_outcome_check$analysis_role_observed == figure1_outcome_check$analysis_role_expected) &&  # Requires correct primary or secondary classification
    all(figure1_outcome_check$eligible_observed == figure1_outcome_check$eligible_expected) &&  # Requires exact eligible counts
    all(figure1_outcome_check$usable_observed == figure1_outcome_check$usable_expected) &&  # Requires exact usable counts
    all(figure1_outcome_check$suppressed_observed == figure1_outcome_check$suppressed_expected),  # Requires exact suppressed counts
  "Figure 1 outcome roles or fixed availability counts changed unexpectedly."  # Explains a source or hierarchy mismatch
)  # Finishes reconciling Figure 1 outcomes

# Write a machine-readable source for every bar segment and count label.
write_csv(  # Saves the exact data underlying the outcome-availability figure
  figure1_source,  # Supplies counts, categories, time bases, and plotted percentages
  file.path(figure_dir, "figure1_outcome_availability_source.csv"),  # Uses the manuscript figure directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the Figure 1 source

# Build the stacked outcome-availability figure.
figure1 <- ggplot(  # Starts a horizontal 100-percent stacked bar chart
  figure1_plot_data,  # Supplies one usable and one suppressed row per outcome
  aes(x = display_key, y = availability_percent, fill = colour_key, group = availability)  # Maps grouped outcome, percentage, colour key, and stack order
) +  # Passes the base plot to bar, label, scale, and theme layers
  geom_col(width = 0.72, colour = "white", linewidth = 0.25) +  # Draws stacked bars with a visible segment boundary
  geom_text(  # Adds count labels at the middle of each bar
    data = figure1_labels,  # Supplies one label per outcome
    aes(x = display_key, y = 50, label = count_label),  # Centres labels at 50 percent on the grouped rows
    inherit.aes = FALSE, colour = "black", size = 3.2  # Uses fixed black label text without inherited bar aesthetics
  ) +  # Passes labels to coordinate and scale layers
  coord_flip() +  # Places outcome labels on the vertical axis
  scale_x_discrete(drop = FALSE, labels = figure1_display_labels) +  # Applies full labels and retains blank outcome-family gaps
  scale_fill_manual(values = availability_colours, breaks = names(availability_colours), drop = FALSE) +  # Applies all-age and age-subgroup availability fills
  labs(  # Labels the availability figure
    title = "Availability of modelled outcomes",  # States the figure purpose
    subtitle = paste0("Quarterly referral-to-first-contact and monthly open-referral records;\n", "age-stratified outcomes are secondary; no values were unavailable for other reasons"),  # States time bases, hierarchy, and category completeness
    x = NULL,  # Omits a redundant outcome-axis title
    y = "Eligible area-periods (%)",  # Labels the full usable-plus-suppressed percentage scale accurately
    fill = NULL  # Omits a redundant legend title
  ) +  # Passes labels to the shared theme
  guides(fill = guide_legend(ncol = 2, byrow = TRUE)) +  # Arranges the four legend entries in two rows
  publication_figure_theme(base_size = 9) +  # Applies the same final-size styling as the model-result figures
  theme(  # Applies availability-specific refinements
    panel.grid.major.y = element_blank(),  # Removes grid lines behind outcome labels
    axis.text.y = element_text(colour = "#202020", lineheight = 1.02),  # Keeps multiline outcome labels readable
    legend.key.width = grid::unit(6, "mm"),  # Gives each fill key enough width
    legend.text = element_text(size = 7.8)  # Keeps the four-entry legend compact but readable
  )  # Finishes availability-specific styling

# Save Figure 1 as a vector PDF at two-column width.
ggsave(  # Exports the publication-ready vector availability figure
  file.path(figure_dir, "figure1_outcome_availability.pdf"), figure1,  # Supplies output path and plot object
  width = 180, height = 250, units = "mm", device = grDevices::cairo_pdf, bg = "white"  # Uses final dimensions and a white background
)  # Finishes saving the vector availability figure

# Save Figure 1 as a 600-dpi Cairo PNG at the same final size.
ggsave(  # Exports the high-resolution raster copy
  file.path(figure_dir, "figure1_outcome_availability.png"), figure1,  # Supplies output path and plot object
  width = 180, height = 250, units = "mm", dpi = 600, type = "cairo", bg = "white"  # Meets print-resolution requirements
)  # Finishes saving the raster availability figure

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

# Read the verified continuous equal-quarter primary prediction curves.
prediction_data <- read_csv(  # Imports both model curves over the observed raw IMD range
  file.path(config$output_dir, "primary_waiting_time_prediction_curves.csv"),  # Uses the stage 05 curve output
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes curve records to reader-facing labelling
  mutate(  # Creates the ordered two-panel model label
    model_label = factor(  # Labels the two primary specifications
      model_id,  # Uses the stable model identifier
      levels = c("asd25_unadjusted", "asd25_adjusted"),  # Places quarter-adjusted before composition-adjusted
      labels = c("Quarter-adjusted only", "Population-composition adjusted")  # Gives each panel a concise label
    )  # Finishes creating the model label
  )  # Finishes preparing the prediction curves

# Read the unique area-level IMD distribution used for the rug marks.
prediction_imd_rug <- read_csv(  # Imports one exposure record per sub-ICB
  file.path(config$output_dir, "primary_waiting_time_prediction_imd_rug.csv"),  # Uses the stage 05 rug source
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading the IMD distribution

# Summarise Figure 3 curve structure before plotting.
prediction_curve_qa <- prediction_data %>%  # Starts with both dense prediction series
  group_by(model_id) %>%  # Forms one group per primary specification
  summarise(  # Records grid size and range
    rows = n(),  # Counts plotted points within the curve
    imd_values = n_distinct(imd),  # Counts distinct raw IMD inputs
    minimum_imd = min(imd),  # Records the lowest raw IMD input
    maximum_imd = max(imd),  # Records the highest raw IMD input
    .groups = "drop"  # Returns an ungrouped two-row check table
  )  # Finishes summarising curve structure

# Require two complete curves, ordered intervals, and one rug value per sub-ICB.
assert_true(  # Checks all source data used by Figure 3
  nrow(prediction_data) == 482L &&  # Requires 241 prediction rows from each model
    nrow(prediction_curve_qa) == 2L &&  # Requires both primary specifications
    all(prediction_curve_qa$rows == 241L) &&  # Requires the planned dense grid in each panel
    all(prediction_curve_qa$imd_values == 241L) &&  # Requires every grid input to be unique within a model
    length(unique(prediction_curve_qa$minimum_imd)) == 1L &&  # Requires the panels to share a lower exposure limit
    length(unique(prediction_curve_qa$maximum_imd)) == 1L &&  # Requires the panels to share an upper exposure limit
    all(is.finite(as.matrix(prediction_data %>% select(imd, imd_sd, predicted_days, conf_low, conf_high)))) &&  # Requires finite inputs and estimates
    all(prediction_data$predicted_days >= 0) &&  # Rejects negative predicted waiting times
    all(prediction_data$conf_low <= prediction_data$predicted_days) &&  # Requires each lower limit below its estimate
    all(prediction_data$predicted_days <= prediction_data$conf_high) &&  # Requires each estimate below its upper limit
    nrow(prediction_imd_rug) == 106L &&  # Requires one rug record per area
    n_distinct(prediction_imd_rug$sicbl_code_hcode) == 106L &&  # Requires 106 unique sub-ICBs
    all(is.finite(as.matrix(prediction_imd_rug %>% select(imd, imd_sd)))) &&  # Requires finite rug values
    abs(min(prediction_imd_rug$imd) - prediction_curve_qa$minimum_imd[1]) < 1e-12 &&  # Aligns the rug and curve lower limits
    abs(max(prediction_imd_rug$imd) - prediction_curve_qa$maximum_imd[1]) < 1e-12,  # Aligns the rug and curve upper limits
  "Figure 3 prediction source is invalid or incomplete."  # Explains invalid curve or rug data
)  # Finishes checking Figure 3 sources

# Save the exact source data used to draw the Figure 3 lines, bands, and rug marks.
write_csv(  # Writes the plotted continuous prediction series
  prediction_data %>% mutate(model_label = as.character(model_label)),  # Stores reader-facing panel labels as text
  file.path(figure_dir, "figure3_predicted_waiting_time_source.csv"),  # Uses the figure source-data directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the curve source
write_csv(  # Writes the plotted area-level exposure distribution
  prediction_imd_rug,  # Supplies one raw and standardised IMD value per area
  file.path(figure_dir, "figure3_predicted_waiting_time_imd_rug.csv"),  # Uses the figure source-data directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the rug source

# Build the continuous absolute waiting-time figure over the observed IMD range.
figure3 <- ggplot(  # Starts the two-panel prediction figure
  prediction_data,  # Supplies both dense prediction curves
  aes(x = imd, y = predicted_days)  # Maps raw IMD and response-scale predicted days
) +  # Passes the base plot to interval, line, rug, and facet layers
  geom_ribbon(  # Draws one 95% confidence band in each panel
    aes(ymin = conf_low, ymax = conf_high, fill = model_label),  # Maps robust confidence limits and panel-specific fill
    alpha = 0.20, linewidth = 0, show.legend = FALSE  # Keeps bands light and removes a redundant legend
  ) +  # Passes bands to the fitted-line layer
  geom_line(aes(colour = model_label), linewidth = 0.9, show.legend = FALSE) +  # Draws the fitted mean, blue on the left and orange on the right
  geom_rug(  # Shows the observed distribution of area IMD scores
    data = prediction_imd_rug, aes(x = imd), inherit.aes = FALSE,  # Uses 106 unique area-level exposure values
    sides = "b", length = grid::unit(1.7, "mm"),  # Places short marks below the horizontal axis
    colour = "#3A3A3A", alpha = 0.55, linewidth = 0.28  # Keeps the rug visible but subordinate
  ) +  # Passes the rug to panel and scale layers
  facet_wrap(~ model_label, nrow = 1) +  # Places quarter-adjusted and adjusted predictions side by side
  scale_colour_manual(values = comparison_colours) +  # Applies the colourblind-safe line colours
  scale_fill_manual(values = comparison_fills) +  # Applies matching lighter confidence-band fills
  scale_x_continuous(breaks = pretty_breaks(n = 6), expand = expansion(mult = c(0.015, 0.015))) +  # Uses readable raw IMD ticks
  scale_y_continuous(labels = label_number(accuracy = 1), expand = expansion(mult = c(0.025, 0.055))) +  # Uses whole-day ticks with modest padding
  labs(  # Labels the prediction figure and states its estimand
    title = "Predicted recorded referral-to-first-contact time",  # States the modelled outcome
    subtitle = "Calendar 2025 all-age outcome across the observed area-deprivation range",  # States the time and exposure range
    x = "Population-weighted Index of Multiple Deprivation 2025 score",  # Labels raw area deprivation
    y = "Predicted recorded median time (days)",  # Labels response-scale fitted means
    caption = paste0(  # Documents averaging, uncertainty, covariate settings, and the rug
      "Lines are equal-quarter response-scale means; bands are 95% confidence intervals using area-clustered HC1 covariance.\n",
      "Rug marks show 106 area IMD scores. Composition-adjusted predictions hold four covariates at fitted-sample means.\n",
      "Bands quantify fitted-mean uncertainty, not prediction uncertainty for a new area-quarter."
    )  # Finishes the methodological caption
  ) +  # Passes labels to the compact publication theme
  publication_figure_theme(base_size = 9)  # Applies final-size typography and spacing

# Save Figure 3 as a vector PDF at two-column width.
ggsave(  # Exports the continuous prediction figure without changing plot data
  file.path(figure_dir, "figure3_predicted_waiting_time.pdf"), figure3,  # Supplies output path and plot object
  width = 180, height = 128, units = "mm", device = grDevices::cairo_pdf, bg = "white"  # Uses final dimensions and a white background
)  # Finishes saving the vector prediction figure

# Save Figure 3 as a 600-dpi Cairo PNG at the same final size.
ggsave(  # Exports the high-resolution raster copy
  file.path(figure_dir, "figure3_predicted_waiting_time.png"), figure3,  # Supplies output path and plot object
  width = 180, height = 128, units = "mm", dpi = 600, type = "cairo", bg = "white"  # Meets print-resolution requirements
)  # Finishes saving the raster prediction figure

# Set the waiting-time outcome order for the first standalone forest plot.
waiting_forest_order <- c(  # Lists three waiting-time rows from top to bottom
  "All ages (primary outcome)",  # Places the all-age waiting-time result first
  "Ages 0–17 (secondary analysis)",  # Places the child waiting-time result second
  "Ages 18+ (secondary analysis)"  # Places the adult waiting-time result third
)  # Finishes the waiting-time forest order

# Set the grouped outcome order for the standalone open-referral forest plot.
open_referral_forest_order <- c(  # Lists nine outcome and age combinations
  "Open referrals lasting at least 13 weeks\nAll ages",  # Places prolonged referrals before contact-timing measures
  "Open referrals lasting at least 13 weeks\nAges 0–17",  # Places child prolonged referrals next
  "Open referrals lasting at least 13 weeks\nAges 18+",  # Places adult prolonged referrals next
  "Late first appointment\nAll ages",  # Places the all-age late-first-appointment result first within its family
  "Late first appointment\nAges 0–17",  # Places the child late-first-appointment result next
  "Late first appointment\nAges 18+",  # Places the adult late-first-appointment result next
  "No recorded qualifying care-contact appointment\nAll ages",  # Places the all-age no-contact result first within its family
  "No recorded qualifying care-contact appointment\nAges 0–17",  # Places the child no-contact result next
  "No recorded qualifying care-contact appointment\nAges 18+"  # Places the adult no-contact result last
)  # Finishes the open-referral forest order

# Select the six waiting-time estimates used in the main-effects forest plot.
waiting_forest <- primary_results %>%  # Starts with the authoritative waiting-time results
  filter(model_id %in% c(  # Retains all primary and secondary waiting-time specifications
    "asd25_unadjusted", "asd25_adjusted",  # Retains the all-age primary models
    "asd25_child_unadjusted", "asd25_child_adjusted",  # Retains the child secondary models
    "asd25_adult_unadjusted", "asd25_adult_adjusted"  # Retains the adult secondary models
  )) %>%  # Passes the six selected rows to common field preparation
  transmute(  # Creates common fields for the forest plot
    outcome_family = "Recorded referral-to-first-contact time",  # Records the common waiting-time outcome family
    age_group = case_when(  # Identifies the age group represented by each waiting-time row
      outcome == "asd25" ~ "All ages",  # Marks the primary all-age outcome
      outcome == "asd25_child" ~ "Ages 0–17",  # Marks the child secondary outcome
      outcome == "asd25_adult" ~ "Ages 18+"  # Marks the adult secondary outcome
    ),  # Finishes assigning waiting-time age groups
    display_order = case_when(  # Records the grouped top-to-bottom waiting-time order
      outcome == "asd25" ~ 1L,  # Places all ages first
      outcome == "asd25_child" ~ 2L,  # Places children second
      outcome == "asd25_adult" ~ 3L  # Places adults third
    ),  # Finishes assigning waiting-time positions
    outcome = case_when(  # Gives each waiting-time outcome a reader-facing label
      outcome == "asd25" ~ "All ages (primary outcome)",  # Labels the primary all-age outcome
      outcome == "asd25_child" ~ "Ages 0–17 (secondary analysis)",  # Labels the child secondary outcome
      outcome == "asd25_adult" ~ "Ages 18+ (secondary analysis)"  # Labels the adult secondary outcome
    ),  # Finishes waiting-time outcome labels
    adjustment = if_else(specification == "Adjusted", "Population-composition adjusted", "Period-adjusted only"),  # Distinguishes model specifications
    colour_key = paste(if_else(age_group == "All ages", "All ages", "Age subgroup"), adjustment, sep = ": "),  # Builds one all-age and one age-subgroup colour pair
    estimate = percent_difference, conf_low = percent_conf_low, conf_high = percent_conf_high,  # Retains estimates and robust intervals
    effect_unit = "Percentage difference in median days + 1",  # Records the waiting-time scale in source data
    model_id, observations, areas  # Retains stable identifiers and fitted sample sizes
  ) %>%  # Passes the prepared rows to stable factor ordering
  mutate(  # Fixes adjustment, colour, and outcome order for plotting
    adjustment = factor(adjustment, levels = c("Period-adjusted only", "Population-composition adjusted")),  # Places period-only estimates before adjusted estimates
    colour_key = factor(colour_key, levels = names(forest_colours)),  # Uses the common four-entry legend order
    outcome = factor(outcome, levels = rev(waiting_forest_order))  # Orders the three outcomes from top to bottom
  ) %>%  # Passes factorised rows to deterministic sorting
  arrange(display_order, adjustment)  # Stores rows in outcome and adjustment order

# Select the central equal-area open-referral estimates under both adjustment levels.
open_referral_forest <- backlog_results %>%  # Starts with all 48 main open-referral models
  filter(  # Retains 18 central equal-area estimates
    model_weighting == "Equal-area fractional logit",  # Uses the main average-area estimand
    specification_id %in% c(  # Uses three all-age and six age-stratified outcomes
      "prolonged", "late_s2", "no_contact_s2",  # Includes all-age central outcomes
      "child_prolonged", "child_late_published", "child_no_contact_published",  # Includes child secondary outcomes
      "adult_prolonged", "adult_late_published", "adult_no_contact_published"  # Includes adult secondary outcomes
    )  # Finishes listing central open-referral outcomes
  ) %>%  # Passes the 18 selected rows to common field preparation
  transmute(  # Creates common fields for the forest plot
    outcome_family = case_when(  # Groups the nine open-referral measures into three clinical families
      specification_id %in% c("prolonged", "child_prolonged", "adult_prolonged") ~ "Open referrals lasting at least 13 weeks",  # Groups all prolonged-referral measures
      grepl("late", specification_id) ~ "Late first appointment",  # Groups all late-first-appointment measures
      grepl("no_contact", specification_id) ~ "No recorded qualifying care-contact appointment"  # Groups all no-contact measures
    ),  # Finishes assigning open-referral outcome families
    age_group = case_when(  # Identifies all-age, child, and adult measures
      grepl("^child", specification_id) ~ "Ages 0–17",  # Marks child secondary measures
      grepl("^adult", specification_id) ~ "Ages 18+",  # Marks adult secondary measures
      TRUE ~ "All ages"  # Marks the three all-age measures
    ),  # Finishes assigning open-referral age groups
    display_order = case_when(  # Records the grouped top-to-bottom open-referral order
      specification_id == "prolonged" ~ 1L,  # Places all-age prolonged referrals first
      specification_id == "child_prolonged" ~ 2L,  # Places child prolonged referrals next
      specification_id == "adult_prolonged" ~ 3L,  # Places adult prolonged referrals next
      specification_id == "late_s2" ~ 4L,  # Places all-age late first appointment next
      specification_id == "child_late_published" ~ 5L,  # Places child late first appointment next
      specification_id == "adult_late_published" ~ 6L,  # Places adult late first appointment next
      specification_id == "no_contact_s2" ~ 7L,  # Places all-age no contact next
      specification_id == "child_no_contact_published" ~ 8L,  # Places child no contact next
      specification_id == "adult_no_contact_published" ~ 9L  # Places adult no contact last
    ),  # Finishes assigning open-referral positions
    outcome = case_when(  # Gives each open-referral outcome a full reader-facing label
      specification_id == "prolonged" ~ "Open referrals lasting at least 13 weeks\nAll ages",  # Labels prolonged open referrals
      specification_id == "child_prolonged" ~ "Open referrals lasting at least 13 weeks\nAges 0–17",  # Labels child prolonged open referrals
      specification_id == "adult_prolonged" ~ "Open referrals lasting at least 13 weeks\nAges 18+",  # Labels adult prolonged open referrals
      specification_id == "late_s2" ~ "Late first appointment\nAll ages",  # Labels all-age late first appointment
      specification_id == "child_late_published" ~ "Late first appointment\nAges 0–17",  # Labels child late first appointment
      specification_id == "adult_late_published" ~ "Late first appointment\nAges 18+",  # Labels adult late first appointment
      specification_id == "no_contact_s2" ~ "No recorded qualifying care-contact appointment\nAll ages",  # Labels all-age no qualifying contact
      specification_id == "child_no_contact_published" ~ "No recorded qualifying care-contact appointment\nAges 0–17",  # Labels child no qualifying contact
      specification_id == "adult_no_contact_published" ~ "No recorded qualifying care-contact appointment\nAges 18+"  # Labels adult no qualifying contact
    ),  # Finishes open-referral outcome labels
    adjustment = if_else(specification == "Adjusted", "Population-composition adjusted", "Period-adjusted only"),  # Distinguishes model specifications
    colour_key = paste(if_else(age_group == "All ages", "All ages", "Age subgroup"), adjustment, sep = ": "),  # Builds one all-age and one age-subgroup colour pair
    estimate = average_difference_pp, conf_low = conf_low_pp, conf_high = conf_high_pp,  # Retains marginal effects and robust intervals
    effect_unit = "Average marginal difference (percentage points)",  # Records the open-referral scale in source data
    model_id, observations, areas  # Retains stable identifiers and fitted sample sizes
  ) %>%  # Passes prepared rows to stable factor ordering
  mutate(  # Fixes adjustment, colour, and outcome order for plotting
    adjustment = factor(adjustment, levels = c("Period-adjusted only", "Population-composition adjusted")),  # Places period-only estimates before adjusted estimates
    colour_key = factor(colour_key, levels = names(forest_colours)),  # Uses the common four-entry legend order
    outcome = factor(outcome, levels = rev(open_referral_forest_order))  # Orders nine outcome rows from top to bottom
  ) %>%  # Passes factorised rows to deterministic sorting
  arrange(display_order, adjustment)  # Stores rows in outcome and adjustment order

# Use the six verified waiting-time rows as the standalone Figure 4 source.
forest_data <- waiting_forest  # Retains the prepared order, factors, estimates, and fitted samples

# List the exact six models permitted in the waiting-time forest plot.
expected_forest_ids <- c(  # Protects against an omitted or unintended result
  "asd25_unadjusted", "asd25_adjusted",  # Lists the two all-age waiting-time models
  "asd25_child_unadjusted", "asd25_child_adjusted",  # Lists the two child waiting-time models
  "asd25_adult_unadjusted", "asd25_adult_adjusted"  # Lists the two adult waiting-time models
)  # Finishes listing the planned forest rows

# Require each planned model once with finite ordered confidence intervals.
assert_true(  # Checks the exact data underlying Figure 4
  nrow(forest_data) == 6L &&  # Requires three outcomes under two adjustment levels
    identical(sort(as.character(forest_data$model_id)), sort(expected_forest_ids)) &&  # Requires exactly the planned stable identifiers
    n_distinct(forest_data$model_id) == 6L &&  # Rejects duplicate model rows
    setequal(forest_data$display_order, seq_len(3L)) &&  # Requires all three waiting-time positions
    n_distinct(forest_data$colour_key) == 4L &&  # Requires the four simplified legend categories
    identical(  # Requires one all-age and two age-subgroup rows for each adjustment level
      as.integer(table(factor(forest_data$colour_key, levels = names(forest_colours)))),  # Counts source rows in legend order
      c(1L, 1L, 2L, 2L)  # Records expected all-age and age-subgroup legend-key counts
    ) &&  # Finishes checking exact forest colour-key counts
    !anyNA(forest_data %>% select(outcome_family, age_group, display_order, colour_key)) &&  # Rejects unclassified forest rows
    all(is.finite(as.matrix(forest_data %>% select(estimate, conf_low, conf_high)))) &&  # Requires finite estimates and intervals
    all(forest_data$conf_low <= forest_data$estimate) &&  # Requires every lower limit below its estimate
    all(forest_data$estimate <= forest_data$conf_high),  # Requires every estimate below its upper limit
  "Figure 4 forest source is invalid or incomplete."  # Explains an invalid forest source
)  # Finishes checking Figure 4 source data

# Save the exact machine-readable estimates and intervals plotted in Figure 4.
write_csv(  # Writes all six plotted model rows
  forest_data %>% mutate(across(where(is.factor), as.character)),  # Stores display labels as plain text
  file.path(figure_dir, "figure4_waiting_time_forest_source.csv"),  # Uses the figure source-data directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the forest source

# Set a common dodge width for paired model specifications.
forest_dodge <- position_dodge(width = 0.55)  # Separates the two adjustment levels within every outcome row

# Build the standalone waiting-time forest plot.
figure4 <- ggplot(  # Starts the waiting-time forest plot
  forest_data,  # Supplies six waiting-time estimates and robust confidence intervals
  aes(x = estimate, y = outcome, colour = colour_key, shape = adjustment, group = adjustment)  # Maps effects, rows, age grouping, and model specification
) +  # Passes the base plot to null-line, interval, point, facet, and scale layers
  geom_vline(xintercept = 0, colour = "#686868", linewidth = 0.55, linetype = "dashed") +  # Marks the no-association value
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high), orientation = "y", width = 0.12, linewidth = 0.62, position = forest_dodge) +  # Draws horizontal 95% intervals
  geom_point(size = 2.5, stroke = 0.85, position = forest_dodge) +  # Draws colour- and shape-coded estimates
  scale_colour_manual(values = forest_colours, breaks = names(forest_colours), drop = FALSE) +  # Applies the four all-age and age-subgroup colours
  scale_shape_manual(values = c("Period-adjusted only" = 16, "Population-composition adjusted" = 17), guide = "none") +  # Preserves adjustment distinction in greyscale
  scale_x_continuous(breaks = pretty_breaks(n = 5), labels = label_number(accuracy = 1), expand = expansion(mult = c(0.08, 0.08))) +  # Uses readable numeric ticks
  labs(  # Labels the forest plot and documents selection choices
    title = "Area deprivation and recorded referral-to-first-contact time",  # States the exposure and waiting-time outcome
    subtitle = "Calendar 2025 estimates for all ages and secondary age groups",  # States the study period and analysis hierarchy
    x = paste0("Percentage difference in recorded median days + 1\n", "per 1-SD higher overall IMD (95% CI)"),  # Labels the response-scale contrast
    y = NULL,  # Uses outcome row labels instead of a redundant axis title
    caption = paste0(  # Documents direction, adjustment, suppression handling, and omitted sensitivities
      "Negative values indicate shorter recorded times in more-deprived areas. All models include categorical quarter.\n",  # Explains direction and period adjustment
      "Population-composition-adjusted models also include four area covariates. Confidence intervals use sub-ICB-clustered HC1 inference."  # Explains adjustment and uncertainty
    )  # Finishes the forest caption
  ) +  # Passes labels to legend and theme layers
  guides(  # Keeps the four combined colour-and-shape legend entries legible at final size
    colour = guide_legend(  # Uses one legend for age grouping and adjustment
      ncol = 2, byrow = TRUE,  # Arranges four entries in two rows
      override.aes = list(linewidth = 0.8, size = 2.7, shape = rep(c(16, 17), 2))  # Displays circles for period adjustment and triangles for composition adjustment
    )  # Finishes the combined legend
  ) +  # Finishes legend guidance
  publication_figure_theme(base_size = 9) +  # Applies final-size styling
  theme(  # Applies forest-specific refinements
    panel.grid.major.y = element_blank(),  # Removes horizontal lines behind outcome labels
    axis.text.y = element_text(colour = "#202020", lineheight = 1.02),  # Keeps outcome labels dark and readable
    legend.key.width = grid::unit(6, "mm"),  # Gives legend symbols enough horizontal space
    legend.text = element_text(size = 7.6)  # Keeps the four-entry legend compact but readable
  )  # Finishes forest-specific styling

# Save Figure 4 as a vector PDF at two-column width.
ggsave(  # Exports the forest without changing plot data
  file.path(figure_dir, "figure4_waiting_time_forest.pdf"), figure4,  # Supplies output path and plot object
  width = 180, height = 140, units = "mm", device = grDevices::cairo_pdf, bg = "white"  # Uses final dimensions and vector output
)  # Finishes saving the vector forest plot

# Save Figure 4 as a 600-dpi Cairo PNG at the same final size.
ggsave(  # Exports the high-resolution raster copy
  file.path(figure_dir, "figure4_waiting_time_forest.png"), figure4,  # Supplies output path and plot object
  width = 180, height = 140, units = "mm", dpi = 600, type = "cairo", bg = "white"  # Meets print-resolution requirements
)  # Finishes saving the raster forest plot

# List the exact 18 models permitted in the open-referral forest plot.
expected_open_referral_forest_ids <- c(  # Protects against an omitted or unintended result
  "prolonged_unadjusted_equal_area", "prolonged_adjusted_equal_area",  # Lists all-age prolonged-referral models
  "child_prolonged_unadjusted_equal_area", "child_prolonged_adjusted_equal_area",  # Lists child prolonged-referral models
  "adult_prolonged_unadjusted_equal_area", "adult_prolonged_adjusted_equal_area",  # Lists adult prolonged-referral models
  "late_s2_unadjusted_equal_area", "late_s2_adjusted_equal_area",  # Lists all-age late-first-appointment models
  "child_late_published_unadjusted_equal_area", "child_late_published_adjusted_equal_area",  # Lists child late-first-appointment models
  "adult_late_published_unadjusted_equal_area", "adult_late_published_adjusted_equal_area",  # Lists adult late-first-appointment models
  "no_contact_s2_unadjusted_equal_area", "no_contact_s2_adjusted_equal_area",  # Lists all-age no-contact models
  "child_no_contact_published_unadjusted_equal_area", "child_no_contact_published_adjusted_equal_area",  # Lists child no-contact models
  "adult_no_contact_published_unadjusted_equal_area", "adult_no_contact_published_adjusted_equal_area"  # Lists adult no-contact models
)  # Finishes listing the planned Figure 5 rows

# Require each planned open-referral model once with finite ordered intervals.
assert_true(  # Checks the exact data underlying Figure 5
  nrow(open_referral_forest) == 18L &&  # Requires nine outcomes under two adjustment levels
    identical(sort(as.character(open_referral_forest$model_id)), sort(expected_open_referral_forest_ids)) &&  # Requires exactly the planned stable identifiers
    n_distinct(open_referral_forest$model_id) == 18L &&  # Rejects duplicate model rows
    setequal(open_referral_forest$display_order, seq_len(9L)) &&  # Requires all nine grouped outcome positions
    n_distinct(open_referral_forest$colour_key) == 4L &&  # Requires the four simplified legend categories
    identical(  # Requires three all-age and six age-subgroup rows for each adjustment level
      as.integer(table(factor(open_referral_forest$colour_key, levels = names(forest_colours)))),  # Counts source rows in legend order
      c(3L, 3L, 6L, 6L)  # Records expected all-age and age-subgroup legend-key counts
    ) &&  # Finishes checking exact forest colour-key counts
    !anyNA(open_referral_forest %>% select(outcome_family, age_group, display_order, colour_key)) &&  # Rejects unclassified rows
    all(is.finite(as.matrix(open_referral_forest %>% select(estimate, conf_low, conf_high)))) &&  # Requires finite estimates and intervals
    all(open_referral_forest$conf_low <= open_referral_forest$estimate) &&  # Requires every lower limit below its estimate
    all(open_referral_forest$estimate <= open_referral_forest$conf_high),  # Requires every estimate below its upper limit
  "Figure 5 open-referral forest source is invalid or incomplete."  # Explains an invalid Figure 5 source
)  # Finishes checking Figure 5 source data

# Save the exact machine-readable estimates and intervals plotted in Figure 5.
write_csv(  # Writes all 18 plotted model rows
  open_referral_forest %>% mutate(across(where(is.factor), as.character)),  # Stores display labels as plain text
  file.path(figure_dir, "figure5_open_referral_forest_source.csv"),  # Uses the figure source-data directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the Figure 5 source

# Add subtle separators between the three open-referral outcome families.
open_referral_separators <- tibble(yintercept = c(3.5, 6.5))  # Separates prolonged, late-first-appointment, and no-contact families

# Build the standalone open-referral forest plot.
figure5 <- ggplot(  # Starts Figure 5 from 18 verified estimates
  open_referral_forest,  # Supplies open-referral estimates and robust confidence intervals
  aes(x = estimate, y = outcome, colour = colour_key, shape = adjustment, group = adjustment)  # Maps effects, rows, age grouping, and adjustment
) +  # Passes the base plot to reference, interval, point, scale, and label layers
  geom_vline(xintercept = 0, colour = "#686868", linewidth = 0.55, linetype = "dashed") +  # Marks the no-association value
  geom_hline(data = open_referral_separators, aes(yintercept = yintercept), inherit.aes = FALSE, colour = "#D9D9D9", linewidth = 0.4) +  # Separates the three outcome families
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high), orientation = "y", width = 0.12, linewidth = 0.62, position = forest_dodge) +  # Draws horizontal 95% intervals
  geom_point(size = 2.5, stroke = 0.85, position = forest_dodge) +  # Draws colour- and shape-coded estimates
  scale_colour_manual(values = forest_colours, breaks = names(forest_colours), drop = FALSE) +  # Applies the common four-colour scheme
  scale_shape_manual(values = c("Period-adjusted only" = 16, "Population-composition adjusted" = 17), guide = "none") +  # Preserves adjustment distinction in greyscale
  scale_x_continuous(breaks = pretty_breaks(n = 5), labels = label_number(accuracy = 1), expand = expansion(mult = c(0.08, 0.08))) +  # Uses readable percentage-point ticks
  labs(  # Labels the open-referral forest and documents selection choices
    title = "Area deprivation and recorded outcomes among open referrals",  # States the exposure and outcome family
    subtitle = "Central equal-area estimates from calendar 2025",  # States the estimand and study period
    x = paste0("Average marginal difference (percentage points)\n", "per 1-SD higher overall IMD (95% CI)"),  # Labels the response-scale contrast
    y = NULL,  # Uses full outcome row labels instead of a redundant axis title
    caption = paste0(  # Documents direction, adjustment, source measures, and omitted sensitivities
      "Negative values indicate lower recorded proportions in more-deprived areas. All models include categorical month.\n",  # Explains direction and period adjustment
      "Population-composition-adjusted models also include four area covariates. Age-specific prolonged-referral rows use\n",  # Explains adjustment and the first age-specific source
      "complete-case ratios from rounded ASD16 counts; age-specific appointment rows use published ASD19e–h percentages.\n",  # Defines the remaining age-specific sources
      "All-age late-appointment and no-contact rows use the central suppressed-numerator value of 2. Age-stratified analyses\n",  # States the all-age disclosure scenario and hierarchy
      "are secondary; disclosure and alternative-weighting sensitivities are not shown."  # States omitted sensitivity results
    )  # Finishes the Figure 5 caption
  ) +  # Passes labels to legend and theme layers
  guides(  # Keeps the four combined colour-and-shape legend entries legible
    colour = guide_legend(  # Uses one legend for age grouping and adjustment
      ncol = 2, byrow = TRUE,  # Arranges four entries in two rows
      override.aes = list(linewidth = 0.8, size = 2.7, shape = rep(c(16, 17), 2))  # Displays circles and triangles in the legend
    )  # Finishes the combined legend
  ) +  # Finishes legend guidance
  publication_figure_theme(base_size = 8.8) +  # Applies final-size typography
  theme(  # Applies open-referral-forest refinements
    panel.grid.major.y = element_blank(),  # Removes horizontal grid lines behind outcome labels
    axis.text.y = element_text(colour = "#202020", lineheight = 1.02),  # Keeps multiline row labels dark and readable
    legend.key.width = grid::unit(6, "mm"),  # Gives legend symbols enough horizontal space
    legend.text = element_text(size = 7.8)  # Keeps the four-entry legend compact
  )  # Finishes Figure 5 styling

# Save Figure 5 as a vector PDF at two-column width.
ggsave(  # Exports the open-referral forest without changing plot data
  file.path(figure_dir, "figure5_open_referral_forest.pdf"), figure5,  # Supplies output path and plot object
  width = 180, height = 240, units = "mm", device = grDevices::cairo_pdf, bg = "white"  # Uses final dimensions and vector output
)  # Finishes saving the vector open-referral forest

# Save Figure 5 as a 600-dpi Cairo PNG at the same final size.
ggsave(  # Exports the high-resolution raster copy
  file.path(figure_dir, "figure5_open_referral_forest.png"), figure5,  # Supplies output path and plot object
  width = 180, height = 240, units = "mm", dpi = 600, type = "cairo", bg = "white"  # Meets print-resolution requirements
)  # Finishes saving the raster open-referral forest

# Set the reporting order for the four formal age-slope comparisons.
age_slope_figure_order <- c(  # Lists the outcomes from top to bottom
  "Recorded referral-to-first-contact time",  # Places the waiting-time comparison first
  "Open referrals lasting at least 13 weeks",  # Places the prolonged-referral comparison second
  "Late first appointment",  # Places the late-first-appointment comparison third
  "No recorded qualifying care-contact appointment"  # Places the no-contact comparison fourth
)  # Finishes setting the formal-comparison order

# Prepare one plotted row per indicator and adjustment specification.
age_slope_figure_source <- age_slope_comparisons %>%  # Starts with the eight verified joint-model results
  mutate(  # Adds fixed display order and plot factors
    display_order = match(outcome, age_slope_figure_order),  # Records the intended outcome position
    outcome = factor(outcome, levels = rev(age_slope_figure_order)),  # Orders outcomes from top to bottom
    specification = factor(specification, levels = names(comparison_colours))  # Uses the shared blue-orange legend order
  ) %>%  # Passes factorised rows to stable sorting
  arrange(display_order, specification) %>%  # Stores each outcome's period-only row before its adjusted row
  select(  # Retains every field needed to recreate and audit the figure
    comparison_id, outcome, display_order, specification,  # Retains identifiers and display fields
    child_to_adult_effect_ratio, effect_ratio_conf_low, effect_ratio_conf_high,  # Retains plotted estimates and intervals
    interaction_p_value, interaction_p_holm, formal_test_scale,  # Retains formal-test details
    child_records, adult_records, child_areas, adult_areas, joint_areas  # Retains fitted sample sizes
  )  # Finishes preparing Figure S8 source data

# List the exact eight formal comparisons permitted in Supplementary Figure S8.
expected_age_slope_figure_ids <- c(  # Protects against an omitted or unintended result
  "waiting_time_period_adjusted", "waiting_time_population_adjusted",  # Lists the two waiting-time comparisons
  "prolonged_referrals_period_adjusted", "prolonged_referrals_population_adjusted",  # Lists the two prolonged-referral comparisons
  "late_first_appointment_period_adjusted", "late_first_appointment_population_adjusted",  # Lists the two late-appointment comparisons
  "no_qualifying_contact_period_adjusted", "no_qualifying_contact_population_adjusted"  # Lists the two no-contact comparisons
)  # Finishes listing the planned Figure S8 rows

# Require all plotted interaction ratios and intervals to be finite and ordered.
assert_true(  # Checks the exact data underlying Supplementary Figure S8
  nrow(age_slope_figure_source) == 8L &&  # Requires four outcomes under two adjustment levels
    identical(  # Requires exactly the planned comparison identifiers
      sort(as.character(age_slope_figure_source$comparison_id)),  # Sorts the plotted stable identifiers
      sort(expected_age_slope_figure_ids)  # Sorts the prespecified stable identifiers
    ) &&  # Finishes checking Figure S8 model identity
    n_distinct(age_slope_figure_source$comparison_id) == 8L &&  # Rejects duplicated comparisons
    setequal(age_slope_figure_source$display_order, seq_len(4L)) &&  # Requires all four outcome positions
    all(is.finite(age_slope_figure_source$child_to_adult_effect_ratio)) &&  # Requires finite plotted ratios
    all(age_slope_figure_source$effect_ratio_conf_low <= age_slope_figure_source$child_to_adult_effect_ratio) &&  # Requires lower limits below estimates
    all(age_slope_figure_source$child_to_adult_effect_ratio <= age_slope_figure_source$effect_ratio_conf_high) &&  # Requires estimates below upper limits
    all(age_slope_figure_source$child_to_adult_effect_ratio > 0),  # Requires positive values for the logarithmic axis
  "Age-slope comparison figure source is invalid or incomplete."  # Explains an invalid Figure S8 source
)  # Finishes checking Figure S8 source data

# Save the exact estimates, intervals, P values, and samples plotted in Figure S8.
write_csv(  # Writes all eight plotted interaction rows
  age_slope_figure_source %>% mutate(across(where(is.factor), as.character)),  # Stores display fields as plain text
  file.path(figure_dir, "figure_s8_age_slope_comparisons_source.csv"),  # Uses the figure source-data directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving Figure S8 source data

# Set a common dodge width for the two interaction specifications.
age_slope_dodge <- position_dodge(width = 0.55)  # Separates period-only and adjusted estimates within each outcome

# Build a focused forest plot of the formal age-group-by-IMD interactions.
figure_s8 <- ggplot(  # Starts Supplementary Figure S8
  age_slope_figure_source,  # Supplies eight formal interaction estimates and confidence intervals
  aes(  # Maps ratio effects, outcome rows, and adjustment specifications
    x = child_to_adult_effect_ratio,  # Places the exponentiated interaction on the horizontal axis
    y = outcome,  # Places one indicator on each outcome row
    colour = specification,  # Uses blue and orange for the two adjustment levels
    shape = specification,  # Preserves adjustment distinction without colour
    group = specification  # Dodges the two estimates within each outcome row
  )  # Finishes mapping Figure S8 fields
) +  # Passes the base plot to reference-line, interval, point, scale, and theme layers
  geom_vline(  # Marks equality of child and adult deprivation slopes
    xintercept = 1, colour = "#686868", linewidth = 0.55, linetype = "dashed"  # Uses the ratio-scale null value
  ) +  # Finishes the null reference line
  geom_errorbar(  # Draws horizontal 95% confidence intervals
    aes(xmin = effect_ratio_conf_low, xmax = effect_ratio_conf_high),  # Supplies the lower and upper ratio limits
    orientation = "y", width = 0.12, linewidth = 0.62, position = age_slope_dodge  # Uses visible caps and dodging
  ) +  # Finishes drawing confidence intervals
  geom_point(size = 2.5, stroke = 0.85, position = age_slope_dodge) +  # Draws colour- and shape-coded ratio estimates
  scale_colour_manual(  # Applies the established blue-orange model colours
    values = comparison_colours,  # Uses the shared accessible colour map
    breaks = c("Period-adjusted only", "Population-composition adjusted"),  # Shows only the two fitted comparison labels
    drop = FALSE  # Preserves the declared legend order
  ) +  # Finishes the colour scale
  scale_shape_manual(  # Uses a redundant shape encoding for greyscale interpretation
    values = c("Period-adjusted only" = 16, "Population-composition adjusted" = 17),  # Uses circles and triangles
    breaks = c("Period-adjusted only", "Population-composition adjusted")  # Matches the colour legend order
  ) +  # Finishes the shape scale
  scale_x_log10(  # Uses an appropriate logarithmic ratio axis
    breaks = c(0.5, 0.75, 1, 1.5, 2),  # Uses symmetric, readable ratio reference values
    labels = label_number(accuracy = 0.01),  # Prints ratios consistently to two decimal places
    limits = c(0.5, 2),  # Includes every plotted confidence interval without excessive whitespace
    expand = expansion(mult = c(0.03, 0.03))  # Adds a small margin around the outer intervals
  ) +  # Finishes the logarithmic ratio scale
  labs(  # Labels the comparison and explains its formal scale
    title = "Child-to-adult comparison of deprivation slopes",  # States the scientific question
    subtitle = "Formal age-group-by-IMD interactions, calendar 2025",  # States the method and study period
    x = paste0(  # Builds the full ratio-scale axis title
      "Child-to-adult ratio of model-scale IMD effects",  # Names the exponentiated interaction
      " per 1-SD higher IMD (95% CI)"  # States the deprivation unit and interval type
    ),  # Finishes the horizontal-axis title
    y = NULL,  # Uses full outcome labels instead of a redundant axis title
    caption = paste0(  # Documents the null, model scales, uncertainty, and multiplicity reporting
      "A ratio of 1 indicates equal child and adult deprivation slopes. For waiting time, ratios compare exponentiated\n",  # Explains the null and waiting-time scale
      "log(days + 1) slopes; for open-referral proportions, ratios compare odds ratios. Confidence intervals and nominal\n",  # Explains the open-referral scale and nominal intervals
      "two-sided interaction P values use sub-ICB-clustered HC1 inference; Holm-adjusted P values are reported in Table S5."  # Explains inference and multiplicity adjustment
    )  # Finishes the Figure S8 caption
  ) +  # Passes labels to theme layers
  publication_figure_theme(base_size = 9) +  # Applies final-size publication styling
  theme(  # Applies interaction-forest refinements
    panel.grid.major.y = element_blank(),  # Removes horizontal lines behind outcome labels
    axis.text.y = element_text(colour = "#202020"),  # Keeps outcome labels dark and readable
    legend.key.width = grid::unit(6, "mm"),  # Gives legend symbols enough horizontal space
    legend.text = element_text(size = 7.8)  # Keeps the two-entry legend compact
  )  # Finishes Figure S8 styling

# Save Supplementary Figure S8 as a vector PDF at two-column width.
ggsave(  # Exports the interaction forest without changing plot data
  file.path(figure_dir, "figure_s8_age_slope_comparisons.pdf"), figure_s8,  # Supplies output path and plot object
  width = 180, height = 145, units = "mm", device = grDevices::cairo_pdf, bg = "white"  # Uses final dimensions and vector output
)  # Finishes saving the vector Figure S8

# Save Supplementary Figure S8 as a 600-dpi Cairo PNG at the same final size.
ggsave(  # Exports the high-resolution raster copy
  file.path(figure_dir, "figure_s8_age_slope_comparisons.png"), figure_s8,  # Supplies output path and plot object
  width = 180, height = 145, units = "mm", dpi = 600, type = "cairo", bg = "white"  # Meets print-resolution requirements
)  # Finishes saving the raster Figure S8

# List every expected manuscript table, figure, and plotted source-data file.
manuscript_files <- c(  # Combines eight tables with 18 figure or source-data files
  file.path(  # Builds paths for manuscript tables
    config$output_dir,  # Supplies the common output directory
    c(  # Lists the eight expected CSV filenames
      "table1_manuscript.csv", "table2_waiting_time_models.csv",  # Lists the first two main tables
      "table3_backlog_models.csv", "table4_sensitivity_analyses.csv",  # Lists backlog and sensitivity tables
      "table_s1_missingness_comparison.csv", "table_s2_contact_count_summary.csv",  # Lists missingness and information-volume supplements
      "table_s3_national_context.csv", "table_s5_age_slope_comparisons.csv"  # Lists national-context and formal age-comparison supplements
    )  # Finishes listing manuscript tables
  ),  # Finishes building table paths
  file.path(  # Builds paths for raster, vector, and plotted source-data files
    figure_dir,  # Supplies the main figure directory
    c(  # Lists the 18 expected figure and source-data filenames
      "figure1_outcome_availability.png", "figure1_outcome_availability.pdf",  # Lists Figure 1 formats
      "figure1_outcome_availability_source.csv",  # Lists the Figure 1 source data
      "figure2_raw_waiting_time.png", "figure2_raw_waiting_time.pdf",  # Lists Figure 2 formats
      "figure3_predicted_waiting_time.png", "figure3_predicted_waiting_time.pdf",  # Lists Figure 3 formats
      "figure3_predicted_waiting_time_source.csv", "figure3_predicted_waiting_time_imd_rug.csv",  # Lists Figure 3 source data
      "figure4_waiting_time_forest.png", "figure4_waiting_time_forest.pdf",  # Lists Figure 4 formats
      "figure4_waiting_time_forest_source.csv",  # Lists Figure 4 source data
      "figure5_open_referral_forest.png", "figure5_open_referral_forest.pdf",  # Lists Figure 5 formats
      "figure5_open_referral_forest_source.csv",  # Lists Figure 5 source data
      "figure_s8_age_slope_comparisons.png", "figure_s8_age_slope_comparisons.pdf",  # Lists Figure S8 formats
      "figure_s8_age_slope_comparisons_source.csv"  # Lists Figure S8 source data
    )  # Finishes listing manuscript figures and sources
  )  # Finishes building figure paths
)  # Finishes listing manuscript files

# Require every manuscript table, figure, and source-data file to exist and contain data.
assert_true(  # Checks all 26 expected output files
  all(file.exists(manuscript_files)) && all(file.size(manuscript_files) > 0),  # Requires each file to exist and contain bytes
  "One or more manuscript tables or figures were not created."  # Explains a missing or empty manuscript output
)  # Finishes checking manuscript files

# Confirm that manuscript tables and figures completed.
message("Manuscript tables and figures complete")  # Reports successful completion in the run log
