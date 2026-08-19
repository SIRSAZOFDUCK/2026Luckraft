# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths and checks available

# Load the common model-fitting and marginal-effect functions.
source("R/waiting_time_model_functions.R")  # Provides warning capture, clustered inference, and logit marginal differences

# Load the fixed backlog specifications and shared fitting procedure.
source("R/backlog_model_functions.R")  # Provides central and sensitivity outcome definitions plus the backlog model function

# Read the verified monthly backlog dataset.
analysis_data <- read_csv(  # Imports one row per sub-ICB and month
  file.path(config$derived_dir, "analysis_area_month.csv"),  # Uses the verified monthly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers analytical fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes monthly records to factor restoration
  mutate(month = factor(month, levels = month.name))  # Orders month contrasts from January to December

# Identify the six age-stratified outcomes that support equal-area models only.
equal_area_age_ids <- c(  # Lists secondary age outcomes retained on the equal-area estimand
  "child_prolonged", "child_late_published", "child_no_contact_published",  # Includes all three child secondary outcomes
  "adult_prolonged", "adult_late_published", "adult_no_contact_published"  # Includes all three adult secondary outcomes
)  # Finishes listing age-stratified outcomes

# Cross all-age variants with both estimands and age outcomes with equal-area fitting only.
backlog_model_grid <- bind_rows(  # Combines the two valid prespecified model grids
  tidyr::crossing(  # Creates 36 all-age models
    specification_id = setdiff(backlog_specifications$specification_id, equal_area_age_ids),  # Supplies the nine all-age specifications
    adjusted = c(FALSE, TRUE),  # Includes unadjusted and composition-adjusted models
    weighting = c("equal_area", "person_count")  # Includes equal-area and denominator-weighted estimands
  ),  # Finishes creating all-age model choices
  tidyr::crossing(  # Creates 12 age-stratified models
    specification_id = equal_area_age_ids,  # Supplies the six age-stratified outcomes
    adjusted = c(FALSE, TRUE),  # Includes unadjusted and composition-adjusted models
    weighting = "equal_area"  # Avoids treating rounded component counts as exact weights
  )  # Finishes creating age-stratified model choices
) %>%  # Passes all 48 model choices to their outcome definitions
  left_join(  # Adds outcome fields and suppression handling
    backlog_specifications,  # Supplies one definition per central specification identifier
    by = "specification_id",  # Joins on the fixed model identifier
    relationship = "many-to-one"  # Requires exactly one definition for each grid row
  )  # Finishes constructing the model grid

# Fit every prespecified open-referral model.
backlog_fits <- pmap(  # Applies the shared fitting procedure to all 48 grid rows
  backlog_model_grid,  # Supplies outcome, adjustment, and weighting choices
  function(specification_id, adjusted, weighting, outcome, proportion_variable, numerator_variable, denominator_variable, suppression_handling) {  # Fits one planned model
    fit_backlog_model(  # Fits the selected quasibinomial logit model
      analysis_data,  # Supplies all verified monthly analytical records
      specification_id = specification_id,  # Selects the fixed outcome specification
      outcome = outcome,  # Supplies the public-health outcome label
      proportion_variable = proportion_variable,  # Selects the fractional outcome
      numerator_variable = numerator_variable,  # Selects the corresponding numerator count
      denominator_variable = denominator_variable,  # Selects the corresponding denominator count
      suppression_handling = suppression_handling,  # Records observed or assigned numerator handling
      adjusted = adjusted,  # Selects the adjustment set
      weighting = weighting  # Selects equal-area or person-count weighting
    )  # Finishes fitting one backlog model
  }  # Finishes processing one model-grid row
)  # Finishes fitting all 48 open-referral models

# Combine the 48 interpretable marginal-effect rows.
backlog_results <- map_dfr(backlog_fits, "result")  # Extracts and stacks one result row from each fitted record

# Require the complete model grid exactly once.
assert_true(  # Checks model count, identifiers, and finite effects
  nrow(backlog_results) == 48L &&  # Requires 36 all-age and 12 age-stratified models
    n_distinct(backlog_results$model_id) == 48L &&  # Requires each planned model identifier once
    all(is.finite(backlog_results$average_difference_pp)) &&  # Requires finite average marginal differences
    all(is.finite(backlog_results$conf_low_pp)) &&  # Requires finite lower confidence limits
    all(is.finite(backlog_results$conf_high_pp)),  # Requires finite upper confidence limits
  "The backlog model grid is incomplete, duplicated, or nonfinite."  # Explains invalid backlog results
)  # Finishes checking backlog model results

# Reconstruct the complete intended identifier set independently from fitted output.
expected_backlog_ids <- backlog_model_grid %>%  # Starts with the prespecified 48-row grid
  transmute(  # Converts each planned choice to its stable model identifier
    model_id = paste(  # Joins the outcome, adjustment, and weighting choices
      specification_id, if_else(adjusted, "adjusted", "unadjusted"), weighting,  # Supplies the three identifier components
      sep = "_"  # Separates components consistently with the fitting helper
    )  # Finishes constructing each planned identifier
  ) %>%  # Passes identifiers to vector extraction
  pull(model_id)  # Returns the planned model identifiers

# Prohibit count-weighted fits for published percentages and require the exact model set.
assert_true(  # Checks central estimand integrity after fitting
  setequal(backlog_results$model_id, expected_backlog_ids) &&  # Requires exactly the prespecified identifiers
    !any(  # Rejects any age-stratified outcome fitted as a grouped-count response
      backlog_results$specification_id %in% equal_area_age_ids &  # Identifies age-stratified secondary outcomes
        backlog_results$model_weighting == "Person-count-weighted quasibinomial"  # Identifies the prohibited estimator
    ),  # Finishes checking prohibited age-specific weighting
  "The backlog model identifiers or age-stratified estimands changed."  # Explains an unintended grid or estimator
)  # Finishes checking backlog model estimands

# Reconcile central age-stratified models to their fixed-input samples.
age_sample_expected <- tribble(  # Records the authoritative available-record sample for each secondary outcome
  ~specification_id, ~expected_observations, ~expected_areas,  # Names outcome and sample fields
  "child_prolonged", 1261L, 106L,  # Records the complete-case child prolonged-referral sample
  "child_late_published", 1040L, 97L,  # Records the published child late-contact sample
  "child_no_contact_published", 1195L, 106L,  # Records the published child no-contact sample
  "adult_prolonged", 1268L, 106L,  # Records the complete-case adult prolonged-referral sample
  "adult_late_published", 1151L, 105L,  # Records the published adult late-contact sample
  "adult_no_contact_published", 1254L, 105L  # Records the published adult no-contact sample
)  # Finishes recording central age-specific samples

# Attach expected sample sizes to both adjustment levels.
age_sample_check <- backlog_results %>%  # Starts with all fitted central models
  filter(specification_id %in% equal_area_age_ids) %>%  # Retains 12 age-stratified rows
  left_join(age_sample_expected, by = "specification_id", relationship = "many-to-one")  # Adds the fixed outcome-specific expectations

# Require adequate clusters and exact samples for both unadjusted and adjusted age models.
assert_true(  # Checks sample stability and minimum independent clusters
  nrow(age_sample_check) == 12L &&  # Requires six outcomes under two adjustment levels
    all(age_sample_check$observations == age_sample_check$expected_observations) &&  # Requires exact fitted record counts
    all(age_sample_check$areas == age_sample_check$expected_areas) &&  # Requires exact contributing-area counts
    all(age_sample_check$areas >= config$minimum_age_areas),  # Requires at least 70 areas per secondary model
  "An age-stratified backlog model retained an unexpected or inadequate sample."  # Explains an invalid secondary sample
)  # Finishes checking age-stratified central samples

# Save all central equal-area and valid person-count-weighted backlog effects.
write_csv(  # Writes one result row per fitted model
  backlog_results,  # Supplies model definitions, samples, validity checks, effects, and uncertainty
  file.path(config$output_dir, "backlog_model_results.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes absent warning text as an empty field
)  # Finishes saving backlog model results

# Combine complete robust coefficient tables from all models.
backlog_coefficients <- map_dfr(backlog_fits, "coefficients")  # Extracts and stacks every fitted coefficient row

# Save all coefficients for model review and diagnostics.
write_csv(  # Writes estimates and cluster-robust uncertainty for every term
  backlog_coefficients,  # Supplies complete coefficient tables for all 48 models
  file.path(config$log_dir, "backlog_model_coefficients.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving backlog coefficients

# Confirm that the backlog model stage completed.
message("Backlog models complete")  # Reports successful completion in the run log
