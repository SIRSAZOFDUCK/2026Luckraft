# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths, model gates, and checks available

# Load the shared robust-inference and prediction functions.
source("R/waiting_time_model_functions.R")  # Provides warning-aware fitting, clustered inference, and waiting-day predictions

# Read the verified quarterly waiting-time dataset.
analysis_data <- read_csv(  # Imports one row per sub-ICB and quarter
  file.path(config$derived_dir, "analysis_area_quarter.csv"),  # Uses the verified quarterly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers analytical fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes quarterly records to factor restoration
  mutate(  # Restores the intended regression reference and contrast order
    quarter = factor(quarter, levels = c("March", "June", "September", "December"))  # Orders quarter levels chronologically with March as reference
  )  # Finishes restoring the quarter factor

# Fit one prespecified waiting-time model and return its analytical evidence.
fit_waiting_model <- function(data, outcome, model_id, adjusted = FALSE) {  # Defines the primary and age-specific model procedure
  predictors <- c(  # Lists fields required by the selected specification
    "imd_sd", "quarter",  # Requires standardised deprivation and categorical quarter
    if (adjusted) c("pct_under18", "pct_female", "pct_nonwhite", "pct_urban")  # Adds four composition covariates only when requested
  )  # Finishes listing required predictors
  model_data <- data %>%  # Starts with all quarterly analytical records
    filter(!is.na(.data[[outcome]])) %>%  # Retains records with an observed selected outcome
    filter(if_all(all_of(predictors), ~ !is.na(.x))) %>%  # Retains records complete for the selected predictors
    mutate(log_waiting_days = log(.data[[outcome]] + 1))  # Applies the prespecified log-plus-one transformation
  assert_true(  # Checks the transformed outcome before fitting
    all(is.finite(model_data$log_waiting_days)),  # Rejects missing or infinite transformed values
    paste("Nonfinite log outcome in", model_id)  # Identifies the affected model
  )  # Finishes checking the transformed outcome
  model_formula <- if (adjusted) {  # Selects the population-composition-adjusted formula
    log_waiting_days ~ imd_sd + quarter + pct_under18 + pct_female + pct_nonwhite + pct_urban  # Adds all four prespecified composition covariates
  } else {  # Selects the unadjusted formula
    log_waiting_days ~ imd_sd + quarter  # Includes deprivation and categorical quarter only
  }  # Finishes selecting the model formula
  fit_record <- fit_lm_with_warnings(model_formula, model_data)  # Fits ordinary least squares while retaining warning text
  assert_true(  # Checks that the fitted coefficients are identifiable
    fit_record$model$rank == length(coef(fit_record$model)) && !anyNA(coef(fit_record$model)),  # Rejects rank deficiency or missing coefficients
    paste("Rank-deficient waiting-time model:", model_id)  # Identifies the affected model
  )  # Finishes checking fitted-model rank
  robust_record <- clustered_model_coefficients(  # Calculates sub-ICB-clustered coefficient inference
    fit_record$model,  # Supplies the fitted linear model
    model_data,  # Supplies the exact fitted rows and cluster identifiers
    "sicbl_code_hcode",  # Clusters repeated quarters within sub-ICBs
    model_id  # Labels every coefficient row
  )  # Finishes calculating robust inference
  deprivation_result <- robust_record$coefficients %>%  # Starts with all fitted robust coefficient rows
    filter(term == "imd_sd")  # Retains the standardised IMD coefficient
  assert_true(  # Checks extraction of the deprivation coefficient
    nrow(deprivation_result) == 1L,  # Requires exactly one IMD coefficient
    paste("Missing deprivation coefficient in", model_id)  # Identifies the affected model
  )  # Finishes checking the deprivation result
  model_summary <- summary(fit_record$model)  # Calculates fitted-model summaries once
  model_result <- deprivation_result %>%  # Starts with robust log-scale IMD inference
    transmute(  # Creates one interpretable result row for the model
      model_id = model_id,  # Records the model identifier
      outcome = outcome,  # Records the fitted outcome variable
      specification = if_else(adjusted, "Adjusted", "Unadjusted"),  # Records the adjustment set
      exposure = "Overall IMD per 1 SD",  # Describes the exposure contrast
      beta = estimate,  # Records the log-scale coefficient
      standard_error = standard_error,  # Records its cluster-robust standard error
      beta_conf_low = conf_low,  # Records the lower log-scale confidence limit
      beta_conf_high = conf_high,  # Records the upper log-scale confidence limit
      percent_difference = 100 * (exp(beta) - 1),  # Converts the coefficient to a percentage difference
      percent_conf_low = 100 * (exp(beta_conf_low) - 1),  # Converts the lower limit to a percentage difference
      percent_conf_high = 100 * (exp(beta_conf_high) - 1),  # Converts the upper limit to a percentage difference
      p_value = p_value,  # Records the cluster-based two-sided p value
      inference_df = inference_df,  # Records cluster-based degrees of freedom
      observations = nrow(model_data),  # Counts fitted area-quarter observations
      areas = n_distinct(model_data$sicbl_code_hcode),  # Counts contributing sub-ICBs
      parent_icbs = n_distinct(model_data$icb_code),  # Counts contributing parent ICBs
      r_squared = model_summary$r.squared,  # Records the ordinary fitted R-squared
      adjusted_r_squared = model_summary$adj.r.squared,  # Records adjusted R-squared
      warnings = paste(fit_record$warnings, collapse = " | ")  # Records any nonfatal fitting warnings
    )  # Finishes the model result row
  list(  # Returns only components used by model outputs and predictions
    model = fit_record$model,  # Supplies the fitted linear model
    model_data = model_data,  # Supplies the exact fitted sample
    vcov = robust_record$vcov,  # Supplies the cluster-robust covariance matrix
    coefficients = robust_record$coefficients,  # Supplies all robust coefficient rows
    result = model_result  # Supplies the interpretable IMD result row
  )  # Finishes the waiting-time model record
}  # Finishes defining the waiting-time model procedure

# Fit the prespecified unadjusted primary all-age model.
primary_unadjusted <- fit_waiting_model(  # Fits equal-area ordinary least squares
  analysis_data, "asd25", "asd25_unadjusted", adjusted = FALSE  # Uses all-age median waiting time with no composition covariates
)  # Finishes the unadjusted primary model

# Fit the prespecified population-composition-adjusted all-age model.
primary_adjusted <- fit_waiting_model(  # Fits the adjusted ordinary least-squares model
  analysis_data, "asd25", "asd25_adjusted", adjusted = TRUE  # Uses all-age median waiting time with four composition covariates
)  # Finishes the adjusted primary model

# Count sub-ICBs contributing at least one child waiting-time median.
child_area_count <- n_distinct(  # Counts unique areas with an observed child outcome
  analysis_data$sicbl_code_hcode[!is.na(analysis_data$asd25_child)]  # Selects areas contributing child medians
)  # Finishes counting child-outcome areas

# Enforce the prespecified minimum-area gate for the child model.
assert_true(  # Checks whether child coverage is sufficient for modelling
  child_area_count >= config$minimum_age_areas,  # Requires at least the configured 70 areas
  "The child waiting-time model failed the 70-area gate."  # Explains insufficient child-outcome coverage
)  # Finishes checking the child-model gate

# Fit the unadjusted child waiting-time model after passing its gate.
child_unadjusted <- fit_waiting_model(  # Fits the child outcome with the prespecified unadjusted formula
  analysis_data, "asd25_child", "asd25_child_unadjusted", adjusted = FALSE  # Uses child median waiting time
)  # Finishes the child waiting-time model

# Fit the population-composition-adjusted child waiting-time model as a secondary analysis.
child_adjusted <- fit_waiting_model(  # Fits the child outcome with the four prespecified composition covariates
  analysis_data, "asd25_child", "asd25_child_adjusted", adjusted = TRUE  # Uses the same child outcome and adjusted formula as the primary analysis
)  # Finishes the adjusted child waiting-time model

# Count sub-ICBs contributing at least one adult waiting-time median.
adult_area_count <- n_distinct(  # Counts unique areas with an observed adult outcome
  analysis_data$sicbl_code_hcode[!is.na(analysis_data$asd25_adult)]  # Selects areas contributing adult medians
)  # Finishes counting adult-outcome areas

# Enforce the prespecified minimum-area gate for the adult model.
assert_true(  # Checks whether adult coverage is sufficient for modelling
  adult_area_count >= config$minimum_age_areas,  # Requires at least the configured 70 areas
  "The adult waiting-time model failed the 70-area gate."  # Explains insufficient adult-outcome coverage
)  # Finishes checking the adult-model gate

# Fit the unadjusted adult waiting-time model after passing its gate.
adult_unadjusted <- fit_waiting_model(  # Fits the adult outcome with the prespecified unadjusted formula
  analysis_data, "asd25_adult", "asd25_adult_unadjusted", adjusted = FALSE  # Uses adult median waiting time
)  # Finishes the adult waiting-time model

# Fit the population-composition-adjusted adult waiting-time model as a secondary analysis.
adult_adjusted <- fit_waiting_model(  # Fits the adult outcome with the four prespecified composition covariates
  analysis_data, "asd25_adult", "asd25_adult_adjusted", adjusted = TRUE  # Uses the same adult outcome and adjusted formula as the primary analysis
)  # Finishes the adjusted adult waiting-time model

# Prepare fitted-row keys for checking that adjustment does not change subgroup samples.
child_unadjusted_keys <- child_unadjusted$model_data %>%  # Starts with the quarter-adjusted child model sample
  select(reporting_period_end, sicbl_code_hcode) %>%  # Retains the reporting-period and area identifiers
  arrange(reporting_period_end, sicbl_code_hcode)  # Places fitted rows in a stable comparison order
child_adjusted_keys <- child_adjusted$model_data %>%  # Starts with the composition-adjusted child model sample
  select(reporting_period_end, sicbl_code_hcode) %>%  # Retains the same fitted-row identifiers
  arrange(reporting_period_end, sicbl_code_hcode)  # Places fitted rows in the same comparison order
adult_unadjusted_keys <- adult_unadjusted$model_data %>%  # Starts with the quarter-adjusted adult model sample
  select(reporting_period_end, sicbl_code_hcode) %>%  # Retains the reporting-period and area identifiers
  arrange(reporting_period_end, sicbl_code_hcode)  # Places fitted rows in a stable comparison order
adult_adjusted_keys <- adult_adjusted$model_data %>%  # Starts with the composition-adjusted adult model sample
  select(reporting_period_end, sicbl_code_hcode) %>%  # Retains the same fitted-row identifiers
  arrange(reporting_period_end, sicbl_code_hcode)  # Places fitted rows in the same comparison order

# Require adjusted and quarter-adjusted specifications to use identical subgroup records.
assert_true(  # Prevents adjustment effects from being mixed with a changed fitted population
  identical(child_unadjusted_keys, child_adjusted_keys) &&  # Requires the two child models to use the same area-quarters
    identical(adult_unadjusted_keys, adult_adjusted_keys),  # Requires the two adult models to use the same area-quarters
  "Age-specific adjusted models did not retain the corresponding quarter-adjusted samples."  # Explains a subgroup sample mismatch
)  # Finishes checking subgroup fitted samples

# Set the exact reporting order for the six waiting-time models.
expected_primary_model_ids <- c(  # Lists every planned primary or secondary waiting-time specification
  "asd25_unadjusted", "asd25_adjusted",  # Lists the two all-age primary specifications
  "asd25_child_unadjusted", "asd25_child_adjusted",  # Lists the two child secondary specifications
  "asd25_adult_unadjusted", "asd25_adult_adjusted"  # Lists the two adult secondary specifications
)  # Finishes defining the waiting-time model order

# Combine the six prespecified deprivation-effect summaries.
primary_results <- bind_rows(  # Stacks results in the planned reporting order
  primary_unadjusted$result, primary_adjusted$result,  # Supplies the two all-age specifications
  child_unadjusted$result, child_adjusted$result,  # Supplies the two child secondary specifications
  adult_unadjusted$result, adult_adjusted$result  # Supplies the two adult secondary specifications
)  # Finishes combining primary waiting-time results

# Require all six planned models with finite effect estimates and confidence intervals.
assert_true(  # Checks completeness and numerical validity of model results
  nrow(primary_results) == length(expected_primary_model_ids) &&  # Requires all six prespecified models
    identical(primary_results$model_id, expected_primary_model_ids) &&  # Requires the exact planned reporting order
    n_distinct(primary_results$model_id) == length(expected_primary_model_ids) &&  # Requires each model identifier once
    all(is.finite(primary_results$percent_difference)) &&  # Requires finite percentage differences
    all(is.finite(primary_results$percent_conf_low)) &&  # Requires finite lower confidence limits
    all(is.finite(primary_results$percent_conf_high)),  # Requires finite upper confidence limits
  "A waiting-time effect estimate is missing, duplicated, or nonfinite."  # Explains invalid primary results
)  # Finishes checking waiting-time results

# Save the primary waiting-time model results.
write_csv(  # Writes one interpretable row per fitted model
  primary_results,  # Supplies deprivation effects, uncertainty, samples, and fit summaries
  file.path(config$output_dir, "primary_waiting_time_results.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes absent warning text as an empty field
)  # Finishes saving primary waiting-time results

# Combine all robust coefficient rows from the six models.
primary_coefficients <- bind_rows(  # Stacks complete fitted coefficient tables
  primary_unadjusted$coefficients, primary_adjusted$coefficients,  # Supplies all-age model coefficients
  child_unadjusted$coefficients, child_adjusted$coefficients,  # Supplies child secondary-model coefficients
  adult_unadjusted$coefficients, adult_adjusted$coefficients  # Supplies adult secondary-model coefficients
)  # Finishes combining robust coefficient tables

# Save complete fitted coefficients for model review.
write_csv(  # Writes every term rather than the exposure term alone
  primary_coefficients,  # Supplies estimates, robust uncertainty, and cluster counts
  file.path(config$log_dir, "primary_model_coefficients.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving primary coefficients

# Generate equal-quarter predictions from the unadjusted primary model.
primary_unadjusted_predictions <- predict_waiting_days(  # Predicts at minus one, zero, and plus one IMD SD
  primary_unadjusted$model, primary_unadjusted$vcov,  # Supplies the fitted model and robust covariance
  primary_unadjusted$model_data, "asd25_unadjusted"  # Supplies the fitted sample and model label
)  # Finishes unadjusted waiting-day predictions

# Generate adjusted predictions at mean population composition.
primary_adjusted_predictions <- predict_waiting_days(  # Predicts at the same three IMD values
  primary_adjusted$model, primary_adjusted$vcov,  # Supplies the adjusted model and robust covariance
  primary_adjusted$model_data, "asd25_adjusted"  # Supplies the adjusted sample and model label
)  # Finishes adjusted waiting-day predictions

# Combine unadjusted and adjusted prediction series.
primary_predictions <- bind_rows(  # Stacks both model series for direct presentation
  primary_unadjusted_predictions, primary_adjusted_predictions  # Supplies three predictions from each model
)  # Finishes combining primary predictions

# Summarise the number and deprivation values of predictions within each model.
prediction_structure <- primary_predictions %>%  # Starts with the six prediction rows
  group_by(model_id) %>%  # Forms one group per primary specification
  summarise(  # Records the required prediction structure
    rows = n(),  # Counts predictions within the model
    values = paste(imd_sd, collapse = ","),  # Records their ordered deprivation values
    .groups = "drop"  # Returns an ungrouped two-row check table
  )  # Finishes summarising prediction structure

# Require three nonnegative finite predictions from each primary model.
assert_true(  # Checks values and the planned minus-one, zero, plus-one structure
  all(is.finite(primary_predictions$predicted_days)) &&  # Rejects missing or infinite predictions
    all(primary_predictions$predicted_days >= 0) &&  # Rejects negative predicted waiting days
    nrow(prediction_structure) == 2L &&  # Requires both primary specifications
    all(prediction_structure$rows == 3L) &&  # Requires three deprivation values per model
    all(prediction_structure$values == "-1,0,1"),  # Requires the prespecified ordered values
  "Primary waiting-day predictions are invalid or incomplete."  # Explains invalid prediction output
)  # Finishes checking primary predictions

# Save public-health-interpretable waiting-day predictions.
write_csv(  # Writes three rows per primary specification
  primary_predictions,  # Supplies predicted days, robust uncertainty, and prediction settings
  file.path(config$output_dir, "primary_waiting_time_predictions.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving waiting-day predictions

# Keep one raw and standardised deprivation record per sub-ICB for the continuous figure.
primary_area_imd <- analysis_data %>%  # Starts with the verified quarterly analytical data
  distinct(sicbl_code_hcode, subicb_name, imd, imd_sd) %>%  # Removes repeated quarterly records
  arrange(imd)  # Orders areas from lower to higher raw IMD

# Recover the fixed centre and scale used to standardise IMD across the 106 areas.
primary_imd_centre <- mean(primary_area_imd$imd)  # Calculates the equal-area raw-score mean
primary_imd_scale <- sd(primary_area_imd$imd)  # Calculates the equal-area raw-score standard deviation

# Confirm that the raw and standardised exposure fields remain aligned.
assert_true(  # Checks area count and the raw-to-standardised score conversion
  nrow(primary_area_imd) == 106L &&  # Requires one record for every retained sub-ICB
    max(abs(primary_area_imd$imd_sd - (primary_area_imd$imd - primary_imd_centre) / primary_imd_scale)) < 1e-12,  # Requires the stored standardisation to reconcile
  "Primary IMD values do not reconcile across raw and standardised units."  # Explains an invalid exposure mapping
)  # Finishes checking the exposure mapping

# Create a dense fixed grid spanning the observed raw IMD range.
primary_curve_grid <- tibble(  # Builds the 241 plotting inputs used by both models
  imd = seq(min(primary_area_imd$imd), max(primary_area_imd$imd), length.out = 241L),  # Spans the complete observed raw-score range
  imd_sd = (imd - primary_imd_centre) / primary_imd_scale  # Expresses each raw score on the fitted model scale
)  # Finishes creating the plotting grid

# Generate one continuous response-scale prediction series from a fitted primary model.
build_primary_prediction_curve <- function(model_record, model_id) {  # Defines the repeated curve calculation
  curve_rows <- predict_waiting_days(  # Uses the same equal-quarter response-scale calculation as the six reported anchors
    model_record$model, model_record$vcov, model_record$model_data, model_id,  # Supplies the fitted model, clustered covariance, sample, and identifier
    deprivation_values = primary_curve_grid$imd_sd  # Requests predictions across the dense observed-range grid
  )  # Finishes calculating the curve on the standardised model scale
  bind_cols(primary_curve_grid %>% select(imd), curve_rows) %>%  # Adds each raw IMD input to its prediction row
    mutate(  # Records the fitted sample represented by the curve
      model_records = nrow(model_record$model_data),  # Counts fitted area-quarter records
      model_areas = n_distinct(model_record$model_data$sicbl_code_hcode)  # Counts fitted sub-ICBs
    )  # Finishes recording the fitted sample
}  # Finishes defining the continuous prediction calculation

# Build the quarter-adjusted and population-composition-adjusted curves.
primary_prediction_curves <- bind_rows(  # Stacks the two primary-model series
  build_primary_prediction_curve(primary_unadjusted, "asd25_unadjusted"),  # Builds the quarter-adjusted-only curve
  build_primary_prediction_curve(primary_adjusted, "asd25_adjusted")  # Builds the population-composition-adjusted curve
)  # Finishes combining the continuous curves

# Summarise the grid used by each continuous curve.
primary_curve_structure <- primary_prediction_curves %>%  # Starts with both curve series
  group_by(model_id) %>%  # Forms one group per primary specification
  summarise(  # Records each model's grid extent and row count
    rows = n(),  # Counts prediction points
    minimum_imd = min(imd),  # Records the lowest raw IMD input
    maximum_imd = max(imd),  # Records the highest raw IMD input
    .groups = "drop"  # Returns an ungrouped two-row check table
  )  # Finishes summarising curve structure

# Require two complete, finite curves over the same observed exposure range.
assert_true(  # Checks structure, samples, values, and confidence-interval ordering
  nrow(primary_prediction_curves) == 482L &&  # Requires 241 grid values from each of two models
    nrow(primary_curve_structure) == 2L &&  # Requires both primary specifications
    all(primary_curve_structure$rows == 241L) &&  # Requires the full fixed grid for each model
    all(abs(primary_curve_structure$minimum_imd - min(primary_area_imd$imd)) < 1e-12) &&  # Requires the observed lower exposure limit
    all(abs(primary_curve_structure$maximum_imd - max(primary_area_imd$imd)) < 1e-12) &&  # Requires the observed upper exposure limit
    all(is.finite(primary_prediction_curves$predicted_days)) &&  # Requires finite predicted waiting days
    all(is.finite(primary_prediction_curves$conf_low)) &&  # Requires finite lower confidence limits
    all(is.finite(primary_prediction_curves$conf_high)) &&  # Requires finite upper confidence limits
    all(primary_prediction_curves$conf_low <= primary_prediction_curves$predicted_days) &&  # Requires every interval to contain its estimate
    all(primary_prediction_curves$predicted_days <= primary_prediction_curves$conf_high) &&  # Requires every estimate below its upper limit
    all(primary_prediction_curves$model_records == 412L) &&  # Requires the complete primary model sample
    all(primary_prediction_curves$model_areas == 106L),  # Requires all retained sub-ICBs
  "Continuous primary prediction curves are invalid or incomplete."  # Explains an invalid curve source
)  # Finishes checking the continuous curves

# Recover the fitted one-SD deprivation effects from the response-scale curves.
curve_implied_effects <- primary_prediction_curves %>%  # Starts with day-scale predictions over the full range
  arrange(model_id, imd_sd) %>%  # Orders each model from lower to higher deprivation
  group_by(model_id) %>%  # Forms one group per primary specification
  summarise(  # Recovers the constant log-scale slope from each response-scale series
    curve_beta = (log(last(predicted_days) + 1) - log(first(predicted_days) + 1)) / (last(imd_sd) - first(imd_sd)),  # Calculates the implied fitted coefficient
    curve_percent_difference = 100 * (exp(curve_beta) - 1),  # Converts the implied coefficient to the reported one-SD effect
    .groups = "drop"  # Returns an ungrouped two-row check table
  ) %>%  # Passes curve-implied effects to the authoritative result comparison
  left_join(  # Adds the saved primary-model percentage differences
    primary_results %>%  # Starts with all six waiting-time result rows
      filter(model_id %in% c("asd25_unadjusted", "asd25_adjusted")) %>%  # Retains the two curves' models
      select(model_id, result_percent_difference = percent_difference),  # Retains the model identifier and authoritative effect
    by = "model_id",  # Joins on the stable model identifier
    relationship = "one-to-one"  # Requires each primary specification once in each source
  )  # Finishes reconciling curve and result effects

# Require the continuous curves to imply the saved primary-model effects.
assert_true(  # Checks both specifications and floating-point agreement
  nrow(curve_implied_effects) == 2L &&  # Requires one reconciliation row per curve
    !anyNA(curve_implied_effects) &&  # Rejects an unmatched or missing effect
    max(abs(curve_implied_effects$curve_percent_difference - curve_implied_effects$result_percent_difference)) < 1e-10,  # Requires numerical equivalence
  "Continuous curves do not reproduce the saved primary-model effects."  # Explains a curve-to-result discrepancy
)  # Finishes checking curve-implied effects

# Recalculate the exact minus-one, mean, and plus-one SD anchor predictions.
primary_curve_anchors <- bind_rows(  # Stacks the three exact inputs from both primary specifications
  predict_waiting_days(  # Recalculates the quarter-adjusted anchors
    primary_unadjusted$model, primary_unadjusted$vcov, primary_unadjusted$model_data, "asd25_unadjusted",  # Supplies the fitted model record
    deprivation_values = c(-1, 0, 1)  # Requests the three published standardised IMD inputs
  ),  # Finishes recalculating the quarter-adjusted anchors
  predict_waiting_days(  # Recalculates the composition-adjusted anchors
    primary_adjusted$model, primary_adjusted$vcov, primary_adjusted$model_data, "asd25_adjusted",  # Supplies the adjusted fitted model record
    deprivation_values = c(-1, 0, 1)  # Requests the same three published inputs
  )  # Finishes recalculating the adjusted anchors
) %>%  # Passes the six recalculated anchors to value comparison
  select(  # Keeps fields required for reconciliation
    model_id, imd_sd, curve_days = predicted_days,  # Retains identifiers and recalculated estimates
    curve_low = conf_low, curve_high = conf_high  # Retains recalculated interval endpoints
  ) %>%  # Passes compact anchor rows to the saved-prediction join
  left_join(primary_predictions, by = c("model_id", "imd_sd"), relationship = "one-to-one")  # Adds the previously saved six predictions

# Require the continuous-curve calculation to reproduce all six reported anchors.
assert_true(  # Checks estimates and both interval endpoints
  nrow(primary_curve_anchors) == 6L &&  # Requires every model-by-IMD anchor once
    max(abs(primary_curve_anchors$curve_days - primary_curve_anchors$predicted_days)) < 1e-10 &&  # Requires prediction agreement
    max(abs(primary_curve_anchors$curve_low - primary_curve_anchors$conf_low)) < 1e-10 &&  # Requires lower-limit agreement
    max(abs(primary_curve_anchors$curve_high - primary_curve_anchors$conf_high)) < 1e-10,  # Requires upper-limit agreement
  "Continuous curves do not reproduce the six reported waiting-day predictions."  # Explains an anchor discrepancy
)  # Finishes checking the six anchor predictions

# Save the exact values used for the continuous prediction lines and confidence bands.
write_csv(  # Writes one row per model and raw IMD grid value
  primary_prediction_curves,  # Supplies inputs, predictions, uncertainty, and fitted samples
  file.path(config$output_dir, "primary_waiting_time_prediction_curves.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the curve source

# Save the unique area-level exposure distribution used for the rug marks.
write_csv(  # Writes one source row per retained sub-ICB
  primary_area_imd,  # Supplies area identifiers and raw and standardised IMD values
  file.path(config$output_dir, "primary_waiting_time_prediction_imd_rug.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the rug source

# Confirm that the waiting-time model stage completed.
message("Waiting-time models complete")  # Reports successful completion in the run log
