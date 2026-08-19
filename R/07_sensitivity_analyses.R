# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths, model gates, and checks available

# Load the common linear, generalised-linear, and clustered-inference functions.
source("R/waiting_time_model_functions.R")  # Provides warning-aware fitting and robust coefficient inference

# Load the fixed backlog specifications and shared backlog fitting procedure.
source("R/backlog_model_functions.R")  # Provides central and age-stratified sensitivity definitions plus marginal-effect models

# Read the verified quarterly waiting-time dataset.
analysis_data <- read_csv(  # Imports one row per sub-ICB and quarter
  file.path(config$derived_dir, "analysis_area_quarter.csv"),  # Uses the verified quarterly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers analytical fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes quarterly records to factor restoration
  mutate(quarter = factor(quarter, levels = c("March", "June", "September", "December")))  # Orders quarter contrasts chronologically

# Read the verified monthly backlog dataset.
backlog_data <- read_csv(  # Imports one row per sub-ICB and month
  file.path(config$derived_dir, "analysis_area_month.csv"),  # Uses the verified monthly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers analytical fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes monthly records to factor restoration
  mutate(month = factor(month, levels = month.name))  # Orders month contrasts from January to December

# Fit one waiting-time sensitivity model and return its result row.
fit_waiting_sensitivity <- function(data, model_id, sensitivity, exposure_variable = "imd_sd", exposure_label = "Overall IMD per 1 SD", outcome_variable = "asd25", outcome_scale = "log", log_offset = 1, adjusted = FALSE, weight_variable = NULL, model_weighting = "Equal-area OLS") {  # Defines the common waiting-time sensitivity procedure
  assert_true(  # Restricts the outcome scale to the two implemented choices
    length(outcome_scale) == 1L && outcome_scale %in% c("log", "identity"),  # Requires log or untransformed waiting days
    paste("Unsupported outcome scale in", model_id)  # Identifies the affected model
  )  # Finishes checking the outcome scale
  assert_true(  # Checks the transformation offset when logarithms are used
    outcome_scale != "log" || (length(log_offset) == 1L && is.finite(log_offset) && log_offset > 0),  # Requires one positive finite offset
    paste("Invalid log offset in", model_id)  # Identifies the affected model
  )  # Finishes checking the log offset
  predictors <- c(  # Lists fields required by the selected specification
    exposure_variable, "quarter",  # Includes the requested exposure and categorical quarter
    if (adjusted) c("pct_under18", "pct_female", "pct_nonwhite", "pct_urban")  # Adds four composition covariates when adjusted
  )  # Finishes listing sensitivity predictors
  required_fields <- c(predictors, weight_variable)  # Adds a contacted-referral weight only when requested
  model_data <- data %>%  # Starts with the supplied quarterly records
    filter(!is.na(.data[[outcome_variable]])) %>%  # Retains records with an observed selected outcome
    filter(if_all(all_of(required_fields), ~ !is.na(.x))) %>%  # Retains records complete for predictors and any weight
    droplevels() %>%  # Removes quarter levels absent from a restricted sample
    mutate(  # Creates the selected model outcome scale
      model_outcome = if (outcome_scale == "log") {  # Handles a logarithmic outcome
        log(.data[[outcome_variable]] + log_offset)  # Applies the requested positive offset before taking logs
      } else {  # Handles the untransformed sensitivity
        .data[[outcome_variable]]  # Retains published waiting days
      }  # Finishes selecting the outcome scale
    )  # Finishes creating the model outcome
  assert_true(  # Checks the transformed or untransformed outcome
    all(is.finite(model_data$model_outcome)),  # Rejects missing or infinite fitted outcomes
    paste("Nonfinite transformed outcome in", model_id)  # Identifies the affected model
  )  # Finishes checking the model outcome
  model_weights <- if (is.null(weight_variable)) {  # Handles equal-area ordinary least squares
    NULL  # Uses no observation weights
  } else {  # Handles contacted-referral-count weighting
    model_data[[weight_variable]]  # Retrieves one published count per fitted row
  }  # Finishes selecting model weights
  assert_true(  # Checks any supplied model weights
    is.null(model_weights) || (length(model_weights) == nrow(model_data) && all(is.finite(model_weights)) && all(model_weights > 0)),  # Requires one positive finite weight per fitted row
    paste("Invalid model weights in", model_id)  # Identifies the affected model
  )  # Finishes checking model weights
  model_formula <- reformulate(predictors, response = "model_outcome")  # Builds the selected exposure, quarter, and adjustment formula
  fit_record <- fit_lm_with_warnings(model_formula, model_data, model_weights)  # Fits ordinary least squares while retaining warnings
  assert_true(  # Checks rank and fitted coefficient values
    fit_record$model$rank == length(coef(fit_record$model)) &&  # Requires full model-matrix rank
      !anyNA(coef(fit_record$model)) &&  # Rejects missing coefficients
      all(is.finite(coef(fit_record$model))),  # Rejects infinite coefficients
    paste("Invalid waiting-time sensitivity model:", model_id)  # Identifies the affected model
  )  # Finishes checking the fitted sensitivity model
  robust_record <- clustered_model_coefficients(  # Calculates sub-ICB-clustered coefficient inference
    fit_record$model, model_data, "sicbl_code_hcode", model_id  # Supplies the fitted model, exact sample, cluster field, and label
  )  # Finishes calculating robust inference
  exposure_result <- robust_record$coefficients %>%  # Starts with all fitted robust coefficient rows
    filter(term == exposure_variable)  # Retains the requested deprivation coefficient
  assert_true(  # Checks extraction of the exposure coefficient
    nrow(exposure_result) == 1L,  # Requires exactly one requested exposure term
    paste("Missing exposure coefficient in", model_id)  # Identifies the affected model
  )  # Finishes checking the exposure result
  exposure_result %>%  # Starts with robust coefficient inference on the fitted scale
    transmute(  # Returns one interpretable sensitivity result row
      model_id = model_id,  # Records the stable model identifier
      sensitivity = sensitivity,  # Describes the altered analytical choice
      outcome = outcome_variable,  # Records the fitted outcome field
      exposure = exposure_label,  # Describes the exposure contrast
      outcome_scale = outcome_scale,  # Records log or untransformed waiting days
      log_offset = if_else(outcome_scale == "log", log_offset, NA_real_),  # Records the offset only for log models
      model_weighting = model_weighting,  # Describes equal-area or contacted-referral weighting
      weight_variable = if (is.null(weight_variable)) NA_character_ else weight_variable,  # Records the weight field when present
      weight_total = if (is.null(model_weights)) NA_real_ else sum(model_weights),  # Sums weights for weighted models
      effect_estimate = if_else(outcome_scale == "log", 100 * (exp(estimate) - 1), estimate),  # Converts log coefficients to percentage differences
      effect_conf_low = if_else(outcome_scale == "log", 100 * (exp(conf_low) - 1), conf_low),  # Converts the lower log limit when needed
      effect_conf_high = if_else(outcome_scale == "log", 100 * (exp(conf_high) - 1), conf_high),  # Converts the upper log limit when needed
      effect_unit = if_else(outcome_scale == "log", "Percent difference", "Difference in days"),  # Records the interpretable effect unit
      standard_error_beta = standard_error,  # Records the cluster-robust coefficient standard error
      p_value = p_value,  # Records the cluster-based two-sided p value
      inference_df = inference_df,  # Records cluster-based degrees of freedom
      observations = nrow(model_data),  # Counts fitted area-quarter observations
      areas = n_distinct(model_data$sicbl_code_hcode),  # Counts contributing sub-ICBs
      parent_icbs = n_distinct(model_data$icb_code),  # Counts contributing parent ICBs
      warnings = paste(fit_record$warnings, collapse = " | ")  # Records any nonfatal fitting warnings
    )  # Finishes the waiting-time sensitivity result
}  # Finishes defining waiting-time sensitivity fitting

# Fit the income-domain exposure sensitivity.
primary_income <- fit_waiting_sensitivity(  # Replaces overall IMD with income deprivation
  analysis_data, "asd25_income", "Income-domain exposure",  # Supplies the primary data, model label, and sensitivity label
  exposure_variable = "income_sd", exposure_label = "Income deprivation per 1 SD"  # Selects the standardised income-domain exposure
)  # Finishes the income-domain sensitivity

# Fit the untransformed waiting-day sensitivity.
primary_untransformed <- fit_waiting_sensitivity(  # Retains waiting days on their published scale
  analysis_data, "asd25_untransformed", "Untransformed waiting days", outcome_scale = "identity"  # Selects the primary outcome without logarithmic transformation
)  # Finishes the untransformed sensitivity

# Test a half-day rather than one-day log offset.
primary_log_offset_half <- fit_waiting_sensitivity(  # Alters only the positive log offset
  analysis_data, "asd25_log_offset_0_5", "Log transformation with 0.5-day offset", log_offset = 0.5  # Uses the primary outcome with a 0.5-day offset
)  # Finishes the half-day-offset sensitivity

# Refit the primary model in its complete four-quarter panel.
primary_balanced <- fit_waiting_sensitivity(  # Restricts to areas observed in every quarter
  filter(analysis_data, balanced_asd25), "asd25_balanced", "Balanced four-quarter panel"  # Supplies the complete all-age panel
)  # Finishes the balanced primary sensitivity

# Refit the adjusted all-age model in the same complete panel.
primary_balanced_adjusted <- fit_waiting_sensitivity(  # Adds four composition covariates after the balance restriction
  filter(analysis_data, balanced_asd25), "asd25_balanced_adjusted",  # Supplies the complete all-age panel and model label
  "Balanced four-quarter panel (adjusted all-age)", adjusted = TRUE  # Labels and selects the adjusted specification
)  # Finishes the adjusted balanced-panel sensitivity

# Refit the child model in its outcome-specific complete panel.
child_balanced <- fit_waiting_sensitivity(  # Restricts to areas with four child medians
  filter(analysis_data, balanced_asd25_child), "asd25_child_balanced",  # Supplies the complete child panel and model label
  "Balanced four-quarter panel (child)", outcome_variable = "asd25_child"  # Labels and selects the child outcome
)  # Finishes the child balanced-panel sensitivity

# Refit the adult model in its outcome-specific complete panel.
adult_balanced <- fit_waiting_sensitivity(  # Restricts to areas with four adult medians
  filter(analysis_data, balanced_asd25_adult), "asd25_adult_balanced",  # Supplies the complete adult panel and model label
  "Balanced four-quarter panel (adult)", outcome_variable = "asd25_adult"  # Labels and selects the adult outcome
)  # Finishes the adult balanced-panel sensitivity

# Combine the four balanced-panel waiting-time results.
balanced_waiting_results <- bind_rows(  # Stacks all-age, adjusted, child, and adult results
  primary_balanced, primary_balanced_adjusted, child_balanced, adult_balanced  # Supplies one row from each balanced model
)  # Finishes combining balanced waiting-time results

# Require four fitted observations per area in every balanced model.
assert_true(  # Checks the panel restriction after complete-case filtering
  all(balanced_waiting_results$observations == 4L * balanced_waiting_results$areas),  # Requires four quarters for every retained area
  "A balanced waiting-time model did not contain four quarters per area."  # Explains an invalid balanced panel
)  # Finishes checking balanced waiting-time panels

# Retain the prespecified area gate after age-specific panel restrictions.
assert_true(  # Checks child and adult area coverage
  child_balanced$areas >= config$minimum_age_areas && adult_balanced$areas >= config$minimum_age_areas,  # Requires at least 70 areas in both age-specific models
  "A balanced age-specific model failed the 70-area gate."  # Explains insufficient age-specific coverage
)  # Finishes checking age-specific balanced panels

# Weight the all-age model by published contacted-referral counts.
primary_contact_weighted <- fit_waiting_sensitivity(  # Gives larger ASD26 counts greater influence
  analysis_data, "asd25_contact_weighted", "Contacted-referral-count weighting",  # Supplies the primary outcome and sensitivity label
  weight_variable = "asd26", model_weighting = "Contacted-referral-count weighted OLS"  # Selects all-age contacted-referral weights
)  # Finishes the weighted all-age sensitivity

# Weight the child model by corresponding contacted-referral counts.
child_contact_weighted <- fit_waiting_sensitivity(  # Gives larger ASD26a counts greater influence
  analysis_data, "asd25_child_contact_weighted", "Contacted-referral-count weighting",  # Supplies the child model and sensitivity label
  outcome_variable = "asd25_child", weight_variable = "asd26_child",  # Selects the child outcome and count weights
  model_weighting = "Contacted-referral-count weighted OLS"  # Records the weighted estimator
)  # Finishes the weighted child sensitivity

# Weight the adult model by corresponding contacted-referral counts.
adult_contact_weighted <- fit_waiting_sensitivity(  # Gives larger ASD26b counts greater influence
  analysis_data, "asd25_adult_contact_weighted", "Contacted-referral-count weighting",  # Supplies the adult model and sensitivity label
  outcome_variable = "asd25_adult", weight_variable = "asd26_adult",  # Selects the adult outcome and count weights
  model_weighting = "Contacted-referral-count weighted OLS"  # Records the weighted estimator
)  # Finishes the weighted adult sensitivity

# Combine contacted-referral-weighted waiting-time results.
contact_weighted_results <- bind_rows(  # Stacks all-age, child, and adult weighted models
  primary_contact_weighted, child_contact_weighted, adult_contact_weighted  # Supplies one result row from each model
)  # Finishes combining weighted results

# Require positive total contacted-referral weight in every weighted model.
assert_true(  # Checks the three weighted model samples
  all(contact_weighted_results$weight_total > 0),  # Requires a positive sum of published counts
  "A contacted-referral-weighted model used the wrong sample."  # Explains invalid weighting data
)  # Finishes checking contacted-referral weights

# Restrict the primary model to the later-release quarters.
primary_later_release <- fit_waiting_sensitivity(  # Removes March, which came from the earlier annual release
  filter(analysis_data, quarter != "March"), "asd25_june_december",  # Supplies June, September, and December records
  "June, September and December only"  # Labels the release-window sensitivity
)  # Finishes the later-release sensitivity

# Build the exact primary sample used for cluster-deletion and CR2 analyses.
primary_influence_data <- analysis_data %>%  # Starts with all quarterly analytical records
  filter(!is.na(asd25)) %>%  # Retains records with an observed primary outcome
  mutate(model_outcome = log(asd25 + 1)) %>%  # Applies the primary log-plus-one transformation
  droplevels()  # Removes any unused quarter levels

# Fit the exact unadjusted primary point-estimate model once.
primary_influence_model <- lm(  # Fits ordinary least squares for influence and parent-ICB CR2 inference
  model_outcome ~ imd_sd + quarter,  # Uses the primary deprivation and quarter formula
  data = primary_influence_data  # Uses the exact complete primary sample
)  # Finishes fitting the primary point-estimate model

# Calculate full-sample sub-ICB-clustered coefficient uncertainty.
primary_influence_robust <- clustered_model_coefficients(  # Applies the same HC1 clustered inference as the primary model
  primary_influence_model, primary_influence_data,  # Supplies the fitted model and exact sample
  "sicbl_code_hcode", "primary_cluster_influence"  # Clusters within sub-ICBs and labels coefficient rows
)  # Finishes calculating full-sample robust inference

# Isolate the full-sample deprivation coefficient and standard error.
primary_influence_exposure <- primary_influence_robust$coefficients %>%  # Starts with all primary robust coefficient rows
  filter(term == "imd_sd")  # Retains the standardised IMD result

# Require one finite deprivation coefficient with positive uncertainty.
assert_true(  # Checks the reference used to standardise deletion changes
  nrow(primary_influence_exposure) == 1L &&  # Requires exactly one IMD coefficient
    is.finite(primary_influence_exposure$estimate) &&  # Requires a finite full-sample coefficient
    primary_influence_exposure$standard_error > 0,  # Requires a positive clustered standard error
  "Full-sample cluster influence coefficient is invalid."  # Explains an invalid influence reference
)  # Finishes checking the full-sample coefficient

# Store the full coefficient and clustered standard error once.
primary_influence_beta <- primary_influence_exposure$estimate  # Records the full-sample IMD coefficient

# Store the clustered standard error used to scale deletion changes.
primary_influence_se <- primary_influence_exposure$standard_error  # Records its sub-ICB-clustered standard error

# List all contributing sub-ICBs and set the cluster-level screening threshold.
primary_cluster_codes <- sort(unique(primary_influence_data$sicbl_code_hcode))  # Orders all primary-model sub-ICB codes

# Count the sub-ICBs contributing to the primary model.
primary_cluster_count <- length(primary_cluster_codes)  # Counts independent repeated-measure units

# Calculate the prespecified cluster-level influence threshold.
cluster_dfbeta_threshold <- 2 / sqrt(primary_cluster_count)  # Applies the conventional two-over-square-root cluster threshold

# Refit the primary model after deleting each sub-ICB in turn.
influence_diagnostics <- map_dfr(  # Creates one deletion record per primary-model area
  primary_cluster_codes,  # Supplies every contributing sub-ICB code
  function(cluster_code) {  # Deletes and refits one sub-ICB
    deletion_data <- primary_influence_data %>%  # Starts with the complete primary model sample
      filter(sicbl_code_hcode != cluster_code) %>%  # Removes all quarters from the selected sub-ICB
      droplevels()  # Removes unused factor levels after deletion
    deletion_model <- lm(model_outcome ~ imd_sd + quarter, data = deletion_data)  # Refits the exact primary point-estimate formula
    deletion_beta <- unname(coef(deletion_model)[["imd_sd"]])  # Extracts the deletion-fit IMD coefficient
    cluster_dfbeta <- primary_influence_beta - deletion_beta  # Calculates the full-minus-deletion coefficient change
    tibble(  # Returns complete evidence for the deleted sub-ICB
      sicbl_code_hcode = cluster_code,  # Records the deleted area code
      subicb_name = first(primary_influence_data$subicb_name[primary_influence_data$sicbl_code_hcode == cluster_code]),  # Records the deleted area name
      observations_removed = sum(primary_influence_data$sicbl_code_hcode == cluster_code),  # Counts deleted quarters
      full_beta = primary_influence_beta,  # Records the common full-sample coefficient
      deletion_beta = deletion_beta,  # Records the coefficient after area deletion
      cluster_dfbeta = cluster_dfbeta,  # Records the raw coefficient change
      standardised_cluster_dfbeta = cluster_dfbeta / primary_influence_se,  # Standardises the change by the full-sample clustered standard error
      absolute_standardised_cluster_dfbeta = abs(standardised_cluster_dfbeta),  # Records the unsigned standardised change
      cluster_dfbeta_threshold = cluster_dfbeta_threshold,  # Records the common screening threshold
      influential_area = absolute_standardised_cluster_dfbeta > cluster_dfbeta_threshold,  # Flags changes exceeding the heuristic threshold
      full_percent_difference = 100 * (exp(primary_influence_beta) - 1),  # Converts the full coefficient to a percentage difference
      deletion_percent_difference = 100 * (exp(deletion_beta) - 1)  # Converts the deletion coefficient to a percentage difference
    )  # Finishes the cluster-deletion record
  }  # Finishes deleting one sub-ICB
)  # Finishes all cluster-deletion fits

# Require one finite deletion result for every primary-model sub-ICB.
assert_true(  # Checks completeness, uniqueness, and numerical validity
  nrow(influence_diagnostics) == primary_cluster_count &&  # Requires one row per contributing area
    n_distinct(influence_diagnostics$sicbl_code_hcode) == primary_cluster_count &&  # Requires each area code once
    sum(influence_diagnostics$observations_removed) == nrow(primary_influence_data) &&  # Requires deleted observations to partition the full sample
    all(influence_diagnostics$observations_removed > 0L) &&  # Requires every area to contribute observations
    !anyNA(influence_diagnostics) &&  # Rejects missing deletion diagnostics
    all(is.finite(influence_diagnostics$standardised_cluster_dfbeta)),  # Requires finite standardised changes
  "Cluster-deletion influence diagnostics are incomplete."  # Explains invalid deletion diagnostics
)  # Finishes checking cluster-deletion results

# Save one cluster-deletion record for every primary-model area.
write_csv(  # Writes full deletion evidence including the screening flag
  influence_diagnostics,  # Supplies coefficients, changes, thresholds, and converted effects
  file.path(config$log_dir, "primary_influence_diagnostics.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving influence diagnostics

# List areas crossing the cluster-DFBETA screening threshold.
influential_area_codes <- influence_diagnostics %>%  # Starts with all cluster-deletion results
  filter(influential_area) %>%  # Retains areas above the heuristic threshold
  arrange(desc(absolute_standardised_cluster_dfbeta)) %>%  # Orders areas from greatest to least influence
  pull(sicbl_code_hcode)  # Returns only the area codes needed for restriction

# Refit after excluding all areas crossing the influence threshold.
primary_without_influential <- fit_waiting_sensitivity(  # Applies the cluster-influence population restriction
  filter(analysis_data, !sicbl_code_hcode %in% influential_area_codes),  # Removes every threshold-exceeding area
  "asd25_without_influential_areas", "Cluster-DFBETAS restricted population"  # Labels the restricted primary model
)  # Finishes the influence-restricted sensitivity

# Read only the area codes in the caseload-stability exclusion list.
abrupt_area_codes <- read_csv(  # Imports the alternative-population restriction from stage 04
  file.path(config$derived_dir, "abrupt_flagged_areas.csv"),  # Uses the verified derived exclusion list
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes flagged area records to code extraction
  pull(sicbl_code_hcode)  # Retains only the area codes required for exclusion

# Refit after excluding every area meeting the caseload-stability rule.
primary_without_abrupt <- fit_waiting_sensitivity(  # Applies the ad hoc alternative-population restriction
  filter(analysis_data, !sicbl_code_hcode %in% abrupt_area_codes),  # Removes all caseload-instability areas
  "asd25_without_abrupt_asd16", "Caseload-stability restricted population"  # Labels the restricted primary model
)  # Finishes the caseload-stability sensitivity

# Calculate small-sample-corrected parent-ICB confidence intervals.
primary_cr2_interval <- clubSandwich::conf_int(  # Applies CR2 covariance with Satterthwaite degrees of freedom
  primary_influence_model,  # Reuses the exact fitted primary point-estimate model
  vcov = "CR2",  # Selects the clubSandwich CR2 correction
  cluster = primary_influence_data$icb_code,  # Clusters sub-ICBs within parent ICBs
  test = "Satterthwaite",  # Uses Satterthwaite small-sample degrees of freedom
  level = 0.95  # Requests a 95% confidence interval
) %>%  # Passes all coefficient intervals to tidy conversion
  as_tibble() %>%  # Converts the clubSandwich result to a tibble
  filter(Coef == "imd_sd")  # Retains the standardised IMD interval

# Calculate the matching parent-ICB CR2 hypothesis test.
primary_cr2_test <- clubSandwich::coef_test(  # Applies the same CR2 covariance and clustering
  primary_influence_model,  # Reuses the exact fitted primary point-estimate model
  vcov = "CR2",  # Selects the clubSandwich CR2 correction
  cluster = primary_influence_data$icb_code,  # Clusters sub-ICBs within parent ICBs
  test = "Satterthwaite"  # Uses Satterthwaite small-sample degrees of freedom
) %>%  # Passes all coefficient tests to tidy conversion
  as_tibble() %>%  # Converts the clubSandwich result to a tibble
  filter(Coef == "imd_sd")  # Retains the standardised IMD test

# Require one interval and test for the CR2 deprivation coefficient.
assert_true(  # Checks extraction of parent-ICB clustered inference
  nrow(primary_cr2_interval) == 1L && nrow(primary_cr2_test) == 1L,  # Requires exactly one IMD row from each calculation
  "Parent-ICB CR2 inference did not return one IMD result."  # Explains invalid CR2 output
)  # Finishes checking parent-ICB CR2 inference

# Transform parent-ICB CR2 inference to an interpretable result row.
primary_parent_icb_cr2 <- tibble(  # Matches the common primary sensitivity schema
  model_id = "asd25_parent_icb_cr2",  # Records the model identifier
  sensitivity = "Parent-ICB CR2 uncertainty",  # Describes the altered clustering level
  outcome = "asd25",  # Records the primary waiting-time outcome
  exposure = "Overall IMD per 1 SD",  # Describes the exposure contrast
  outcome_scale = "log",  # Records the primary logarithmic outcome scale
  log_offset = 1,  # Records the primary one-day log offset
  model_weighting = "Equal-area OLS",  # Records equal-area point estimation
  weight_variable = NA_character_,  # Records that no observation weight was used
  weight_total = NA_real_,  # Leaves the weight sum undefined for equal-area OLS
  effect_estimate = 100 * (exp(primary_cr2_interval$beta) - 1),  # Converts the CR2 coefficient to a percentage difference
  effect_conf_low = 100 * (exp(primary_cr2_interval$CI_L) - 1),  # Converts the lower CR2 confidence limit
  effect_conf_high = 100 * (exp(primary_cr2_interval$CI_U) - 1),  # Converts the upper CR2 confidence limit
  effect_unit = "Percent difference",  # Records the interpretable effect unit
  standard_error_beta = primary_cr2_interval$SE,  # Records the CR2 standard error
  p_value = primary_cr2_test$p_Satt,  # Records the Satterthwaite two-sided p value
  inference_df = primary_cr2_test$df_Satt,  # Records Satterthwaite degrees of freedom
  observations = nrow(primary_influence_data),  # Counts fitted primary area-quarters
  areas = n_distinct(primary_influence_data$sicbl_code_hcode),  # Counts contributing sub-ICBs
  parent_icbs = n_distinct(primary_influence_data$icb_code),  # Counts parent ICB clusters
  warnings = ""  # Records no fitting warnings from the reused OLS model
)  # Finishes the parent-ICB CR2 result

# Combine all 14 primary waiting-time sensitivity results.
primary_sensitivity_results <- bind_rows(  # Stacks results in the planned reporting order
  primary_income, primary_untransformed, primary_log_offset_half,  # Supplies exposure, scale, and offset sensitivities
  balanced_waiting_results, contact_weighted_results,  # Supplies balanced-panel and weighting sensitivities
  primary_later_release, primary_without_influential,  # Supplies timing and influence restrictions
  primary_without_abrupt, primary_parent_icb_cr2  # Supplies caseload-stability and parent-ICB uncertainty results
)  # Finishes combining primary sensitivities

# Require every planned primary sensitivity once with finite effects.
assert_true(  # Checks result count, identifiers, and numerical validity
  nrow(primary_sensitivity_results) == 14L &&  # Requires all 14 planned sensitivity rows
    n_distinct(primary_sensitivity_results$model_id) == 14L &&  # Requires each model identifier once
    all(is.finite(primary_sensitivity_results$effect_estimate)) &&  # Requires finite effect estimates
    all(is.finite(primary_sensitivity_results$effect_conf_low)) &&  # Requires finite lower confidence limits
    all(is.finite(primary_sensitivity_results$effect_conf_high)),  # Requires finite upper confidence limits
  "A primary sensitivity result is missing, duplicated, or nonfinite."  # Explains invalid primary sensitivity output
)  # Finishes checking primary sensitivity results

# Save all primary waiting-time sensitivity effects.
write_csv(  # Writes one row per planned sensitivity model
  primary_sensitivity_results,  # Supplies model choices, samples, effects, and robust uncertainty
  file.path(config$output_dir, "primary_sensitivity_results.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes inapplicable weights and warning text as empty fields
)  # Finishes saving primary sensitivity results

# Fit a common unadjusted equal-area backlog sensitivity set.
run_backlog_set <- function(specifications, data, sensitivity, exposure_variable = "imd_sd", exposure_label = "Overall IMD per 1 SD", period_variable = "month", include_period = TRUE, time_basis = "Twelve monthly cross-sections", suffix) {  # Defines repeated backlog sensitivity fitting
  pmap_dfr(  # Fits and combines every supplied backlog specification
    specifications,  # Supplies fixed outcome, numerator, denominator, and handling fields
    function(specification_id, outcome, proportion_variable, numerator_variable, denominator_variable, suppression_handling) {  # Fits one outcome definition
      fitted_record <- fit_backlog_model(  # Fits an unadjusted equal-area sensitivity model
        data, specification_id, outcome, proportion_variable,  # Supplies data, identifier, label, and fractional outcome
        numerator_variable, denominator_variable, suppression_handling,  # Supplies counts and disclosure handling
        adjusted = FALSE, weighting = "equal_area",  # Fixes the sensitivity to the central equal-area unadjusted estimator
        exposure_variable = exposure_variable, exposure_label = exposure_label,  # Selects and labels the deprivation exposure
        period_variable = period_variable, include_period = include_period,  # Selects the time adjustment
        time_basis = time_basis, model_suffix = suffix  # Records period structure and a unique sensitivity suffix
      )  # Finishes fitting one backlog sensitivity
      fitted_record$result %>%  # Starts with the interpretable marginal-effect row
        mutate(sensitivity = sensitivity, .before = 1)  # Adds the common sensitivity label
    }  # Finishes processing one backlog definition
  )  # Finishes the common backlog sensitivity set
}  # Finishes defining repeated backlog sensitivity fitting

# Select the three central all-age backlog outcomes.
central_backlog <- backlog_specifications %>%  # Starts with all 15 fixed central outcome definitions
  filter(specification_id %in% c("prolonged", "late_s2", "no_contact_s2"))  # Retains prolonged backlog and midpoint contact scenarios

# Fit income-domain versions of the three central backlog outcomes.
backlog_income <- run_backlog_set(  # Replaces overall IMD with income deprivation
  central_backlog, backlog_data, "Income-domain exposure",  # Supplies central outcomes, monthly data, and sensitivity label
  exposure_variable = "income_sd", exposure_label = "Income deprivation per 1 SD",  # Selects and labels standardised income deprivation
  suffix = "income"  # Adds a unique model identifier suffix
)  # Finishes income-domain backlog sensitivities

# Select the two incomplete all-age complete-case backlog outcomes.
complete_case_backlog <- backlog_specifications %>%  # Starts with all 15 fixed central outcome definitions
  filter(specification_id %in% c("late_complete_case", "no_contact_complete_case"))  # Retains late-contact and no-contact complete cases

# Fit complete-case backlog models in outcome-specific balanced panels.
backlog_balanced <- pmap_dfr(  # Fits and combines the two balanced monthly models
  complete_case_backlog,  # Supplies the two complete-case outcome definitions
  function(specification_id, outcome, proportion_variable, numerator_variable, denominator_variable, suppression_handling) {  # Fits one balanced outcome
    balanced_data <- if (specification_id == "late_complete_case") {  # Selects the outcome-specific 12-month balance flag
      filter(backlog_data, balanced_late_complete_case)  # Retains areas observed for late contact in all months
    } else {  # Handles complete-case no contact
      filter(backlog_data, balanced_no_contact_complete_case)  # Retains areas observed for no contact in all months
    }  # Finishes selecting the balanced monthly data
    fitted_record <- fit_backlog_model(  # Fits the unadjusted equal-area balanced-panel model
      balanced_data, specification_id, outcome, proportion_variable,  # Supplies restricted data, identifier, label, and outcome
      numerator_variable, denominator_variable, suppression_handling,  # Supplies counts and disclosure handling
      adjusted = FALSE, weighting = "equal_area", model_suffix = "balanced"  # Fixes the central estimator and unique suffix
    )  # Finishes fitting one balanced backlog model
    fitted_record$result %>%  # Starts with the interpretable marginal-effect row
      mutate(sensitivity = "Balanced 12-month complete-case panel", .before = 1)  # Adds the balanced-panel label
  }  # Finishes processing one complete-case outcome
)  # Finishes balanced backlog sensitivities

# Require 12 observations per retained area in each balanced backlog model.
assert_true(  # Checks the outcome-specific monthly panel restrictions
  all(backlog_balanced$observations == 12L * backlog_balanced$areas),  # Requires all 12 months for every retained area
  "A balanced backlog fit did not retain 12 months per area."  # Explains an invalid balanced backlog panel
)  # Finishes checking balanced backlog models

# Fit all 22 age-stratified rounded-count alternatives with the common unadjusted equal-area estimator.
age_backlog_count_scenarios <- run_backlog_set(  # Compares disclosure assignments and count-derived complete cases for six outcomes
  age_backlog_sensitivity_specifications,  # Supplies the fixed rounded-count sensitivity definitions
  backlog_data,  # Supplies all verified monthly analytical records
  "Age-stratified rounded-count sensitivity",  # Labels the common sensitivity family
  suffix = "age_count_sensitivity"  # Adds a stable identifier suffix
)  # Finishes fitting age-stratified rounded-count sensitivities

# Record the fixed sample expected for every rounded-count age sensitivity.
age_count_expected <- tribble(  # Creates authoritative outcome-specific record and area counts
  ~specification_id, ~expected_observations, ~expected_areas,  # Names the sensitivity and expected sample fields
  "child_prolonged_s0", 1265L, 106L,  # Records the zero-assignment child prolonged-referral sample
  "child_prolonged_s2", 1265L, 106L,  # Records the midpoint child prolonged-referral sample
  "child_prolonged_s4", 1265L, 106L,  # Records the upper child prolonged-referral sample
  "child_late_s0", 1261L, 106L,  # Records the zero-assignment child late-contact sample
  "child_late_s2", 1261L, 106L,  # Records the midpoint child late-contact sample
  "child_late_s4", 1261L, 106L,  # Records the upper child late-contact sample
  "child_late_count_complete_case", 1040L, 97L,  # Records the rounded-count complete-case child late-contact sample
  "child_no_contact_s0", 1261L, 106L,  # Records the zero-assignment child no-contact sample
  "child_no_contact_s2", 1261L, 106L,  # Records the midpoint child no-contact sample
  "child_no_contact_s4", 1261L, 106L,  # Records the upper child no-contact sample
  "child_no_contact_count_complete_case", 1195L, 106L,  # Records the rounded-count complete-case child no-contact sample
  "adult_prolonged_s0", 1269L, 106L,  # Records the zero-assignment adult prolonged-referral sample
  "adult_prolonged_s2", 1269L, 106L,  # Records the midpoint adult prolonged-referral sample
  "adult_prolonged_s4", 1269L, 106L,  # Records the upper adult prolonged-referral sample
  "adult_late_s0", 1268L, 106L,  # Records the zero-assignment adult late-contact sample
  "adult_late_s2", 1268L, 106L,  # Records the midpoint adult late-contact sample
  "adult_late_s4", 1268L, 106L,  # Records the upper adult late-contact sample
  "adult_late_count_complete_case", 1151L, 105L,  # Records the rounded-count complete-case adult late-contact sample
  "adult_no_contact_s0", 1268L, 106L,  # Records the zero-assignment adult no-contact sample
  "adult_no_contact_s2", 1268L, 106L,  # Records the midpoint adult no-contact sample
  "adult_no_contact_s4", 1268L, 106L,  # Records the upper adult no-contact sample
  "adult_no_contact_count_complete_case", 1254L, 105L  # Records the rounded-count complete-case adult no-contact sample
)  # Finishes recording age-stratified rounded-count samples

# Attach expected samples to the 22 fitted rounded-count sensitivities.
age_count_check <- age_count_expected %>%  # Starts with one expected row per sensitivity definition
  left_join(  # Adds observed fitted sample metadata
    age_backlog_count_scenarios %>% select(specification_id, observations, areas),  # Supplies observed record and area counts
    by = "specification_id",  # Joins on the stable sensitivity identifier
    relationship = "one-to-one"  # Rejects missing or duplicated sensitivity fits
  )  # Finishes attaching observed sample metadata

# Require the exact rounded-count sensitivity set and adequate independent area clusters.
assert_true(  # Checks identifiers, samples, and the minimum-age-area gate
  nrow(age_backlog_count_scenarios) == 22L &&  # Requires all disclosure-compatible variants for six outcomes
    n_distinct(age_backlog_count_scenarios$specification_id) == 22L &&  # Requires each definition exactly once
    all(age_count_check$observations == age_count_check$expected_observations) &&  # Requires exact record counts
    all(age_count_check$areas == age_count_check$expected_areas) &&  # Requires exact contributing-area counts
    all(age_backlog_count_scenarios$areas >= config$minimum_age_areas),  # Requires at least 70 areas per model
  "Age-stratified rounded-count sensitivity samples did not reconcile."  # Explains an invalid count-sensitivity sample
)  # Finishes checking rounded-count sensitivities

# Select the four central published percentages for complete-panel sensitivities.
age_published_specs <- backlog_specifications %>%  # Starts with all 15 central open-referral definitions
  filter(  # Retains the four secondary age-stratified outcomes
    specification_id %in% c(  # Lists the central published-percentage identifiers
      "child_late_published", "child_no_contact_published",  # Includes both child outcomes
      "adult_late_published", "adult_no_contact_published"  # Includes both adult outcomes
    )  # Finishes listing central published-percentage identifiers
  )  # Finishes selecting age-stratified central outcomes

# Map each published age outcome to its outcome-specific complete 12-month panel flag.
age_balance_flags <- c(  # Creates a stable lookup used during balanced fitting
  child_late_published = "balanced_child_late_complete_case",  # Maps child late contact to its balance flag
  child_no_contact_published = "balanced_child_no_contact_complete_case",  # Maps child no contact to its balance flag
  adult_late_published = "balanced_adult_late_complete_case",  # Maps adult late contact to its balance flag
  adult_no_contact_published = "balanced_adult_no_contact_complete_case"  # Maps adult no contact to its balance flag
)  # Finishes defining published-outcome balance flags

# Fit one complete 12-month published-percentage panel for each age-stratified outcome.
age_backlog_balanced <- pmap_dfr(  # Fits and combines four outcome-specific balanced models
  age_published_specs,  # Supplies central published-percentage definitions
  function(specification_id, outcome, proportion_variable, numerator_variable, denominator_variable, suppression_handling) {  # Fits one age-stratified balanced model
    balance_flag <- unname(age_balance_flags[[specification_id]])  # Retrieves the matching complete-panel flag
    balanced_data <- backlog_data %>% filter(.data[[balance_flag]])  # Retains areas observed in all 12 months for this outcome
    fitted_record <- fit_backlog_model(  # Fits the unadjusted equal-area published-percentage model
      balanced_data, specification_id, outcome, proportion_variable,  # Supplies restricted data, identifier, label, and outcome
      numerator_variable, denominator_variable, suppression_handling,  # Supplies components used only for sample validation
      adjusted = FALSE, weighting = "equal_area", model_suffix = "balanced"  # Fixes the central estimator and balanced suffix
    )  # Finishes fitting one age-stratified balanced model
    fitted_record$result %>%  # Starts with the interpretable marginal-effect row
      mutate(sensitivity = "Balanced 12-month published-percentage panel", .before = 1)  # Adds the balanced-panel sensitivity label
  }  # Finishes processing one age-stratified outcome
)  # Finishes fitting all four published-percentage balanced panels

# Record exact complete-panel samples in the stable published-outcome order.
age_balance_expected <- tribble(  # Creates one expected row per published age outcome
  ~specification_id, ~expected_observations, ~expected_areas,  # Names the outcome and expected sample fields
  "child_late_published", 960L, 80L,  # Records the child late-contact complete panel
  "child_no_contact_published", 1080L, 90L,  # Records the child no-contact complete panel
  "adult_late_published", 1020L, 85L,  # Records the adult late-contact complete panel
  "adult_no_contact_published", 1200L, 100L  # Records the adult no-contact complete panel
)  # Finishes recording complete-panel samples

# Attach expected complete-panel samples to the fitted balanced models.
age_balance_check <- age_balance_expected %>%  # Starts with the fixed four-row sample authority
  left_join(  # Adds fitted record and area counts
    age_backlog_balanced %>% select(specification_id, observations, areas),  # Supplies balanced-model sample metadata
    by = "specification_id",  # Joins on the stable published outcome identifier
    relationship = "one-to-one"  # Rejects missing or duplicated balanced models
  )  # Finishes attaching balanced sample metadata

# Require exact complete panels and adequate independent area clusters.
assert_true(  # Checks all four published-percentage balanced sensitivities
  nrow(age_backlog_balanced) == 4L &&  # Requires one balanced model per published age outcome
    all(age_balance_check$observations == age_balance_check$expected_observations) &&  # Requires exact record counts
    all(age_balance_check$areas == age_balance_check$expected_areas) &&  # Requires exact complete-panel area counts
    all(age_backlog_balanced$observations == 12L * age_backlog_balanced$areas) &&  # Requires all 12 months per retained area
    all(age_backlog_balanced$areas >= config$minimum_age_areas),  # Requires at least 70 areas per model
  "An age-stratified balanced fit retained an unexpected or inadequate sample."  # Explains an invalid balanced age sample
)  # Finishes checking age-stratified balanced panels

# Select the two count-derived age-specific prolonged-referral outcomes.
age_prolonged_specs <- backlog_specifications %>%  # Starts with all central open-referral definitions
  filter(specification_id %in% c("child_prolonged", "adult_prolonged"))  # Retains the child and adult prolonged-referral ratios

# Map each prolonged-referral outcome to its complete 12-month panel flag.
age_prolonged_balance_flags <- c(  # Creates a stable lookup used during balanced fitting
  child_prolonged = "balanced_child_prolonged_complete_case",  # Maps the child outcome to its balance flag
  adult_prolonged = "balanced_adult_prolonged_complete_case"  # Maps the adult outcome to its balance flag
)  # Finishes defining prolonged-referral balance flags

# Fit one complete 12-month panel for each age-specific prolonged-referral outcome.
age_prolonged_balanced <- pmap_dfr(  # Fits and combines two outcome-specific balanced models
  age_prolonged_specs,  # Supplies the two count-derived prolonged-referral definitions
  function(specification_id, outcome, proportion_variable, numerator_variable, denominator_variable, suppression_handling) {  # Fits one balanced age-specific outcome
    balance_flag <- unname(age_prolonged_balance_flags[[specification_id]])  # Retrieves the matching complete-panel flag
    balanced_data <- backlog_data %>% filter(.data[[balance_flag]])  # Retains areas observed in all 12 months
    fitted_record <- fit_backlog_model(  # Fits the unadjusted equal-area complete-case model
      balanced_data, specification_id, outcome, proportion_variable,  # Supplies restricted data, identifier, label, and outcome
      numerator_variable, denominator_variable, suppression_handling,  # Supplies the rounded component counts and handling
      adjusted = FALSE, weighting = "equal_area", model_suffix = "balanced"  # Fixes the central estimator and balanced suffix
    )  # Finishes fitting one balanced prolonged-referral model
    fitted_record$result %>%  # Starts with the interpretable marginal-effect row
      mutate(sensitivity = "Balanced 12-month rounded-count complete-case panel", .before = 1)  # Adds the balanced-panel label
  }  # Finishes processing one age-specific prolonged-referral outcome
)  # Finishes fitting both prolonged-referral balanced panels

# Require the exact complete panels for the two count-derived age outcomes.
assert_true(  # Checks child and adult balanced samples in their fixed specification order
  identical(age_prolonged_balanced$observations, c(1212L, 1248L)) &&  # Requires 101 child and 104 adult areas across 12 months
    identical(age_prolonged_balanced$areas, c(101L, 104L)),  # Requires the fixed complete-panel area counts
  "An age-specific prolonged-referral balanced fit used the wrong panel."  # Explains an invalid balanced age-specific sample
)  # Finishes checking prolonged-referral balanced panels

# Restrict central outcomes to April-December observations.
backlog_later_release <- run_backlog_set(  # Removes January-March from the earlier annual release
  central_backlog, filter(backlog_data, month_index >= 4L),  # Supplies the three central outcomes and nine later-release months
  "April-December 2025 monthly observations",  # Labels the timing sensitivity
  time_basis = "Nine monthly cross-sections", suffix = "april_december"  # Records the restricted period structure and suffix
)  # Finishes later-release backlog sensitivities

# Select the four quarter-end monthly observations.
backlog_quarter_ends_data <- backlog_data %>%  # Starts with all 12 monthly records per area
  filter(is_quarter_end) %>%  # Retains March, June, September, and December
  mutate(quarter = factor(month, levels = c("March", "June", "September", "December")))  # Creates a chronological quarter-end factor

# Fit central outcomes at the four quarter ends.
backlog_quarter_ends <- run_backlog_set(  # Aligns backlog timing with the waiting-time analysis
  central_backlog, backlog_quarter_ends_data,  # Supplies the three central outcomes and quarter-end records
  "Four quarter-end monthly observations",  # Labels the timing sensitivity
  period_variable = "quarter", time_basis = "Four quarter-end monthly cross-sections",  # Uses categorical quarter adjustment
  suffix = "quarter_ends"  # Adds a unique model identifier suffix
)  # Finishes quarter-end backlog sensitivities

# Fit central outcomes in the December cross-section only.
backlog_december <- run_backlog_set(  # Removes repeated periods and the period adjustment
  central_backlog, filter(backlog_data, month == "December"),  # Supplies the three central outcomes and December records
  "December-only cross-section", include_period = FALSE,  # Labels the sensitivity and omits a constant period term
  time_basis = "December 2025 cross-section", suffix = "december"  # Records the cross-sectional basis and suffix
)  # Finishes December-only backlog sensitivities

# Read unadjusted suppression, weighting, and published-percentage references from the main models.
stage6_backlog <- read_csv(  # Imports the verified 48-model result table
  file.path(config$output_dir, "backlog_model_results.csv"),  # Uses the stage 06 manuscript-output file
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes main backlog results to the sensitivity subset
  filter(specification == "Unadjusted") %>%  # Retains 18 all-age weighting rows and six age-stratified references
  mutate(  # Labels the reference family for each central outcome
    sensitivity = if_else(  # Distinguishes published age outcomes from all-age estimand comparisons
      specification_id %in% age_published_specs$specification_id,  # Identifies published age-stratified outcomes
      "Published-percentage available-record reference",  # Labels the central published-percentage reference
      "Suppression and estimand comparison"  # Labels all-age suppression and weighting/estimand comparisons
    ),  # Finishes assigning sensitivity labels
    .before = 1  # Places the label first in the output table
  )  # Finishes labelling Stage 6 reference rows

# Combine all 66 open-referral sensitivity results.
backlog_sensitivity_results <- bind_rows(  # Stacks main comparisons and newly fitted restrictions
  stage6_backlog, backlog_income, backlog_balanced,  # Supplies all-age suppression, weighting, exposure, and balance comparisons
  age_backlog_count_scenarios, age_backlog_balanced, age_prolonged_balanced,  # Supplies age-stratified disclosure and complete-panel sensitivities
  backlog_later_release, backlog_quarter_ends, backlog_december  # Supplies the three timing comparisons
)  # Finishes combining backlog sensitivities

# Require every planned backlog sensitivity once with finite converged effects.
assert_true(  # Checks result count, identifiers, convergence, and numerical validity
  nrow(backlog_sensitivity_results) == 66L &&  # Requires all 66 planned sensitivity rows
    n_distinct(backlog_sensitivity_results$model_id) == 66L &&  # Requires each model identifier once
    all(is.finite(backlog_sensitivity_results$average_difference_pp)) &&  # Requires finite marginal differences
    all(is.finite(backlog_sensitivity_results$conf_low_pp)) &&  # Requires finite lower confidence limits
    all(is.finite(backlog_sensitivity_results$conf_high_pp)) &&  # Requires finite upper confidence limits
    all(backlog_sensitivity_results$converged),  # Requires numerical convergence throughout
  "A backlog sensitivity result is missing, duplicated, nonfinite, or unconverged."  # Explains invalid backlog sensitivity output
)  # Finishes checking backlog sensitivities

# Save all backlog sensitivity comparisons.
write_csv(  # Writes one row per suppression, weighting, exposure, balance, or timing model
  backlog_sensitivity_results,  # Supplies model definitions, samples, validity checks, effects, and uncertainty
  file.path(config$output_dir, "backlog_sensitivity_results.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes absent warning text as an empty field
)  # Finishes saving backlog sensitivity results

# Confirm that the sensitivity-analysis stage completed.
message("Sensitivity analyses complete")  # Reports successful completion in the run log
