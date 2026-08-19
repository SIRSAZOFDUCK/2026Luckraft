# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths and checks available

# Load the warning-aware linear and fractional-logit fitting functions.
source("R/waiting_time_model_functions.R")  # Provides model fitting while retaining warning text

# Read the verified quarterly dataset for child and adult waiting-time comparisons.
quarter_data <- read_csv(  # Imports one row per sub-ICB and quarter
  file.path(config$derived_dir, "analysis_area_quarter.csv"),  # Uses the verified quarterly analytical data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers remaining fields
  show_col_types = FALSE,  # Keeps the run output free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes quarterly records to factor restoration
  mutate(  # Restores the chronological quarter order used by the separate models
    quarter = factor(quarter, levels = c("March", "June", "September", "December"))  # Uses March as the reference quarter
  )  # Finishes restoring quarter levels

# Read the verified monthly dataset for the three open-referral comparisons.
month_data <- read_csv(  # Imports one row per sub-ICB and month
  file.path(config$derived_dir, "analysis_area_month.csv"),  # Uses the verified monthly analytical data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers remaining fields
  show_col_types = FALSE,  # Keeps the run output free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes monthly records to factor restoration
  mutate(month = factor(month, levels = month.name))  # Restores January-to-December month levels

# Use adults as the reference so the interaction coefficient is child minus adult.
age_group_levels <- c("Ages 18+", "Ages 0-17")  # Fixes the reference and comparison age groups

# List the four population-composition variables used in adjusted comparisons.
age_adjustment_variables <- c(  # Records the same adjustment set used in the separate models
  "pct_under18", "pct_female", "pct_nonwhite", "pct_urban"  # Includes age, sex, ethnicity, and urban composition
)  # Finishes listing the adjusted-model variables

# Create coefficient vectors for the adult slope, child slope, and their difference.
age_slope_vectors <- function(model) {  # Defines link-scale contrasts for one joint age model
  coefficient_names <- names(coef(model))  # Retains coefficients in fitted model-matrix order
  interaction_term <- grep(  # Finds the single child-versus-adult deprivation interaction
    "age_group.*:imd_sd|imd_sd:age_group",  # Matches either valid interaction-term ordering
    coefficient_names,  # Searches the fitted coefficient names
    value = TRUE  # Returns the matching term rather than its position
  )  # Finishes locating the interaction coefficient
  assert_true(  # Requires one unambiguous formal interaction term
    length(interaction_term) == 1L,  # Rejects a missing or duplicated age-by-IMD coefficient
    "The age-by-IMD interaction term was not identified uniquely."  # Explains an invalid joint model
  )  # Finishes checking the interaction term
  adult_vector <- setNames(  # Starts a contrast for the adult-reference deprivation slope
    numeric(length(coefficient_names)),  # Gives every coefficient an initial weight of zero
    coefficient_names  # Retains the fitted coefficient names
  )  # Finishes creating the adult contrast
  adult_vector[["imd_sd"]] <- 1  # Selects the adult-reference IMD coefficient
  child_vector <- adult_vector  # Starts the child slope from the adult-reference slope
  child_vector[[interaction_term]] <- 1  # Adds the child-versus-adult interaction to obtain the child slope
  list(  # Returns the three contrasts needed for inference
    adult = adult_vector,  # Supplies the adult deprivation slope contrast
    child = child_vector,  # Supplies the child deprivation slope contrast
    difference = child_vector - adult_vector,  # Supplies the formal child-minus-adult contrast
    interaction_term = interaction_term  # Records the exact fitted interaction name
  )  # Finishes returning slope contrasts
}  # Finishes defining the slope-vector function

# Calculate formal link-scale and interpretable response-scale age contrasts.
summarise_age_slope_comparison <- function(model, robust_vcov, model_data, model_family) {  # Summarises one joint age comparison
  slope_vectors <- age_slope_vectors(model)  # Builds the adult, child, and interaction contrasts
  coefficients <- coef(model)  # Extracts fitted coefficients in covariance-matrix order
  adult_link_slope <- sum(slope_vectors$adult * coefficients)  # Calculates the adult deprivation slope on the fitted link scale
  child_link_slope <- sum(slope_vectors$child * coefficients)  # Calculates the child deprivation slope on the fitted link scale
  link_difference <- sum(slope_vectors$difference * coefficients)  # Calculates the formal child-minus-adult interaction
  link_standard_error <- sqrt(as.numeric(  # Calculates cluster-robust uncertainty for the interaction
    t(slope_vectors$difference) %*% robust_vcov %*% slope_vectors$difference  # Applies the linear-contrast variance formula
  ))  # Finishes calculating the interaction standard error
  cluster_count <- n_distinct(model_data$sicbl_code_hcode)  # Counts independent sub-ICB clusters in the joint sample
  inference_df <- cluster_count - 1L  # Uses cluster count minus one for two-sided inference
  critical_value <- qt(0.975, df = inference_df)  # Calculates the 95% confidence critical value
  link_conf_low <- link_difference - critical_value * link_standard_error  # Calculates the lower link-scale confidence limit
  link_conf_high <- link_difference + critical_value * link_standard_error  # Calculates the upper link-scale confidence limit
  interaction_p_value <- 2 * pt(  # Calculates the formal two-sided interaction P value
    abs(link_difference / link_standard_error),  # Uses the absolute cluster-robust t statistic
    df = inference_df,  # Uses cluster-based degrees of freedom
    lower.tail = FALSE  # Returns the two-sided upper-tail probability
  )  # Finishes calculating the formal P value

  if (model_family == "Waiting-time OLS") {  # Selects the waiting-time response transformation
    child_response_effect <- 100 * (exp(child_link_slope) - 1)  # Converts the child log slope to a percentage difference
    adult_response_effect <- 100 * (exp(adult_link_slope) - 1)  # Converts the adult log slope to a percentage difference
    response_difference <- child_response_effect - adult_response_effect  # Calculates the difference between percentage effects
    child_gradient <- 100 * exp(child_link_slope) * slope_vectors$child  # Derives the child percentage-effect gradient
    adult_gradient <- 100 * exp(adult_link_slope) * slope_vectors$adult  # Derives the adult percentage-effect gradient
    response_gradient <- child_gradient - adult_gradient  # Derives the response-scale child-minus-adult gradient
    response_effect_unit <- paste(  # Records the waiting-time response unit
      "Percentage difference in median days + 1 per 1-SD higher IMD"  # Describes the transformed waiting-time contrast
    )  # Finishes recording the waiting-time unit
  } else {  # Selects the fractional-logit response transformation
    model_matrix <- model.matrix(model)  # Extracts the fitted logit model matrix in coefficient order
    fitted_probabilities <- fitted(model)  # Extracts fitted proportions for every stacked record
    calculate_group_ame <- function(group_label, slope_vector) {  # Calculates one age group's average marginal difference
      group_rows <- model_data$age_group == group_label  # Selects records belonging to the requested age group
      group_slope <- sum(slope_vector * coefficients)  # Calculates that age group's deprivation coefficient
      probability_derivative <- fitted_probabilities[group_rows] * (  # Starts the Bernoulli derivative for retained records
        1 - fitted_probabilities[group_rows]  # Completes the probability-times-one-minus-probability term
      )  # Finishes calculating the Bernoulli derivative
      gradient_rows <- sweep(  # Starts observation-level gradients of marginal effects
        model_matrix[group_rows, , drop = FALSE],  # Uses the selected age group's model rows
        1,  # Applies one multiplier to each selected observation
        group_slope * probability_derivative * (  # Starts the probability-gradient contribution
          1 - 2 * fitted_probabilities[group_rows]  # Completes the logistic second-derivative term
        ),  # Finishes the row multiplier
        "*"  # Multiplies every model-matrix row by its derivative term
      ) + probability_derivative %o% slope_vector  # Adds uncertainty from the age-specific deprivation coefficient
      list(  # Returns the equal-record marginal difference and gradient
        effect = 100 * mean(group_slope * probability_derivative),  # Averages the percentage-point deprivation effect
        gradient = 100 * colMeans(gradient_rows)  # Averages its coefficient gradient for robust uncertainty
      )  # Finishes returning one age group's marginal result
    }  # Finishes defining the age-specific marginal-effect calculation
    child_ame <- calculate_group_ame("Ages 0-17", slope_vectors$child)  # Calculates the child marginal percentage-point difference
    adult_ame <- calculate_group_ame("Ages 18+", slope_vectors$adult)  # Calculates the adult marginal percentage-point difference
    child_response_effect <- child_ame$effect  # Retains the child response-scale deprivation effect
    adult_response_effect <- adult_ame$effect  # Retains the adult response-scale deprivation effect
    response_difference <- child_response_effect - adult_response_effect  # Calculates the child-minus-adult marginal difference
    response_gradient <- child_ame$gradient - adult_ame$gradient  # Derives robust uncertainty for that marginal contrast
    response_effect_unit <- paste(  # Records the open-referral response unit
      "Average marginal difference in percentage points per 1-SD higher IMD"  # Describes the fractional-logit contrast
    )  # Finishes recording the open-referral unit
  }  # Finishes selecting the response-scale calculation

  response_standard_error <- sqrt(as.numeric(  # Calculates cluster-robust response-scale uncertainty
    t(response_gradient) %*% robust_vcov %*% response_gradient  # Applies the delta-method variance formula
  ))  # Finishes calculating the response-scale standard error
  response_conf_low <- response_difference - critical_value * response_standard_error  # Calculates the lower response-scale confidence limit
  response_conf_high <- response_difference + critical_value * response_standard_error  # Calculates the upper response-scale confidence limit
  response_p_value <- 2 * pt(  # Calculates a secondary response-scale contrast P value
    abs(response_difference / response_standard_error),  # Uses the absolute response-scale t statistic
    df = inference_df,  # Uses cluster-based degrees of freedom
    lower.tail = FALSE  # Returns the two-sided upper-tail probability
  )  # Finishes calculating the response-scale P value
  tibble(  # Returns formal and interpretable comparison fields
    child_link_slope = child_link_slope,  # Records the child fitted link-scale slope
    adult_link_slope = adult_link_slope,  # Records the adult fitted link-scale slope
    child_minus_adult_link_slope = link_difference,  # Records the formal interaction contrast
    link_standard_error = link_standard_error,  # Records cluster-robust interaction uncertainty
    link_conf_low = link_conf_low,  # Records the lower link-scale confidence limit
    link_conf_high = link_conf_high,  # Records the upper link-scale confidence limit
    child_to_adult_effect_ratio = exp(link_difference),  # Exponentiates the interaction as a child-to-adult effect ratio
    effect_ratio_conf_low = exp(link_conf_low),  # Exponentiates the lower confidence limit
    effect_ratio_conf_high = exp(link_conf_high),  # Exponentiates the upper confidence limit
    interaction_p_value = interaction_p_value,  # Records the formal link-scale P value
    child_response_effect = child_response_effect,  # Records the child interpretable effect
    adult_response_effect = adult_response_effect,  # Records the adult interpretable effect
    child_minus_adult_response_effect = response_difference,  # Records the response-scale child-minus-adult contrast
    response_standard_error = response_standard_error,  # Records its delta-method uncertainty
    response_conf_low = response_conf_low,  # Records its lower confidence limit
    response_conf_high = response_conf_high,  # Records its upper confidence limit
    response_p_value = response_p_value,  # Records its secondary response-scale P value
    response_effect_unit = response_effect_unit,  # Records the response-scale unit
    inference_df = inference_df,  # Records cluster-based degrees of freedom
    joint_areas = cluster_count  # Records contributing sub-ICB clusters
  )  # Finishes returning comparison fields
}  # Finishes defining the comparison summary

# Fit one joint child-versus-adult waiting-time interaction model.
fit_waiting_age_comparison <- function(data, adjusted) {  # Fits one quarter-adjusted or composition-adjusted comparison
  model_data <- bind_rows(  # Stacks child and adult medians while retaining their original area-quarters
    data %>% mutate(age_group = "Ages 0-17", model_outcome = asd25_child),  # Adds child waiting-time records
    data %>% mutate(age_group = "Ages 18+", model_outcome = asd25_adult)  # Adds adult waiting-time records
  ) %>%  # Passes stacked records to sample preparation
    mutate(age_group = factor(age_group, levels = age_group_levels)) %>%  # Uses adults as the model reference
    filter(!is.na(model_outcome)) %>%  # Retains published age-specific medians
    filter(  # Retains records complete for the selected predictors
      if_all(  # Checks every required predictor
        all_of(c("imd_sd", "quarter", if (adjusted) age_adjustment_variables)),  # Lists exposure, quarter, and optional covariates
        ~ !is.na(.x)  # Requires each selected value to be observed
      )  # Finishes checking selected predictors
    ) %>%  # Passes complete records to outcome transformation
    mutate(log_outcome = log(model_outcome + 1)) %>%  # Applies the established log-plus-one waiting-time transformation
    droplevels()  # Removes factor levels absent from the fitted sample
  model_formula <- if (adjusted) {  # Selects the population-composition-adjusted comparison
    log_outcome ~ age_group * (  # Allows every adjusted association to differ by age group
      imd_sd + quarter + pct_under18 + pct_female + pct_nonwhite + pct_urban  # Matches the two separate adjusted age models
    )  # Finishes the fully age-specific adjusted formula
  } else {  # Selects the period-adjusted-only comparison
    log_outcome ~ age_group * (imd_sd + quarter)  # Matches the two separate quarter-adjusted age models
  }  # Finishes selecting the waiting-time formula
  fit_record <- fit_lm_with_warnings(model_formula, model_data)  # Fits ordinary least squares while retaining warnings
  assert_true(  # Requires an identifiable finite joint model
    fit_record$model$rank == length(coef(fit_record$model)) && all(is.finite(coef(fit_record$model))),  # Rejects rank deficiency or nonfinite coefficients
    "A waiting-time age-interaction model was rank deficient."  # Explains an invalid waiting-time comparison
  )  # Finishes checking the waiting-time model
  robust_vcov <- sandwich::vcovCL(  # Calculates covariance clustered across both age outcomes within sub-ICB
    fit_record$model,  # Supplies the fitted joint linear model
    cluster = model_data$sicbl_code_hcode,  # Clusters all child and adult records from the same area
    type = "HC1"  # Uses the same heteroskedasticity correction as the separate models
  )  # Finishes calculating clustered covariance
  comparison <- summarise_age_slope_comparison(  # Calculates formal and response-scale contrasts
    fit_record$model, robust_vcov, model_data, "Waiting-time OLS"  # Supplies the fitted model, covariance, sample, and model family
  )  # Finishes summarising the waiting-time comparison
  comparison %>%  # Starts with calculated interaction and marginal fields
    mutate(  # Adds stable identifiers, definitions, samples, and warnings
      comparison_id = paste0(  # Creates one stable identifier per adjustment specification
        "waiting_time_",  # Records the waiting-time indicator family
        if_else(adjusted, "population_adjusted", "period_adjusted")  # Records the selected adjustment level
      ),  # Finishes creating the comparison identifier
      indicator_id = "waiting_time",  # Records the indicator family
      outcome = "Recorded referral-to-first-contact time",  # Provides the reader-facing outcome label
      specification = if_else(  # Labels the model adjustment level
        adjusted, "Population-composition adjusted", "Period-adjusted only"  # Uses the same labels as other figures
      ),  # Finishes labelling the specification
      model_family = "OLS log(days + 1)",  # Records the fitted waiting-time scale
      formal_test_scale = "Child minus adult log(days + 1) slope",  # Records the formal interaction scale
      child_outcome_definition = "ASD25a",  # Identifies the child published outcome
      adult_outcome_definition = "ASD25b",  # Identifies the adult published outcome
      child_records = sum(model_data$age_group == "Ages 0-17"),  # Counts fitted child area-quarters
      adult_records = sum(model_data$age_group == "Ages 18+"),  # Counts fitted adult area-quarters
      child_areas = n_distinct(  # Counts sub-ICBs contributing child records
        model_data$sicbl_code_hcode[model_data$age_group == "Ages 0-17"]  # Selects child areas
      ),  # Finishes counting child areas
      adult_areas = n_distinct(  # Counts sub-ICBs contributing adult records
        model_data$sicbl_code_hcode[model_data$age_group == "Ages 18+"]  # Selects adult areas
      ),  # Finishes counting adult areas
      joint_records = nrow(model_data),  # Counts all stacked fitted records
      parent_icbs = n_distinct(model_data$icb_code),  # Counts contributing parent ICBs
      warnings = paste(fit_record$warnings, collapse = " | "),  # Records any nonfatal fitting warnings
      .before = 1  # Places model details before numerical results
    )  # Finishes adding waiting-time comparison details
}  # Finishes defining the joint waiting-time comparison

# Register the three age-stratified open-referral comparisons.
open_referral_age_comparisons <- tribble(  # Lists outcomes and child/adult analytical fields
  ~indicator_id, ~outcome, ~child_variable, ~adult_variable, ~child_definition, ~adult_definition,  # Names the six registration fields
  "prolonged_referrals", "Open referrals lasting at least 13 weeks",  # Registers the prolonged-referral comparison
  "child_prolonged_proportion_complete_case", "adult_prolonged_proportion_complete_case",  # Uses central complete-case age proportions
  "ASD16c/ASD16b", "ASD16e/ASD16d",  # Records the rounded child and adult component definitions
  "late_first_appointment", "Late first appointment",  # Registers the late-first-appointment comparison
  "child_late_published_proportion", "adult_late_published_proportion",  # Uses the published ASD19 percentages
  "ASD19e", "ASD19g",  # Records the published child and adult indicators
  "no_qualifying_contact", "No recorded qualifying care-contact appointment",  # Registers the no-recorded-contact comparison
  "child_no_contact_published_proportion", "adult_no_contact_published_proportion",  # Uses the published ASD19 percentages
  "ASD19f", "ASD19h"  # Records the published child and adult indicators
)  # Finishes registering the three open-referral comparisons

# Fit one joint child-versus-adult fractional-logit interaction model.
fit_open_referral_age_comparison <- function(data, indicator_id, outcome, child_variable, adult_variable, child_definition, adult_definition, adjusted) {  # Fits one open-referral comparison
  model_data <- bind_rows(  # Stacks child and adult proportions while retaining their original area-months
    data %>% mutate(age_group = "Ages 0-17", model_outcome = .data[[child_variable]]),  # Adds child open-referral records
    data %>% mutate(age_group = "Ages 18+", model_outcome = .data[[adult_variable]])  # Adds adult open-referral records
  ) %>%  # Passes stacked records to sample preparation
    mutate(age_group = factor(age_group, levels = age_group_levels)) %>%  # Uses adults as the model reference
    filter(!is.na(model_outcome)) %>%  # Retains records with the selected age-specific outcome
    filter(  # Retains records complete for the selected predictors
      if_all(  # Checks every required predictor
        all_of(c("imd_sd", "month", if (adjusted) age_adjustment_variables)),  # Lists exposure, month, and optional covariates
        ~ !is.na(.x)  # Requires each selected value to be observed
      )  # Finishes checking selected predictors
    ) %>%  # Passes complete records to final factor preparation
    droplevels()  # Removes month levels absent from the fitted sample
  assert_true(  # Requires every fractional outcome to lie on its valid scale
    all(model_data$model_outcome >= 0 & model_data$model_outcome <= 1),  # Rejects proportions below zero or above one
    paste("Invalid age-interaction outcome values for", indicator_id)  # Identifies the affected indicator
  )  # Finishes checking fractional outcomes
  model_formula <- if (adjusted) {  # Selects the population-composition-adjusted comparison
    model_outcome ~ age_group * (  # Allows every adjusted association to differ by age group
      imd_sd + month + pct_under18 + pct_female + pct_nonwhite + pct_urban  # Matches the two separate adjusted age models
    )  # Finishes the fully age-specific adjusted formula
  } else {  # Selects the period-adjusted-only comparison
    model_outcome ~ age_group * (imd_sd + month)  # Matches the two separate month-adjusted age models
  }  # Finishes selecting the open-referral formula
  fit_record <- fit_glm_with_warnings(  # Fits a fractional logit while retaining warnings
    model_formula,  # Supplies the joint age-interaction formula
    model_data,  # Supplies the exact fitted area-month records
    quasibinomial(link = "logit")  # Uses a logit mean with estimated dispersion
  )  # Finishes fitting the joint fractional logit
  assert_true(  # Requires a converged, identifiable, finite model
    isTRUE(fit_record$model$converged) &&  # Requires numerical convergence
      fit_record$model$rank == length(coef(fit_record$model)) &&  # Rejects rank deficiency
      all(is.finite(coef(fit_record$model))),  # Rejects nonfinite coefficients
    paste("Age-interaction model failed for", indicator_id)  # Identifies the affected indicator
  )  # Finishes checking the joint logit model
  robust_vcov <- sandwich::vcovCL(  # Calculates covariance clustered across both age outcomes within sub-ICB
    fit_record$model,  # Supplies the fitted joint fractional logit
    cluster = model_data$sicbl_code_hcode,  # Clusters all child and adult records from the same area
    type = "HC1"  # Uses the same heteroskedasticity correction as the separate models
  )  # Finishes calculating clustered covariance
  comparison <- summarise_age_slope_comparison(  # Calculates formal and response-scale contrasts
    fit_record$model, robust_vcov, model_data, "Fractional logit"  # Supplies the fitted model, covariance, sample, and family
  )  # Finishes summarising the open-referral comparison
  comparison %>%  # Starts with calculated interaction and marginal fields
    mutate(  # Adds stable identifiers, definitions, samples, and warnings
      comparison_id = paste0(  # Creates one stable identifier per indicator and adjustment level
        indicator_id, "_",  # Records the open-referral indicator family
        if_else(adjusted, "population_adjusted", "period_adjusted")  # Records the selected adjustment level
      ),  # Finishes creating the comparison identifier
      indicator_id = indicator_id,  # Records the indicator family
      outcome = outcome,  # Provides the reader-facing outcome label
      specification = if_else(  # Labels the model adjustment level
        adjusted, "Population-composition adjusted", "Period-adjusted only"  # Uses the same labels as other figures
      ),  # Finishes labelling the specification
      model_family = "Fractional logit",  # Records the fitted open-referral model family
      formal_test_scale = "Child minus adult log-odds slope",  # Records the formal interaction scale
      child_outcome_definition = child_definition,  # Identifies the child outcome definition
      adult_outcome_definition = adult_definition,  # Identifies the adult outcome definition
      child_records = sum(model_data$age_group == "Ages 0-17"),  # Counts fitted child area-months
      adult_records = sum(model_data$age_group == "Ages 18+"),  # Counts fitted adult area-months
      child_areas = n_distinct(  # Counts sub-ICBs contributing child records
        model_data$sicbl_code_hcode[model_data$age_group == "Ages 0-17"]  # Selects child areas
      ),  # Finishes counting child areas
      adult_areas = n_distinct(  # Counts sub-ICBs contributing adult records
        model_data$sicbl_code_hcode[model_data$age_group == "Ages 18+"]  # Selects adult areas
      ),  # Finishes counting adult areas
      joint_records = nrow(model_data),  # Counts all stacked fitted records
      parent_icbs = n_distinct(model_data$icb_code),  # Counts contributing parent ICBs
      warnings = paste(fit_record$warnings, collapse = " | "),  # Records any nonfatal fitting warnings
      .before = 1  # Places model details before numerical results
    )  # Finishes adding open-referral comparison details
}  # Finishes defining the joint open-referral comparison

# Fit period-adjusted and population-composition-adjusted waiting-time comparisons.
waiting_age_comparisons <- bind_rows(  # Combines the two waiting-time interaction specifications
  fit_waiting_age_comparison(quarter_data, adjusted = FALSE),  # Fits the period-adjusted comparison
  fit_waiting_age_comparison(quarter_data, adjusted = TRUE)  # Fits the population-composition-adjusted comparison
)  # Finishes fitting waiting-time comparisons

# Fit both comparison specifications for every open-referral indicator.
open_referral_comparisons <- pmap_dfr(  # Repeats the joint fitting procedure across three indicator families
  open_referral_age_comparisons,  # Supplies the registered child and adult outcome fields
  function(indicator_id, outcome, child_variable, adult_variable, child_definition, adult_definition) {  # Receives one registered indicator
    bind_rows(  # Combines period-adjusted and population-adjusted results
      fit_open_referral_age_comparison(  # Fits the period-adjusted indicator comparison
        month_data, indicator_id, outcome, child_variable, adult_variable,  # Supplies data, identifiers, and analytical fields
        child_definition, adult_definition, adjusted = FALSE  # Supplies definitions and selects period adjustment only
      ),  # Finishes the period-adjusted comparison
      fit_open_referral_age_comparison(  # Fits the population-composition-adjusted indicator comparison
        month_data, indicator_id, outcome, child_variable, adult_variable,  # Supplies data, identifiers, and analytical fields
        child_definition, adult_definition, adjusted = TRUE  # Supplies definitions and selects the adjusted model
      )  # Finishes the population-adjusted comparison
    )  # Finishes combining one indicator's two comparisons
  }  # Finishes defining the repeated indicator fitting step
)  # Finishes fitting open-referral comparisons

# Combine all eight comparisons and adjust P values within each model specification.
age_slope_comparisons <- bind_rows(  # Places waiting time before the three open-referral concepts
  waiting_age_comparisons, open_referral_comparisons  # Supplies all four indicators under two adjustment levels
) %>%  # Passes the eight results to multiplicity adjustment
  group_by(specification) %>%  # Defines one four-indicator family within each adjustment specification
  mutate(interaction_p_holm = p.adjust(interaction_p_value, method = "holm")) %>%  # Controls family-wise error across four indicators
  ungroup()  # Returns an ordinary result table

# List the exact eight formal comparisons in reporting order.
expected_comparison_ids <- c(  # Protects against missing, duplicated, or unintended models
  "waiting_time_period_adjusted", "waiting_time_population_adjusted",  # Lists the two waiting-time comparisons
  "prolonged_referrals_period_adjusted", "prolonged_referrals_population_adjusted",  # Lists the two prolonged-referral comparisons
  "late_first_appointment_period_adjusted", "late_first_appointment_population_adjusted",  # Lists the two late-appointment comparisons
  "no_qualifying_contact_period_adjusted", "no_qualifying_contact_population_adjusted"  # Lists the two no-contact comparisons
)  # Finishes listing the planned comparisons

# Require the complete fixed comparison set in its intended order.
assert_true(  # Checks result identity and order
  identical(age_slope_comparisons$comparison_id, expected_comparison_ids),  # Requires each planned comparison exactly once
  "The age-slope interaction result set is incomplete or out of order."  # Explains a changed comparison set
)  # Finishes checking result identity

# Require finite, ordered estimates, valid P values, and warning-free fits.
assert_true(  # Checks numerical and sample validity of all eight comparisons
  nrow(age_slope_comparisons) == 8L &&  # Requires four indicators under two specifications
    all(is.finite(age_slope_comparisons$child_to_adult_effect_ratio)) &&  # Requires finite exponentiated interactions
    all(age_slope_comparisons$effect_ratio_conf_low <= age_slope_comparisons$child_to_adult_effect_ratio) &&  # Requires lower limits below estimates
    all(age_slope_comparisons$child_to_adult_effect_ratio <= age_slope_comparisons$effect_ratio_conf_high) &&  # Requires estimates below upper limits
    all(age_slope_comparisons$interaction_p_value >= 0 & age_slope_comparisons$interaction_p_value <= 1) &&  # Requires valid nominal P values
    all(age_slope_comparisons$interaction_p_holm >= age_slope_comparisons$interaction_p_value) &&  # Requires Holm P values no smaller than nominal values
    all(age_slope_comparisons$joint_areas == 106L) &&  # Requires all 106 sub-ICBs in each joint comparison
    all(age_slope_comparisons$parent_icbs == 42L) &&  # Requires all 42 parent ICBs
    !any(nzchar(age_slope_comparisons$warnings)),  # Requires every joint fit to be warning-free
  "An age-slope interaction result failed validity checks."  # Explains an invalid comparison result
)  # Finishes checking all comparison results

# Read the separate-model coefficients used in the existing waiting-time results.
primary_coefficients <- read_csv(  # Imports robust coefficients from all six waiting-time models
  file.path(config$log_dir, "primary_model_coefficients.csv"),  # Uses the stage 05 coefficient record
  show_col_types = FALSE,  # Keeps the run output free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading waiting-time coefficients

# Read the separate-model coefficients used in the existing open-referral results.
backlog_coefficients <- read_csv(  # Imports robust coefficients from all 48 open-referral models
  file.path(config$log_dir, "backlog_model_coefficients.csv"),  # Uses the stage 06 coefficient record
  show_col_types = FALSE,  # Keeps the run output free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading open-referral coefficients

# Express each joint-model child and adult deprivation slope as a comparison row.
joint_slope_rows <- bind_rows(  # Creates 16 rows across eight comparisons and two age groups
  age_slope_comparisons %>% transmute(  # Starts with joint child slopes
    comparison_id, age_group = "Ages 0-17", joint_slope = child_link_slope  # Records child slopes by comparison
  ),  # Finishes child slope rows
  age_slope_comparisons %>% transmute(  # Starts with joint adult slopes
    comparison_id, age_group = "Ages 18+", joint_slope = adult_link_slope  # Records adult slopes by comparison
  )  # Finishes adult slope rows
)  # Finishes combining joint slopes

# Map the four separate waiting-time slopes to their joint comparison identifiers.
separate_waiting_slopes <- primary_coefficients %>%  # Starts with all waiting-time coefficient rows
  filter(  # Retains age-specific standardised-IMD coefficients
    term == "imd_sd",  # Selects the deprivation coefficient
    model_id %in% c(  # Selects child and adult models under both adjustment levels
      "asd25_child_unadjusted", "asd25_child_adjusted",  # Lists child waiting-time models
      "asd25_adult_unadjusted", "asd25_adult_adjusted"  # Lists adult waiting-time models
    )  # Finishes listing the four separate models
  ) %>%  # Passes separate slopes to joint-comparison labels
  transmute(  # Creates common comparison, age, and slope fields
    comparison_id = case_when(  # Maps separate model identifiers to joint specifications
      grepl("unadjusted", model_id) ~ "waiting_time_period_adjusted",  # Maps quarter-adjusted models
      TRUE ~ "waiting_time_population_adjusted"  # Maps population-composition-adjusted models
    ),  # Finishes mapping waiting-time specifications
    age_group = if_else(grepl("child", model_id), "Ages 0-17", "Ages 18+"),  # Identifies the fitted age group
    separate_slope = estimate  # Retains the separate fitted IMD coefficient
  )  # Finishes preparing separate waiting-time slopes

# Map the 12 separate open-referral slopes to their joint comparison identifiers.
separate_open_referral_slopes <- backlog_coefficients %>%  # Starts with all open-referral coefficient rows
  filter(  # Retains central equal-area age-specific IMD coefficients
    term == "imd_sd",  # Selects the deprivation coefficient
    grepl("^(child|adult)_(prolonged|late_published|no_contact_published)_", model_id),  # Selects the six age-specific outcome families
    grepl("_equal_area$", model_id)  # Retains the established equal-area models
  ) %>%  # Passes separate slopes to joint-comparison labels
  transmute(  # Creates common comparison, age, and slope fields
    indicator_id = case_when(  # Maps model identifiers to indicator families
      grepl("prolonged", model_id) ~ "prolonged_referrals",  # Maps prolonged-referral models
      grepl("late_published", model_id) ~ "late_first_appointment",  # Maps late-first-appointment models
      TRUE ~ "no_qualifying_contact"  # Maps no-recorded-contact models
    ),  # Finishes mapping indicator families
    specification_id = if_else(  # Maps adjustment status to comparison identifiers
      grepl("_unadjusted_", model_id), "period_adjusted", "population_adjusted"  # Distinguishes period-only and adjusted models
    ),  # Finishes mapping adjustment status
    comparison_id = paste(indicator_id, specification_id, sep = "_"),  # Builds the joint comparison identifier
    age_group = if_else(grepl("^child_", model_id), "Ages 0-17", "Ages 18+"),  # Identifies the fitted age group
    separate_slope = estimate  # Retains the separate fitted IMD coefficient
  ) %>%  # Passes mapped rows to final field selection
  select(comparison_id, age_group, separate_slope)  # Retains only fields needed for reconciliation

# Reconcile every joint child and adult slope with the established separate models.
slope_reconciliation <- joint_slope_rows %>%  # Starts with 16 joint-model slopes
  left_join(  # Adds the corresponding separate-model slope
    bind_rows(separate_waiting_slopes, separate_open_referral_slopes),  # Supplies all 16 established age-specific slopes
    by = c("comparison_id", "age_group")  # Matches comparison specification and age group
  )  # Finishes joining separate slopes

# Stop if the joint interaction formulation changes any existing age-specific slope.
assert_true(  # Checks complete and exact slope reproduction
  nrow(slope_reconciliation) == 16L &&  # Requires eight comparisons by two age groups
    !anyNA(slope_reconciliation) &&  # Requires every joint slope to find a separate counterpart
    max(abs(slope_reconciliation$joint_slope - slope_reconciliation$separate_slope)) < 1e-10,  # Requires numerical agreement to floating-point tolerance
  "Joint interaction models did not reproduce separate age slopes."  # Explains a changed established slope
)  # Finishes checking slope reconciliation

# Save the formal interaction estimates and interpretable response-scale contrasts.
write_csv(  # Writes one row for each indicator and adjustment specification
  age_slope_comparisons,  # Supplies formal tests, marginal contrasts, samples, and warnings
  file.path(config$output_dir, "age_slope_comparison_results.csv"),  # Uses the analysis-results directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving formal age-slope comparisons

# Confirm completion of the formal child-versus-adult comparisons.
message("Formal child-versus-adult slope comparisons complete")  # Reports successful completion in the run output
