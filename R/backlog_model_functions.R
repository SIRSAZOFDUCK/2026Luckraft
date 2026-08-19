# Define the 15 fixed all-age and age-stratified open-referral specifications.
backlog_specifications <- tribble(  # Creates the central specification table shared by models, sensitivities, and diagnostics
  ~specification_id, ~outcome, ~proportion_variable, ~numerator_variable,  # Names the model identifier, label, outcome, and numerator fields
  ~denominator_variable, ~suppression_handling,  # Names the denominator and disclosure-handling fields
  "prolonged", "Prolonged open-referral burden", "prolonged_proportion",  # Defines the observed prolonged-backlog outcome
  "prolonged_numerator", "prolonged_denominator", "Observed counts",  # Supplies its numerator, denominator, and handling
  "late_s0", "Late first appointment", "late_proportion_s0",  # Defines the lower late-contact scenario
  "late_numerator_s0", "late_denominator", "Suppressed numerator set to 0",  # Supplies its numerator, denominator, and handling
  "late_s2", "Late first appointment", "late_proportion_s2",  # Defines the midpoint late-contact scenario
  "late_numerator_s2", "late_denominator", "Suppressed numerator set to 2",  # Supplies its numerator, denominator, and handling
  "late_s4", "Late first appointment", "late_proportion_s4",  # Defines the upper late-contact scenario
  "late_numerator_s4", "late_denominator", "Suppressed numerator set to 4",  # Supplies its numerator, denominator, and handling
  "late_complete_case", "Late first appointment", "late_proportion_complete_case",  # Defines complete-case late contact
  "late_numerator_complete_case", "late_denominator", "Outcome-specific complete case",  # Supplies its numerator, denominator, and handling
  "no_contact_s0", "No recorded qualifying contact", "no_contact_proportion_s0",  # Defines the lower no-contact scenario
  "no_contact_numerator_s0", "no_contact_denominator", "Suppressed numerator set to 0",  # Supplies its numerator, denominator, and handling
  "no_contact_s2", "No recorded qualifying contact", "no_contact_proportion_s2",  # Defines the midpoint no-contact scenario
  "no_contact_numerator_s2", "no_contact_denominator", "Suppressed numerator set to 2",  # Supplies its numerator, denominator, and handling
  "no_contact_s4", "No recorded qualifying contact", "no_contact_proportion_s4",  # Defines the upper no-contact scenario
  "no_contact_numerator_s4", "no_contact_denominator", "Suppressed numerator set to 4",  # Supplies its numerator, denominator, and handling
  "no_contact_complete_case", "No recorded qualifying contact", "no_contact_proportion_complete_case",  # Defines complete-case no contact
  "no_contact_numerator_complete_case", "no_contact_denominator", "Outcome-specific complete case",  # Supplies its numerator, denominator, and handling
  "child_prolonged", "Ages 0-17: open referrals lasting at least 13 weeks", "child_prolonged_proportion_complete_case",  # Defines the central complete-case child prolonged-referral outcome
  "child_prolonged_numerator_complete_case", "child_prolonged_denominator", "Rounded component counts; complete case",  # Supplies its rounded components and handling
  "child_late_published", "Ages 0-17: late first appointment", "child_late_published_proportion",  # Defines the central published child late-contact outcome
  "child_late_numerator_complete_case", "child_late_denominator", "Published ASD19e percentage; complete case",  # Supplies matching rounded components only to define availability
  "child_no_contact_published", "Ages 0-17: no recorded qualifying contact", "child_no_contact_published_proportion",  # Defines the central published child no-contact outcome
  "child_no_contact_numerator_complete_case", "child_no_contact_denominator", "Published ASD19f percentage; complete case",  # Supplies matching rounded components only to define availability
  "adult_prolonged", "Ages 18+: open referrals lasting at least 13 weeks", "adult_prolonged_proportion_complete_case",  # Defines the central complete-case adult prolonged-referral outcome
  "adult_prolonged_numerator_complete_case", "adult_prolonged_denominator", "Rounded component counts; complete case",  # Supplies its rounded components and handling
  "adult_late_published", "Ages 18+: late first appointment", "adult_late_published_proportion",  # Defines the central published adult late-contact outcome
  "adult_late_numerator_complete_case", "adult_late_denominator", "Published ASD19g percentage; complete case",  # Supplies matching rounded components only to define availability
  "adult_no_contact_published", "Ages 18+: no recorded qualifying contact", "adult_no_contact_published_proportion",  # Defines the central published adult no-contact outcome
  "adult_no_contact_numerator_complete_case", "adult_no_contact_denominator", "Published ASD19h percentage; complete case"  # Supplies matching rounded components only to define availability
)  # Finishes defining the 15 central open-referral specifications

# Define 22 rounded-count alternatives used only as age-stratified sensitivities.
age_backlog_sensitivity_specifications <- tribble(  # Creates disclosure variants for six secondary outcomes
  ~specification_id, ~outcome, ~proportion_variable, ~numerator_variable,  # Names the model identifier, label, outcome, and numerator fields
  ~denominator_variable, ~suppression_handling,  # Names the denominator and disclosure-handling fields
  "child_prolonged_s0", "Ages 0-17: open referrals lasting at least 13 weeks", "child_prolonged_proportion_s0",  # Defines the lower child prolonged-referral scenario
  "child_prolonged_numerator_s0", "child_prolonged_denominator", "Suppressed numerator set to 0",  # Supplies its rounded components and handling
  "child_prolonged_s2", "Ages 0-17: open referrals lasting at least 13 weeks", "child_prolonged_proportion_s2",  # Defines the midpoint child prolonged-referral scenario
  "child_prolonged_numerator_s2", "child_prolonged_denominator", "Suppressed numerator set to 2",  # Supplies its rounded components and handling
  "child_prolonged_s4", "Ages 0-17: open referrals lasting at least 13 weeks", "child_prolonged_proportion_s4",  # Defines the upper child prolonged-referral scenario
  "child_prolonged_numerator_s4", "child_prolonged_denominator", "Suppressed numerator set to 4",  # Supplies its rounded components and handling
  "child_late_s0", "Ages 0-17: late first appointment", "child_late_proportion_s0",  # Defines the lower child late-contact scenario
  "child_late_numerator_s0", "child_late_denominator", "Suppressed numerator set to 0",  # Supplies its rounded components and handling
  "child_late_s2", "Ages 0-17: late first appointment", "child_late_proportion_s2",  # Defines the midpoint child late-contact scenario
  "child_late_numerator_s2", "child_late_denominator", "Suppressed numerator set to 2",  # Supplies its rounded components and handling
  "child_late_s4", "Ages 0-17: late first appointment", "child_late_proportion_s4",  # Defines the upper child late-contact scenario
  "child_late_numerator_s4", "child_late_denominator", "Suppressed numerator set to 4",  # Supplies its rounded components and handling
  "child_late_count_complete_case", "Ages 0-17: late first appointment", "child_late_proportion_complete_case",  # Defines complete-case child late contact from rounded counts
  "child_late_numerator_complete_case", "child_late_denominator", "Rounded component counts; complete case",  # Supplies its rounded components and handling
  "child_no_contact_s0", "Ages 0-17: no recorded qualifying contact", "child_no_contact_proportion_s0",  # Defines the lower child no-contact scenario
  "child_no_contact_numerator_s0", "child_no_contact_denominator", "Suppressed numerator set to 0",  # Supplies its rounded components and handling
  "child_no_contact_s2", "Ages 0-17: no recorded qualifying contact", "child_no_contact_proportion_s2",  # Defines the midpoint child no-contact scenario
  "child_no_contact_numerator_s2", "child_no_contact_denominator", "Suppressed numerator set to 2",  # Supplies its rounded components and handling
  "child_no_contact_s4", "Ages 0-17: no recorded qualifying contact", "child_no_contact_proportion_s4",  # Defines the upper child no-contact scenario
  "child_no_contact_numerator_s4", "child_no_contact_denominator", "Suppressed numerator set to 4",  # Supplies its rounded components and handling
  "child_no_contact_count_complete_case", "Ages 0-17: no recorded qualifying contact", "child_no_contact_proportion_complete_case",  # Defines complete-case child no contact from rounded counts
  "child_no_contact_numerator_complete_case", "child_no_contact_denominator", "Rounded component counts; complete case",  # Supplies its rounded components and handling
  "adult_prolonged_s0", "Ages 18+: open referrals lasting at least 13 weeks", "adult_prolonged_proportion_s0",  # Defines the lower adult prolonged-referral scenario
  "adult_prolonged_numerator_s0", "adult_prolonged_denominator", "Suppressed numerator set to 0",  # Supplies its rounded components and handling
  "adult_prolonged_s2", "Ages 18+: open referrals lasting at least 13 weeks", "adult_prolonged_proportion_s2",  # Defines the midpoint adult prolonged-referral scenario
  "adult_prolonged_numerator_s2", "adult_prolonged_denominator", "Suppressed numerator set to 2",  # Supplies its rounded components and handling
  "adult_prolonged_s4", "Ages 18+: open referrals lasting at least 13 weeks", "adult_prolonged_proportion_s4",  # Defines the upper adult prolonged-referral scenario
  "adult_prolonged_numerator_s4", "adult_prolonged_denominator", "Suppressed numerator set to 4",  # Supplies its rounded components and handling
  "adult_late_s0", "Ages 18+: late first appointment", "adult_late_proportion_s0",  # Defines the lower adult late-contact scenario
  "adult_late_numerator_s0", "adult_late_denominator", "Suppressed numerator set to 0",  # Supplies its rounded components and handling
  "adult_late_s2", "Ages 18+: late first appointment", "adult_late_proportion_s2",  # Defines the midpoint adult late-contact scenario
  "adult_late_numerator_s2", "adult_late_denominator", "Suppressed numerator set to 2",  # Supplies its rounded components and handling
  "adult_late_s4", "Ages 18+: late first appointment", "adult_late_proportion_s4",  # Defines the upper adult late-contact scenario
  "adult_late_numerator_s4", "adult_late_denominator", "Suppressed numerator set to 4",  # Supplies its rounded components and handling
  "adult_late_count_complete_case", "Ages 18+: late first appointment", "adult_late_proportion_complete_case",  # Defines complete-case adult late contact from rounded counts
  "adult_late_numerator_complete_case", "adult_late_denominator", "Rounded component counts; complete case",  # Supplies its rounded components and handling
  "adult_no_contact_s0", "Ages 18+: no recorded qualifying contact", "adult_no_contact_proportion_s0",  # Defines the lower adult no-contact scenario
  "adult_no_contact_numerator_s0", "adult_no_contact_denominator", "Suppressed numerator set to 0",  # Supplies its rounded components and handling
  "adult_no_contact_s2", "Ages 18+: no recorded qualifying contact", "adult_no_contact_proportion_s2",  # Defines the midpoint adult no-contact scenario
  "adult_no_contact_numerator_s2", "adult_no_contact_denominator", "Suppressed numerator set to 2",  # Supplies its rounded components and handling
  "adult_no_contact_s4", "Ages 18+: no recorded qualifying contact", "adult_no_contact_proportion_s4",  # Defines the upper adult no-contact scenario
  "adult_no_contact_numerator_s4", "adult_no_contact_denominator", "Suppressed numerator set to 4",  # Supplies its rounded components and handling
  "adult_no_contact_count_complete_case", "Ages 18+: no recorded qualifying contact", "adult_no_contact_proportion_complete_case",  # Defines complete-case adult no contact from rounded counts
  "adult_no_contact_numerator_complete_case", "adult_no_contact_denominator", "Rounded component counts; complete case"  # Supplies its rounded components and handling
)  # Finishes defining the 22 age-stratified sensitivity specifications

# Fit one equal-area or person-count-weighted backlog model.
fit_backlog_model <- function(data, specification_id, outcome, proportion_variable, numerator_variable, denominator_variable, suppression_handling, adjusted, weighting, exposure_variable = "imd_sd", exposure_label = "Overall IMD per 1 SD", period_variable = "month", include_period = TRUE, time_basis = "Twelve monthly cross-sections", model_suffix = NULL) {  # Defines the shared backlog model procedure
  assert_true(  # Restricts weighting to the two implemented estimands
    length(weighting) == 1L && weighting %in% c("equal_area", "person_count"),  # Requires equal-area or person-count weighting
    paste("Unsupported backlog weighting for", specification_id)  # Identifies the affected specification
  )  # Finishes checking the weighting choice
  predictors <- c(  # Lists fields required by the selected specification
    exposure_variable,  # Includes the requested deprivation exposure
    if (include_period) period_variable,  # Includes calendar period when requested
    if (adjusted) c("pct_under18", "pct_female", "pct_nonwhite", "pct_urban")  # Includes four composition covariates when adjusted
  )  # Finishes listing model predictors
  model_data <- data %>%  # Starts with all supplied area-period records
    filter(  # Retains records with complete outcome counts and proportion
      !is.na(.data[[proportion_variable]]),  # Requires the selected backlog proportion
      !is.na(.data[[numerator_variable]]),  # Requires its selected numerator
      !is.na(.data[[denominator_variable]])  # Requires its selected denominator
    ) %>%  # Passes outcome-complete records to predictor filtering
    filter(if_all(all_of(predictors), ~ !is.na(.x))) %>%  # Retains records complete for every selected predictor
    droplevels() %>%  # Removes period levels absent from a restricted sample
    mutate(  # Gives selected fields common model names
      model_outcome = .data[[proportion_variable]],  # Records the fractional outcome
      model_success = .data[[numerator_variable]],  # Records the numerator count
      model_denominator = .data[[denominator_variable]],  # Records the denominator count
      model_failure = model_denominator - model_success  # Calculates the complementary count
    )  # Finishes preparing backlog model fields
  assert_true(  # Checks count and proportion inputs before fitting
    all(model_data$model_denominator > 0) &&  # Requires positive denominators
      all(model_data$model_success >= 0) &&  # Requires nonnegative numerator counts
      all(model_data$model_failure >= 0) &&  # Requires numerators no greater than denominators
      all(model_data$model_outcome >= 0 & model_data$model_outcome <= 1),  # Requires fractional outcomes between zero and one
    paste("Invalid backlog inputs for", specification_id)  # Identifies the affected specification
  )  # Finishes checking model inputs
  model_id <- paste(  # Creates a stable identifier from the fitted choices
    c(specification_id, if_else(adjusted, "adjusted", "unadjusted"), weighting, model_suffix),  # Lists outcome, adjustment, weighting, and optional sensitivity suffix
    collapse = "_"  # Separates identifier components with underscores
  )  # Finishes creating the model identifier
  predictor_text <- paste(predictors, collapse = " + ")  # Builds the right-hand side of the model formula
  if (weighting == "equal_area") {  # Selects the equal-area fractional-response estimand
    model_formula <- as.formula(paste("model_outcome ~", predictor_text))  # Models each area-period proportion with equal observation weight
  } else {  # Selects the person-count-weighted estimand
    model_formula <- as.formula(  # Builds the grouped success-failure formula
      paste("cbind(model_success, model_failure) ~", predictor_text)  # Uses published numerator and complementary counts
    )  # Finishes the grouped-count formula
  }  # Finishes selecting the backlog formula
  fit_record <- fit_glm_with_warnings(  # Fits the quasibinomial logit while retaining warnings
    model_formula,  # Supplies the selected equal-area or grouped-count formula
    model_data,  # Supplies the exact complete analytical rows
    quasibinomial(link = "logit")  # Uses a logit mean with estimated dispersion
  )  # Finishes fitting the backlog model
  assert_true(  # Checks numerical convergence and fitted coefficients
    isTRUE(fit_record$model$converged) &&  # Requires the fitting algorithm to converge
      !anyNA(coef(fit_record$model)) &&  # Rejects missing coefficients
      all(is.finite(coef(fit_record$model))),  # Rejects infinite coefficients
    paste("Backlog model failed convergence:", model_id)  # Identifies the affected model
  )  # Finishes checking model convergence
  robust_record <- clustered_model_coefficients(  # Calculates sub-ICB-clustered coefficient inference
    fit_record$model,  # Supplies the fitted quasibinomial model
    model_data,  # Supplies the exact fitted rows and cluster identifiers
    "sicbl_code_hcode",  # Clusters repeated periods within sub-ICBs
    model_id  # Labels every coefficient row
  )  # Finishes calculating robust coefficient inference
  averaging_weights <- if (weighting == "person_count") {  # Selects weights for averaging marginal differences
    model_data$model_denominator  # Gives larger published denominators greater influence
  } else {  # Handles the equal-area estimand
    rep(1, nrow(model_data))  # Gives every fitted area-period equal influence
  }  # Finishes setting marginal-effect weights
  marginal_result <- average_logit_marginal_difference(  # Calculates the response-scale deprivation contrast
    fit_record$model, robust_record$vcov, model_data,  # Supplies the fitted model, robust covariance, and exact sample
    exposure = exposure_variable,  # Selects the fitted deprivation coefficient
    averaging_weights = averaging_weights  # Applies equal-area or denominator-weighted averaging
  )  # Finishes calculating the average marginal difference
  fitted_probabilities <- fitted(fit_record$model)  # Extracts fitted probabilities for boundary checks
  model_summary <- summary(fit_record$model)  # Calculates the quasibinomial dispersion once
  model_result <- marginal_result %>%  # Starts with the robust average marginal difference
    mutate(  # Adds model definition, sample, validity, and fitting details
      model_id = model_id,  # Records the stable model identifier
      specification_id = specification_id,  # Records the backlog outcome specification
      outcome = outcome,  # Records the public-health outcome label
      specification = if_else(adjusted, "Adjusted", "Unadjusted"),  # Records the adjustment set
      model_weighting = if_else(  # Describes the fitted estimand
        weighting == "equal_area",  # Identifies the equal-area formula
        "Equal-area fractional logit",  # Labels equal-area fractional-response fitting
        "Person-count-weighted quasibinomial"  # Labels grouped-count fitting
      ),  # Finishes describing model weighting
      exposure = exposure_label,  # Describes the deprivation contrast
      time_basis = time_basis,  # Records the period structure of the fitted data
      period_adjustment = if_else(include_period, period_variable, "None"),  # Records categorical period adjustment
      suppression_handling = suppression_handling,  # Records observed or assigned numerator handling
      observations = nrow(model_data),  # Counts fitted area-period observations
      areas = n_distinct(model_data$sicbl_code_hcode),  # Counts contributing sub-ICBs
      parent_icbs = n_distinct(model_data$icb_code),  # Counts contributing parent ICBs
      denominator_total = sum(model_data$model_denominator),  # Sums published denominators across fitted rows
      boundary_outcomes = sum(model_data$model_outcome %in% c(0, 1)),  # Counts observed proportions at zero or one
      near_boundary_fitted = sum(fitted_probabilities < 1e-6 | fitted_probabilities > 1 - 1e-6),  # Counts fitted probabilities near zero or one
      dispersion = model_summary$dispersion,  # Records estimated quasibinomial dispersion
      converged = fit_record$model$converged,  # Records numerical convergence
      warnings = paste(fit_record$warnings, collapse = " | "),  # Records any nonfatal fitting warnings
      .before = 1  # Places model details before marginal-effect fields
    )  # Finishes the backlog model result row
  list(  # Returns only components used by main models, sensitivities, or diagnostics
    result = model_result,  # Supplies the interpretable model summary
    coefficients = robust_record$coefficients,  # Supplies all cluster-robust coefficient rows
    model = fit_record$model,  # Supplies the fitted quasibinomial model
    model_data = model_data  # Supplies the exact fitted analytical rows
  )  # Finishes the backlog model record
}  # Finishes defining the backlog model procedure
