# Fit one linear model while retaining any nonfatal warnings.
fit_lm_with_warnings <- function(formula, data, weights = NULL) {  # Defines a common linear-model fit record
  warning_messages <- character()  # Starts an empty record of warning messages
  fitted_model <- withCallingHandlers(  # Fits the model while intercepting warnings
    if (is.null(weights)) {  # Distinguishes equal-weight from weighted specifications
      lm(formula = formula, data = data)  # Fits the unweighted linear model
    } else {  # Handles a supplied observation-weight vector
      weighted_data <- data  # Copies the exact model rows before adding weights
      weighted_data$.analysis_weights <- weights  # Binds each weight to its corresponding model row
      lm(  # Fits the weighted linear model
        formula = formula,  # Uses the supplied model formula
        data = weighted_data,  # Uses rows with the bound weight column
        weights = .analysis_weights  # Applies the supplied observation weights
      )  # Finishes the weighted linear-model fit
    },  # Finishes choosing the unweighted or weighted fit
    warning = function(warning_condition) {  # Handles each warning raised during fitting
      warning_messages <<- c(warning_messages, conditionMessage(warning_condition))  # Appends the warning text to the fit record
      invokeRestart("muffleWarning")  # Prevents the recorded warning from being printed repeatedly
    }  # Finishes handling one warning
  )  # Finishes fitting the linear model
  list(  # Returns the fitted model and its unique warnings
    model = fitted_model,  # Supplies the fitted linear-model object
    warnings = unique(warning_messages)  # Supplies each warning message once
  )  # Finishes the linear-model fit record
}  # Finishes defining warning-aware linear-model fitting

# Calculate coefficient inference using cluster-robust covariance.
clustered_model_coefficients <- function(model, model_data, cluster_variable, model_id) {  # Defines clustered coefficient summaries
  robust_vcov <- sandwich::vcovCL(  # Calculates the finite-sample cluster-robust covariance matrix
    model,  # Supplies the fitted regression model
    cluster = model_data[[cluster_variable]],  # Supplies one cluster identifier per fitted row
    type = "HC1"  # Applies the HC1 finite-sample adjustment
  )  # Finishes calculating robust covariance
  cluster_count <- n_distinct(model_data[[cluster_variable]])  # Counts independent clusters in the fitted sample
  inference_df <- cluster_count - 1L  # Uses clusters minus one as conservative t degrees of freedom
  critical_value <- qt(0.975, df = inference_df)  # Calculates the two-sided 95% t critical value
  estimates <- coef(model)  # Extracts coefficients in fitted model-matrix order
  standard_errors <- sqrt(diag(robust_vcov))  # Extracts cluster-robust standard errors
  coefficient_table <- tibble(  # Builds one robust-inference row per fitted coefficient
    model_id = model_id,  # Records the model identifier
    term = names(estimates),  # Records the fitted coefficient name
    estimate = as.numeric(estimates),  # Records the coefficient estimate
    standard_error = as.numeric(standard_errors),  # Records its cluster-robust standard error
    conf_low = estimate - critical_value * standard_error,  # Calculates the lower 95% confidence limit
    conf_high = estimate + critical_value * standard_error,  # Calculates the upper 95% confidence limit
    statistic = estimate / standard_error,  # Calculates the robust t statistic
    p_value = 2 * pt(abs(statistic), df = inference_df, lower.tail = FALSE),  # Calculates the two-sided cluster-based p value
    inference_df = inference_df,  # Records the degrees of freedom
    clusters = cluster_count  # Records the number of independent clusters
  )  # Finishes the robust coefficient table
  list(  # Returns coefficient summaries and covariance for later calculations
    coefficients = coefficient_table,  # Supplies the tidy robust-inference table
    vcov = robust_vcov  # Supplies the full robust covariance matrix
  )  # Finishes the clustered-inference record
}  # Finishes defining clustered coefficient inference

# Fit one generalised linear model while retaining any nonfatal warnings.
fit_glm_with_warnings <- function(formula, data, family) {  # Defines a common generalised-linear-model fit record
  warning_messages <- character()  # Starts an empty record of warning messages
  fitted_model <- withCallingHandlers(  # Fits the model while intercepting warnings
    glm(formula = formula, data = data, family = family),  # Fits the supplied generalised linear model
    warning = function(warning_condition) {  # Handles each warning raised during fitting
      warning_messages <<- c(warning_messages, conditionMessage(warning_condition))  # Appends the warning text to the fit record
      invokeRestart("muffleWarning")  # Prevents the recorded warning from being printed repeatedly
    }  # Finishes handling one warning
  )  # Finishes fitting the generalised linear model
  list(  # Returns the fitted model and its unique warnings
    model = fitted_model,  # Supplies the fitted generalised-linear-model object
    warnings = unique(warning_messages)  # Supplies each warning message once
  )  # Finishes the generalised-linear-model fit record
}  # Finishes defining warning-aware generalised-linear-model fitting

# Calculate an average marginal percentage-point difference from a logit model.
average_logit_marginal_difference <- function(model, robust_vcov, model_data, exposure = "imd_sd", averaging_weights = NULL) {  # Defines the response-scale deprivation contrast
  model_matrix <- model.matrix(model)  # Extracts the fitted model matrix in coefficient order
  coefficients <- coef(model)  # Extracts the fitted coefficient vector
  assert_true(  # Checks that the requested exposure was fitted
    exposure %in% names(coefficients),  # Requires one coefficient with the requested exposure name
    paste("Exposure absent from logit model:", exposure)  # Identifies the missing exposure
  )  # Finishes checking the exposure coefficient
  if (is.null(averaging_weights)) {  # Handles equal-area averaging
    averaging_weights <- rep(1, nrow(model_data))  # Gives every fitted area-period equal influence
  }  # Finishes setting default averaging weights
  assert_true(  # Checks weights used to average observation-level effects
    length(averaging_weights) == nrow(model_data) &&  # Requires one weight per fitted row
      all(is.finite(averaging_weights)) &&  # Rejects missing or infinite weights
      all(averaging_weights > 0),  # Requires strictly positive averaging weights
    "Marginal-effect averaging weights are invalid."  # Explains invalid marginal-effect weights
  )  # Finishes checking averaging weights
  fitted_probabilities <- fitted(model)  # Extracts fitted probabilities on the response scale
  probability_derivative <- fitted_probabilities * (1 - fitted_probabilities)  # Calculates each Bernoulli mean derivative
  exposure_coefficient <- coefficients[[exposure]]  # Extracts the fitted deprivation coefficient
  marginal_derivatives <- exposure_coefficient * probability_derivative  # Calculates each observation's probability derivative
  average_difference <- 100 * weighted.mean(  # Averages derivatives on the percentage-point scale
    marginal_derivatives,  # Supplies observation-level marginal differences
    averaging_weights  # Applies equal-area or person-count averaging
  )  # Finishes calculating the average marginal difference
  exposure_indicator <- as.numeric(names(coefficients) == exposure)  # Marks the exposure position in the coefficient vector
  gradient_rows <- sweep(  # Calculates the fitted-probability part of each delta-method gradient
    model_matrix,  # Supplies each observation's predictor values
    1,  # Applies one multiplier to each model-matrix row
    exposure_coefficient * probability_derivative * (1 - 2 * fitted_probabilities),  # Supplies the row-specific multiplier
    "*"  # Multiplies every coefficient column by the row multiplier
  )  # Finishes the fitted-probability gradient component
  gradient_rows <- gradient_rows + probability_derivative %o% exposure_indicator  # Adds the direct derivative of the exposure coefficient
  average_gradient <- 100 * colSums(gradient_rows * averaging_weights) / sum(averaging_weights)  # Averages gradients with the same weights as the marginal difference
  standard_error <- sqrt(as.numeric(t(average_gradient) %*% robust_vcov %*% average_gradient))  # Calculates the cluster-robust delta-method standard error
  inference_df <- n_distinct(model_data$sicbl_code_hcode) - 1L  # Uses sub-ICB clusters minus one as degrees of freedom
  critical_value <- qt(0.975, df = inference_df)  # Calculates the two-sided 95% t critical value
  tibble(  # Returns the average marginal difference and robust uncertainty
    average_difference_pp = average_difference,  # Records the percentage-point difference per exposure unit
    standard_error_pp = standard_error,  # Records its robust standard error
    conf_low_pp = average_difference - critical_value * standard_error,  # Calculates the lower 95% confidence limit
    conf_high_pp = average_difference + critical_value * standard_error,  # Calculates the upper 95% confidence limit
    statistic = average_difference / standard_error,  # Calculates the robust t statistic
    p_value = 2 * pt(abs(statistic), df = inference_df, lower.tail = FALSE),  # Calculates the two-sided cluster-based p value
    inference_df = inference_df  # Records the cluster-based degrees of freedom
  )  # Finishes the average marginal-effect summary
}  # Finishes defining the logit marginal-difference calculation

# Produce equal-quarter, back-transformed waiting-day predictions.
predict_waiting_days <- function(model, robust_vcov, model_data, model_id, deprivation_values = c(-1, 0, 1)) {  # Defines public-health predictions from a log model
  coefficients <- coef(model)  # Extracts the fitted coefficient vector once
  quarter_levels <- levels(model_data$quarter)  # Retains fitted quarter levels in chronological order
  cluster_count <- n_distinct(model_data$sicbl_code_hcode)  # Counts sub-ICB clusters in the prediction model
  critical_value <- qt(0.975, df = cluster_count - 1L)  # Calculates the cluster-based 95% t critical value
  adjustment_variables <- intersect(  # Identifies composition covariates included in the fitted model
    c("pct_under18", "pct_female", "pct_nonwhite", "pct_urban"),  # Lists the four possible adjustment variables
    names(coefficients)  # Restricts the list to fitted coefficients
  )  # Finishes identifying adjusted covariates
  adjustment_means <- model_data %>%  # Starts with the exact fitted model sample
    summarise(across(all_of(adjustment_variables), mean))  # Calculates sample means for any adjusted covariates
  map_dfr(  # Builds one prediction summary for each deprivation value
    deprivation_values,  # Supplies minus one, zero, and plus one SD by default
    function(deprivation_value) {  # Calculates an equal-quarter prediction at one deprivation value
      new_data <- tibble(  # Creates one counterfactual record per fitted quarter
        imd_sd = deprivation_value,  # Fixes deprivation at the requested standardised value
        quarter = factor(quarter_levels, levels = quarter_levels)  # Gives all fitted quarters equal representation
      )  # Finishes creating the base counterfactual records
      if (length(adjustment_variables) > 0L) {  # Handles population-composition-adjusted models
        new_data <- bind_cols(  # Adds fixed composition values to each quarter
          new_data,  # Supplies the deprivation and quarter records
          adjustment_means[rep(1L, length(quarter_levels)), , drop = FALSE]  # Repeats model-sample means across all quarters
        )  # Finishes adding adjusted covariates
      }  # Finishes handling adjusted predictions
      prediction_matrix <- model.matrix(  # Builds the counterfactual model matrix
        delete.response(terms(model)),  # Uses the fitted predictor terms without the outcome
        new_data  # Supplies the counterfactual quarter records
      )  # Finishes building the prediction matrix
      prediction_matrix <- prediction_matrix[, names(coefficients), drop = FALSE]  # Aligns columns with the fitted coefficient order
      predicted_log_days <- as.vector(prediction_matrix %*% coefficients)  # Calculates quarter-specific predictions on the log scale
      predicted_days_by_quarter <- exp(predicted_log_days) - 1  # Back-transforms each quarter to waiting days
      predicted_days <- mean(predicted_days_by_quarter)  # Averages the four quarters equally on the day scale
      prediction_gradient <- colMeans(  # Calculates the delta-method gradient of the equal-quarter mean
        prediction_matrix * as.numeric(exp(predicted_log_days))  # Applies the back-transformation derivative to each quarter
      )  # Finishes calculating the prediction gradient
      prediction_se <- sqrt(as.numeric(t(prediction_gradient) %*% robust_vcov %*% prediction_gradient))  # Calculates the cluster-robust delta-method standard error
      tibble(  # Returns interpretable waiting-day predictions and uncertainty
        model_id = model_id,  # Records the fitted model identifier
        imd_sd = deprivation_value,  # Records the standardised deprivation value
        predicted_days = predicted_days,  # Records the equal-quarter predicted waiting days
        standard_error = prediction_se,  # Records the delta-method standard error
        conf_low = pmax(0, predicted_days - critical_value * prediction_se),  # Calculates the nonnegative lower 95% confidence limit
        conf_high = predicted_days + critical_value * prediction_se,  # Calculates the upper 95% confidence limit
        composition_setting = if_else(  # Describes covariate settings used in prediction
          length(adjustment_variables) == 0L,  # Identifies an unadjusted fitted model
          "No population-composition covariates in model",  # Describes unadjusted predictions
          paste("Population-composition covariates fixed at", "their model-sample means")  # Describes adjusted predictions
        ),  # Finishes describing population-composition settings
        quarter_weighting = "Equal weight across March, June, September and December"  # Records equal quarter averaging
      )  # Finishes the prediction summary at one deprivation value
    }  # Finishes predicting at one deprivation value
  )  # Finishes all requested deprivation predictions
}  # Finishes defining waiting-day predictions
