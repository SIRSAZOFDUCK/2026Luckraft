# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths and checks available

# Load the common model-fitting and marginal-effect functions.
source("R/waiting_time_model_functions.R")  # Provides warning capture, clustered inference, and logit marginal differences

# Load the fixed backlog specifications and shared fitting procedure.
source("R/backlog_model_functions.R")  # Provides the nine outcome definitions and backlog model function

# Read the verified monthly backlog dataset.
analysis_data <- read_csv(  # Imports one row per sub-ICB and month
  file.path(config$derived_dir, "analysis_area_month.csv"),  # Uses the verified monthly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers analytical fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes monthly records to factor restoration
  mutate(month = factor(month, levels = month.name))  # Orders month contrasts from January to December

# Cross all nine outcomes with adjustment and weighting choices.
backlog_model_grid <- tidyr::crossing(  # Creates the complete 9-by-2-by-2 model grid
  specification_id = backlog_specifications$specification_id,  # Supplies the nine fixed backlog specifications
  adjusted = c(FALSE, TRUE),  # Includes unadjusted and composition-adjusted models
  weighting = c("equal_area", "person_count")  # Includes equal-area and denominator-weighted estimands
) %>%  # Passes the 36 model choices to their outcome definitions
  left_join(  # Adds outcome fields and suppression handling
    backlog_specifications,  # Supplies one definition per specification identifier
    by = "specification_id",  # Joins on the fixed model identifier
    relationship = "many-to-one"  # Requires exactly one definition for each grid row
  )  # Finishes constructing the model grid

# Fit every prespecified backlog model.
backlog_fits <- pmap(  # Applies the shared fitting procedure to all 36 grid rows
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
)  # Finishes fitting all 36 backlog models

# Combine the 36 interpretable marginal-effect rows.
backlog_results <- map_dfr(backlog_fits, "result")  # Extracts and stacks one result row from each fitted record

# Require the complete model grid exactly once.
assert_true(  # Checks model count, identifiers, and finite effects
  nrow(backlog_results) == 36L &&  # Requires nine outcomes by two adjustment sets by two weighting choices
    n_distinct(backlog_results$model_id) == 36L &&  # Requires each planned model identifier once
    all(is.finite(backlog_results$average_difference_pp)) &&  # Requires finite average marginal differences
    all(is.finite(backlog_results$conf_low_pp)) &&  # Requires finite lower confidence limits
    all(is.finite(backlog_results$conf_high_pp)),  # Requires finite upper confidence limits
  "The backlog model grid is incomplete, duplicated, or nonfinite."  # Explains invalid backlog results
)  # Finishes checking backlog model results

# Save all equal-area and person-count-weighted backlog effects.
write_csv(  # Writes one result row per fitted model
  backlog_results,  # Supplies model definitions, samples, validity checks, effects, and uncertainty
  file.path(config$output_dir, "backlog_model_results.csv"),  # Uses the manuscript-output directory
  na = ""  # Writes absent warning text as an empty field
)  # Finishes saving backlog model results

# Combine complete robust coefficient tables from all models.
backlog_coefficients <- map_dfr(backlog_fits, "coefficients")  # Extracts and stacks every fitted coefficient row

# Save all coefficients for model review and diagnostics.
write_csv(  # Writes estimates and cluster-robust uncertainty for every term
  backlog_coefficients,  # Supplies complete coefficient tables for all 36 models
  file.path(config$log_dir, "backlog_model_coefficients.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving backlog coefficients

# Confirm that the backlog model stage completed.
message("Backlog models complete")  # Reports successful completion in the run log
