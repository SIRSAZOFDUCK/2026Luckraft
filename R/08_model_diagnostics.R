# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths and checks available

# Load plotting, reshaping, and spline functions used in diagnostics.
suppressPackageStartupMessages({  # Keeps package attachment messages out of the run log
  library(ggplot2)  # Builds diagnostic graphics
  library(ggsci)  # Provides the fixed Nature Publishing Group colour palette
  library(tidyr)  # Reshapes correlation results and creates prediction grids
  library(splines)  # Provides the natural-spline basis for the functional-form check
})  # Finishes loading diagnostic packages

# Load the common model-fitting and clustered-inference functions.
source("R/waiting_time_model_functions.R")  # Provides robust coefficient and marginal-effect calculations

# Load the fixed backlog specifications and shared backlog fitting procedure.
source("R/backlog_model_functions.R")  # Provides central outcome definitions and fitted model records

# Create the directory used for diagnostic graphics.
diagnostic_dir <- file.path(config$output_dir, "diagnostics")  # Sets the diagnostic figure location

# Create the diagnostic figure directory when it is absent.
dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)  # Creates the directory when absent

# Store the fixed Nature Publishing Group colours used in diagnostic plots.
npg_colours <- pal_npg()(10)  # Retrieves ten palette colours in their documented order

# Define a consistent high-contrast theme for all diagnostic figures.
scientific_theme <- theme_bw(base_size = 12) +  # Starts with a white-background 12-point theme
  theme(  # Applies the shared diagnostic typography and grid settings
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
  )  # Finishes the common diagnostic theme

# Read the verified quarterly waiting-time dataset.
analysis_data <- read_csv(  # Imports one row per sub-ICB and quarter
  file.path(config$derived_dir, "analysis_area_quarter.csv"),  # Uses the verified quarterly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers analytical fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes quarterly records to factor restoration
  mutate(quarter = factor(quarter, levels = c("March", "June", "September", "December")))  # Orders quarter levels chronologically

# Read the verified monthly backlog dataset.
backlog_data <- read_csv(  # Imports one row per sub-ICB and month
  file.path(config$derived_dir, "analysis_area_month.csv"),  # Uses the verified monthly derived data
  col_types = cols(reporting_period_end = col_date(), .default = col_guess()),  # Reads dates explicitly and infers analytical fields
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes monthly records to factor restoration
  mutate(month = factor(month, levels = month.name))  # Orders month levels from January to December

# Build the exact unadjusted primary-model sample.
primary_data <- analysis_data %>%  # Starts with all quarterly analytical records
  filter(!is.na(asd25)) %>%  # Retains records with an observed primary outcome
  mutate(log_waiting_days = log(asd25 + 1)) %>%  # Applies the primary log-plus-one transformation
  droplevels()  # Removes quarter levels absent from the complete-case sample

# Fit the exact primary model for residual and functional-form diagnostics.
primary_model <- lm(log_waiting_days ~ imd_sd + quarter, data = primary_data)  # Uses deprivation and categorical quarter

# Read only influence fields required by the diagnostic checks and plot.
cluster_influence <- read_csv(  # Imports the verified leave-one-sub-ICB-out results
  file.path(config$log_dir, "primary_influence_diagnostics.csv"),  # Uses the detailed influence log from stage 07
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
) %>%  # Passes the full influence log to field selection
  select(  # Retains the area key, standardised change, threshold, and flag
    sicbl_code_hcode, standardised_cluster_dfbeta,  # Retains area identity and signed standardised influence
    absolute_standardised_cluster_dfbeta, cluster_dfbeta_threshold, influential_area  # Retains ranking, threshold, and flag fields
  )  # Finishes selecting influence fields

# Require one finite influence result for every primary-model area.
assert_true(  # Checks influence coverage, uniqueness, values, and threshold
  nrow(cluster_influence) == n_distinct(primary_data$sicbl_code_hcode) &&  # Requires one deletion result per fitted area
    n_distinct(cluster_influence$sicbl_code_hcode) == n_distinct(primary_data$sicbl_code_hcode) &&  # Requires each area code once
    all(is.finite(cluster_influence$standardised_cluster_dfbeta)) &&  # Requires finite standardised influence values
    n_distinct(cluster_influence$cluster_dfbeta_threshold) == 1L,  # Requires one common cluster threshold
  "Cluster influence results are incomplete."  # Explains invalid influence input
)  # Finishes checking cluster influence

# Calculate observation-level residual and leverage diagnostics.
primary_diagnostics <- primary_data %>%  # Starts with the exact fitted primary sample
  transmute(  # Adds fitted and residual quantities in fitted-row order
    reporting_period_end, quarter, sicbl_code_hcode, subicb_name,  # Retains period and area identification
    imd_sd, asd25,  # Retains exposure and observed waiting days
    fitted_log_days = fitted(primary_model),  # Records fitted values on the log scale
    fitted_days = exp(fitted_log_days) - 1,  # Back-transforms fitted values to waiting days
    residual = residuals(primary_model),  # Records raw residuals on the fitted log scale
    standardised_residual = rstandard(primary_model),  # Records internally standardised residuals
    leverage = hatvalues(primary_model)  # Records diagonal leverage values
  )  # Finishes primary observation-level diagnostics

# Require diagnostics to align with every fitted primary record.
assert_true(  # Checks row alignment after adding model quantities
  nrow(primary_diagnostics) == nrow(primary_data),  # Requires one diagnostic row per fitted observation
  "Primary diagnostic rows do not match the fitted sample."  # Explains misaligned diagnostics
)  # Finishes checking primary diagnostic rows

# Save machine-readable primary residual and leverage values.
write_csv(  # Writes one row per fitted primary area-quarter
  primary_diagnostics,  # Supplies observed, fitted, residual, and leverage values
  file.path(config$log_dir, "primary_diagnostics.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving primary diagnostics

# Plot standardised residuals against fitted log waiting time.
residual_plot <- ggplot(  # Starts the residual-versus-fitted diagnostic
  primary_diagnostics,  # Supplies fitted log values and standardised residuals
  aes(x = fitted_log_days, y = standardised_residual)  # Maps fitted values horizontally and residuals vertically
) +  # Passes the base plot to diagnostic layers
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.4) +  # Marks zero residual
  geom_point(alpha = 0.55, colour = npg_colours[4], size = 1.5) +  # Draws one semi-transparent point per fitted record
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = npg_colours[1], linewidth = 0.8) +  # Adds a smooth pattern guide without an interval
  labs(  # Labels the residual diagnostic
    title = "Primary model residuals versus fitted values",  # States the diagnostic purpose
    x = "Fitted log(median waiting days + 1)",  # Labels the fitted log outcome
    y = "Standardised residual"  # Labels the residual scale
  ) +  # Passes labelled layers to the shared theme
  scientific_theme  # Applies the common diagnostic styling

# Save the residual-versus-fitted diagnostic figure.
ggsave(  # Exports a reproducible PNG
  file.path(diagnostic_dir, "primary_residuals_vs_fitted.png"),  # Sets the diagnostic filename
  residual_plot, width = 7, height = 5, dpi = 180  # Supplies the plot and fixed export dimensions
)  # Finishes saving the residual plot

# Plot the normal Q-Q diagnostic for standardised residuals.
qq_plot <- ggplot(  # Starts the normal quantile comparison
  primary_diagnostics, aes(sample = standardised_residual)  # Supplies standardised residuals as sample quantiles
) +  # Passes the base plot to Q-Q layers
  stat_qq(colour = npg_colours[4], alpha = 0.6, size = 1.5) +  # Draws observed against theoretical quantiles
  stat_qq_line(colour = npg_colours[1], linewidth = 0.8) +  # Adds the normal-reference line
  labs(  # Labels the Q-Q diagnostic
    title = "Primary model normal Q-Q diagnostic",  # States the diagnostic purpose
    x = "Theoretical quantile",  # Labels theoretical normal quantiles
    y = "Observed quantile"  # Labels observed residual quantiles
  ) +  # Passes labelled layers to the shared theme
  scientific_theme  # Applies the common diagnostic styling

# Save the normal Q-Q diagnostic figure.
ggsave(  # Exports a reproducible PNG
  file.path(diagnostic_dir, "primary_qq.png"),  # Sets the diagnostic filename
  qq_plot, width = 6, height = 5, dpi = 180  # Supplies the plot and fixed export dimensions
)  # Finishes saving the Q-Q plot

# Rank sub-ICBs by absolute cluster-deletion influence.
influence_plot_data <- cluster_influence %>%  # Starts with one deletion result per fitted area
  arrange(desc(absolute_standardised_cluster_dfbeta)) %>%  # Orders areas from greatest to least absolute influence
  mutate(cluster_rank = row_number())  # Assigns the horizontal plotting rank

# Read the single cluster-level DFBETA threshold.
cluster_dfbeta_threshold <- unique(influence_plot_data$cluster_dfbeta_threshold)  # Extracts the common two-over-square-root threshold

# Plot signed cluster-deletion influence with two-sided thresholds.
influence_plot <- ggplot(  # Starts the ranked influence diagnostic
  influence_plot_data,  # Supplies ranked signed influence values and flags
  aes(x = cluster_rank, y = standardised_cluster_dfbeta, colour = influential_area)  # Maps rank, influence, and threshold status
) +  # Passes the base plot to diagnostic layers
  geom_hline(yintercept = c(-cluster_dfbeta_threshold, cluster_dfbeta_threshold), linetype = "dashed", colour = npg_colours[1]) +  # Draws lower and upper heuristic thresholds
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.4) +  # Marks no coefficient change
  geom_point(alpha = 0.8, size = 1.7) +  # Draws one point per deleted sub-ICB
  scale_color_npg(labels = c("No", "Yes")) +  # Uses fixed colours and plain threshold labels
  labs(  # Labels the influence diagnostic
    title = "Primary model cluster-deletion influence",  # States the diagnostic purpose
    subtitle = "Each point omitted all observations from one sub-ICB",  # Describes the deletion unit
    x = "Sub-ICB ranked by absolute influence",  # Labels the ranked horizontal scale
    y = "Standardised cluster DFBETA for deprivation",  # Labels the signed influence scale
    colour = "Flagged"  # Labels the threshold-status legend
  ) +  # Passes labelled layers to the shared theme
  scientific_theme  # Applies the common diagnostic styling

# Save the cluster-deletion influence figure.
ggsave(  # Exports a reproducible PNG
  file.path(diagnostic_dir, "primary_cluster_dfbeta.png"),  # Sets the diagnostic filename
  influence_plot, width = 7, height = 5, dpi = 180  # Supplies the plot and fixed export dimensions
)  # Finishes saving the influence plot

# Fit the prespecified three-degree-of-freedom natural-spline diagnostic.
spline_model <- lm(  # Fits an alternative deprivation functional form
  log_waiting_days ~ ns(imd_sd, df = 3) + quarter,  # Replaces the linear IMD term with a three-df natural spline
  data = primary_data  # Uses the exact primary complete-case sample
)  # Finishes fitting the spline diagnostic model

# Compare linear and spline fit summaries without changing the primary model.
spline_comparison <- tibble(  # Creates one diagnostic row per functional form
  model = c("Linear deprivation term", "Natural spline, 3 df"),  # Labels the primary and alternative models
  parameters = c(length(coef(primary_model)), length(coef(spline_model))),  # Counts fitted coefficients
  observations = c(nobs(primary_model), nobs(spline_model)),  # Records fitted observations
  adjusted_r_squared = c(summary(primary_model)$adj.r.squared, summary(spline_model)$adj.r.squared),  # Compares adjusted explained variance
  residual_rmse = c(sqrt(mean(residuals(primary_model)^2)), sqrt(mean(residuals(spline_model)^2))),  # Compares residual root mean squared error
  aic = c(AIC(primary_model), AIC(spline_model)),  # Compares Akaike information criteria
  diagnostic_role = "Functional-form assessment only"  # States that the spline is not a replacement primary model
)  # Finishes comparing functional forms

# Save the spline-versus-linear fit comparison.
write_csv(  # Writes two rows of model-fit summaries
  spline_comparison,  # Supplies parameters, observations, fit, error, and AIC
  file.path(config$log_dir, "spline_comparison.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving the spline comparison

# Create a common deprivation grid and fitted quarter list.
imd_grid <- seq(min(primary_data$imd_sd), max(primary_data$imd_sd), length.out = 100)  # Spans the observed primary-sample IMD range

# Retain the fitted quarters in chronological order.
quarter_levels <- levels(primary_data$quarter)  # Retains the four fitted quarter levels in chronological order

# Calculate equal-quarter predicted days for one fitted model.
predict_curve <- function(model, model_name) {  # Defines a visual functional-form prediction curve
  prediction_data <- expand_grid(  # Crosses every IMD grid value with all four quarters
    imd_sd = imd_grid,  # Supplies 100 standardised deprivation values
    quarter = factor(quarter_levels, levels = quarter_levels)  # Gives each grid value equal representation in all quarters
  ) %>%  # Passes counterfactual records to prediction
    mutate(  # Calculates log-scale and back-transformed predictions
      predicted_log_days = predict(model, newdata = pick(everything())),  # Predicts log waiting time for each grid-quarter record
      predicted_days = exp(predicted_log_days) - 1  # Back-transforms each prediction to waiting days
    )  # Finishes counterfactual predictions
  prediction_data %>%  # Starts with four predictions per IMD grid value
    group_by(imd_sd) %>%  # Groups predictions across the four quarters
    summarise(predicted_days = mean(predicted_days), .groups = "drop") %>%  # Averages after back-transformation with equal quarter weights
    mutate(model = model_name)  # Labels the fitted functional form
}  # Finishes defining equal-quarter diagnostic curves

# Calculate and combine the linear and spline diagnostic curves.
linear_curve <- predict_curve(primary_model, "Linear primary model")  # Predicts from the linear primary model

# Calculate waiting-time predictions from the spline diagnostic.
spline_curve <- predict_curve(spline_model, "Natural spline, 3 df")  # Predicts from the natural-spline diagnostic

# Combine the linear and spline curves for comparison.
functional_form_curves <- bind_rows(linear_curve, spline_curve)  # Stacks both curves for comparison

# Save the numerical functional-form curves.
write_csv(  # Writes 100 IMD points for each fitted model
  functional_form_curves,  # Supplies equal-quarter predicted waiting days
  file.path(config$log_dir, "functional_form_curves.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving functional-form curves

# Plot linear and spline predictions on the waiting-day scale.
functional_form_plot <- ggplot(  # Starts the functional-form comparison
  functional_form_curves,  # Supplies both equal-quarter prediction curves
  aes(x = imd_sd, y = predicted_days, colour = model)  # Maps deprivation, waiting days, and model form
) +  # Passes the base plot to line and label layers
  geom_line(linewidth = 1) +  # Draws both smooth prediction curves
  scale_color_npg() +  # Uses fixed contrasting colours
  labs(  # Labels the functional-form diagnostic
    title = "Primary model functional-form diagnostic",  # States the diagnostic purpose
    subtitle = "Equal-quarter predicted waiting days",  # Describes the averaging method
    x = "Overall IMD (SD units)",  # Labels standardised deprivation
    y = "Predicted median waiting days",  # Labels back-transformed predictions
    colour = "Model"  # Labels the functional-form legend
  ) +  # Passes labelled layers to the shared theme
  scientific_theme  # Applies the common diagnostic styling

# Save the functional-form diagnostic figure.
ggsave(  # Exports a reproducible PNG
  file.path(diagnostic_dir, "primary_functional_form.png"),  # Sets the diagnostic filename
  functional_form_plot, width = 7, height = 5, dpi = 180  # Supplies the plot and fixed export dimensions
)  # Finishes saving the functional-form plot

# List continuous predictors in the population-composition-adjusted model.
continuous_predictors <- c("imd_sd", "pct_under18", "pct_female", "pct_nonwhite", "pct_urban")  # Sets the VIF and correlation order

# Calculate VIF for one continuous predictor conditional on quarter and its peers.
calculate_vif <- function(target_variable) {  # Defines one auxiliary-regression VIF
  other_predictors <- setdiff(continuous_predictors, target_variable)  # Lists the other continuous predictors
  auxiliary_formula <- reformulate(  # Builds the auxiliary regression for the target predictor
    c(other_predictors, "quarter"),  # Conditions on all peer predictors and categorical quarter
    response = target_variable  # Treats the selected predictor as the auxiliary outcome
  )  # Finishes the auxiliary formula
  auxiliary_model <- lm(auxiliary_formula, data = primary_data)  # Fits the auxiliary regression in the primary model sample
  tibble(  # Returns one variance-inflation result
    variable = target_variable,  # Records the assessed predictor
    vif = 1 / (1 - summary(auxiliary_model)$r.squared)  # Converts auxiliary R-squared to VIF
  )  # Finishes the predictor-specific VIF
}  # Finishes defining VIF calculation

# Calculate and check VIFs for all continuous adjusted predictors.
vif_results <- map_dfr(continuous_predictors, calculate_vif)  # Applies the auxiliary regression to all five predictors

# Require every calculated VIF to be finite.
assert_true(  # Checks numerical validity before interpretation
  all(is.finite(vif_results$vif)),  # Requires every VIF to be finite
  "One or more adjusted-model VIFs are nonfinite."  # Explains an invalid VIF result
)  # Finishes checking VIFs

# Save adjusted-model VIF diagnostics.
write_csv(  # Writes one VIF row per continuous predictor
  vif_results,  # Supplies variable names and VIF values
  file.path(config$log_dir, "adjusted_model_vif.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving VIF diagnostics

# Calculate the continuous-predictor correlation matrix in the primary sample.
covariate_correlations <- cor(  # Calculates Pearson correlations
  select(primary_data, all_of(continuous_predictors)),  # Supplies the five continuous adjusted predictors
  use = "complete.obs"  # Uses records complete for every selected predictor
)  # Finishes calculating predictor correlations

# Convert the correlation matrix to one row per variable pair.
covariate_correlations_tidy <- as.data.frame(covariate_correlations) %>%  # Converts the matrix to a rectangular table
  rownames_to_column("variable_1") %>%  # Retains row-variable names as a column
  pivot_longer(-variable_1, names_to = "variable_2", values_to = "correlation")  # Stacks column variables and correlations

# Save exact correlations for adjusted-model review.
write_csv(  # Writes all diagonal and off-diagonal variable pairs
  covariate_correlations_tidy,  # Supplies both variable names and their correlation
  file.path(config$log_dir, "adjusted_covariate_correlations.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving predictor correlations

# Give continuous predictors readable labels in the correlation plot.
correlation_labels <- c(  # Maps analytical field names to public-health labels
  imd_sd = "IMD (SD units)",  # Labels standardised deprivation
  pct_female = "Female (%)",  # Labels female population share
  pct_nonwhite = "Other than White (%)",  # Labels population share in ethnic groups other than White
  pct_under18 = "Aged under 18 (%)",  # Labels the under-18 population share
  pct_urban = "Urban (%)"  # Labels the urban population share
)  # Finishes defining correlation labels

# Plot the adjusted-model predictor correlation matrix.
correlation_plot <- ggplot(  # Starts the tiled correlation display
  covariate_correlations_tidy,  # Supplies every ordered predictor pair
  aes(x = variable_1, y = variable_2, fill = correlation)  # Maps the two predictors and correlation value
) +  # Passes the base plot to tile, text, and scale layers
  geom_tile(colour = "white") +  # Draws one white-bordered tile per correlation
  geom_text(aes(label = sprintf("%.2f", correlation)), size = 3) +  # Prints each correlation to two decimal places
  scale_x_discrete(labels = correlation_labels) +  # Applies readable horizontal predictor labels
  scale_y_discrete(labels = correlation_labels) +  # Applies readable vertical predictor labels
  scale_fill_gradient2(low = npg_colours[4], mid = "white", high = npg_colours[1], midpoint = 0, limits = c(-1, 1)) +  # Uses a symmetric diverging scale
  labs(title = "Adjusted-model covariate correlations", x = NULL, y = NULL, fill = "Correlation") +  # Labels the diagnostic and removes redundant axis titles
  scientific_theme +  # Applies the common diagnostic styling
  theme(  # Adds correlation-specific layout settings
    axis.text.x = element_text(angle = 35, hjust = 1, colour = "black"),  # Angles horizontal labels to prevent overlap
    panel.grid = element_blank()  # Removes gridlines behind correlation tiles
  )  # Finishes correlation-specific styling

# Save the adjusted-predictor correlation figure.
ggsave(  # Exports a reproducible PNG
  file.path(diagnostic_dir, "adjusted_covariate_correlations.png"),  # Sets the diagnostic filename
  correlation_plot, width = 7, height = 6, dpi = 180  # Supplies the plot and fixed export dimensions
)  # Finishes saving the correlation plot

# Select the nine central open-referral outcomes for fitted-value diagnostics.
central_backlog <- backlog_specifications %>%  # Starts with all 15 fixed central open-referral definitions
  filter(  # Retains three all-age and six age-stratified outcomes
    specification_id %in% c(  # Lists the nine central specification identifiers
      "prolonged", "late_s2", "no_contact_s2",  # Includes all-age central outcomes
      "child_prolonged", "adult_prolonged",  # Includes child and adult prolonged-referral outcomes
      "child_late_published", "child_no_contact_published",  # Includes child secondary outcomes
      "adult_late_published", "adult_no_contact_published"  # Includes adult secondary outcomes
    )  # Finishes listing central diagnostic outcomes
  )  # Finishes selecting central diagnostic outcomes

# Refit the nine central equal-area models for observation-level diagnostics.
central_backlog_fits <- pmap(  # Creates one fitted record per central outcome
  central_backlog,  # Supplies the fixed central outcome definitions
  function(specification_id, outcome, proportion_variable, numerator_variable, denominator_variable, suppression_handling) {  # Fits one central outcome
    fit_backlog_model(  # Fits the unadjusted equal-area diagnostic model
      backlog_data, specification_id, outcome, proportion_variable,  # Supplies monthly data, identifier, label, and fractional outcome
      numerator_variable, denominator_variable, suppression_handling,  # Supplies counts and disclosure handling
      adjusted = FALSE, weighting = "equal_area", model_suffix = "diagnostic"  # Fixes the central estimator and diagnostic suffix
    )  # Finishes fitting one central diagnostic model
  }  # Finishes processing one central backlog definition
)  # Finishes fitting central backlog diagnostics

# Extract observation-level fitted values and residuals from central open-referral models.
backlog_diagnostics <- map_dfr(  # Stacks fitted-record diagnostics for all nine outcomes
  central_backlog_fits,  # Supplies the nine fitted central model records
  function(fit_record) {  # Extracts diagnostics from one model
    model <- fit_record$model  # Stores the fitted quasibinomial model
    fit_record$model_data %>%  # Starts with the exact fitted monthly sample
      transmute(  # Adds fitted and residual quantities in fitted-row order
        model_id = fit_record$result$model_id,  # Records the diagnostic model identifier
        reporting_period_end, sicbl_code_hcode,  # Retains month and area identification
        observed_proportion = model_outcome,  # Records the observed backlog proportion
        fitted_proportion = fitted(model),  # Records the fitted backlog probability
        response_residual = residuals(model, type = "response"),  # Records response-scale residuals
        pearson_residual = residuals(model, type = "pearson"),  # Records Pearson residuals
        deviance_residual = residuals(model, type = "deviance"),  # Records deviance residuals
        boundary_outcome = model_outcome %in% c(0, 1),  # Flags observed outcomes at zero or one
        near_boundary_fitted = fitted_proportion < 1e-6 | fitted_proportion > 1 - 1e-6  # Flags fitted probabilities near zero or one
      )  # Finishes observation-level backlog diagnostics
  }  # Finishes extracting one model's diagnostics
)  # Finishes combining central backlog diagnostics

# Require every fitted backlog probability to remain strictly inside zero and one.
assert_true(  # Checks numerical validity of central fitted probabilities
  all(backlog_diagnostics$fitted_proportion > 0 & backlog_diagnostics$fitted_proportion < 1),  # Rejects boundary fitted values
  "A central backlog model produced a boundary fitted probability."  # Explains invalid fitted probabilities
)  # Finishes checking backlog fitted values

# Save central fractional-logit fitted and residual values.
write_csv(  # Writes one row per fitted area-month and central outcome
  backlog_diagnostics,  # Supplies observed, fitted, residual, and boundary values
  file.path(config$log_dir, "backlog_fitted_diagnostics.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing values as empty fields
)  # Finishes saving backlog diagnostics

# Plot observed against fitted central backlog proportions.
backlog_fitted_plot <- ggplot(  # Starts the observed-versus-fitted display
  backlog_diagnostics,  # Supplies observed and fitted values for all central outcomes
  aes(x = fitted_proportion, y = observed_proportion)  # Maps fitted values horizontally and observed values vertically
) +  # Passes the base plot to reference, point, and facet layers
  geom_abline(slope = 1, intercept = 0, colour = "grey60", linewidth = 0.5) +  # Marks exact observed-fitted agreement
  geom_point(alpha = 0.45, colour = npg_colours[4], size = 1.3) +  # Draws one semi-transparent point per fitted record
  facet_wrap(  # Separates the nine central outcomes
    ~ model_id, scales = "free",  # Gives each outcome a panel with its own axes
    labeller = as_labeller(c(  # Replaces model identifiers with outcome labels
      late_s2_unadjusted_equal_area_diagnostic = "Late first appointment",  # Labels midpoint late contact
      no_contact_s2_unadjusted_equal_area_diagnostic = "No recorded qualifying contact",  # Labels midpoint no contact
      prolonged_unadjusted_equal_area_diagnostic = "Prolonged open-referral burden",  # Labels prolonged backlog
      child_prolonged_unadjusted_equal_area_diagnostic = "Ages 0-17: referrals open at least 13 weeks",  # Labels the child prolonged-referral outcome
      adult_prolonged_unadjusted_equal_area_diagnostic = "Ages 18+: referrals open at least 13 weeks",  # Labels the adult prolonged-referral outcome
      child_late_published_unadjusted_equal_area_diagnostic = "Ages 0-17: late first appointment",  # Labels published child late contact
      child_no_contact_published_unadjusted_equal_area_diagnostic = "Ages 0-17: no recorded qualifying contact",  # Labels published child no contact
      adult_late_published_unadjusted_equal_area_diagnostic = "Ages 18+: late first appointment",  # Labels published adult late contact
      adult_no_contact_published_unadjusted_equal_area_diagnostic = "Ages 18+: no recorded qualifying contact"  # Labels published adult no contact
    ))  # Finishes the facet-label map
  ) +  # Passes faceted points to labels and styling
  labs(  # Labels the fitted-value diagnostic
    title = "Central backlog models: observed versus fitted",  # States the diagnostic purpose
    x = "Fitted proportion",  # Labels fitted fractional outcomes
    y = "Observed proportion"  # Labels observed fractional outcomes
  ) +  # Passes labelled layers to the shared theme
  scientific_theme  # Applies the common diagnostic styling

# Save the backlog observed-versus-fitted figure.
ggsave(  # Exports a reproducible PNG
  file.path(diagnostic_dir, "backlog_observed_vs_fitted.png"),  # Sets the diagnostic filename
  backlog_fitted_plot, width = 9, height = 8, dpi = 180  # Supplies the plot and a readable nine-panel layout
)  # Finishes saving the backlog fitted plot

# List all six expected diagnostic figure files.
diagnostic_files <- file.path(  # Builds absolute paths within the diagnostic directory
  diagnostic_dir,  # Supplies the common output directory
  c(  # Lists the six diagnostic PNG filenames
    "primary_residuals_vs_fitted.png", "primary_qq.png",  # Lists residual and Q-Q diagnostics
    "primary_cluster_dfbeta.png", "primary_functional_form.png",  # Lists influence and functional-form diagnostics
    "adjusted_covariate_correlations.png", "backlog_observed_vs_fitted.png"  # Lists correlation and backlog fitted-value diagnostics
  )  # Finishes listing diagnostic filenames
)  # Finishes building diagnostic paths

# Require every diagnostic figure to exist and contain data.
assert_true(  # Checks successful graphic creation
  all(file.exists(diagnostic_files)) && all(file.size(diagnostic_files) > 0),  # Requires six nonempty PNG files
  "One or more diagnostic figures were not created."  # Explains a missing or empty diagnostic figure
)  # Finishes checking diagnostic files

# Confirm that the model-diagnostic stage completed.
message("Model diagnostics complete")  # Reports successful completion in the run log
