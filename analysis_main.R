# Locate the analysis directory and activate its project-local R package library.
file_argument <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)  # Finds the analysis script path supplied by Rscript

# Select the entry-script path for this run.
script_path <- if (length(file_argument) == 1L) {  # Uses the path when Rscript supplies exactly one
  sub("^--file=", "", file_argument)  # Removes the Rscript argument prefix
} else {  # Allows the file to be sourced from the analysis directory
  "analysis_main.R"  # Uses the local analysis entry-script name
}  # Finishes selecting the analysis script path

# Locate the directory containing the entry script.
project_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))  # Finds the directory containing analysis_main.R

# Run subsequent relative paths from the analysis directory.
setwd(project_dir)  # Uses the analysis directory for subsequent relative paths

# Point renv to the analysis project.
Sys.setenv(RENV_PROJECT = project_dir)  # Ensures that renv activates this analysis project

# Disable the local renv sandbox that delays startup on macOS.
options(renv.config.sandbox.enabled = FALSE)  # Prevents the known macOS startup delay for this local library

# Activate the package library recorded for the analysis.
source(file.path(project_dir, "renv", "activate.R"))  # Activates the project-local R package library

# Run the 2025 analysis stages in dependency order and report their progress.
analysis_files <- c(  # Lists the analysis scripts in their required order
  "R/00_analysis_settings.R",  # Checks the inputs and defines shared analysis settings
  "R/01_prepare_waiting_time_data.R",  # Prepares the 2025 NHS waiting-time records
  "R/02_prepare_area_covariates.R",  # Prepares deprivation and other area covariates
  "R/03_prepare_analysis_data.R",  # Creates the monthly and quarterly analysis datasets
  "R/04_descriptive_analysis.R",  # Calculates the descriptive and missingness results
  "R/05_waiting_time_models.R",  # Fits the primary waiting-time models
  "R/06_backlog_models.R",  # Fits the secondary backlog models
  "R/06_age_slope_comparisons.R",  # Tests whether child and adult deprivation slopes differ
  "R/07_sensitivity_analyses.R",  # Runs the prespecified sensitivity analyses
  "R/08_model_diagnostics.R",  # Assesses the model assumptions and influential areas
  "R/09_tables_and_figures.R"  # Creates the manuscript tables and figures
)  # Finishes listing the eleven analysis stages

# Run every analysis stage in the listed order.
for (analysis_file in analysis_files) {  # Runs each stage after the preceding stage finishes
  message("Running ", analysis_file)  # Reports the active analysis stage
  source(analysis_file)  # Runs the stage and retains its objects for later stages
}  # Finishes running the eleven analysis stages

# Report successful completion of the whole analysis.
message("Analysis complete")  # Confirms that every analysis stage finished without an error
