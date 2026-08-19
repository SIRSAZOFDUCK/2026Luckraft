# Load the shared settings when this stage is run on its own.
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Makes shared paths, thresholds, and checks available

# Load the reshaping functions used to create area-period datasets.
suppressPackageStartupMessages(library(tidyr))  # Provides the long-to-wide and table-crossing functions

# Read the verified calendar-2025 AWTS panel with explicit core types.
awts_long <- read_csv(  # Imports the long sub-ICB outcome dataset from stage 01
  file.path(config$derived_dir, "awts_2025_long.csv"),  # Uses the verified derived-data location
  col_types = cols(  # Fixes types for dates, values, and disclosure flags
    reporting_period_end = col_date(),  # Reads each month end as a date
    is_quarter_end = col_logical(),  # Reads the quarter-end indicator
    metric_value_numeric = col_double(),  # Reads visible metric values as numbers
    is_suppressed = col_logical(),  # Reads the disclosure-control indicator
    is_blank = col_logical(),  # Reads the source-blank indicator
    .default = col_character()  # Preserves codes, names, and metric identifiers as text
  ),  # Finishes defining the AWTS input types
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading the long AWTS panel

# Restrict the panel to the 106 identifiable analytical areas.
awts_month <- awts_long %>%  # Starts with all published areas, including the unknown-area row
  filter(sicbl_code_hcode != "UNKNOWN")  # Removes the national unknown-area record

# Require one long record per area, month, and required metric.
assert_true(  # Checks the expected long-data size before reshaping
  nrow(awts_month) == 106L * 12L * length(config$required_metrics),  # Requires 106 areas, 12 months, and every retained metric
  "Monthly AWTS rows do not match 106 areas by 12 months by required metrics."  # Explains an incomplete long panel
)  # Finishes checking the long monthly grain

# Reshape visible metric values to one row per area-month.
numeric_wide <- awts_month %>%  # Starts with the checked long monthly panel
  select(reporting_period_end, is_quarter_end, sicbl_code_hcode, subicb_name, metric, metric_value_numeric) %>%  # Retains the area-month identifiers and numeric values
  pivot_wider(names_from = metric, values_from = metric_value_numeric)  # Creates one numeric column for each retained metric

# Reshape suppression indicators with a clear metric-specific prefix.
suppression_wide <- awts_month %>%  # Starts with the checked long monthly panel
  select(reporting_period_end, sicbl_code_hcode, metric, is_suppressed) %>%  # Retains keys and suppression flags
  pivot_wider(names_from = metric, values_from = is_suppressed, names_prefix = "suppressed_")  # Creates one suppression column per metric

# Reshape source-blank indicators with a clear metric-specific prefix.
blank_wide <- awts_month %>%  # Starts with the checked long monthly panel
  select(reporting_period_end, sicbl_code_hcode, metric, is_blank) %>%  # Retains keys and blank flags
  pivot_wider(names_from = metric, values_from = is_blank, names_prefix = "blank_")  # Creates one blank column per metric

# Combine numeric values and disclosure flags at the area-month level.
area_month <- numeric_wide %>%  # Starts with one numeric record per area-month
  left_join(  # Adds the matching suppression flags
    suppression_wide,  # Supplies one suppression record per area-month
    by = c("reporting_period_end", "sicbl_code_hcode"),  # Joins on the area-month key
    relationship = "one-to-one"  # Rejects duplicated area-month records in either table
  ) %>%  # Passes values and suppression flags to the next join
  left_join(  # Adds the matching source-blank flags
    blank_wide,  # Supplies one blank record per area-month
    by = c("reporting_period_end", "sicbl_code_hcode"),  # Joins on the area-month key
    relationship = "one-to-one"  # Rejects duplicated area-month records in either table
  )  # Finishes combining monthly values and disclosure flags

# Require one record for every expected area-month.
assert_true(  # Checks the wide monthly panel size and area coverage
  nrow(area_month) == 106L * 12L && n_distinct(area_month$sicbl_code_hcode) == 106L,  # Requires 1,272 rows across 106 areas
  "The AWTS reshape did not produce 1,272 records across 106 areas."  # Explains an invalid area-month panel
)  # Finishes checking the wide monthly panel

# Read the fixed sub-ICB covariates prepared in stage 02.
subicb_covariates <- read_csv(  # Imports one checked covariate row per sub-ICB
  file.path(config$derived_dir, "subicb_covariates_2025.csv"),  # Uses the verified derived-data location
  show_col_types = FALSE,  # Keeps the run log free of column messages
  progress = FALSE  # Hides the interactive import progress bar
)  # Finishes reading the area covariates

# Add one fixed covariate record to every area-month.
area_month <- area_month %>%  # Starts with the wide AWTS area-month panel
  left_join(  # Adds population, composition, and deprivation measures
    subicb_covariates,  # Supplies one covariate record per short sub-ICB code
    by = "sicbl_code_hcode",  # Joins on the short code shared with AWTS
    relationship = "many-to-one"  # Requires one covariate match for each repeated area
  )  # Finishes linking fixed covariates

# Require complete geography, population, and deprivation linkage.
assert_true(  # Checks every covariate used by later analysis
  !anyNA(select(area_month, icb_code, resident_population, imd, imd_sd, income, income_sd, pct_under18, pct_female, pct_nonwhite, pct_urban)),  # Rejects an unmatched or incomplete area record
  "One or more area-months failed covariate linkage."  # Explains incomplete covariate linkage
)  # Finishes checking area covariates

# Require each linked area to contribute all 12 calendar months.
assert_true(  # Checks the repeated monthly structure within areas
  all(count(area_month, sicbl_code_hcode)[["n"]] == 12L),  # Requires exactly 12 records for every sub-ICB
  "A linked sub-ICB does not contribute 12 monthly records."  # Explains an incomplete within-area panel
)  # Finishes checking monthly area coverage

# Add chronological month fields and clearly named waiting-time measures.
area_month <- area_month %>%  # Starts with the linked area-month panel
  mutate(  # Creates period labels and direct aliases for modelled waiting-time fields
    month_index = as.integer(format(reporting_period_end, "%m")),  # Records the calendar month number
    month = factor(month_index, levels = 1:12, labels = month.name),  # Creates chronological month labels
    asd25 = ASD25,  # Renames the all-age median waiting time
    asd25_child = ASD25a,  # Renames the child median waiting time
    asd25_adult = ASD25b,  # Renames the adult median waiting time
    asd26 = ASD26,  # Renames the all-age contacted-referral count
    asd26_child = ASD26a,  # Renames the child contacted-referral count
    asd26_adult = ASD26b  # Renames the adult contacted-referral count
  )  # Finishes adding period and waiting-time fields

# Require observed and positive monthly backlog denominators.
assert_true(  # Checks the two counts used as backlog denominators
  !any(area_month$suppressed_ASD16 | area_month$blank_ASD16 | area_month$suppressed_ASD16a | area_month$blank_ASD16a) &&  # Rejects suppressed or blank denominator counts
    all(area_month$ASD16 > 0) && all(area_month$ASD16a > 0),  # Requires both denominator counts to be positive
  "A required backlog denominator is suppressed, blank, or nonpositive."  # Explains an invalid backlog denominator
)  # Finishes checking backlog denominators

# Require missing ASD18a and ASD18b counts to be explicitly suppressed.
assert_true(  # Checks disclosure flags for the two modelled contact numerators
  all(!is.na(area_month$ASD18a) | area_month$suppressed_ASD18a) &&  # Requires a suppression flag whenever ASD18a is missing
    all(!is.na(area_month$ASD18b) | area_month$suppressed_ASD18b) &&  # Requires a suppression flag whenever ASD18b is missing
    !any(area_month$blank_ASD18a | area_month$blank_ASD18b),  # Rejects unexplained source blanks in either numerator
  "A monthly ASD18a or ASD18b value is missing without suppression."  # Explains an unclassified missing numerator
)  # Finishes checking numerator disclosure flags

# Require every age-stratified count and percentage to have an explicit missingness reason.
age_metric_codes <- c(  # Lists the age-stratified fields required by secondary models and sensitivities
  "ASD16b", "ASD16c", "ASD16d", "ASD16e", "ASD18e", "ASD18f",  # Includes child and adult open-referral counts plus two contact counts
  "ASD18g", "ASD18h", "ASD19e", "ASD19f", "ASD19g", "ASD19h"  # Includes the remaining contact counts and four published percentages
)  # Finishes listing age-stratified fields

# Count unexplained missing or blank values separately for every age-stratified metric.
age_metric_availability <- map_dfr(  # Applies the same source-availability check to all 12 fields
  age_metric_codes,  # Supplies the fixed age-stratified metric list
  function(metric_code) {  # Checks one NHS metric code
    tibble(  # Returns one availability-summary row
      metric = metric_code,  # Records the checked metric code
      missing_without_suppression = sum(  # Counts numeric values missing without disclosure control
        is.na(area_month[[metric_code]]) &  # Identifies unavailable numeric values
          !area_month[[paste0("suppressed_", metric_code)]]  # Excludes values explicitly marked as suppressed
      ),  # Finishes counting unexplained missing values
      blank_values = sum(area_month[[paste0("blank_", metric_code)]])  # Counts source blanks separately
    )  # Finishes the metric-specific availability summary
  }  # Finishes checking one age-stratified metric
)  # Finishes checking all age-stratified metrics

# Stop when an age-stratified field has a missing value not explained by suppression.
assert_true(  # Checks missingness provenance before deriving secondary outcomes
  all(age_metric_availability$missing_without_suppression == 0L) &&  # Requires every numeric missing value to be suppressed
    all(age_metric_availability$blank_values == 0L),  # Rejects unexplained source blanks
  "An age-stratified backlog metric is missing without suppression or contains an unexplained blank."  # Explains an invalid source record
)  # Finishes checking age-stratified missingness provenance

# Pair each published age-stratified percentage with its rounded numerator and denominator.
age_percentage_pairs <- tribble(  # Defines the four age-stratified component relationships
  ~percentage, ~numerator, ~denominator,  # Names the published percentage and rounded component fields
  "ASD19e", "ASD18e", "ASD16c",  # Pairs child late-first-appointment fields
  "ASD19f", "ASD18f", "ASD16c",  # Pairs child no-contact fields
  "ASD19g", "ASD18g", "ASD16e",  # Pairs adult late-first-appointment fields
  "ASD19h", "ASD18h", "ASD16e"  # Pairs adult no-contact fields
)  # Finishes defining age-stratified component relationships

# Check that each published percentage is available exactly when both rounded components are visible.
age_percentage_availability <- pmap_lgl(  # Applies the availability equivalence to all four outcomes
  age_percentage_pairs,  # Supplies the four component definitions
  function(percentage, numerator, denominator) {  # Checks one published percentage
    identical(  # Requires identical missingness patterns record by record
      is.na(area_month[[percentage]]),  # Marks unavailable published percentages
      is.na(area_month[[numerator]]) | is.na(area_month[[denominator]])  # Marks records with either rounded component unavailable
    )  # Finishes comparing missingness patterns
  }  # Finishes checking one age-stratified percentage
)  # Finishes checking all four percentages

# Stop when published-percentage availability disagrees with component availability.
assert_true(  # Protects the complete-case sample definition used by models and sensitivities
  all(age_percentage_availability),  # Requires all four missingness patterns to reconcile
  "An age-stratified published percentage does not match its component-count availability."  # Explains an inconsistent published record
)  # Finishes checking age-stratified percentage availability

# Require each visible backlog component to remain within its denominator.
assert_true(  # Checks published count relationships before deriving proportions
  all(area_month$ASD16a <= area_month$ASD16) &&  # Requires 13-week referrals not to exceed all open referrals
    all(area_month$ASD16c <= area_month$ASD16b, na.rm = TRUE) &&  # Requires child 13-week referrals not to exceed all child open referrals
    all(area_month$ASD16e <= area_month$ASD16d, na.rm = TRUE) &&  # Requires adult 13-week referrals not to exceed all adult open referrals
    all(area_month$ASD18[!area_month$suppressed_ASD18] <= area_month$ASD16a[!area_month$suppressed_ASD18]) &&  # Checks visible ASD18 counts against ASD16a
    all(area_month$ASD18a[!area_month$suppressed_ASD18a] <= area_month$ASD16a[!area_month$suppressed_ASD18a]) &&  # Checks visible ASD18a counts against ASD16a
    all(area_month$ASD18b[!area_month$suppressed_ASD18b] <= area_month$ASD16a[!area_month$suppressed_ASD18b]) &&  # Checks visible ASD18b counts against ASD16a
    all(area_month$ASD18e[!area_month$suppressed_ASD18e] <= area_month$ASD16c[!area_month$suppressed_ASD18e], na.rm = TRUE) &&  # Checks visible child late-contact counts
    all(area_month$ASD18f[!area_month$suppressed_ASD18f] <= area_month$ASD16c[!area_month$suppressed_ASD18f], na.rm = TRUE) &&  # Checks visible child no-contact counts
    all(area_month$ASD18g[!area_month$suppressed_ASD18g] <= area_month$ASD16e[!area_month$suppressed_ASD18g], na.rm = TRUE) &&  # Checks visible adult late-contact counts
    all(area_month$ASD18h[!area_month$suppressed_ASD18h] <= area_month$ASD16e[!area_month$suppressed_ASD18h], na.rm = TRUE),  # Checks visible adult no-contact counts
  "A published backlog numerator exceeds its denominator."  # Explains an impossible published count relationship
)  # Finishes checking backlog components

# Require the three prespecified suppressed-count assignments.
assert_true(  # Checks both the names and values promised in the analysis methods
  identical(names(config$suppression_values), c("lower", "midpoint", "upper")) &&  # Requires clear lower, midpoint, and upper labels
    identical(as.numeric(config$suppression_values), c(0, 2, 4)),  # Requires assignments of zero, two, and four people
  "Suppression scenarios must be lower 0, midpoint 2, and upper 4."  # Explains an altered suppression specification
)  # Finishes checking suppressed-count assignments

# Store the three suppressed-count values with short analytical names.
suppression_lower <- unname(config$suppression_values[["lower"]])  # Retrieves the lower assignment of zero

# Store the midpoint suppressed-count assignment.
suppression_midpoint <- unname(config$suppression_values[["midpoint"]])  # Retrieves the midpoint assignment of two

# Store the upper suppressed-count assignment.
suppression_upper <- unname(config$suppression_values[["upper"]])  # Retrieves the upper assignment of four

# Describe the suppressed-count assignments for the sample-flow log.
suppression_description <- sprintf(  # Builds the exact handling statement used for scenario rows
  "Suppressed numerators assigned %s, %s or %s",  # States the three assignments in ascending order
  suppression_lower, suppression_midpoint, suppression_upper  # Inserts the configured values
)  # Finishes describing the suppression scenarios

# Derive monthly backlog outcomes under complete-case and disclosure-compatible scenarios.
area_month <- area_month %>%  # Starts with checked monthly counts and covariates
  mutate(  # Creates all prespecified backlog numerators, denominators, and proportions
    prolonged_numerator = ASD16a,  # Uses open referrals lasting at least 13 weeks as the prolonged numerator
    prolonged_denominator = ASD16,  # Uses all open referrals as the prolonged denominator
    prolonged_proportion = prolonged_numerator / prolonged_denominator,  # Calculates the prolonged backlog share
    late_numerator_complete_case = if_else(suppressed_ASD18a, NA_real_, ASD18a),  # Leaves suppressed late-contact counts missing
    late_numerator_s0 = if_else(suppressed_ASD18a, suppression_lower, ASD18a),  # Assigns zero to suppressed late-contact counts
    late_numerator_s2 = if_else(suppressed_ASD18a, suppression_midpoint, ASD18a),  # Assigns two to suppressed late-contact counts
    late_numerator_s4 = if_else(suppressed_ASD18a, suppression_upper, ASD18a),  # Assigns four to suppressed late-contact counts
    late_denominator = ASD16a,  # Uses referrals open at least 13 weeks as the late-contact denominator
    late_proportion_complete_case = late_numerator_complete_case / late_denominator,  # Calculates the complete-case late-contact share
    late_proportion_s0 = late_numerator_s0 / late_denominator,  # Calculates the lower-bound late-contact share
    late_proportion_s2 = late_numerator_s2 / late_denominator,  # Calculates the midpoint late-contact share
    late_proportion_s4 = late_numerator_s4 / late_denominator,  # Calculates the upper-bound late-contact share
    no_contact_numerator_complete_case = if_else(suppressed_ASD18b, NA_real_, ASD18b),  # Leaves suppressed no-contact counts missing
    no_contact_numerator_s0 = if_else(suppressed_ASD18b, suppression_lower, ASD18b),  # Assigns zero to suppressed no-contact counts
    no_contact_numerator_s2 = if_else(suppressed_ASD18b, suppression_midpoint, ASD18b),  # Assigns two to suppressed no-contact counts
    no_contact_numerator_s4 = if_else(suppressed_ASD18b, suppression_upper, ASD18b),  # Assigns four to suppressed no-contact counts
    no_contact_denominator = ASD16a,  # Uses referrals open at least 13 weeks as the no-contact denominator
    no_contact_proportion_complete_case = no_contact_numerator_complete_case / no_contact_denominator,  # Calculates the complete-case no-contact share
    no_contact_proportion_s0 = no_contact_numerator_s0 / no_contact_denominator,  # Calculates the lower-bound no-contact share
    no_contact_proportion_s2 = no_contact_numerator_s2 / no_contact_denominator,  # Calculates the midpoint no-contact share
    no_contact_proportion_s4 = no_contact_numerator_s4 / no_contact_denominator,  # Calculates the upper-bound no-contact share
    child_prolonged_denominator = ASD16b,  # Uses all open child referrals as the child prolonged-referral denominator
    child_prolonged_numerator_complete_case = if_else(suppressed_ASD16b | suppressed_ASD16c, NA_real_, ASD16c),  # Leaves the child ratio missing when either rounded component is suppressed
    child_prolonged_numerator_s0 = if_else(suppressed_ASD16b, NA_real_, if_else(suppressed_ASD16c, suppression_lower, ASD16c)),  # Assigns zero only when the child numerator is suppressed
    child_prolonged_numerator_s2 = if_else(suppressed_ASD16b, NA_real_, if_else(suppressed_ASD16c, suppression_midpoint, ASD16c)),  # Assigns two only when the child numerator is suppressed
    child_prolonged_numerator_s4 = if_else(suppressed_ASD16b, NA_real_, if_else(suppressed_ASD16c, suppression_upper, ASD16c)),  # Assigns four only when the child numerator is suppressed
    child_prolonged_proportion_complete_case = child_prolonged_numerator_complete_case / child_prolonged_denominator,  # Calculates the complete-case child prolonged-referral share
    child_prolonged_proportion_s0 = child_prolonged_numerator_s0 / child_prolonged_denominator,  # Calculates the zero-assignment child prolonged-referral share
    child_prolonged_proportion_s2 = child_prolonged_numerator_s2 / child_prolonged_denominator,  # Calculates the midpoint child prolonged-referral share
    child_prolonged_proportion_s4 = child_prolonged_numerator_s4 / child_prolonged_denominator,  # Calculates the upper child prolonged-referral share
    adult_prolonged_denominator = ASD16d,  # Uses all open adult referrals as the adult prolonged-referral denominator
    adult_prolonged_numerator_complete_case = if_else(suppressed_ASD16d | suppressed_ASD16e, NA_real_, ASD16e),  # Leaves the adult ratio missing when either rounded component is suppressed
    adult_prolonged_numerator_s0 = if_else(suppressed_ASD16d, NA_real_, if_else(suppressed_ASD16e, suppression_lower, ASD16e)),  # Assigns zero only when the adult numerator is suppressed
    adult_prolonged_numerator_s2 = if_else(suppressed_ASD16d, NA_real_, if_else(suppressed_ASD16e, suppression_midpoint, ASD16e)),  # Assigns two only when the adult numerator is suppressed
    adult_prolonged_numerator_s4 = if_else(suppressed_ASD16d, NA_real_, if_else(suppressed_ASD16e, suppression_upper, ASD16e)),  # Assigns four only when the adult numerator is suppressed
    adult_prolonged_proportion_complete_case = adult_prolonged_numerator_complete_case / adult_prolonged_denominator,  # Calculates the complete-case adult prolonged-referral share
    adult_prolonged_proportion_s0 = adult_prolonged_numerator_s0 / adult_prolonged_denominator,  # Calculates the zero-assignment adult prolonged-referral share
    adult_prolonged_proportion_s2 = adult_prolonged_numerator_s2 / adult_prolonged_denominator,  # Calculates the midpoint adult prolonged-referral share
    adult_prolonged_proportion_s4 = adult_prolonged_numerator_s4 / adult_prolonged_denominator,  # Calculates the upper adult prolonged-referral share
    child_late_denominator = ASD16c,  # Uses the rounded child 13-week open-referral count as the sensitivity denominator
    child_late_numerator_complete_case = if_else(suppressed_ASD18e | suppressed_ASD16c, NA_real_, ASD18e),  # Leaves either suppressed rounded component missing
    child_late_numerator_s0 = if_else(suppressed_ASD16c, NA_real_, if_else(suppressed_ASD18e, suppression_lower, ASD18e)),  # Assigns zero only when the child numerator is suppressed
    child_late_numerator_s2 = if_else(suppressed_ASD16c, NA_real_, if_else(suppressed_ASD18e, suppression_midpoint, ASD18e)),  # Assigns two only when the child numerator is suppressed
    child_late_numerator_s4 = if_else(suppressed_ASD16c, NA_real_, if_else(suppressed_ASD18e, suppression_upper, ASD18e)),  # Assigns four only when the child numerator is suppressed
    child_late_proportion_complete_case = child_late_numerator_complete_case / child_late_denominator,  # Derives the rounded-count complete-case child late-contact share
    child_late_proportion_s0 = child_late_numerator_s0 / child_late_denominator,  # Derives the zero-assignment child late-contact share
    child_late_proportion_s2 = child_late_numerator_s2 / child_late_denominator,  # Derives the midpoint child late-contact share
    child_late_proportion_s4 = child_late_numerator_s4 / child_late_denominator,  # Derives the upper child late-contact share
    child_late_published_proportion = if_else(suppressed_ASD19e, NA_real_, ASD19e / 100),  # Converts the published child late-contact percentage to a central fractional outcome
    child_no_contact_denominator = ASD16c,  # Uses the rounded child 13-week open-referral count as the sensitivity denominator
    child_no_contact_numerator_complete_case = if_else(suppressed_ASD18f | suppressed_ASD16c, NA_real_, ASD18f),  # Leaves either suppressed rounded component missing
    child_no_contact_numerator_s0 = if_else(suppressed_ASD16c, NA_real_, if_else(suppressed_ASD18f, suppression_lower, ASD18f)),  # Assigns zero only when the child numerator is suppressed
    child_no_contact_numerator_s2 = if_else(suppressed_ASD16c, NA_real_, if_else(suppressed_ASD18f, suppression_midpoint, ASD18f)),  # Assigns two only when the child numerator is suppressed
    child_no_contact_numerator_s4 = if_else(suppressed_ASD16c, NA_real_, if_else(suppressed_ASD18f, suppression_upper, ASD18f)),  # Assigns four only when the child numerator is suppressed
    child_no_contact_proportion_complete_case = child_no_contact_numerator_complete_case / child_no_contact_denominator,  # Derives the rounded-count complete-case child no-contact share
    child_no_contact_proportion_s0 = child_no_contact_numerator_s0 / child_no_contact_denominator,  # Derives the zero-assignment child no-contact share
    child_no_contact_proportion_s2 = child_no_contact_numerator_s2 / child_no_contact_denominator,  # Derives the midpoint child no-contact share
    child_no_contact_proportion_s4 = child_no_contact_numerator_s4 / child_no_contact_denominator,  # Derives the upper child no-contact share
    child_no_contact_published_proportion = if_else(suppressed_ASD19f, NA_real_, ASD19f / 100),  # Converts the published child no-contact percentage to a central fractional outcome
    adult_late_denominator = ASD16e,  # Uses the rounded adult 13-week open-referral count as the sensitivity denominator
    adult_late_numerator_complete_case = if_else(suppressed_ASD18g | suppressed_ASD16e, NA_real_, ASD18g),  # Leaves either suppressed rounded component missing
    adult_late_numerator_s0 = if_else(suppressed_ASD16e, NA_real_, if_else(suppressed_ASD18g, suppression_lower, ASD18g)),  # Assigns zero only when the adult numerator is suppressed
    adult_late_numerator_s2 = if_else(suppressed_ASD16e, NA_real_, if_else(suppressed_ASD18g, suppression_midpoint, ASD18g)),  # Assigns two only when the adult numerator is suppressed
    adult_late_numerator_s4 = if_else(suppressed_ASD16e, NA_real_, if_else(suppressed_ASD18g, suppression_upper, ASD18g)),  # Assigns four only when the adult numerator is suppressed
    adult_late_proportion_complete_case = adult_late_numerator_complete_case / adult_late_denominator,  # Derives the rounded-count complete-case adult late-contact share
    adult_late_proportion_s0 = adult_late_numerator_s0 / adult_late_denominator,  # Derives the zero-assignment adult late-contact share
    adult_late_proportion_s2 = adult_late_numerator_s2 / adult_late_denominator,  # Derives the midpoint adult late-contact share
    adult_late_proportion_s4 = adult_late_numerator_s4 / adult_late_denominator,  # Derives the upper adult late-contact share
    adult_late_published_proportion = if_else(suppressed_ASD19g, NA_real_, ASD19g / 100),  # Converts the published adult late-contact percentage to a central fractional outcome
    adult_no_contact_denominator = ASD16e,  # Uses the rounded adult 13-week open-referral count as the sensitivity denominator
    adult_no_contact_numerator_complete_case = if_else(suppressed_ASD18h | suppressed_ASD16e, NA_real_, ASD18h),  # Leaves either suppressed rounded component missing
    adult_no_contact_numerator_s0 = if_else(suppressed_ASD16e, NA_real_, if_else(suppressed_ASD18h, suppression_lower, ASD18h)),  # Assigns zero only when the adult numerator is suppressed
    adult_no_contact_numerator_s2 = if_else(suppressed_ASD16e, NA_real_, if_else(suppressed_ASD18h, suppression_midpoint, ASD18h)),  # Assigns two only when the adult numerator is suppressed
    adult_no_contact_numerator_s4 = if_else(suppressed_ASD16e, NA_real_, if_else(suppressed_ASD18h, suppression_upper, ASD18h)),  # Assigns four only when the adult numerator is suppressed
    adult_no_contact_proportion_complete_case = adult_no_contact_numerator_complete_case / adult_no_contact_denominator,  # Derives the rounded-count complete-case adult no-contact share
    adult_no_contact_proportion_s0 = adult_no_contact_numerator_s0 / adult_no_contact_denominator,  # Derives the zero-assignment adult no-contact share
    adult_no_contact_proportion_s2 = adult_no_contact_numerator_s2 / adult_no_contact_denominator,  # Derives the midpoint adult no-contact share
    adult_no_contact_proportion_s4 = adult_no_contact_numerator_s4 / adult_no_contact_denominator,  # Derives the upper adult no-contact share
    adult_no_contact_published_proportion = if_else(suppressed_ASD19h, NA_real_, ASD19h / 100),  # Converts the published adult no-contact percentage to a central fractional outcome
    open_referrals_per_100k = 100000 * ASD16 / resident_population,  # Standardises open referrals to the resident population
    complete_case_prolonged = !suppressed_ASD16a & !suppressed_ASD16,  # Marks observed prolonged-backlog records
    complete_case_child_prolonged = !is.na(child_prolonged_proportion_complete_case),  # Marks complete child prolonged-referral ratios
    complete_case_adult_prolonged = !is.na(adult_prolonged_proportion_complete_case),  # Marks complete adult prolonged-referral ratios
    child_prolonged_scenarios_available = !is.na(child_prolonged_proportion_s0) & !is.na(child_prolonged_proportion_s2) & !is.na(child_prolonged_proportion_s4),  # Marks child records retained under every numerator assignment
    adult_prolonged_scenarios_available = !is.na(adult_prolonged_proportion_s0) & !is.na(adult_prolonged_proportion_s2) & !is.na(adult_prolonged_proportion_s4),  # Marks adult records retained under every numerator assignment
    complete_case_late = !suppressed_ASD18a & !suppressed_ASD16a,  # Marks observed late-contact records
    complete_case_no_contact = !suppressed_ASD18b & !suppressed_ASD16a,  # Marks observed no-contact records
    late_scenarios_available = !is.na(late_proportion_s0) & !is.na(late_proportion_s2) & !is.na(late_proportion_s4),  # Marks records available in all late-contact scenarios
    no_contact_scenarios_available = !is.na(no_contact_proportion_s0) & !is.na(no_contact_proportion_s2) & !is.na(no_contact_proportion_s4),  # Marks records available in all no-contact scenarios
    complete_case_child_late = !is.na(child_late_published_proportion),  # Marks published child late-contact percentages available for central models
    complete_case_child_no_contact = !is.na(child_no_contact_published_proportion),  # Marks published child no-contact percentages available for central models
    complete_case_adult_late = !is.na(adult_late_published_proportion),  # Marks published adult late-contact percentages available for central models
    complete_case_adult_no_contact = !is.na(adult_no_contact_published_proportion),  # Marks published adult no-contact percentages available for central models
    child_late_scenarios_available = !is.na(child_late_proportion_s0) & !is.na(child_late_proportion_s2) & !is.na(child_late_proportion_s4),  # Marks child late-contact records available in all rounded-count scenarios
    child_no_contact_scenarios_available = !is.na(child_no_contact_proportion_s0) & !is.na(child_no_contact_proportion_s2) & !is.na(child_no_contact_proportion_s4),  # Marks child no-contact records available in all rounded-count scenarios
    adult_late_scenarios_available = !is.na(adult_late_proportion_s0) & !is.na(adult_late_proportion_s2) & !is.na(adult_late_proportion_s4),  # Marks adult late-contact records available in all rounded-count scenarios
    adult_no_contact_scenarios_available = !is.na(adult_no_contact_proportion_s0) & !is.na(adult_no_contact_proportion_s2) & !is.na(adult_no_contact_proportion_s4)  # Marks adult no-contact records available in all rounded-count scenarios
  )  # Finishes deriving monthly backlog outcomes

# Require every scenario numerator to remain within its disclosure-compatible denominator.
assert_true(  # Checks all six substituted numerators
  all(area_month$late_numerator_s0 <= area_month$late_denominator) &&  # Checks the zero late-contact assignment
    all(area_month$late_numerator_s2 <= area_month$late_denominator) &&  # Checks the midpoint late-contact assignment
    all(area_month$late_numerator_s4 <= area_month$late_denominator) &&  # Checks the upper late-contact assignment
    all(area_month$no_contact_numerator_s0 <= area_month$no_contact_denominator) &&  # Checks the zero no-contact assignment
    all(area_month$no_contact_numerator_s2 <= area_month$no_contact_denominator) &&  # Checks the midpoint no-contact assignment
    all(area_month$no_contact_numerator_s4 <= area_month$no_contact_denominator) &&  # Checks the upper no-contact assignment
    all(area_month$child_prolonged_numerator_s0 <= area_month$child_prolonged_denominator, na.rm = TRUE) &&  # Checks the zero child prolonged-referral assignment
    all(area_month$child_prolonged_numerator_s2 <= area_month$child_prolonged_denominator, na.rm = TRUE) &&  # Checks the midpoint child prolonged-referral assignment
    all(area_month$child_prolonged_numerator_s4 <= area_month$child_prolonged_denominator, na.rm = TRUE) &&  # Checks the upper child prolonged-referral assignment
    all(area_month$adult_prolonged_numerator_s0 <= area_month$adult_prolonged_denominator, na.rm = TRUE) &&  # Checks the zero adult prolonged-referral assignment
    all(area_month$adult_prolonged_numerator_s2 <= area_month$adult_prolonged_denominator, na.rm = TRUE) &&  # Checks the midpoint adult prolonged-referral assignment
    all(area_month$adult_prolonged_numerator_s4 <= area_month$adult_prolonged_denominator, na.rm = TRUE) &&  # Checks the upper adult prolonged-referral assignment
    all(area_month$child_late_numerator_s0 <= area_month$child_late_denominator, na.rm = TRUE) &&  # Checks the zero child late-contact assignment
    all(area_month$child_late_numerator_s2 <= area_month$child_late_denominator, na.rm = TRUE) &&  # Checks the midpoint child late-contact assignment
    all(area_month$child_late_numerator_s4 <= area_month$child_late_denominator, na.rm = TRUE) &&  # Checks the upper child late-contact assignment
    all(area_month$child_no_contact_numerator_s0 <= area_month$child_no_contact_denominator, na.rm = TRUE) &&  # Checks the zero child no-contact assignment
    all(area_month$child_no_contact_numerator_s2 <= area_month$child_no_contact_denominator, na.rm = TRUE) &&  # Checks the midpoint child no-contact assignment
    all(area_month$child_no_contact_numerator_s4 <= area_month$child_no_contact_denominator, na.rm = TRUE) &&  # Checks the upper child no-contact assignment
    all(area_month$adult_late_numerator_s0 <= area_month$adult_late_denominator, na.rm = TRUE) &&  # Checks the zero adult late-contact assignment
    all(area_month$adult_late_numerator_s2 <= area_month$adult_late_denominator, na.rm = TRUE) &&  # Checks the midpoint adult late-contact assignment
    all(area_month$adult_late_numerator_s4 <= area_month$adult_late_denominator, na.rm = TRUE) &&  # Checks the upper adult late-contact assignment
    all(area_month$adult_no_contact_numerator_s0 <= area_month$adult_no_contact_denominator, na.rm = TRUE) &&  # Checks the zero adult no-contact assignment
    all(area_month$adult_no_contact_numerator_s2 <= area_month$adult_no_contact_denominator, na.rm = TRUE) &&  # Checks the midpoint adult no-contact assignment
    all(area_month$adult_no_contact_numerator_s4 <= area_month$adult_no_contact_denominator, na.rm = TRUE),  # Checks the upper adult no-contact assignment
  "A suppressed-count assignment exceeds its denominator."  # Explains an impossible disclosure scenario
)  # Finishes checking scenario numerators

# Collect every derived backlog proportion for a common range check.
derived_proportions <- c(  # Lists complete-case and scenario proportions
  "prolonged_proportion",  # Includes the prolonged backlog share
  "child_prolonged_proportion_complete_case", "child_prolonged_proportion_s0", "child_prolonged_proportion_s2", "child_prolonged_proportion_s4",  # Includes all child prolonged-referral variants
  "adult_prolonged_proportion_complete_case", "adult_prolonged_proportion_s0", "adult_prolonged_proportion_s2", "adult_prolonged_proportion_s4",  # Includes all adult prolonged-referral variants
  "late_proportion_complete_case",  # Includes complete-case late contact
  "late_proportion_s0", "late_proportion_s2", "late_proportion_s4",  # Includes all late-contact scenarios
  "no_contact_proportion_complete_case",  # Includes complete-case no contact
  "no_contact_proportion_s0", "no_contact_proportion_s2", "no_contact_proportion_s4",  # Includes all no-contact scenarios
  "child_late_proportion_complete_case", "child_late_proportion_s0", "child_late_proportion_s2", "child_late_proportion_s4", "child_late_published_proportion",  # Includes child late-contact count and published variants
  "child_no_contact_proportion_complete_case", "child_no_contact_proportion_s0", "child_no_contact_proportion_s2", "child_no_contact_proportion_s4", "child_no_contact_published_proportion",  # Includes child no-contact count and published variants
  "adult_late_proportion_complete_case", "adult_late_proportion_s0", "adult_late_proportion_s2", "adult_late_proportion_s4", "adult_late_published_proportion",  # Includes adult late-contact count and published variants
  "adult_no_contact_proportion_complete_case", "adult_no_contact_proportion_s0", "adult_no_contact_proportion_s2", "adult_no_contact_proportion_s4", "adult_no_contact_published_proportion"  # Includes adult no-contact count and published variants
)  # Finishes listing derived proportions

# Flatten the derived proportions for one missing-aware range check.
proportion_values <- unlist(select(area_month, all_of(derived_proportions)))  # Combines all proportion values while retaining missing records

# Require every observed derived proportion to lie between zero and one.
assert_true(  # Checks the mathematical range of all backlog outcomes
  all(proportion_values[!is.na(proportion_values)] >= 0 & proportion_values[!is.na(proportion_values)] <= 1),  # Allows missing complete-case values but no impossible observed values
  "A derived backlog proportion is outside zero to one."  # Explains an invalid derived proportion
)  # Finishes checking backlog proportion ranges

# Mark areas with complete 12-month records for each backlog handling rule.
area_month <- area_month %>%  # Starts with monthly outcome availability flags
  group_by(sicbl_code_hcode) %>%  # Evaluates completeness separately within each sub-ICB
  mutate(  # Repeats each area-level balance result across its 12 records
    balanced_prolonged = sum(complete_case_prolonged) == 12L,  # Marks areas with 12 observed prolonged-backlog records
    balanced_child_prolonged_complete_case = sum(complete_case_child_prolonged) == 12L,  # Marks complete child prolonged-referral panels
    balanced_child_prolonged_scenarios = sum(child_prolonged_scenarios_available) == 12L,  # Marks child panels retained in every suppression scenario
    balanced_adult_prolonged_complete_case = sum(complete_case_adult_prolonged) == 12L,  # Marks complete adult prolonged-referral panels
    balanced_adult_prolonged_scenarios = sum(adult_prolonged_scenarios_available) == 12L,  # Marks adult panels retained in every suppression scenario
    balanced_late_complete_case = sum(complete_case_late) == 12L,  # Marks areas with 12 observed late-contact records
    balanced_late_scenarios = sum(late_scenarios_available) == 12L,  # Marks areas available in every late-contact scenario month
    balanced_no_contact_complete_case = sum(complete_case_no_contact) == 12L,  # Marks areas with 12 observed no-contact records
    balanced_no_contact_scenarios = sum(no_contact_scenarios_available) == 12L,  # Marks areas available in every no-contact scenario month
    balanced_child_late_complete_case = sum(complete_case_child_late) == 12L,  # Marks complete published child late-contact panels
    balanced_child_late_scenarios = sum(child_late_scenarios_available) == 12L,  # Marks complete child late-contact count-scenario panels
    balanced_child_no_contact_complete_case = sum(complete_case_child_no_contact) == 12L,  # Marks complete published child no-contact panels
    balanced_child_no_contact_scenarios = sum(child_no_contact_scenarios_available) == 12L,  # Marks complete child no-contact count-scenario panels
    balanced_adult_late_complete_case = sum(complete_case_adult_late) == 12L,  # Marks complete published adult late-contact panels
    balanced_adult_late_scenarios = sum(adult_late_scenarios_available) == 12L,  # Marks complete adult late-contact count-scenario panels
    balanced_adult_no_contact_complete_case = sum(complete_case_adult_no_contact) == 12L,  # Marks complete published adult no-contact panels
    balanced_adult_no_contact_scenarios = sum(adult_no_contact_scenarios_available) == 12L  # Marks complete adult no-contact count-scenario panels
  ) %>%  # Passes the flagged panel to group removal
  ungroup()  # Restores an ungrouped area-month table

# Select the four non-overlapping quarter ends and mark complete waiting-time panels.
area_quarter <- area_month %>%  # Starts with the fully derived monthly panel
  filter(is_quarter_end) %>%  # Retains March, June, September, and December
  mutate(  # Creates the chronological quarter label
    quarter = factor(  # Converts matched quarter positions to a labelled factor
      match(reporting_period_end, config$quarter_ends),  # Matches each date to the four configured quarter ends
      levels = 1:4,  # Fixes the chronological factor order
      labels = c("March", "June", "September", "December")  # Gives each quarter its month-end label
    )  # Finishes creating the quarter factor
  ) %>%  # Passes quarter-labelled records to area-level completeness checks
  group_by(sicbl_code_hcode) %>%  # Evaluates waiting-time completeness within each sub-ICB
  mutate(  # Repeats each area-level four-quarter result across its records
    balanced_asd25 = sum(!is.na(asd25)) == 4L,  # Marks complete all-age waiting-time panels
    balanced_asd25_child = sum(!is.na(asd25_child)) == 4L,  # Marks complete child waiting-time panels
    balanced_asd25_adult = sum(!is.na(asd25_adult)) == 4L  # Marks complete adult waiting-time panels
  ) %>%  # Passes the flagged panel to group removal
  ungroup()  # Restores an ungrouped area-quarter table

# Require 424 valid records across the four configured quarter ends.
assert_true(  # Checks quarterly size, area coverage, and date matching
  nrow(area_quarter) == 106L * 4L &&  # Requires four records for each of 106 areas
    n_distinct(area_quarter$sicbl_code_hcode) == 106L &&  # Requires all analytical areas
    !anyNA(area_quarter$quarter),  # Requires every selected date to match a configured quarter
  "The quarter-end subset did not produce 424 valid area-quarter records."  # Explains an invalid quarterly panel
)  # Finishes checking the area-quarter grain

# Pair each published waiting-time median with its contacted-referral count.
median_count_pairs <- tribble(  # Defines the three information-volume checks
  ~outcome, ~median_variable, ~count_variable, ~suppressed_count_variable,  # Names the check fields
  "ASD25", "asd25", "asd26", "suppressed_ASD26",  # Pairs the all-age median and count
  "ASD25 child", "asd25_child", "asd26_child", "suppressed_ASD26a",  # Pairs the child median and count
  "ASD25 adult", "asd25_adult", "asd26_adult", "suppressed_ASD26b"  # Pairs the adult median and count
)  # Finishes defining median-count pairs

# Summarise count availability for every observed waiting-time median.
median_count_checks <- pmap_dfr(  # Applies the same check to each median-count pair
  median_count_pairs,  # Supplies the three defined outcome pairs
  function(outcome, median_variable, count_variable, suppressed_count_variable) {  # Checks one waiting-time outcome
    observed_median <- !is.na(area_quarter[[median_variable]])  # Marks area-quarters with a published median
    tibble(  # Returns count-availability evidence for this outcome
      outcome = outcome,  # Records the waiting-time outcome name
      observed_medians = sum(observed_median),  # Counts published medians
      count_available = sum(observed_median & !is.na(area_quarter[[count_variable]])),  # Counts observed medians with a visible contacted-referral count
      count_suppressed = sum(observed_median & area_quarter[[suppressed_count_variable]]),  # Counts observed medians with a suppressed count
      nonpositive_counts = sum(observed_median & area_quarter[[count_variable]] <= 0, na.rm = TRUE)  # Counts invalid zero or negative information volumes
    )  # Finishes the outcome-specific count summary
  }  # Finishes checking one median-count pair
)  # Finishes checking all three waiting-time outcomes

# Require a visible positive contacted-referral count for every observed median.
assert_true(  # Checks the information-volume source for modelled medians
  all(median_count_checks$observed_medians == median_count_checks$count_available) &&  # Requires a count beside every observed median
    all(median_count_checks$count_suppressed == 0L) &&  # Rejects suppressed counts beside observed medians
    all(median_count_checks$nonpositive_counts == 0L),  # Rejects zero or negative counts
  "An observed ASD25-family median lacks a positive ASD26-family count."  # Explains an invalid median-count pair
)  # Finishes checking contacted-referral counts

# Return the lowest count compatible with nearest-five rounding.
rounded_count_lower <- function(value) {  # Defines the lower endpoint used in reconciliation
  pmax(5, value - 2)  # Subtracts two while enforcing the minimum published unsuppressed count
}  # Finishes calculating the lower rounded-count endpoint

# Return the highest count compatible with nearest-five rounding.
rounded_count_upper <- function(value) {  # Defines the upper endpoint used in reconciliation
  value + 2  # Adds two to the published nearest-five count
}  # Finishes calculating the upper rounded-count endpoint

# Compare one count-derived percentage with its published percentage.
build_rounding_check <- function(data, numerator, denominator, percentage, suppressed_numerator, suppressed_percentage, outcome_name) {  # Defines one publisher-rounding check
  check_data <- data %>%  # Starts with the monthly analytical records
    transmute(  # Retains and renames only fields required by the check
      reporting_period_end,  # Retains the month end
      sicbl_code_hcode,  # Retains the sub-ICB identifier
      outcome = outcome_name,  # Records the numerator-denominator comparison
      numerator = .data[[numerator]],  # Retrieves the selected published numerator
      denominator = .data[[denominator]],  # Retrieves the selected published denominator
      published_percentage = .data[[percentage]],  # Retrieves the selected published percentage
      numerator_suppressed = .data[[suppressed_numerator]],  # Retrieves the numerator disclosure flag
      percentage_suppressed = .data[[suppressed_percentage]]  # Retrieves the percentage disclosure flag
    )  # Finishes selecting rounding-check fields
  check_data %>%  # Starts with the selected count and percentage fields
    mutate(  # Derives compatible count and percentage intervals
      eligible = !numerator_suppressed & !percentage_suppressed & !is.na(numerator) & !is.na(denominator) & !is.na(published_percentage),  # Restricts the comparison to visible complete values
      numerator_lower = if_else(eligible, rounded_count_lower(numerator), NA_real_),  # Calculates the lowest compatible numerator
      numerator_upper = if_else(eligible, rounded_count_upper(numerator), NA_real_),  # Calculates the highest compatible numerator
      denominator_lower = if_else(eligible, rounded_count_lower(denominator), NA_real_),  # Calculates the lowest compatible denominator
      denominator_upper = if_else(eligible, rounded_count_upper(denominator), NA_real_),  # Calculates the highest compatible denominator
      derived_percentage_lower = 100 * numerator_lower / denominator_upper,  # Calculates the lowest compatible derived percentage
      derived_percentage_upper = pmin(100, 100 * numerator_upper / denominator_lower),  # Calculates the highest compatible derived percentage
      published_percentage_lower = pmax(0, published_percentage - 0.5),  # Allows the published integer percentage to round down by half a point
      published_percentage_upper = pmin(100, published_percentage + 0.5),  # Allows the published integer percentage to round up by half a point
      compatible = if_else(  # Tests overlap between derived and published intervals
        eligible,  # Performs the test only for visible complete records
        derived_percentage_upper >= published_percentage_lower & derived_percentage_lower <= published_percentage_upper,  # Requires the two intervals to overlap
        NA  # Leaves ineligible records unclassified
      )  # Finishes testing interval compatibility
    )  # Finishes deriving rounding compatibility
}  # Finishes the publisher-rounding function

# Check the ASD18-to-ASD16a percentage against published ASD19.
rounding_asd18 <- build_rounding_check(  # Builds the broad contact-related reconciliation
  area_month, "ASD18", "ASD16a", "ASD19",  # Supplies the published count and percentage fields
  "suppressed_ASD18", "suppressed_ASD19", "ASD18 / ASD16a"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18 against ASD19

# Check the ASD18a-to-ASD16a percentage against published ASD19a.
rounding_asd18a <- build_rounding_check(  # Builds the late-contact reconciliation
  area_month, "ASD18a", "ASD16a", "ASD19a",  # Supplies the published count and percentage fields
  "suppressed_ASD18a", "suppressed_ASD19a", "ASD18a / ASD16a"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18a against ASD19a

# Check the ASD18b-to-ASD16a percentage against published ASD19b.
rounding_asd18b <- build_rounding_check(  # Builds the no-contact reconciliation
  area_month, "ASD18b", "ASD16a", "ASD19b",  # Supplies the published count and percentage fields
  "suppressed_ASD18b", "suppressed_ASD19b", "ASD18b / ASD16a"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18b against ASD19b

# Check the child late-first-appointment percentage against its rounded components.
rounding_asd18e <- build_rounding_check(  # Builds the child late-contact reconciliation
  area_month, "ASD18e", "ASD16c", "ASD19e",  # Supplies child numerator, denominator, and percentage fields
  "suppressed_ASD18e", "suppressed_ASD19e", "ASD18e / ASD16c"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18e against ASD19e

# Check the child no-contact percentage against its rounded components.
rounding_asd18f <- build_rounding_check(  # Builds the child no-contact reconciliation
  area_month, "ASD18f", "ASD16c", "ASD19f",  # Supplies child numerator, denominator, and percentage fields
  "suppressed_ASD18f", "suppressed_ASD19f", "ASD18f / ASD16c"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18f against ASD19f

# Check the adult late-first-appointment percentage against its rounded components.
rounding_asd18g <- build_rounding_check(  # Builds the adult late-contact reconciliation
  area_month, "ASD18g", "ASD16e", "ASD19g",  # Supplies adult numerator, denominator, and percentage fields
  "suppressed_ASD18g", "suppressed_ASD19g", "ASD18g / ASD16e"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18g against ASD19g

# Check the adult no-contact percentage against its rounded components.
rounding_asd18h <- build_rounding_check(  # Builds the adult no-contact reconciliation
  area_month, "ASD18h", "ASD16e", "ASD19h",  # Supplies adult numerator, denominator, and percentage fields
  "suppressed_ASD18h", "suppressed_ASD19h", "ASD18h / ASD16e"  # Supplies disclosure flags and the output label
)  # Finishes checking ASD18h against ASD19h

# Combine all seven count-to-percentage reconciliation results.
rounding_compatibility <- bind_rows(  # Stacks the checks without changing their order
  rounding_asd18, rounding_asd18a, rounding_asd18b,  # Supplies the three all-age checks
  rounding_asd18e, rounding_asd18f, rounding_asd18g, rounding_asd18h  # Supplies four age-stratified checks
)  # Finishes combining rounding checks

# Require exactly the seven intended count-to-percentage mappings.
expected_rounding_outcomes <- c(  # Lists the fixed rounding-audit labels
  "ASD18 / ASD16a", "ASD18a / ASD16a", "ASD18b / ASD16a",  # Includes the three all-age mappings
  "ASD18e / ASD16c", "ASD18f / ASD16c", "ASD18g / ASD16e", "ASD18h / ASD16e"  # Includes four age-stratified mappings
)  # Finishes listing rounding-audit labels

# Stop if a mapping is omitted, duplicated, or introduced unintentionally.
assert_true(  # Checks the complete rounding-audit outcome set
  setequal(unique(rounding_compatibility$outcome), expected_rounding_outcomes) &&  # Requires exactly the seven expected labels
    nrow(rounding_compatibility) == 1272L * length(expected_rounding_outcomes),  # Requires one row per area-month and mapping
  "The count-to-percentage rounding audit does not contain the seven planned mappings."  # Explains an incomplete rounding audit
)  # Finishes checking rounding-audit mappings

# Require every eligible count-derived interval to overlap its published interval.
assert_true(  # Checks all visible publisher percentages
  all(rounding_compatibility$compatible[rounding_compatibility$eligible]),  # Requires compatibility wherever the comparison is possible
  "A component-derived proportion conflicts with publisher rounding."  # Explains a count-percentage reconciliation failure
)  # Finishes checking rounding compatibility

# Save detailed evidence from the publisher-rounding checks.
write_csv(  # Writes one row per area-month and checked component
  rounding_compatibility,  # Supplies all eligibility, interval, and compatibility fields
  file.path(config$log_dir, "rounding_compatibility.csv"),  # Uses the analysis log directory
  na = ""  # Writes ineligible interval fields as empty values
)  # Finishes saving rounding evidence

# Retain only fields used by later monthly backlog analyses.
analysis_area_month <- area_month %>%  # Starts with the complete checked area-month table
  select(  # Removes waiting-time, raw disclosure, and temporary balance fields not used downstream
    reporting_period_end, is_quarter_end,  # Retains month timing and quarter-end selection fields
    sicbl_code_hcode, subicb_name, icb_code,  # Retains area identification and clustering fields
    resident_population, pct_under18, pct_female, pct_nonwhite, pct_urban,  # Retains population and composition covariates
    imd, imd_sd, income, income_sd, imd_quintile,  # Retains deprivation measures used in descriptions and models
    month_index, month,  # Retains numeric and labelled calendar month fields
    ASD16a, ASD16b, ASD16c, ASD16d, ASD16e,  # Retains all-age, child, and adult caseloads for missingness comparisons
    prolonged_numerator, prolonged_denominator, prolonged_proportion,  # Retains the prolonged-backlog model fields
    child_prolonged_numerator_complete_case, child_prolonged_numerator_s0, child_prolonged_numerator_s2, child_prolonged_numerator_s4, child_prolonged_denominator,  # Retains child prolonged-referral rounded-count inputs
    child_prolonged_proportion_complete_case, child_prolonged_proportion_s0, child_prolonged_proportion_s2, child_prolonged_proportion_s4,  # Retains child prolonged-referral outcome variants
    adult_prolonged_numerator_complete_case, adult_prolonged_numerator_s0, adult_prolonged_numerator_s2, adult_prolonged_numerator_s4, adult_prolonged_denominator,  # Retains adult prolonged-referral rounded-count inputs
    adult_prolonged_proportion_complete_case, adult_prolonged_proportion_s0, adult_prolonged_proportion_s2, adult_prolonged_proportion_s4,  # Retains adult prolonged-referral outcome variants
    late_numerator_complete_case, late_numerator_s0, late_numerator_s2, late_numerator_s4, late_denominator,  # Retains all late-contact numerators and their denominator
    late_proportion_complete_case, late_proportion_s0, late_proportion_s2, late_proportion_s4,  # Retains all late-contact outcome variants
    no_contact_numerator_complete_case, no_contact_numerator_s0, no_contact_numerator_s2, no_contact_numerator_s4, no_contact_denominator,  # Retains all no-contact numerators and their denominator
    no_contact_proportion_complete_case, no_contact_proportion_s0, no_contact_proportion_s2, no_contact_proportion_s4,  # Retains all no-contact outcome variants
    child_late_numerator_complete_case, child_late_numerator_s0, child_late_numerator_s2, child_late_numerator_s4, child_late_denominator,  # Retains child late-contact rounded-count inputs
    child_late_proportion_complete_case, child_late_proportion_s0, child_late_proportion_s2, child_late_proportion_s4, child_late_published_proportion,  # Retains child late-contact sensitivity and published outcomes
    child_no_contact_numerator_complete_case, child_no_contact_numerator_s0, child_no_contact_numerator_s2, child_no_contact_numerator_s4, child_no_contact_denominator,  # Retains child no-contact rounded-count inputs
    child_no_contact_proportion_complete_case, child_no_contact_proportion_s0, child_no_contact_proportion_s2, child_no_contact_proportion_s4, child_no_contact_published_proportion,  # Retains child no-contact sensitivity and published outcomes
    adult_late_numerator_complete_case, adult_late_numerator_s0, adult_late_numerator_s2, adult_late_numerator_s4, adult_late_denominator,  # Retains adult late-contact rounded-count inputs
    adult_late_proportion_complete_case, adult_late_proportion_s0, adult_late_proportion_s2, adult_late_proportion_s4, adult_late_published_proportion,  # Retains adult late-contact sensitivity and published outcomes
    adult_no_contact_numerator_complete_case, adult_no_contact_numerator_s0, adult_no_contact_numerator_s2, adult_no_contact_numerator_s4, adult_no_contact_denominator,  # Retains adult no-contact rounded-count inputs
    adult_no_contact_proportion_complete_case, adult_no_contact_proportion_s0, adult_no_contact_proportion_s2, adult_no_contact_proportion_s4, adult_no_contact_published_proportion,  # Retains adult no-contact sensitivity and published outcomes
    open_referrals_per_100k,  # Retains the population-standardised backlog descriptor
    balanced_late_complete_case, balanced_no_contact_complete_case,  # Retains all-age complete-case balance flags
    balanced_child_prolonged_complete_case, balanced_adult_prolonged_complete_case,  # Retains complete child and adult prolonged-referral panel flags
    balanced_child_late_complete_case, balanced_child_no_contact_complete_case,  # Retains published child outcome balance flags
    balanced_adult_late_complete_case, balanced_adult_no_contact_complete_case  # Retains published adult outcome balance flags
  ) %>%  # Passes the downstream monthly fields to stable ordering
  arrange(sicbl_code_hcode, reporting_period_end)  # Orders records by area and month

# Require the reduced monthly source to retain every planned record and downstream field.
assert_true(  # Checks monthly grain and the fixed reduced schema
  nrow(analysis_area_month) == 1272L &&  # Requires 106 areas by 12 months
    n_distinct(analysis_area_month$sicbl_code_hcode) == 106L &&  # Requires all analytical areas
    ncol(analysis_area_month) == 110L,  # Requires the original fields plus child and adult prolonged-referral additions
  "The reduced monthly analysis dataset has an unexpected grain or schema."  # Explains a missing record or downstream field
)  # Finishes checking the monthly analytical source

# Save the monthly dataset used by backlog models and diagnostics.
write_csv(  # Writes the reduced area-month analytical source
  analysis_area_month,  # Supplies only fields used after this stage
  file.path(config$derived_dir, "analysis_area_month.csv"),  # Uses the derived-data directory
  na = ""  # Writes missing complete-case outcomes as empty values
)  # Finishes saving the monthly analysis dataset

# Retain only fields used by later quarterly waiting-time analyses.
analysis_area_quarter <- area_quarter %>%  # Starts with the complete checked area-quarter table
  select(  # Removes monthly backlog, raw disclosure, and redundant period fields
    reporting_period_end, quarter,  # Retains the quarter date and chronological label
    sicbl_code_hcode, subicb_name, icb_code,  # Retains area identification and clustering fields
    resident_population, pct_under18, pct_female, pct_nonwhite, pct_urban,  # Retains population and composition covariates
    imd, imd_sd, income, income_sd, imd_quintile,  # Retains deprivation measures used in descriptions and models
    ASD16,  # Retains the relevant caseload for waiting-time missingness comparisons
    asd25, asd25_child, asd25_adult,  # Retains the three published median waiting-time outcomes
    asd26, asd26_child, asd26_adult,  # Retains their contacted-referral information volumes
    balanced_asd25, balanced_asd25_child, balanced_asd25_adult  # Retains complete-panel flags used in sensitivity analyses
  ) %>%  # Passes the downstream quarterly fields to stable ordering
  arrange(sicbl_code_hcode, reporting_period_end)  # Orders records by area and quarter

# Save the quarterly dataset used by waiting-time models and figures.
write_csv(  # Writes the reduced area-quarter analytical source
  analysis_area_quarter,  # Supplies only fields used after this stage
  file.path(config$derived_dir, "analysis_area_quarter.csv"),  # Uses the derived-data directory
  na = ""  # Writes suppressed median outcomes as empty values
)  # Finishes saving the quarterly analysis dataset

# Summarise suppression and missingness in each outcome's native time unit.
suppression_missingness <- bind_rows(  # Stacks quarterly waiting-time and monthly backlog summaries
  area_quarter %>% transmute(reporting_period_end, time_basis = "Quarter", outcome = "ASD25", suppressed = suppressed_ASD25, missing = is.na(asd25)),  # Summarises all-age waiting-time availability
  area_quarter %>% transmute(reporting_period_end, time_basis = "Quarter", outcome = "ASD25 child", suppressed = suppressed_ASD25a, missing = is.na(asd25_child)),  # Summarises child waiting-time availability
  area_quarter %>% transmute(reporting_period_end, time_basis = "Quarter", outcome = "ASD25 adult", suppressed = suppressed_ASD25b, missing = is.na(asd25_adult)),  # Summarises adult waiting-time availability
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Prolonged backlog", suppressed = !complete_case_prolonged, missing = !complete_case_prolonged),  # Summarises prolonged-backlog completeness
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Child prolonged open referral", suppressed = !complete_case_child_prolonged, missing = !complete_case_child_prolonged),  # Summarises child prolonged-referral completeness
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Adult prolonged open referral", suppressed = !complete_case_adult_prolonged, missing = !complete_case_adult_prolonged),  # Summarises adult prolonged-referral completeness
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Late contact", suppressed = !complete_case_late, missing = !complete_case_late),  # Summarises late-contact complete cases
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "No contact", suppressed = !complete_case_no_contact, missing = !complete_case_no_contact),  # Summarises no-contact complete cases
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Child late contact", suppressed = suppressed_ASD19e, missing = is.na(child_late_published_proportion)),  # Summarises published child late-contact availability
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Child no contact", suppressed = suppressed_ASD19f, missing = is.na(child_no_contact_published_proportion)),  # Summarises published child no-contact availability
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Adult late contact", suppressed = suppressed_ASD19g, missing = is.na(adult_late_published_proportion)),  # Summarises published adult late-contact availability
  area_month %>% transmute(reporting_period_end, time_basis = "Month", outcome = "Adult no contact", suppressed = suppressed_ASD19h, missing = is.na(adult_no_contact_published_proportion))  # Summarises published adult no-contact availability
) %>%  # Passes record-level availability to period-outcome aggregation
  group_by(reporting_period_end, time_basis, outcome) %>%  # Groups records within each outcome period
  summarise(  # Counts eligible, suppressed, missing, and usable area-periods
    eligible_area_periods = n(),  # Counts all 106 areas in the period
    suppressed_area_periods = sum(suppressed),  # Counts disclosure-controlled area-periods
    missing_area_periods = sum(missing),  # Counts area-periods excluded as missing
    usable_area_periods = sum(!missing),  # Counts area-periods available for complete-case analysis
    .groups = "drop"  # Returns an ungrouped summary table
  )  # Finishes summarising suppression and missingness

# Require 12 outcomes across their complete calendar-2025 reporting periods.
assert_true(  # Checks the full availability log before saving it
  nrow(suppression_missingness) == 120L &&  # Requires three outcomes by four quarters plus nine outcomes by 12 months
    n_distinct(suppression_missingness$outcome) == 12L &&  # Requires all 12 substantive outcomes
    all(suppression_missingness$eligible_area_periods == 106L),  # Requires every period to begin with all 106 areas
  "Suppression and missingness output has an unexpected outcome-period structure."  # Explains an incomplete availability log
)  # Finishes checking suppression and missingness output

# Save outcome-specific missingness counts for reporting.
write_csv(  # Writes one row per outcome period
  suppression_missingness,  # Supplies eligible, missing, and usable counts
  file.path(config$log_dir, "suppression_missingness.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving suppression and missingness

# Record observations, contributing areas, and balanced panels for every planned outcome.
model_sample_flow <- tribble(  # Creates the prespecified model-sample table
  ~outcome, ~time_basis, ~eligible_area_periods, ~usable_area_periods, ~contributing_areas, ~balanced_areas, ~handling,  # Names the sample-flow fields
  "ASD25", "Four non-overlapping quarters", nrow(area_quarter),  # Identifies the all-age quarterly outcome and eligible records
  sum(!is.na(area_quarter$asd25)),  # Counts usable all-age area-quarters
  n_distinct(area_quarter$sicbl_code_hcode[!is.na(area_quarter$asd25)]),  # Counts areas contributing an all-age median
  n_distinct(area_quarter$sicbl_code_hcode[area_quarter$balanced_asd25]),  # Counts complete all-age panels
  "Suppressed medians remain missing",  # Records all-age missing-value handling
  "ASD25 child", "Four non-overlapping quarters", nrow(area_quarter),  # Identifies the child quarterly outcome and eligible records
  sum(!is.na(area_quarter$asd25_child)),  # Counts usable child area-quarters
  n_distinct(area_quarter$sicbl_code_hcode[!is.na(area_quarter$asd25_child)]),  # Counts areas contributing a child median
  n_distinct(area_quarter$sicbl_code_hcode[area_quarter$balanced_asd25_child]),  # Counts complete child panels
  "Suppressed medians remain missing",  # Records child missing-value handling
  "ASD25 adult", "Four non-overlapping quarters", nrow(area_quarter),  # Identifies the adult quarterly outcome and eligible records
  sum(!is.na(area_quarter$asd25_adult)),  # Counts usable adult area-quarters
  n_distinct(area_quarter$sicbl_code_hcode[!is.na(area_quarter$asd25_adult)]),  # Counts areas contributing an adult median
  n_distinct(area_quarter$sicbl_code_hcode[area_quarter$balanced_asd25_adult]),  # Counts complete adult panels
  "Suppressed medians remain missing",  # Records adult missing-value handling
  "Prolonged backlog", "Twelve monthly cross-sections", nrow(area_month),  # Identifies the prolonged monthly outcome and eligible records
  sum(area_month$complete_case_prolonged),  # Counts usable prolonged-backlog area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_prolonged]),  # Counts contributing prolonged-backlog areas
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_prolonged]),  # Counts complete prolonged-backlog panels
  "Complete observed counts",  # Records prolonged-backlog handling
  "Child prolonged open referral complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies the complete-case child prolonged-referral outcome
  sum(area_month$complete_case_child_prolonged),  # Counts usable child prolonged-referral area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_child_prolonged]),  # Counts contributing child prolonged-referral areas
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_child_prolonged_complete_case]),  # Counts complete child prolonged-referral panels
  "Rounded ASD16c/ASD16b counts; suppressed values remain missing",  # Records complete-case child prolonged-referral handling
  "Child prolonged open referral scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies child prolonged-referral numerator scenarios
  sum(area_month$child_prolonged_scenarios_available),  # Counts child area-months retained under all numerator assignments
  n_distinct(area_month$sicbl_code_hcode[area_month$child_prolonged_scenarios_available]),  # Counts areas contributing to child numerator scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_child_prolonged_scenarios]),  # Counts complete child scenario panels
  suppression_description,  # Records child suppressed-numerator assignments
  "Adult prolonged open referral complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies the complete-case adult prolonged-referral outcome
  sum(area_month$complete_case_adult_prolonged),  # Counts usable adult prolonged-referral area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_adult_prolonged]),  # Counts contributing adult prolonged-referral areas
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_adult_prolonged_complete_case]),  # Counts complete adult prolonged-referral panels
  "Rounded ASD16e/ASD16d counts; suppressed values remain missing",  # Records complete-case adult prolonged-referral handling
  "Adult prolonged open referral scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies adult prolonged-referral numerator scenarios
  sum(area_month$adult_prolonged_scenarios_available),  # Counts adult area-months retained under all numerator assignments
  n_distinct(area_month$sicbl_code_hcode[area_month$adult_prolonged_scenarios_available]),  # Counts areas contributing to adult numerator scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_adult_prolonged_scenarios]),  # Counts complete adult scenario panels
  suppression_description,  # Records adult suppressed-numerator assignments
  "Late contact complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies complete-case late contact and eligible records
  sum(area_month$complete_case_late),  # Counts usable complete-case late-contact area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_late]),  # Counts areas contributing complete-case late contact
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_late_complete_case]),  # Counts complete late-contact panels
  "Outcome-specific complete case",  # Records complete-case late-contact handling
  "Late contact scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies late-contact scenarios and eligible records
  sum(area_month$late_scenarios_available),  # Counts area-months available under all late-contact assignments
  n_distinct(area_month$sicbl_code_hcode[area_month$late_scenarios_available]),  # Counts areas contributing to late-contact scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_late_scenarios]),  # Counts complete late-contact scenario panels
  suppression_description,  # Records the late-contact suppressed-count assignments
  "No contact complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies complete-case no contact and eligible records
  sum(area_month$complete_case_no_contact),  # Counts usable complete-case no-contact area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_no_contact]),  # Counts areas contributing complete-case no contact
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_no_contact_complete_case]),  # Counts complete no-contact panels
  "Outcome-specific complete case",  # Records complete-case no-contact handling
  "No contact scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies no-contact scenarios and eligible records
  sum(area_month$no_contact_scenarios_available),  # Counts area-months available under all no-contact assignments
  n_distinct(area_month$sicbl_code_hcode[area_month$no_contact_scenarios_available]),  # Counts areas contributing to no-contact scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_no_contact_scenarios]),  # Counts complete no-contact scenario panels
  suppression_description,  # Records the no-contact suppressed-count assignments
  "Child late contact complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies the published child late-contact outcome
  sum(area_month$complete_case_child_late),  # Counts usable published child late-contact area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_child_late]),  # Counts contributing child late-contact areas
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_child_late_complete_case]),  # Counts complete published child late-contact panels
  "Published ASD19e percentage; suppressed values remain missing",  # Records published child late-contact handling
  "Child late contact scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies rounded-count child late-contact scenarios
  sum(area_month$child_late_scenarios_available),  # Counts child late-contact records available in all count scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$child_late_scenarios_available]),  # Counts child late-contact areas in count scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_child_late_scenarios]),  # Counts complete child late-contact count-scenario panels
  suppression_description,  # Records child late-contact suppressed-numerator assignments
  "Child no contact complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies the published child no-contact outcome
  sum(area_month$complete_case_child_no_contact),  # Counts usable published child no-contact area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_child_no_contact]),  # Counts contributing child no-contact areas
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_child_no_contact_complete_case]),  # Counts complete published child no-contact panels
  "Published ASD19f percentage; suppressed values remain missing",  # Records published child no-contact handling
  "Child no contact scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies rounded-count child no-contact scenarios
  sum(area_month$child_no_contact_scenarios_available),  # Counts child no-contact records available in all count scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$child_no_contact_scenarios_available]),  # Counts child no-contact areas in count scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_child_no_contact_scenarios]),  # Counts complete child no-contact count-scenario panels
  suppression_description,  # Records child no-contact suppressed-numerator assignments
  "Adult late contact complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies the published adult late-contact outcome
  sum(area_month$complete_case_adult_late),  # Counts usable published adult late-contact area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_adult_late]),  # Counts contributing adult late-contact areas
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_adult_late_complete_case]),  # Counts complete published adult late-contact panels
  "Published ASD19g percentage; suppressed values remain missing",  # Records published adult late-contact handling
  "Adult late contact scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies rounded-count adult late-contact scenarios
  sum(area_month$adult_late_scenarios_available),  # Counts adult late-contact records available in all count scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$adult_late_scenarios_available]),  # Counts adult late-contact areas in count scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_adult_late_scenarios]),  # Counts complete adult late-contact count-scenario panels
  suppression_description,  # Records adult late-contact suppressed-numerator assignments
  "Adult no contact complete case", "Twelve monthly cross-sections", nrow(area_month),  # Identifies the published adult no-contact outcome
  sum(area_month$complete_case_adult_no_contact),  # Counts usable published adult no-contact area-months
  n_distinct(area_month$sicbl_code_hcode[area_month$complete_case_adult_no_contact]),  # Counts contributing adult no-contact areas
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_adult_no_contact_complete_case]),  # Counts complete published adult no-contact panels
  "Published ASD19h percentage; suppressed values remain missing",  # Records published adult no-contact handling
  "Adult no contact scenarios", "Twelve monthly cross-sections", nrow(area_month),  # Identifies rounded-count adult no-contact scenarios
  sum(area_month$adult_no_contact_scenarios_available),  # Counts adult no-contact records available in all count scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$adult_no_contact_scenarios_available]),  # Counts adult no-contact areas in count scenarios
  n_distinct(area_month$sicbl_code_hcode[area_month$balanced_adult_no_contact_scenarios]),  # Counts complete adult no-contact count-scenario panels
  suppression_description  # Records adult no-contact suppressed-numerator assignments
)  # Finishes recording model-sample flow

# Require all waiting-time, all-age, and age-stratified open-referral handling rows.
assert_true(  # Checks the complete model-sample flow before saving
  nrow(model_sample_flow) == 20L &&  # Requires three waiting, five all-age, and 12 age-stratified rows
    n_distinct(model_sample_flow$outcome) == 20L,  # Requires one row per planned outcome-handling rule
  "Model-sample flow does not contain all 20 planned handling rows."  # Explains an incomplete sample-flow log
)  # Finishes checking model-sample flow

# Save the prespecified model-sample flow.
write_csv(  # Writes one row per planned outcome handling rule
  model_sample_flow,  # Supplies eligible records, usable records, and area counts
  file.path(config$log_dir, "model_sample_flow.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving model-sample flow

# Document each derived outcome and its denominator or missing-value rule.
outcome_codebook <- tribble(  # Creates the outcome metadata table
  ~variable, ~unit, ~numerator_or_source, ~denominator_or_handling,  # Names the outcome metadata fields
  "asd25", "median days", "Published ASD25", "Suppressed medians missing",  # Documents all-age waiting time
  "asd25_child", "median days", "Published ASD25a", "Suppressed medians missing",  # Documents child waiting time
  "asd25_adult", "median days", "Published ASD25b", "Suppressed medians missing",  # Documents adult waiting time
  "asd26", "contacted referrals", "Published ASD26", "Information-volume descriptor and sensitivity weight",  # Documents all-age contacted-referral count
  "asd26_child", "contacted referrals", "Published ASD26a", "Information-volume descriptor and sensitivity weight",  # Documents child contacted-referral count
  "asd26_adult", "contacted referrals", "Published ASD26b", "Information-volume descriptor and sensitivity weight",  # Documents adult contacted-referral count
  "prolonged_proportion", "proportion", "ASD16a", "ASD16",  # Documents prolonged backlog
  "child_prolonged_proportion_complete_case", "proportion", "Observed rounded ASD16c", "Observed rounded ASD16b",  # Documents the complete-case child prolonged-referral outcome
  "child_prolonged_proportion_s0", "proportion", "ASD16c with suppressed values set to 0", "ASD16b; denominator suppression remains missing",  # Documents the lower child prolonged-referral scenario
  "child_prolonged_proportion_s2", "proportion", "ASD16c with suppressed values set to 2", "ASD16b; denominator suppression remains missing",  # Documents the midpoint child prolonged-referral scenario
  "child_prolonged_proportion_s4", "proportion", "ASD16c with suppressed values set to 4", "ASD16b; denominator suppression remains missing",  # Documents the upper child prolonged-referral scenario
  "adult_prolonged_proportion_complete_case", "proportion", "Observed rounded ASD16e", "Observed rounded ASD16d",  # Documents the complete-case adult prolonged-referral outcome
  "adult_prolonged_proportion_s0", "proportion", "ASD16e with suppressed values set to 0", "ASD16d; denominator suppression remains missing",  # Documents the lower adult prolonged-referral scenario
  "adult_prolonged_proportion_s2", "proportion", "ASD16e with suppressed values set to 2", "ASD16d; denominator suppression remains missing",  # Documents the midpoint adult prolonged-referral scenario
  "adult_prolonged_proportion_s4", "proportion", "ASD16e with suppressed values set to 4", "ASD16d; denominator suppression remains missing",  # Documents the upper adult prolonged-referral scenario
  "late_proportion_complete_case", "proportion", "Observed ASD18a", "ASD16a",  # Documents complete-case late contact
  "late_proportion_s0", "proportion", "ASD18a with suppressed values set to 0", "ASD16a",  # Documents the lower late-contact scenario
  "late_proportion_s2", "proportion", "ASD18a with suppressed values set to 2", "ASD16a",  # Documents the midpoint late-contact scenario
  "late_proportion_s4", "proportion", "ASD18a with suppressed values set to 4", "ASD16a",  # Documents the upper late-contact scenario
  "no_contact_proportion_complete_case", "proportion", "Observed ASD18b", "ASD16a",  # Documents complete-case no contact
  "no_contact_proportion_s0", "proportion", "ASD18b with suppressed values set to 0", "ASD16a",  # Documents the lower no-contact scenario
  "no_contact_proportion_s2", "proportion", "ASD18b with suppressed values set to 2", "ASD16a",  # Documents the midpoint no-contact scenario
  "no_contact_proportion_s4", "proportion", "ASD18b with suppressed values set to 4", "ASD16a",  # Documents the upper no-contact scenario
  "child_late_proportion_complete_case", "proportion", "Observed rounded ASD18e", "Observed rounded ASD16c",  # Documents the child late-contact rounded-count complete case
  "child_late_proportion_s0", "proportion", "ASD18e with suppressed values set to 0", "ASD16c; denominator suppression remains missing",  # Documents the lower child late-contact scenario
  "child_late_proportion_s2", "proportion", "ASD18e with suppressed values set to 2", "ASD16c; denominator suppression remains missing",  # Documents the midpoint child late-contact scenario
  "child_late_proportion_s4", "proportion", "ASD18e with suppressed values set to 4", "ASD16c; denominator suppression remains missing",  # Documents the upper child late-contact scenario
  "child_late_published_proportion", "proportion", "Published ASD19e divided by 100", "Suppressed percentages remain missing",  # Documents the central published child late-contact outcome
  "child_no_contact_proportion_complete_case", "proportion", "Observed rounded ASD18f", "Observed rounded ASD16c",  # Documents the child no-contact rounded-count complete case
  "child_no_contact_proportion_s0", "proportion", "ASD18f with suppressed values set to 0", "ASD16c; denominator suppression remains missing",  # Documents the lower child no-contact scenario
  "child_no_contact_proportion_s2", "proportion", "ASD18f with suppressed values set to 2", "ASD16c; denominator suppression remains missing",  # Documents the midpoint child no-contact scenario
  "child_no_contact_proportion_s4", "proportion", "ASD18f with suppressed values set to 4", "ASD16c; denominator suppression remains missing",  # Documents the upper child no-contact scenario
  "child_no_contact_published_proportion", "proportion", "Published ASD19f divided by 100", "Suppressed percentages remain missing",  # Documents the central published child no-contact outcome
  "adult_late_proportion_complete_case", "proportion", "Observed rounded ASD18g", "Observed rounded ASD16e",  # Documents the adult late-contact rounded-count complete case
  "adult_late_proportion_s0", "proportion", "ASD18g with suppressed values set to 0", "ASD16e; denominator suppression remains missing",  # Documents the lower adult late-contact scenario
  "adult_late_proportion_s2", "proportion", "ASD18g with suppressed values set to 2", "ASD16e; denominator suppression remains missing",  # Documents the midpoint adult late-contact scenario
  "adult_late_proportion_s4", "proportion", "ASD18g with suppressed values set to 4", "ASD16e; denominator suppression remains missing",  # Documents the upper adult late-contact scenario
  "adult_late_published_proportion", "proportion", "Published ASD19g divided by 100", "Suppressed percentages remain missing",  # Documents the central published adult late-contact outcome
  "adult_no_contact_proportion_complete_case", "proportion", "Observed rounded ASD18h", "Observed rounded ASD16e",  # Documents the adult no-contact rounded-count complete case
  "adult_no_contact_proportion_s0", "proportion", "ASD18h with suppressed values set to 0", "ASD16e; denominator suppression remains missing",  # Documents the lower adult no-contact scenario
  "adult_no_contact_proportion_s2", "proportion", "ASD18h with suppressed values set to 2", "ASD16e; denominator suppression remains missing",  # Documents the midpoint adult no-contact scenario
  "adult_no_contact_proportion_s4", "proportion", "ASD18h with suppressed values set to 4", "ASD16e; denominator suppression remains missing",  # Documents the upper adult no-contact scenario
  "adult_no_contact_published_proportion", "proportion", "Published ASD19h divided by 100", "Suppressed percentages remain missing",  # Documents the central published adult no-contact outcome
  "open_referrals_per_100k", "people per 100,000 residents", "ASD16", "Mid-2024 resident population"  # Documents population-standardised open referrals
)  # Finishes documenting derived outcomes

# Require every original and age-stratified derived outcome definition once.
assert_true(  # Checks the fixed outcome metadata schema
  nrow(outcome_codebook) == 44L &&  # Requires the original definitions plus eight age-prolonged variants
    n_distinct(outcome_codebook$variable) == 44L,  # Requires unique derived variable names
  "Outcome codebook does not contain all 44 planned definitions."  # Explains incomplete outcome metadata
)  # Finishes checking outcome metadata

# Save the outcome derivation details.
write_csv(  # Writes outcome metadata to the analysis log
  outcome_codebook,  # Supplies source, numerator, denominator, and handling definitions
  file.path(config$log_dir, "outcome_codebook.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing text as an empty field
)  # Finishes saving outcome metadata

# Confirm that monthly and quarterly dataset preparation completed.
message("Monthly and quarterly analysis data prepared")  # Reports successful completion in the run log
