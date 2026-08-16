# Prepare the 2025 sub-ICB and England autism waiting-time files
if (!exists("config", inherits = TRUE)) source("R/00_analysis_settings.R")  # Loads settings for an independent run

# Load the date functions used for NHS reporting periods.
suppressPackageStartupMessages(library(lubridate))  # Loads the NHS date-reading functions

# Read one sub-ICB AWTS release without converting suppressed values
read_awts_source <- function(path, release_id, release_order) {  # Defines the repeated sub-ICB file read
  raw_data <- read_csv(  # Reads all publisher fields as text
    path,  # Uses the registered AWTS source path
    col_types = cols(.default = col_character()),  # Preserves codes and disclosure symbols
    na = character(),  # Keeps publisher blanks distinct from missing values
    show_col_types = FALSE,  # Omits the column summary from the run output
    progress = FALSE,  # Omits the read progress display
    name_repair = "unique"  # Gives any unnamed publisher columns temporary names
  )  # Finishes reading the AWTS release
  names(raw_data) <- tolower(names(raw_data))  # Standardises publisher field names
  raw_data <- raw_data %>%  # Starts cleaning the registered AWTS rows
    select(-where(~ all(is.na(.x) | str_trim(.x) == ""))) %>%  # Removes fields that contain no published values
    mutate(  # Adds dates and release details needed to combine files
      reporting_period_start = dmy(reporting_period_start, quiet = TRUE),  # Reads the monthly period start
      reporting_period_end = dmy(reporting_period_end, quiet = TRUE),  # Reads the monthly period end
      source_release = release_id,  # Identifies the annual publication release
      source_release_order = release_order  # Orders overlapping area labels by release
    )  # Finishes preparing the AWTS release
  raw_data  # Returns the prepared publisher rows
}  # Finishes defining the sub-ICB file read

# Combine the two publication releases covering calendar 2025
awts_all <- bind_rows(  # Combines the earlier and later AWTS releases
  read_awts_source(source_path("awts_2024_25_subicb"), "2024_25", 1L),  # Reads the January-March source release
  read_awts_source(source_path("awts_2025_26_subicb"), "2025_26", 2L)  # Reads the April-December source release
)  # Finishes combining the sub-ICB releases

# Check that every publisher reporting date was read successfully
assert_true(  # Checks both reporting-date fields
  !any(is.na(awts_all$reporting_period_start) | is.na(awts_all$reporting_period_end)),  # Rejects any unreadable date
  "AWTS reporting dates could not all be parsed."  # Explains an invalid publisher date
)  # Finishes checking the AWTS dates

# Select the unstratified calendar-2025 sub-ICB records
awts_2025 <- awts_all %>%  # Starts from both registered releases
  filter(  # Keeps each month from its designated release
    (source_release == "2024_25" &  # Selects the earlier release
       reporting_period_end >= as.Date("2025-01-01") &  # Starts with January 2025
       reporting_period_end <= as.Date("2025-03-31")) |  # Ends the earlier window in March
      (source_release == "2025_26" &  # Selects the later release
         reporting_period_end >= as.Date("2025-04-01") &  # Starts the later window in April
         reporting_period_end <= as.Date("2025-12-31"))  # Ends the later window in December
  ) %>%  # Finishes selecting the non-overlapping release windows
  filter(  # Keeps the required sub-ICB publication grain
    breakdown == "CCG or Sub ICB Location - GP Practice or Residence",  # Selects sub-ICB geography
    secondary_level == "NONE",  # Excludes secondary stratification
    status == "Latest Available Data",  # Uses the final published value
    metric %in% config$required_metrics  # Keeps the analysis metrics
  ) %>%  # Finishes selecting the sub-ICB rows
  rename(  # Gives the publisher geography fields analytical names
    sicbl_code_hcode = primary_level,  # Identifies the published sub-ICB H-code
    published_area_name = primary_level_description  # Retains the publisher area label temporarily
  ) %>%  # Finishes naming the geography fields
  mutate(  # Records disclosure status and numeric values
    metric_value_raw = str_trim(metric_value),  # Removes surrounding spaces from published values
    is_suppressed = metric_value_raw == "*",  # Marks publisher-suppressed values
    is_blank = is.na(metric_value_raw) | metric_value_raw == "",  # Marks blank publisher values
    metric_value_numeric = suppressWarnings(  # Converts only visible values to numbers
      parse_double(  # Reads the published numeric value
        if_else(is_suppressed | is_blank, NA_character_, metric_value_raw)  # Leaves suppressed and blank values missing
      )  # Finishes reading the numeric value
    ),  # Finishes the disclosure-safe numeric conversion
    is_quarter_end = reporting_period_end %in% config$quarter_ends  # Marks the four waiting-time quarters
  )  # Finishes preparing the selected AWTS rows

# Check that every visible publisher value was converted to a number
assert_true(  # Checks values that are neither suppressed nor blank
  !any(!awts_2025$is_suppressed & !awts_2025$is_blank & is.na(awts_2025$metric_value_numeric)),  # Rejects failed numeric conversion
  "A non-suppressed AWTS value failed numeric parsing."  # Explains an invalid visible value
)  # Finishes checking numeric conversion

# Choose one current presentation name for each identifiable sub-ICB
presentation_names <- awts_2025 %>%  # Starts from all selected monthly area labels
  filter(sicbl_code_hcode != "UNKNOWN") %>%  # Excludes the national unknown-geography row
  arrange(sicbl_code_hcode, desc(source_release_order), desc(reporting_period_end)) %>%  # Puts the latest label first
  distinct(sicbl_code_hcode, .keep_all = TRUE) %>%  # Keeps one label per sub-ICB
  select(sicbl_code_hcode, subicb_name = published_area_name)  # Retains the H-code and chosen name

# Apply the selected sub-ICB name consistently across all months
awts_2025 <- awts_2025 %>%  # Starts from the selected AWTS records
  left_join(presentation_names, by = "sicbl_code_hcode", relationship = "many-to-one") %>%  # Adds one name to each area record
  mutate(subicb_name = if_else(sicbl_code_hcode == "UNKNOWN", "UNKNOWN", subicb_name))  # Labels the unknown-geography rows

# Record the observed reporting months for the calendar check
observed_months <- awts_2025 %>%  # Starts from the selected AWTS records
  distinct(reporting_period_end) %>%  # Keeps one row per reporting month
  arrange(reporting_period_end)  # Orders the reporting months chronologically

# Require one reporting endpoint in every month of 2025
assert_true(  # Checks the complete calendar sequence
  nrow(observed_months) == 12L &&  # Requires exactly 12 reporting months
    identical(format(observed_months$reporting_period_end, "%Y-%m"), sprintf("2025-%02d", 1:12)),  # Requires January through December
  "The combined AWTS panel does not contain all 12 months of 2025."  # Explains incomplete monthly coverage
)  # Finishes checking the reporting months

# Require every configured AWTS metric after filtering
assert_true(  # Checks the selected metric set
  setequal(unique(awts_2025$metric), config$required_metrics),  # Requires all and only the configured metrics
  "One or more required AWTS metrics are absent."  # Explains an incomplete metric set
)  # Finishes checking metric coverage

# Identify duplicated month-area-metric records
duplicate_keys <- awts_2025 %>%  # Starts from the selected AWTS records
  count(reporting_period_end, sicbl_code_hcode, metric) %>%  # Counts each expected record key
  filter(n != 1L)  # Retains duplicated record keys

# Require one row for every observed month-area-metric key
assert_true(  # Checks the publication grain
  nrow(duplicate_keys) == 0L,  # Rejects duplicated record keys
  "AWTS month-area-metric keys are not unique."  # Explains an invalid publication grain
)  # Finishes checking the record keys

# Count published geography tokens within each reporting month
area_counts <- awts_2025 %>%  # Starts from the selected AWTS records
  distinct(reporting_period_end, sicbl_code_hcode) %>%  # Keeps one row per month and geography
  count(reporting_period_end, name = "area_tokens")  # Counts identifiable areas plus UNKNOWN

# Require 106 sub-ICBs and one UNKNOWN row in every month
assert_true(  # Checks monthly geography coverage
  all(area_counts$area_tokens == 107L),  # Requires the complete published geography each month
  "An AWTS month does not contain 106 areas plus UNKNOWN."  # Explains incomplete geography coverage
)  # Finishes checking monthly geography

# Read the deprivation H-codes used by the analysis
exposure_codes <- read_csv(  # Reads the registered deprivation file as text
  source_path("imd_subicb_2025"),  # Uses the verified deprivation source path
  col_types = cols(.default = col_character()),  # Preserves the published geography codes
  show_col_types = FALSE,  # Omits the column summary from the run output
  progress = FALSE  # Omits the read progress display
) %>%  # Finishes reading the deprivation file
  distinct(sicbl_code_hcode)  # Keeps one row per deprivation H-code

# Identify AWTS sub-ICBs without a deprivation record
unlinked_awts <- awts_2025 %>%  # Starts from the selected AWTS geography
  filter(sicbl_code_hcode != "UNKNOWN") %>%  # Excludes the unknown-geography rows
  distinct(sicbl_code_hcode) %>%  # Keeps one row per identifiable sub-ICB
  anti_join(exposure_codes, by = "sicbl_code_hcode")  # Finds AWTS H-codes absent from deprivation data

# Identify deprivation sub-ICBs absent from the AWTS publication
missing_awts <- exposure_codes %>%  # Starts from the deprivation geography
  anti_join(  # Finds deprivation H-codes absent from AWTS
    awts_2025 %>% distinct(sicbl_code_hcode),  # Lists the published AWTS H-codes
    by = "sicbl_code_hcode"  # Matches the shared H-code field
  )  # Finishes identifying missing AWTS areas

# Require complete bidirectional sub-ICB linkage
assert_true(  # Checks both sides of the geography linkage
  nrow(unlinked_awts) == 0L && nrow(missing_awts) == 0L,  # Rejects unmatched H-codes in either source
  "AWTS and deprivation H-code coverage is incomplete."  # Explains incomplete analytical geography
)  # Finishes checking the H-code linkage

# Keep only fields used by later analysis stages
awts_2025_long <- awts_2025 %>%  # Starts from the verified monthly source records
  select(  # Retains the analysis dates, geography, values, and disclosure flags
    reporting_period_end, is_quarter_end,  # Keeps the reporting month and quarter marker
    sicbl_code_hcode, subicb_name,  # Keeps the analytical sub-ICB identifiers
    metric, metric_value_numeric,  # Keeps the AWTS measure and visible value
    is_suppressed, is_blank  # Keeps the two reasons for unavailable values
  ) %>%  # Finishes selecting the analytical fields
  arrange(reporting_period_end, sicbl_code_hcode, metric)  # Orders the monthly panel reproducibly

# Save the verified calendar-2025 sub-ICB panel
write_csv(  # Saves the long AWTS analysis input
  awts_2025_long,  # Uses the verified monthly sub-ICB records
  file.path(config$derived_dir, "awts_2025_long.csv"),  # Uses the derived-data directory
  na = ""  # Writes unavailable values as blank fields
)  # Finishes saving the sub-ICB panel

# Summarise suppressed and blank values by month and metric
suppression_summary <- awts_2025_long %>%  # Starts from the verified monthly panel
  group_by(reporting_period_end, metric) %>%  # Groups records by month and AWTS measure
  summarise(  # Counts published availability within each group
    rows = n(),  # Counts all published geography rows
    identifiable_rows = sum(sicbl_code_hcode != "UNKNOWN"),  # Counts identifiable sub-ICBs
    suppressed_rows = sum(is_suppressed),  # Counts publisher-suppressed values
    blank_rows = sum(is_blank),  # Counts blank publisher values
    .groups = "drop"  # Returns an ungrouped summary
  )  # Finishes the monthly availability summary

# Save the monthly source-availability record
write_csv(  # Saves suppression and blank counts
  suppression_summary,  # Uses the month-by-metric availability summary
  file.path(config$log_dir, "awts_suppression_by_month_metric.csv"),  # Uses the analysis log directory
  na = ""  # Writes missing summary values as blank fields
)  # Finishes saving the availability record

# Read one England-level AWTS release without converting suppressed values
read_england_source <- function(path, release_id) {  # Defines the repeated England file read
  england_raw <- read_csv(  # Reads all national publisher fields as text
    path,  # Uses the registered England source path
    col_types = cols(.default = col_character()),  # Preserves codes and disclosure symbols
    na = character(),  # Keeps publisher blanks distinct from missing values
    show_col_types = FALSE,  # Omits the column summary from the run output
    progress = FALSE,  # Omits the read progress display
    name_repair = "unique"  # Gives any unnamed publisher columns temporary names
  )  # Finishes reading the England release
  names(england_raw) <- tolower(names(england_raw))  # Standardises publisher field names
  england_raw <- england_raw %>%  # Starts cleaning the national source rows
    select(-where(~ all(is.na(.x) | str_trim(.x) == ""))) %>%  # Removes fields with no published values
    mutate(  # Adds reporting dates and release identity
      reporting_period_start = dmy(reporting_period_start, quiet = TRUE),  # Reads the monthly period start
      reporting_period_end = dmy(reporting_period_end, quiet = TRUE),  # Reads the monthly period end
      source_release = release_id  # Identifies the annual publication release
    )  # Finishes preparing the England release
  england_raw  # Returns the prepared national rows
}  # Finishes defining the England file read

# Select the national main-publication values for calendar 2025
england_2025 <- bind_rows(  # Combines the earlier and later England releases
  read_england_source(source_path("awts_2024_25_england"), "2024_25"),  # Reads the January-March national release
  read_england_source(source_path("awts_2025_26_england"), "2025_26")  # Reads the April-December national release
) %>%  # Finishes combining the England releases
  filter(  # Keeps each month from its designated release
    (source_release == "2024_25" &  # Selects the earlier release
       reporting_period_end >= as.Date("2025-01-01") &  # Starts with January 2025
       reporting_period_end <= as.Date("2025-03-31")) |  # Ends the earlier window in March
      (source_release == "2025_26" &  # Selects the later release
         reporting_period_end >= as.Date("2025-04-01") &  # Starts the later window in April
         reporting_period_end <= as.Date("2025-12-31")),  # Ends the later window in December
    breakdown == "England",  # Selects the national publication grain
    primary_level == "England",  # Keeps the England geography row
    secondary_level == "NONE",  # Excludes secondary stratification
    metric %in% config$required_metrics  # Keeps the analysis metrics
  ) %>%  # Finishes selecting the national records
  mutate(  # Converts the visible national values to numbers
    metric_value_raw = str_trim(metric_value),  # Removes surrounding spaces from published values
    metric_value_numeric = parse_double(metric_value_raw)  # Reads the national numeric value
  ) %>%  # Finishes reading the national values
  select(reporting_period_end, metric, england_value = metric_value_numeric) %>%  # Keeps fields used by later stages
  arrange(reporting_period_end, metric)  # Orders the national panel reproducibly

# Require one national value for every month and configured metric
assert_true(  # Checks the national main-publication panel
  nrow(england_2025) == 12L * length(config$required_metrics),  # Requires the complete month-by-metric grid
  "England reconciliation data are incomplete."  # Explains incomplete national values
)  # Finishes checking the national panel

# Save the national values used for context and reconciliation
write_csv(  # Saves the calendar-2025 England panel
  england_2025,  # Uses the selected national values
  file.path(config$derived_dir, "england_2025_long.csv"),  # Uses the derived-data directory
  na = ""  # Writes unavailable values as blank fields
)  # Finishes saving the England panel

# Select the national ASD11 and ASD17 context values for calendar 2025
england_dq_2025 <- bind_rows(  # Combines the two national data-quality releases
  read_england_source(source_path("awts_2024_25_dq"), "2024_25"),  # Reads the January-March context release
  read_england_source(source_path("awts_2025_26_dq"), "2025_26")  # Reads the April-December context release
) %>%  # Finishes combining the context releases
  filter(  # Keeps the required months and national record grain
    (source_release == "2024_25" &  # Selects the earlier release
       reporting_period_end >= as.Date("2025-01-01") &  # Starts with January 2025
       reporting_period_end <= as.Date("2025-03-31")) |  # Ends the earlier window in March
      (source_release == "2025_26" &  # Selects the later release
         reporting_period_end >= as.Date("2025-04-01") &  # Starts the later window in April
         reporting_period_end <= as.Date("2025-12-31")),  # Ends the later window in December
    status == "Latest Available Data",  # Uses the final published value
    breakdown == "England",  # Selects the national publication grain
    primary_level == "England",  # Keeps the England geography row
    secondary_level == "NONE",  # Excludes secondary stratification
    metric %in% c("ASD11", "ASD17")  # Keeps referral-count context measures
  ) %>%  # Finishes selecting the national context rows
  mutate(  # Converts the visible context values to numbers
    metric_value_raw = str_trim(metric_value),  # Removes surrounding spaces from published values
    england_value = parse_double(metric_value_raw)  # Reads the national context count
  ) %>%  # Finishes reading the context values
  select(reporting_period_end, metric, metric_value_raw, england_value) %>%  # Keeps fields needed for checks and saving
  arrange(reporting_period_end, metric)  # Orders the context panel reproducibly

# Require complete unsuppressed national context for both metrics
assert_true(  # Checks the ASD11 and ASD17 context panel
  nrow(england_dq_2025) == 24L &&  # Requires two metrics in each of 12 months
    n_distinct(england_dq_2025$reporting_period_end) == 12L &&  # Requires every calendar month
    setequal(england_dq_2025$metric, c("ASD11", "ASD17")) &&  # Requires both context metrics
    !anyDuplicated(england_dq_2025[c("reporting_period_end", "metric")]) &&  # Requires one value per month and metric
    !anyNA(england_dq_2025$england_value) &&  # Rejects missing national counts
    !any(england_dq_2025$metric_value_raw %in% c("", "*")),  # Rejects blank or suppressed national counts
  "National ASD11/ASD17 data-quality context is incomplete."  # Explains incomplete national context
)  # Finishes checking the context panel

# Save the national referral-count context used later
write_csv(  # Saves the calendar-2025 ASD11 and ASD17 values
  england_dq_2025 %>% select(-metric_value_raw),  # Removes the raw text after disclosure checks
  file.path(config$derived_dir, "england_dq_2025_long.csv"),  # Uses the derived-data directory
  na = ""  # Writes unavailable values as blank fields
)  # Finishes saving the national context

# Sum visible sub-ICB values without replacing suppressed cells
subicb_reconciliation <- awts_2025_long %>%  # Starts from the verified sub-ICB panel
  group_by(reporting_period_end, metric) %>%  # Groups records by month and metric
  summarise(  # Calculates the visible sub-ICB total and disclosure context
    subicb_visible_sum = sum(metric_value_numeric, na.rm = TRUE),  # Sums visible published values
    suppressed_cells = sum(is_suppressed),  # Counts suppressed geography cells
    unknown_value = metric_value_numeric[sicbl_code_hcode == "UNKNOWN"][1],  # Records the published UNKNOWN component
    .groups = "drop"  # Returns an ungrouped reconciliation table
  )  # Finishes summarising the sub-ICB values

# Compare visible sub-ICB sums with the published England values
england_reconciliation <- england_2025 %>%  # Starts from the national values
  left_join(  # Adds the visible sub-ICB summaries
    subicb_reconciliation,  # Uses the month-by-metric sub-ICB totals
    by = c("reporting_period_end", "metric"),  # Matches reporting month and metric
    relationship = "one-to-one"  # Requires one summary for each national value
  ) %>%  # Finishes joining national and sub-ICB values
  mutate(visible_difference = subicb_visible_sum - england_value)  # Calculates the visible sub-ICB minus England difference

# Select ASD16 months with complete visible sub-ICB counts
asd16_reconciliation <- england_reconciliation %>%  # Starts from all reconciled metrics
  filter(metric == "ASD16")  # Keeps the open-referral count

# Allow only plausible nearest-five rounding differences for ASD16
assert_true(  # Checks complete cells and the reconciliation tolerance
  all(asd16_reconciliation$suppressed_cells == 0L) &&  # Requires no suppressed ASD16 sub-ICB values
    all(abs(asd16_reconciliation$visible_difference) <= 300),  # Allows accumulated publisher rounding only
  "ASD16 sub-ICB totals do not reconcile within rounding tolerance."  # Explains an implausible national difference
)  # Finishes checking ASD16 reconciliation

# Save the national and visible sub-ICB reconciliation
write_csv(  # Saves all month-by-metric comparisons
  england_reconciliation,  # Uses the national reconciliation table
  file.path(config$log_dir, "england_reconciliation.csv"),  # Uses the analysis log directory
  na = ""  # Writes suppressed or blank values as empty fields
)  # Finishes saving the reconciliation evidence

# Report successful waiting-time data preparation
message("Waiting-time data preparation complete")  # Confirms that Stage 01 reached its end
