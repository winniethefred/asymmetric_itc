# =============================================================================
# 01_data_prep.R
# Builds the analysis data sets from the raw inputs in data/.
#
# Inputs
#   data/civey_credibility.csv     individual survey responses (Civey)
#   data/macrodata.csv             monthly inflation and unemployment rates
#   data/civey_expectations_agg.csv, data/ec_expectations_de.csv,
#   data/ec_expectations_ea.csv    expectations balances (Figure 2)
# Outputs (not tracked by git, re-created on every run)
#   derived/survey.rds             all 250,703 responses with regressors
#   derived/estimation_data.rds    regression sample (219,629 responses)
#   derived/macrodata.rds          monthly macro data with transformations
#   derived/expectations.rds       daily expectations balances
# =============================================================================

# ---- Macroeconomic data -------------------------------------------------------
# pi_t is the inflation rate of the month before the survey response, so all
# inflation measures enter with a one-month lag (suffix _lag1).
macrodata <- read_csv(file.path(dir_data, "macrodata.csv"), show_col_types = FALSE) |>
  arrange(Day) |>
  mutate(
    across(c(cpi, hicp_ea, cpi_avg, cpi_core, unemp_rate),
           ~ dplyr::lag(.x, 1), .names = "{.col}_lag1"),
    across(c(cpi_lag1, hicp_ea_lag1, cpi_avg_lag1, cpi_core_lag1),
           list(dev     = ~ abs(.x - 2),        # |pi - 2|
                dev_pos = ~ pmax(.x - 2, 0),    # |pi - 2|^+
                dev_neg = ~ pmax(2 - .x, 0)),   # |pi - 2|^-
           .names = "{.col}_{.fn}"),
    cpi_above4     = as.integer(cpi_lag1 > 4),
    cpi_below0     = as.integer(cpi_lag1 < 0),
    delta_cpi_lag1 = cpi_lag1 - dplyr::lag(cpi_lag1, 1)
  ) |>
  filter(Day >= as.Date("2019-01-01"))

saveRDS(macrodata, file.path(dir_derived, "macrodata.rds"))

# ---- Survey data ------------------------------------------------------------
# Timestamps are stored in ISO 8601 format. They are read as they are written
# in the file (no time zone conversion).
survey <- read_csv(
  file.path(dir_data, "civey_credibility.csv"),
  col_types = cols(Day = col_datetime(), Weight = col_double(), .default = col_character())
) |>
  rename(Timestamp = Day) |>
  mutate(
    Day = as.Date(Timestamp),
    year_month = zoo::as.yearmon(Day),
    Cred = as.integer(Response %in% c("C", "B")),         # ITC = C + B
    Degree_dummy = as.integer(ProfessionalEducation == "Degree"),
    Age50_dummy = as.integer(Age %in% c("50 - 64", "65 +")),
    Gender = relevel(factor(Gender), ref = "Male"),
    EastWest = relevel(factor(EastWest), ref = "West"),
    MaritalStatus = relevel(factor(MaritalStatus), ref = "Single"),
    JobPosition = relevel(factor(JobPosition), ref = "Not employed"),
    EmploymentStatus = factor(EmploymentStatus),
    day_of_week = factor(weekdays(Day),
                         levels = c("Monday", "Tuesday", "Wednesday", "Thursday",
                                    "Friday", "Saturday", "Sunday"))
  )

# Weekday dummies (Monday is the reference category in Table 5)
for (d in levels(survey$day_of_week)) {
  survey[[d]] <- as.integer(survey$day_of_week == d)
}

# Monthly macro data -> daily values, then merge with the responses
macro_daily <- tibble(Day = seq(min(macrodata$Day), max(survey$Day), by = "day")) |>
  left_join(macrodata, by = "Day") |>
  fill(everything(), .direction = "down")

survey <- survey |>
  left_join(
    macro_daily |>
      select(Day, cpi_lag1, ends_with("_dev"), ends_with("_dev_pos"),
             ends_with("_dev_neg"), cpi_above4, cpi_below0, delta_cpi_lag1,
             unemp_rate_lag1),
    by = "Day"
  ) |>
  arrange(Timestamp)

saveRDS(survey, file.path(dir_derived, "survey.rds"))

# Regression sample: respondents with complete personal characteristics
estimation_data <- survey |>
  filter(!is.na(Degree_dummy), !is.na(JobPosition), !is.na(EmploymentStatus),
         !is.na(MaritalStatus), !is.na(Weight))

saveRDS(estimation_data, file.path(dir_derived, "estimation_data.rds"))

# ---- Expectations balances (Figure 2) ---------------------------------------
# Civey: daily representative results. EC: monthly balances, linearly
# interpolated to a daily frequency.
civey_eb <- read_csv(file.path(dir_data, "civey_expectations_agg.csv"), show_col_types = FALSE) |>
  select(Day, EB)
ec_eb <- full_join(
  read_csv(file.path(dir_data, "ec_expectations_de.csv"), show_col_types = FALSE) |>
    select(Day, EB_EC_DE = EB),
  read_csv(file.path(dir_data, "ec_expectations_ea.csv"), show_col_types = FALSE) |>
    select(Day, EB_EC_EA = EB),
  by = "Day"
)

expectations <- tibble(Day = seq(min(ec_eb$Day), max(civey_eb$Day), by = "day")) |>
  left_join(civey_eb, by = "Day") |>
  left_join(ec_eb, by = "Day") |>
  mutate(across(c(EB_EC_DE, EB_EC_EA), ~ zoo::na.approx(.x, na.rm = FALSE))) |>
  filter(Day >= as.Date("2019-01-18"), Day <= as.Date("2024-11-27"))

saveRDS(expectations, file.path(dir_derived, "expectations.rds"))

cat("Data preparation done:", nrow(survey), "responses,",
    nrow(estimation_data), "in the regression sample.\n")
