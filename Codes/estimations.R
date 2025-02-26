# Script to replicate estimation results from
# Coleman and Nautz (2025) "Asymmetric Inflation Target Credibility"


#### Packages and settings ####
rm(list = ls())
options(scipen = 999)
Sys.setlocale(category = "LC_ALL", locale = "en_US.UTF-8")
library(tidyverse)
library(reshape2)
library(stargazer)
library(lmtest)
library(sandwich)
# library(car)
library(marginaleffects)


#### Load data ####
load("./Data/data.RData")

# Remove NAs
estimation_data <- data %>% 
  filter(
    is.na(Degree_dummy) == F 
    & is.na(JobPosition) == F 
    & is.na(EmploymentStatus) == F 
    & is.na(MaritalStatus) == F 
    & is.na(Weight) == F
  )


#### Table 2 ####
# Symmetric ITC model: results for different measures of inflation
# Stargazer controls
keep_controls <- c(
  "GenderFemale", "EastWestEast", "Degree_dummy",
  "Age50_dummy", "pi_measure")


##### Headline CPI #####
# Declare cpi as inflation measure
estimation_data <- estimation_data %>% 
  mutate("pi_measure" = cpi_lag1_dev)

# Estimate model
lpm_symmetry_cpi <- lm(
  Cred ~ pi_measure 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight,
  data = estimation_data)

# Cluster standard errors
lpm_symmetry_cpi_cl <- round(coeftest(
  lpm_symmetry_cpi, 
  vcov = vcovCL(lpm_symmetry_cpi, type = "HC0", cluster = ~year_month),
  df = lpm_symmetry_cpi$df.residual), 3)
se_sym_cpi_cl <- list(lpm_symmetry_cpi_cl[, 2])


##### Euro area HICP #####
estimation_data <- estimation_data %>% 
  mutate("pi_measure" = hicp_ea_lag1_dev)

# Estimate model
lpm_symmetry_ea <- lm(
  Cred ~ pi_measure
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_symmetry_ea_cl <- round(coeftest(
  lpm_symmetry_ea, 
  vcov = vcovCL(lpm_symmetry_ea, type = "HC0", cluster = ~year_month),
  df = lpm_symmetry_ea$df.residual), 3)
se_sym_ea_cl <- list(lpm_symmetry_ea_cl[, 2])


##### Average CPI over last 12 months #####
estimation_data <- estimation_data %>% 
  mutate("pi_measure" = cpi_avg_lag1_dev)

# Estimate model
lpm_symmetry_average <- lm(
  Cred ~ pi_measure
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_symmetry_average_cl <- round(coeftest(
  lpm_symmetry_average, 
  vcov = vcovCL(lpm_symmetry_average, type = "HC0", cluster = ~year_month),
  df = lpm_symmetry_average$df.residual), 3)
se_sym_average_cl <- list(lpm_symmetry_average_cl[, 2])


##### Core inflation #####
estimation_data <- estimation_data %>% 
  mutate("pi_measure" = cpi_core_lag1_dev)

# Estimate model
lpm_symmetry_core <- lm(
  Cred ~ pi_measure 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_symmetry_core_cl <- round(coeftest(
  lpm_symmetry_core, 
  vcov = vcovCL(lpm_symmetry_core, type = "HC0", cluster = ~year_month),
  df = lpm_symmetry_core$df.residual), 3)
se_sym_core_cl <- list(lpm_symmetry_core_cl[, 2])


##### Export results with stargazer #####
stargazer(
  lpm_symmetry_cpi, lpm_symmetry_ea, 
  lpm_symmetry_average, lpm_symmetry_core, 
  se = c(se_sym_cpi_cl, se_sym_ea_cl, se_sym_average_cl, se_sym_core_cl), 
  type = "text",
  keep = c("pi_measure", keep_controls),
  keep.stat = c("n", "rsq"),
  column.labels = c("CPI", "EA HICP", "Average", "Core"),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = ""
)

stargazer(
  lpm_symmetry_cpi, lpm_symmetry_ea, 
  lpm_symmetry_average, lpm_symmetry_core, 
  se = c(se_sym_cpi_cl, se_sym_ea_cl, se_sym_average_cl, se_sym_core_cl), 
  type = "latex",
  column.labels = c("CPI", "EA HICP", "Average", "Core"),
  keep = c("pi_measure", keep_controls),
  keep.stat = c("n", "rsq"),
  star.char = "*", 
  notes = "Standard errors are clustered at the monthly level.",
  out = "./Tables/symmetry_results.tex",
  dep.var.caption = ""
)

#### Table 3 ####
# Asymmetric inflation target credibility
##### LPM Asymmetry #####
estimation_data <- estimation_data %>% 
  mutate("pi_measure_pos" = cpi_lag1_dev_pos,
         "pi_measure_neg" = cpi_lag1_dev_neg)

# Estimate model
lpm_asymmetry_cpi <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_cl <- round(coeftest(
  lpm_asymmetry_cpi, 
  vcov = vcovCL(lpm_asymmetry_cpi, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_cpi$df.residual), 3)
se_asym_cpi_cl <- list(lpm_asymmetry_cl[, 2])

# Test whether gamma^+ = gamma^-
(ftest <- linearHypothesis(
  lpm_asymmetry_cpi, c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_cpi, type = "HC0", cluster = ~year_month))
)

# Model predictions
pred_tibble <- tibble(
  estimation_data %>% select(User, Cred), 
  "predictions" = predict(
    lpm_asymmetry_cpi, 
    newdata = estimation_data, 
    type = "response"))

pred_tibble %>% filter(predictions < 0) %>% nrow()
pred_tibble %>% filter(predictions > 1) %>% nrow()

# Obs (months) with pi > 2 and pi < 2
(obs_above <- estimation_data %>% 
    filter(cpi_lag1_dev_pos > 0) %>% 
    nrow()
)

(obs_below <- estimation_data %>% 
    filter(cpi_lag1_dev_neg > 0) %>% 
    nrow()
)

load("./Data/macrodata.RData")

(months_above <- macrodata %>% 
    filter(cpi_lag1 > 2) %>% 
    nrow()
)

(months_below <- macrodata %>% 
    filter(cpi_lag1 < 2) %>% 
    nrow()
)


##### Logit Asymmetry ######
logit_asymmetry <- glm(
  Cred ~ pi_measure_pos + pi_measure_neg
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data,
  family = binomial(link = "logit"))

# Cluster logit_asymmetry standard errors at monthly level
logit_asymmetry_cl <- round(coeftest(
  logit_asymmetry, 
  vcov = vcovCL(logit_asymmetry, type = "HC0", cluster = ~year_month), 
  df = logit_asymmetry$df.residual),
  3)
se_asym_logit_cl <- list(logit_asymmetry_cl[, 2])

linearHypothesis(
  logit_asymmetry, 
  "pi_measure_pos = pi_measure_neg",
  vcov = vcovCL(logit_asymmetry, type = "HC0", cluster = ~year_month), 
)

# Marginal effects 
avg_mfx <- avg_comparisons(
  logit_asymmetry, 
  vcov = vcovCL(logit_asymmetry, type = "HC0", cluster = ~year_month)
)


##### LPM pi > 4 * abs(pi - 2) #####
keep_controls <- c(
  "Gender", "EastWest", "Degree_dummy", "Age50_dummy",
  "pi_measure_pos","pi_measure_neg", 
  "cpi_above4_interaction", 
  "cpi_below0_interaction"
)
estimation_data <- estimation_data %>% 
  mutate("cpi_above4_interaction" = cpi_above4 * cpi_lag1_dev_pos)

# Estimate model
lpm_asymmetry_4dummy <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg + cpi_above4_interaction
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_4dummy_cl <- round(coeftest(
  lpm_asymmetry_4dummy, 
  vcov = vcovCL(lpm_asymmetry_4dummy, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_4dummy$df.residual), 3)
se_asymmetry_4dummy_cl <- list(lpm_asymmetry_4dummy_cl[, 2])
# stargazer(lpm_asymmetry_4dummy_cl,  type = "text", keep = keep_controls,
#           keep.stat = c("n", "rsq"), se = se_asymmetry_4dummy_cl, star.char = "*")

(ftest <- linearHypothesis(
  lpm_asymmetry_4dummy, 
  c("pi_measure_pos + cpi_above4_interaction = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_4dummy, type = "HC0", cluster = ~year_month))
)

# Obs (months) with pi > 2 and pi < 2
(obs_above4 <- estimation_data %>% 
    filter(
      is.na(ProfessionalEducation) == F &
        is.na(JobPosition) == F & 
        is.na(EmploymentStatus) == F & 
        is.na(MaritalStatus) == F
      & cpi_lag1_dev_pos > 2
    ) %>% 
    nrow()
)

(months_above4 <- macrodata %>% 
    filter(cpi_lag1 > 4) %>% 
    nrow()
)

##### LPM pi < 0 * abs(pi - 2) #####
estimation_data <- estimation_data %>% 
  mutate("cpi_below0_interaction" = cpi_below0 * cpi_lag1_dev_neg)

# Estimate model
lpm_asymmetry_0dummy <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg + cpi_below0_interaction
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_0dummy_cl <- round(coeftest(
  lpm_asymmetry_0dummy, 
  vcov = vcovCL(lpm_asymmetry_0dummy, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_0dummy$df.residual), 3)

se_asymmetry_0dummy_cl <- list(lpm_asymmetry_0dummy_cl[, 2])

(obs_below0 <- estimation_data %>% 
    filter(
      is.na(ProfessionalEducation) == F &
        is.na(JobPosition) == F & 
        is.na(EmploymentStatus) == F & 
        is.na(MaritalStatus) == F &
        cpi_below0 == 1
    ) %>% 
    nrow()
)

(months_below0 <- macrodata %>% 
    filter(cpi_lag1 < 0) %>% 
    nrow()
)

##### Export results with stargazer #####
stargazer(
  lpm_asymmetry_cpi, logit_asymmetry, lpm_asymmetry_4dummy, lpm_asymmetry_0dummy,
  type = "text",
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  se = c(se_asym_cpi_cl, se_asym_logit_cl, se_asymmetry_4dummy_cl, se_asymmetry_0dummy_cl),
  dep.var.caption = "",
  dep.var.labels = "",
  title = "Asymmetric inflation target credibility",
  model.names = FALSE
)

stargazer(
  lpm_asymmetry_cpi, logit_asymmetry, lpm_asymmetry_4dummy, lpm_asymmetry_0dummy,
  type = "latex",
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  se = c(se_asym_cpi_cl, se_asym_logit_cl, se_asymmetry_4dummy_cl, se_asymmetry_0dummy_cl),
  dep.var.caption = "",
  dep.var.labels = "",
  title = "Asymmetric inflation target credibility",
  model.names = FALSE,
  out = "./Tables/asymmetry_results.tex"
)

#### Table 4 ####
#Asymmetric inflation target credibility: 
# the role of personal characteristics
##### Gender #####
Data_female <- estimation_data %>% 
  filter(Gender == "Female")
Data_male <- estimation_data %>% 
  filter(Gender == "Male")

# Estimate model for women
lpm_asymmetry_genderf <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = Data_female)

# Cluster standard errors
lpm_asymmetry_genderf_cl <- round(coeftest(
  lpm_asymmetry_genderf, 
  vcov = vcovCL(lpm_asymmetry_genderf, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_genderf$df.residual), 3)

se_asym_genderf_cl <- list(lpm_asymmetry_genderf_cl[, 2])

linearHypothesis(
  lpm_asymmetry_genderf, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_genderf, type = "HC0", cluster = ~year_month))

# Estimate model for men
lpm_asymmetry_genderm <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = Data_male)

# Cluster standard errors
lpm_asymmetry_genderm_cl <- round(coeftest(
  lpm_asymmetry_genderm, 
  vcov = vcovCL(lpm_asymmetry_genderm, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_genderm$df.residual), 3)

se_asym_genderm_cl <- list(lpm_asymmetry_genderm_cl[, 2])

linearHypothesis(
  lpm_asymmetry_genderm, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_genderm, type = "HC0", cluster = ~year_month))


##### East-West #####
Data_east <- estimation_data %>% 
  filter(EastWest == "East")
Data_west <- estimation_data %>% 
  filter(EastWest == "West")

# Estimate model for East
lpm_asymmetry_east <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + Degree_dummy + Age50_dummy,
  weights = Weight, data = Data_east)

# Cluster standard errors
lpm_asymmetry_east_cl <- round(coeftest(
  lpm_asymmetry_east, 
  vcov = vcovCL(lpm_asymmetry_east, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_east$df.residual), 3)

se_asym_east_cl <- list(lpm_asymmetry_east_cl[, 2])

linearHypothesis(
  lpm_asymmetry_east, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_east, type = "HC0", cluster = ~year_month))

# Estimate model for West
lpm_asymmetry_west <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + Degree_dummy + Age50_dummy,
  weights = Weight, data = Data_west)

# Cluster standard errors
lpm_asymmetry_west_cl <- round(coeftest(
  lpm_asymmetry_west, 
  vcov = vcovCL(lpm_asymmetry_west, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_west$df.residual), 3)

se_asym_west_cl <- list(lpm_asymmetry_west_cl[, 2])

linearHypothesis(
  lpm_asymmetry_west, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_west, type = "HC0", cluster = ~year_month))


##### College #####
Data_college <- estimation_data %>% 
  filter(ProfessionalEducation == "Degree")
Data_nocollege <- estimation_data %>% 
  filter(ProfessionalEducation != "Degree")

# Estimate model for people with college degree
lpm_asymmetry_college <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Age50_dummy,
  weights = Weight, data = Data_college)

# Cluster standard errors
lpm_asymmetry_college_cl <- round(coeftest(
  lpm_asymmetry_college, 
  vcov = vcovCL(lpm_asymmetry_college, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_college$df.residual), 3)

se_asym_college_cl <- list(lpm_asymmetry_college_cl[, 2])

linearHypothesis(
  lpm_asymmetry_college, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_college, type = "HC0", cluster = ~year_month))

# Estimate model for people without college degree
lpm_asymmetry_nocollege <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Age50_dummy,
  weights = Weight, data = Data_nocollege)

# Cluster standard errors
lpm_asymmetry_nocollege_cl <- round(coeftest(
  lpm_asymmetry_nocollege,
  vcov = vcovCL(lpm_asymmetry_nocollege, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_nocollege$df.residual), 3)

se_asym_nocollege_cl <- list(lpm_asymmetry_nocollege_cl[, 2])

linearHypothesis(
  lpm_asymmetry_nocollege,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_nocollege, type = "HC0", cluster = ~year_month))


##### Age #####
Data_above50 <- estimation_data %>% 
  filter(Age == "65 +" | Age == "50 - 64")
Data_below50 <- estimation_data %>% 
  filter(Age != "65 +") %>% 
  filter(Age != "50 - 64")

# Estimate model for people >= 50 
lpm_asymmetry_age50a <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy,
  weights = Weight, data = Data_above50)

# Cluster standard errors
lpm_asymmetry_age50a_cl <- round(coeftest(
  lpm_asymmetry_age50a, 
  vcov = vcovCL(lpm_asymmetry_age50a, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_age50a$df.residual), 3)

se_asym_age50a_cl <- list(lpm_asymmetry_age50a_cl[, 2])

linearHypothesis(
  lpm_asymmetry_age50a,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_age50a, type = "HC0", cluster = ~year_month))

# Estimate model for people < 50 
lpm_asymmetry_age50b <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy,
  weights = Weight, data = Data_below50)

# Cluster standard errors
lpm_asymmetry_age50b_cl <- round(coeftest(
  lpm_asymmetry_age50b, 
  vcov = vcovCL(lpm_asymmetry_age50b, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_age50b$df.residual), 3)

se_asym_age50b_cl <- list(lpm_asymmetry_age50b_cl[, 2])

linearHypothesis(
  lpm_asymmetry_age50b, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_age50b, type = "HC0", cluster = ~year_month))


###### Export demographics with stargazer ######
stargazer(
  lpm_asymmetry_cpi, lpm_asymmetry_genderf, lpm_asymmetry_genderm, lpm_asymmetry_east, lpm_asymmetry_west,
  lpm_asymmetry_college, lpm_asymmetry_nocollege, lpm_asymmetry_age50a, lpm_asymmetry_age50b,
  type = "text",
  se = c(se_asym_cpi_cl, se_asym_genderf_cl, se_asym_genderm_cl, se_asym_east_cl, se_asym_west_cl,
         se_asym_college_cl, se_asym_nocollege_cl, se_asym_age50a_cl, se_asym_age50b_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  column.labels = c("Baseline", "Female", "Male", "East", "West", "Degree", "No degree", ">= 50", "< 50"),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = ""
)

stargazer(
  lpm_asymmetry_cpi, lpm_asymmetry_genderf, lpm_asymmetry_genderm, lpm_asymmetry_east, lpm_asymmetry_west,
  lpm_asymmetry_college, lpm_asymmetry_nocollege, lpm_asymmetry_age50a, lpm_asymmetry_age50b,
  type = "latex",
  se = c(se_asym_cpi_cl, se_asym_genderf_cl, se_asym_genderm_cl, se_asym_east_cl, se_asym_west_cl,
         se_asym_college_cl, se_asym_nocollege_cl, se_asym_age50a_cl, se_asym_age50b_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  column.labels = c("Baseline", "Female", "Male", "East", "West", "Degree", "No degree", ">= 50", "< 50"),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = "",
  out = "./Tables/asymmetry_results_demographics.tex",
  title = "Asymmetric inflation target credibility: the role of personal characteristics"
)

#### Table 5 ####
# Asymmetric inflation target credibility during the  week
keep_controls <- c(
  "Gender", "EastWest", "Degree_dummy", "Age50_dummy",
  "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday",
  "pi_measure_pos","pi_measure_neg")

##### Weekdays level controls #####
lpm_asymmetry_dow <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy
  + Tuesday + Wednesday + Thursday + Friday + Saturday + Sunday,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_dow_cl <- round(coeftest(
  lpm_asymmetry_dow, 
  vcov = vcovCL(lpm_asymmetry_dow, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_dow$df.residual), 3)

se_asym_dow_cl <- list(lpm_asymmetry_dow_cl[, 2])

linearHypothesis(
  lpm_asymmetry_dow, 
  c("pi_measure_pos = pi_measure_neg"),
  vcov. = vcovCL(lpm_asymmetry_dow, type = "HC0", cluster = ~year_month))

##### Mondays #####
estimation_data_Monday <- estimation_data %>%
  filter(day_of_week == "Monday")

lpm_asymmetry_dow_mon <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_Monday)

# Cluster standard errors
lpm_asymmetry_dow_mon_cl <- round(coeftest(
  lpm_asymmetry_dow_mon, 
  vcov = vcovCL(lpm_asymmetry_dow_mon, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_dow_mon$df.residual), 3)

se_asym_dow_mon_cl <- list(lpm_asymmetry_dow_mon_cl[, 2])

linearHypothesis(
  lpm_asymmetry_dow_mon, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_dow_mon, type = "HC0", cluster = ~year_month))


##### Tuesday #####
estimation_data_Tuesday <- estimation_data %>%
  filter(day_of_week == "Tuesday")

lpm_asymmetry_dow_tue <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_Tuesday)

# Cluster standard errors
lpm_asymmetry_dow_tue_cl <- round(coeftest(
  lpm_asymmetry_dow_tue, 
  vcov = vcovCL(lpm_asymmetry_dow_tue, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_dow_tue$df.residual), 3)

se_asym_dow_tue_cl <- list(lpm_asymmetry_dow_tue_cl[, 2])

linearHypothesis(
  lpm_asymmetry_dow_tue, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_dow_tue, type = "HC0", cluster = ~year_month))


##### Wednesday #####
estimation_data_Wednesday <- estimation_data %>%
  filter(day_of_week == "Wednesday")

lpm_asymmetry_dow_wed <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_Wednesday)

# Cluster standard errors
lpm_asymmetry_dow_wed_cl <- round(coeftest(
  lpm_asymmetry_dow_wed,
  vcov = vcovCL(lpm_asymmetry_dow_wed, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_dow_wed$df.residual), 3)

se_asym_dow_wed_cl <- list(lpm_asymmetry_dow_wed_cl[, 2])

linearHypothesis(
  lpm_asymmetry_dow_wed,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_dow_wed, type = "HC0", cluster = ~year_month))


##### Thursday #####
estimation_data_Thursday <- estimation_data %>%
  filter(day_of_week == "Thursday")

lpm_asymmetry_dow_thu <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_Thursday)

# Cluster standard errors
lpm_asymmetry_dow_thu_cl <- round(coeftest(
  lpm_asymmetry_dow_thu, 
  vcov = vcovCL(lpm_asymmetry_dow_thu, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_dow_thu$df.residual), 3)

se_asym_dow_thu_cl <- list(lpm_asymmetry_dow_thu_cl[, 2])

linearHypothesis(
  lpm_asymmetry_dow_thu,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_dow_thu, type = "HC0", cluster = ~year_month))


##### Friday #####
estimation_data_Friday <- estimation_data %>%
  filter(day_of_week == "Friday")

lpm_asymmetry_dow_fri <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_Friday)

# Cluster standard errors
lpm_asymmetry_dow_fri_cl <- round(coeftest(
  lpm_asymmetry_dow_fri,
  vcov = vcovCL(lpm_asymmetry_dow_fri, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_dow_fri$df.residual), 3)

se_asym_dow_fri_cl <- list(lpm_asymmetry_dow_fri_cl[, 2])

linearHypothesis(
  lpm_asymmetry_dow_fri, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_dow_fri, type = "HC0", cluster = ~year_month))


##### Saturday #####
estimation_data_Saturday <- estimation_data %>%
  filter(day_of_week == "Saturday")

lpm_asymmetry_dow_sat <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_Saturday)

# Cluster standard errors
lpm_asymmetry_dow_sat_cl <- round(coeftest(
  lpm_asymmetry_dow_sat,
  vcov = vcovCL(lpm_asymmetry_dow_sat, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_dow_sat$df.residual), 3)

se_asym_dow_sat_cl <- list(lpm_asymmetry_dow_sat_cl[, 2])

linearHypothesis(
  lpm_asymmetry_dow_sat, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_dow_sat, type = "HC0", cluster = ~year_month))


##### Sunday #####
estimation_data_Sunday <- estimation_data %>%
  filter(day_of_week == "Sunday")

lpm_asymmetry_dow_sun <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_Sunday)

# Cluster standard errors
lpm_asymmetry_dow_sun_cl <- round(coeftest(
  lpm_asymmetry_dow_sun,
  vcov = vcovCL(lpm_asymmetry_dow_sun, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_dow_sun$df.residual), 3)

se_asym_dow_sun_cl <- list(lpm_asymmetry_dow_sun_cl[, 2])

linearHypothesis(
  lpm_asymmetry_dow_sun,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_dow_sun, type = "HC0", cluster = ~year_month))


###### Export with stargazer ######
stargazer(
  lpm_asymmetry_dow, lpm_asymmetry_dow_mon, lpm_asymmetry_dow_tue, lpm_asymmetry_dow_wed, lpm_asymmetry_dow_thu, lpm_asymmetry_dow_fri, lpm_asymmetry_dow_sat, lpm_asymmetry_dow_sun,
  type = "text", se = c(se_asym_dow_cl, se_asym_dow_mon_cl, se_asym_dow_tue_cl, se_asym_dow_wed_cl, se_asym_dow_thu_cl, se_asym_dow_fri_cl, se_asym_dow_sat_cl, se_asym_dow_sun_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  column.labels = c("All", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = ""
)

stargazer(
  lpm_asymmetry_dow, lpm_asymmetry_dow_mon, lpm_asymmetry_dow_tue, lpm_asymmetry_dow_wed, lpm_asymmetry_dow_thu, lpm_asymmetry_dow_fri, lpm_asymmetry_dow_sat, lpm_asymmetry_dow_sun,
  type = "latex", se = c(se_asym_dow_cl, se_asym_dow_mon_cl, se_asym_dow_tue_cl, se_asym_dow_wed_cl, se_asym_dow_thu_cl, se_asym_dow_fri_cl, se_asym_dow_sat_cl, se_asym_dow_sun_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  column.labels = c("All", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = "",
  out = "./Tables/asymmetry_results_dow.tex",
  title = "Asymmetric inflation target credibility: day of the week effects"
)

#### Table 6 ####
# Asymmetric ITC and the change of inflation
##### Delta pi > 0 #####
###### Everyone ######
estimation_data_deltapos <- estimation_data %>% 
  filter(delta_cpi_lag1 > 0)

lpm_asymmetry_deltapos <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltapos)

# Cluster standard errors
lpm_asymmetry_deltapos_cl <- round(coeftest(
  lpm_asymmetry_deltapos, 
  vcov = vcovCL(lpm_asymmetry_deltapos, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos$df.residual), 3)

se_asym_deltapos_cl <- list(lpm_asymmetry_deltapos_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos, type = "HC0", cluster = ~year_month))


###### Gender ######
# Female 
estimation_data_deltapos_f <- estimation_data_deltapos %>% 
  filter(Gender == "Female")

lpm_asymmetry_deltapos_f <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltapos_f)

# Cluster standard errors
lpm_asymmetry_deltapos_f_cl <- round(coeftest(
  lpm_asymmetry_deltapos_f,
  vcov = vcovCL(lpm_asymmetry_deltapos_f, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos_f$df.residual), 3)

se_asym_deltapos_f_cl <- list(lpm_asymmetry_deltapos_f_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos_f,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos_f, type = "HC0", cluster = ~year_month))

# Male
estimation_data_deltapos_m <- estimation_data_deltapos %>% 
  filter(Gender == "Male")

lpm_asymmetry_deltapos_m <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltapos_m)

# Cluster standard errors
lpm_asymmetry_deltapos_m_cl <- round(coeftest(
  lpm_asymmetry_deltapos_m,
  vcov = vcovCL(lpm_asymmetry_deltapos_m, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos_m$df.residual), 3)

se_asym_deltapos_m_cl <- list(lpm_asymmetry_deltapos_m_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos_m,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos_m, type = "HC0", cluster = ~year_month))


###### East-West ######
# East
estimation_data_deltapos_east <- estimation_data_deltapos %>% 
  filter(EastWest == "East")

lpm_asymmetry_deltapos_e <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltapos_east)

# Cluster standard errors
lpm_asymmetry_deltapos_east_cl <- round(coeftest(
  lpm_asymmetry_deltapos_e,
  vcov = vcovCL(lpm_asymmetry_deltapos_e, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos_e$df.residual), 3)

se_asym_deltapos_e_cl <- list(lpm_asymmetry_deltapos_east_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos_e,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos_e, type = "HC0", cluster = ~year_month))

# West
estimation_data_deltapos_west <- estimation_data_deltapos %>% 
  filter(EastWest == "West")

lpm_asymmetry_deltapos_w <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltapos_west)

# Cluster standard errors
lpm_asymmetry_deltapos_west_cl <- round(coeftest(
  lpm_asymmetry_deltapos_w,
  vcov = vcovCL(lpm_asymmetry_deltapos_w, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos_w$df.residual), 3)

se_asym_deltapos_w_cl <- list(lpm_asymmetry_deltapos_west_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos_w,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos_w, type = "HC0", cluster = ~year_month))


###### College ######
# No College
estimation_data_deltapos_nocollege <- estimation_data_deltapos %>% 
  filter(Degree_dummy == 0)

lpm_asymmetry_deltapos_noc <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Age50_dummy,
  weights = Weight, data = estimation_data_deltapos_nocollege)

# Cluster standard errors
lpm_asymmetry_deltapos_noc_cl <- round(coeftest(
  lpm_asymmetry_deltapos_noc,
  vcov = vcovCL(lpm_asymmetry_deltapos_noc, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos_noc$df.residual), 3)

se_asym_deltapos_noc_cl <- list(lpm_asymmetry_deltapos_noc_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos_noc, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos_noc, type = "HC0", cluster = ~year_month))

# College
estimation_data_deltapos_college <- estimation_data_deltapos %>% 
  filter(Degree_dummy == 1)

lpm_asymmetry_deltapos_c <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Age50_dummy,
  weights = Weight, data = estimation_data_deltapos_college)

# Cluster standard errors
lpm_asymmetry_deltapos_c_cl <- round(coeftest(
  lpm_asymmetry_deltapos_c, 
  vcov = vcovCL(lpm_asymmetry_deltapos_c, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos_c$df.residual), 3)

se_asym_deltapos_c_cl <- list(lpm_asymmetry_deltapos_c_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos_c,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos_c, type = "HC0", cluster = ~year_month))


###### Age ######
# Below 50
estimation_data_deltapos_b50 <- estimation_data_deltapos %>% 
  filter(Age50_dummy == 0)

lpm_asymmetry_deltapos_b50 <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy,
  weights = Weight, data = estimation_data_deltapos_b50)

# Cluster standard errors
lpm_asymmetry_deltapos_b50_cl <- round(coeftest(
  lpm_asymmetry_deltapos_b50,
  vcov = vcovCL(lpm_asymmetry_deltapos_b50, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos_b50$df.residual), 3)

se_asym_deltapos_b50_cl <- list(lpm_asymmetry_deltapos_b50_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos_b50,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos_b50, type = "HC0", cluster = ~year_month))

# Above 50
estimation_data_deltapos_a50 <- estimation_data_deltapos %>% 
  filter(Age50_dummy == 1)

lpm_asymmetry_deltapos_a50 <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy,
  weights = Weight, data = estimation_data_deltapos_a50)

# Cluster standard errors
lpm_asymmetry_deltapos_a50_cl <- round(coeftest(
  lpm_asymmetry_deltapos_a50,
  vcov = vcovCL(lpm_asymmetry_deltapos_a50, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltapos_a50$df.residual), 3)

se_asym_deltapos_a50_cl <- list(lpm_asymmetry_deltapos_a50_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltapos_a50,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltapos_a50, type = "HC0", cluster = ~year_month))


###### Export with stargazer ######
stargazer(
  lpm_asymmetry_deltapos, lpm_asymmetry_deltapos_f, lpm_asymmetry_deltapos_m, lpm_asymmetry_deltapos_e, lpm_asymmetry_deltapos_w,
  lpm_asymmetry_deltapos_c, lpm_asymmetry_deltapos_noc, lpm_asymmetry_deltapos_a50, lpm_asymmetry_deltapos_b50, 
  type = "text", se = c(se_asym_deltapos_cl, se_asym_deltapos_f_cl, se_asym_deltapos_m_cl, se_asym_deltapos_e_cl, se_asym_deltapos_w_cl,
                        se_asym_deltapos_noc_cl, se_asym_deltapos_c_cl, se_asym_deltapos_a50_cl, se_asym_deltapos_b50_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  notes = "Standard errors are clustered at the monthly level.Estimation results for different personal characteristics including (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No College, (8) Age >= 50, (9) Age < 50.",
  dep.var.caption = ""
)

stargazer(
  lpm_asymmetry_deltapos, lpm_asymmetry_deltapos_f, lpm_asymmetry_deltapos_m, lpm_asymmetry_deltapos_e, lpm_asymmetry_deltapos_w,
  lpm_asymmetry_deltapos_c, lpm_asymmetry_deltapos_noc, lpm_asymmetry_deltapos_a50, lpm_asymmetry_deltapos_b50, 
  type = "latex", se = c(se_asym_deltapos_cl, se_asym_deltapos_f_cl, se_asym_deltapos_m_cl, se_asym_deltapos_e_cl, se_asym_deltapos_w_cl,
                         se_asym_deltapos_noc_cl, se_asym_deltapos_c_cl, se_asym_deltapos_a50_cl, se_asym_deltapos_b50_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  notes = "Standard errors are clustered at the monthly level.Estimation results for different personal characteristics including (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No College, (8) Age >= 50, (9) Age < 50.",
  dep.var.caption = "",
  out = "./Tables/asymmetry_results_deltapos.tex"
)


##### Delta pi < 0 #####
###### Everyone ######
estimation_data_deltaneg <- estimation_data %>% 
  filter(delta_cpi_lag1 <= 0)

lpm_asymmetry_deltaneg <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltaneg)

# Cluster standard errors
lpm_asymmetry_deltaneg_cl <- round(coeftest(
  lpm_asymmetry_deltaneg, 
  vcov = vcovCL(lpm_asymmetry_deltaneg, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg$df.residual), 3)

se_asym_deltaneg_cl <- list(lpm_asymmetry_deltaneg_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg, type = "HC0", cluster = ~year_month))

###### Gender ######
# Female 
estimation_data_deltaneg_f <- estimation_data_deltaneg %>% 
  filter(Gender == "Female")

lpm_asymmetry_deltaneg_f <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltaneg_f)

# Cluster standard errors
lpm_asymmetry_deltaneg_f_cl <- round(coeftest(
  lpm_asymmetry_deltaneg_f,
  vcov = vcovCL(lpm_asymmetry_deltaneg_f, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg_f$df.residual), 3)

se_asym_deltaneg_f_cl <- list(lpm_asymmetry_deltaneg_f_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg_f,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg_f, type = "HC0", cluster = ~year_month))

# Male
estimation_data_deltaneg_m <- estimation_data_deltaneg %>% 
  filter(Gender == "Male")

lpm_asymmetry_deltaneg_m <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltaneg_m)

# Cluster standard errors
lpm_asymmetry_deltaneg_m_cl <- round(coeftest(
  lpm_asymmetry_deltaneg_m, 
  vcov = vcovCL(lpm_asymmetry_deltaneg_m, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg_m$df.residual), 3)

se_asym_deltaneg_m_cl <- list(lpm_asymmetry_deltaneg_m_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg_m,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg_m, type = "HC0", cluster = ~year_month))


###### East-West ######
# East
estimation_data_deltaneg_east <- estimation_data_deltaneg %>% 
  filter(EastWest == "East")

lpm_asymmetry_deltaneg_e <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltaneg_east)

# Cluster standard errors
lpm_asymmetry_deltaneg_e_cl <- round(coeftest(
  lpm_asymmetry_deltaneg_e,
  vcov = vcovCL(lpm_asymmetry_deltaneg_e, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg_e$df.residual), 3)

se_asym_deltaneg_e_cl <- list(lpm_asymmetry_deltaneg_e_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg_e,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg_e, type = "HC0", cluster = ~year_month))

# West
estimation_data_deltaneg_west <- estimation_data_deltaneg %>% 
  filter(EastWest == "West")

lpm_asymmetry_deltaneg_w <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_deltaneg_west)

# Cluster standard errors
lpm_asymmetry_deltaneg_w_cl <- round(coeftest(
  lpm_asymmetry_deltaneg_w,
  vcov = vcovCL(lpm_asymmetry_deltaneg_w, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg_w$df.residual), 3)

se_asym_deltaneg_w_cl <- list(lpm_asymmetry_deltaneg_w_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg_w,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg_w, type = "HC0", cluster = ~year_month))


###### College ######
# No College
estimation_data_deltaneg_nocollege <- estimation_data_deltaneg %>% 
  filter(Degree_dummy == 0)

lpm_asymmetry_deltaneg_noc <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Age50_dummy,
  weights = Weight, data = estimation_data_deltaneg_nocollege)

# Cluster standard errors
lpm_asymmetry_deltaneg_noc_cl <- round(coeftest(
  lpm_asymmetry_deltaneg_noc,
  vcov = vcovCL(lpm_asymmetry_deltaneg_noc, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg_noc$df.residual), 3)

se_asym_deltaneg_noc_cl <- list(lpm_asymmetry_deltaneg_noc_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg_noc,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg_noc, type = "HC0", cluster = ~year_month))

# College
estimation_data_deltaneg_college <- estimation_data_deltaneg %>% 
  filter(Degree_dummy == 1)

lpm_asymmetry_deltaneg_c <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Age50_dummy,
  weights = Weight, data = estimation_data_deltaneg_college)

# Cluster standard errors
lpm_asymmetry_deltaneg_c_cl <- round(coeftest(
  lpm_asymmetry_deltaneg_c,
  vcov = vcovCL(lpm_asymmetry_deltaneg_c, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg_c$df.residual), 3)

se_asym_deltaneg_c_cl <- list(lpm_asymmetry_deltaneg_c_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg_c,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg_c, type = "HC0", cluster = ~year_month))


###### Age ######
# Below 50
estimation_data_deltaneg_b50 <- estimation_data_deltaneg %>% 
  filter(Age50_dummy == 0)

lpm_asymmetry_deltaneg_b50 <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy,
  weights = Weight, data = estimation_data_deltaneg_b50)

# Cluster standard errors
lpm_asymmetry_deltaneg_b50_cl <- round(coeftest(
  lpm_asymmetry_deltaneg_b50, 
  vcov = vcovCL(lpm_asymmetry_deltaneg_b50, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg_b50$df.residual), 3)

se_asym_deltaneg_b50_cl <- list(lpm_asymmetry_deltaneg_b50_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg_b50,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg_b50, type = "HC0", cluster = ~year_month))

# Above 50
estimation_data_deltaneg_a50 <- estimation_data_deltaneg %>% 
  filter(Age50_dummy == 1)

lpm_asymmetry_deltaneg_a50 <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy,
  weights = Weight, data = estimation_data_deltaneg_a50)

# Cluster standard errors
lpm_asymmetry_deltaneg_a50_cl <- round(coeftest(
  lpm_asymmetry_deltaneg_a50,
  vcov = vcovCL(lpm_asymmetry_deltaneg_a50, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_deltaneg_a50$df.residual), 3)

se_asym_deltaneg_a50_cl <- list(lpm_asymmetry_deltaneg_a50_cl[, 2])

linearHypothesis(
  lpm_asymmetry_deltaneg_a50,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_deltaneg_a50, type = "HC0", cluster = ~year_month))


###### Export with stargazer ######
stargazer(
  lpm_asymmetry_deltaneg, lpm_asymmetry_deltaneg_f, lpm_asymmetry_deltaneg_m, lpm_asymmetry_deltaneg_e, lpm_asymmetry_deltaneg_w,
  lpm_asymmetry_deltaneg_c, lpm_asymmetry_deltaneg_noc, lpm_asymmetry_deltaneg_a50, lpm_asymmetry_deltaneg_b50, 
  type = "text", se = c(se_asym_deltaneg_cl, se_asym_deltaneg_f_cl, se_asym_deltaneg_m_cl, se_asym_deltaneg_e_cl, se_asym_deltaneg_w_cl,
                        se_asym_deltaneg_noc_cl, se_asym_deltaneg_c_cl, se_asym_deltaneg_a50_cl, se_asym_deltaneg_b50_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  notes = "Standard errors are clustered at the monthly level.Estimation results for different personal characteristics including (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) No college, (7) College, (8) Age >= 50, (9) Age < 50.",
  dep.var.caption = ""
)

stargazer(
  lpm_asymmetry_deltaneg, lpm_asymmetry_deltaneg_f, lpm_asymmetry_deltaneg_m, lpm_asymmetry_deltaneg_e, lpm_asymmetry_deltaneg_w,
  lpm_asymmetry_deltaneg_c, lpm_asymmetry_deltaneg_noc, lpm_asymmetry_deltaneg_a50, lpm_asymmetry_deltaneg_b50, 
  type = "latex", se = c(se_asym_deltaneg_cl, se_asym_deltaneg_f_cl, se_asym_deltaneg_m_cl, se_asym_deltaneg_e_cl, se_asym_deltaneg_w_cl,
                         se_asym_deltaneg_noc_cl, se_asym_deltaneg_c_cl, se_asym_deltaneg_a50_cl, se_asym_deltaneg_b50_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  notes = "Standard errors are clustered at the monthly level.Estimation results for different personal characteristics including (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) No college, (7) College, (8) Age >= 50, (9) Age < 50.",
  dep.var.caption = "",
  out = "./Tables/asymmetry_results_deltaneg_clustered.tex"
)


#### Table 7 ####
# The effect of the new inflation target on ITC

##### Data prep for event study #####
revision_day <- as.Date("2021-07-08")
wording_ch_day <- as.Date("2021-07-14")

# Be careful of timezone!
press_release <- as.POSIXct("2021-07-08 14:15:00 UTC")
press_conference <- as.POSIXct("2021-07-08 14:30:00 UTC")
end_revision_window <- as.POSIXct("2021-07-10 23:59:00 UTC")

# Create dummy variables
estimation_data_revision <- estimation_data %>% 
  filter(Day >= "2021-07-06" & Day <= "2021-08-20") %>% 
  mutate(
    revision_window = ifelse(Day >= (revision_day - 2) & Day <= (revision_day + 2), 1, 0),
    pre_revision = ifelse(Day < revision_day, 1, 0),
    post_revision = ifelse(Day >= revision_day, 1, 0),
    post_revision_window = revision_window * post_revision,
    post_revision_window_precise = ifelse(Day_as_dttme >= press_conference & Day_as_dttme <= end_revision_window, 1, 0),
    pre_wording_ch = ifelse(Day < wording_ch_day, 1, 0),
    post_wording_ch = ifelse(Day >= wording_ch_day, 1, 0),
    wording_window = ifelse(Day >= (wording_ch_day - 2) & Day <= (wording_ch_day + 2), 1, 0),
    "pi_measure_pos" = cpi_lag1_dev_pos
    )

estimation_data_revision %>%
  filter(revision_window == 1) %>% 
  nrow()

estimation_data_revision %>%
  filter(post_revision_window == 1) %>% 
  nrow()

estimation_data_revision %>%
  filter(wording_window == 1) %>% 
  nrow()


##### Whole sample ####
lpm_asymmetry_revision <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision)

# Robust standard errors
lpm_asymmetry_revision_robust <- round(coeftest(
  lpm_asymmetry_revision, 
  vcov = vcovCL(lpm_asymmetry_revision, type = "HC0"), 
  df = lpm_asymmetry_revision$df.residual), 3)

se_asym_event_robust <- list(lpm_asymmetry_revision_robust[, 2])


###### Female ######
estimation_data_revision_female <- estimation_data_revision %>% 
  filter(Gender == "Female")

lpm_asymmetry_revision_f <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + EastWest + Degree_dummy + Age50_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision_female)

# Robust standard errors
lpm_asymmetry_revision_f_robust <- round(coeftest(
  lpm_asymmetry_revision_f, 
  vcov = vcovCL(lpm_asymmetry_revision_f, type = "HC0"), 
  df = lpm_asymmetry_revision_f$df.residual), 3)

se_asym_event_f_robust <- list(lpm_asymmetry_revision_f_robust[, 2])


###### Male ######
estimation_data_revision_male <- estimation_data_revision %>% 
  filter(Gender == "Male")

lpm_asymmetry_revision_m <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + EastWest + Degree_dummy + Age50_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision_male)

# Robust standard errors
lpm_asymmetry_revision_m_robust <- round(coeftest(
  lpm_asymmetry_revision_m, 
  vcov = vcovCL(lpm_asymmetry_revision_m, type = "HC0"), 
  df = lpm_asymmetry_revision_m$df.residual), 3)

se_asym_event_m_robust <- list(lpm_asymmetry_revision_m_robust[, 2])


###### East ######
estimation_data_revision_east <- estimation_data_revision %>% 
  filter(EastWest == "East")

lpm_asymmetry_revision_east <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + Gender + Degree_dummy + Age50_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision_east)

# Robust standard errors
lpm_asymmetry_revision_east_robust <- round(coeftest(
  lpm_asymmetry_revision_east, 
  vcov = vcovCL(lpm_asymmetry_revision_east, type = "HC0"), 
  df = lpm_asymmetry_revision_east$df.residual), 3)
se_asym_event_east_robust <- list(lpm_asymmetry_revision_east_robust[, 2])


###### West ######
estimation_data_revision_west <- estimation_data_revision %>% 
  filter(EastWest == "West")

lpm_asymmetry_revision_west <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + Gender + Degree_dummy + Age50_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision_west)

# Robust standard errors
lpm_asymmetry_revision_west_robust <- round(coeftest(
  lpm_asymmetry_revision_west, 
  vcov = vcovCL(lpm_asymmetry_revision_west, type = "HC0"), 
  df = lpm_asymmetry_revision_west$df.residual), 3)

se_asym_event_west_robust <- list(lpm_asymmetry_revision_west_robust[, 2])


###### College ######
estimation_data_revision_college <- estimation_data_revision %>% 
  filter(Degree_dummy == 1)

lpm_asymmetry_revision_college <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Age50_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision_college)

# Robust standard errors
lpm_asymmetry_revision_college_robust <- round(coeftest(
  lpm_asymmetry_revision_college,
  vcov = vcovCL(lpm_asymmetry_revision_college, type = "HC0"), 
  df = lpm_asymmetry_revision_college$df.residual), 3)

se_asym_event_college_robust <- list(lpm_asymmetry_revision_college_robust[, 2])


###### No college ######
estimation_data_revision_nocollege <- estimation_data_revision %>% 
  filter(Degree_dummy == 0)

lpm_asymmetry_revision_nocollege <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Age50_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision_nocollege)

# Robust standard errors
lpm_asymmetry_revision_nocollege_robust <- round(coeftest(
  lpm_asymmetry_revision_nocollege, 
  vcov = vcovCL(lpm_asymmetry_revision_nocollege, type = "HC0"), 
  df = lpm_asymmetry_revision_nocollege$df.residual), 3)

se_asym_event_nocollege_robust <- list(lpm_asymmetry_revision_nocollege_robust[, 2])


###### Age >= 50 ######
estimation_data_revision_agea50 <- estimation_data_revision %>% 
  filter(Age50_dummy == 1)

lpm_asymmetry_revision_agea50 <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision_agea50)

# Robust standard errors
lpm_asymmetry_revision_agea50_robust <- round(coeftest(
  lpm_asymmetry_revision_agea50, 
  vcov = vcovCL(lpm_asymmetry_revision_agea50, type = "HC0"), 
  df = lpm_asymmetry_revision_agea50$df.residual), 3)

se_asym_event_agea50_robust <- list(lpm_asymmetry_revision_agea50_robust[, 2])


###### Age < 50 ######
estimation_data_revision_ageb50 <- estimation_data_revision %>% 
  filter(Age50_dummy == 0)

lpm_asymmetry_revision_ageb50 <- lm(
  Cred ~ MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + pi_measure_pos
  + revision_window + post_revision_window_precise,
  weights = Weight, data = estimation_data_revision_ageb50)

# Robust standard errors
lpm_asymmetry_revision_ageb50_robust <- round(coeftest(
  lpm_asymmetry_revision_ageb50,
  vcov = vcovCL(lpm_asymmetry_revision_ageb50, type = "HC0"), 
  df = lpm_asymmetry_revision_ageb50$df.residual), 3)
se_asym_event_ageb50_robust <- list(lpm_asymmetry_revision_ageb50_robust[, 2])


###### Export with stargazer ####
stargazer(lpm_asymmetry_revision, 
          lpm_asymmetry_revision_f, 
          lpm_asymmetry_revision_m,
          lpm_asymmetry_revision_east, 
          lpm_asymmetry_revision_west,
          lpm_asymmetry_revision_college, 
          lpm_asymmetry_revision_nocollege,
          lpm_asymmetry_revision_agea50, 
          lpm_asymmetry_revision_ageb50,
          type = "text", dep.var.caption = "",
          se = c(
            se_asym_event_robust, 
            se_asym_event_f_robust, 
            se_asym_event_m_robust,
            se_asym_event_east_robust, 
            se_asym_event_west_robust,
            se_asym_event_college_robust, 
            se_asym_event_nocollege_robust,
            se_asym_event_agea50_robust,
            se_asym_event_ageb50_robust),
          star.char = "*", keep.stat = c("n", "rsq"),
          keep = "post_revision_window_precise",
          notes = "(1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No College, (8) Age $>=$ 50, (9) Age $<$ 50")


stargazer(lpm_asymmetry_revision, 
          lpm_asymmetry_revision_f, 
          lpm_asymmetry_revision_m,
          lpm_asymmetry_revision_east, 
          lpm_asymmetry_revision_west,
          lpm_asymmetry_revision_college, 
          lpm_asymmetry_revision_nocollege,
          lpm_asymmetry_revision_agea50, 
          lpm_asymmetry_revision_ageb50,
          type = "latex", dep.var.caption = "",
          se = c(
            se_asym_event_robust, 
            se_asym_event_f_robust, 
            se_asym_event_m_robust,
            se_asym_event_east_robust, 
            se_asym_event_west_robust,
            se_asym_event_college_robust, 
            se_asym_event_nocollege_robust,
            se_asym_event_agea50_robust,
            se_asym_event_ageb50_robust),
          star.char = "*", keep.stat = c("n", "rsq"),
          keep = "post_revision_window_precise",
          notes = "(1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No College, (8) Age $>=$ 50, (9) Age $<$ 50",
          out = "./Tables/revision_45days_demographics.tex")


#### Table 8 ####
# Additional robustness checks: 
# ITC and (1) Russia's invasion of Ukraine, 
# (2) the unemployment rate and (3) time-fixed effects
##### Russia's invasion of Ukraine ####
estimation_data_2022 <- estimation_data %>% 
  filter(Day < "2022-02-24")

lpm_asymmetry_2022 <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_2022)

# Cluster standard errors
lpm_asymmetry_2022_cl <- round(coeftest(
  lpm_asymmetry_2022,
  vcov = vcovCL(lpm_asymmetry_2022, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_2022$df.residual), 3)

se_asym_2022_cl <- list(lpm_asymmetry_2022_cl[, 2])


##### Unemployment as controls #####
estimation_data <- estimation_data %>% 
  mutate("unemp" = unemp_rate_lag1)
keep_controls <- c(
  "Gender", "EastWest", "Degree_dummy", "Age50_dummy",
  "unemp", "pi_measure_pos","pi_measure_neg")

lpm_asymmetry_unemp <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg + unemp
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_unemp_cl <- round(coeftest(
  lpm_asymmetry_unemp, 
  vcov = vcovCL(lpm_asymmetry_unemp, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_unemp$df.residual), 3)

se_asym_unemp_cl <- list(lpm_asymmetry_unemp_cl[, 2])

linearHypothesis(
  lpm_asymmetry_unemp, 
  c("pi_measure_pos = pi_measure_neg"),
  vcov. = vcovCL(lpm_asymmetry_unemp, type = "HC0", cluster = ~year_month))


##### Including year FE #####
estimation_data <- estimation_data %>% 
  mutate(year_fe = relevel(as.factor(year(Day)), ref = "2019"))

# Year FE
lpm_asymmetry_year_fe <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy + year_fe,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_year_fe_cl <- round(coeftest(
  lpm_asymmetry_year_fe,
  vcov = vcovCL(lpm_asymmetry_year_fe, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_year_fe$df.residual), 3)

se_asym_year_fe_cl <- list(lpm_asymmetry_year_fe_cl[, 2])

linearHypothesis(
  lpm_asymmetry_year_fe, 
  c("pi_measure_pos = pi_measure_neg"),
  vcov. = vcovCL(lpm_asymmetry_year_fe, type = "HC0", cluster = ~year_month))


##### Export results with stargazer #####
stargazer(
  lpm_asymmetry_2022, lpm_asymmetry_unemp, lpm_asymmetry_year_fe,
  type = "text",
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  se = c(
    se_asym_2022_cl, se_asym_unemp_cl, se_asym_year_fe_cl
  ),
  dep.var.caption = "",
  dep.var.labels = "",
  title = "Additional robustness checks: ITC and 
  (1) Russia's invasion of Ukraine, 
  (2) the unemployment rate and (3) time-fixed effects"
)

stargazer(
  lpm_asymmetry_2022, lpm_asymmetry_unemp, lpm_asymmetry_year_fe,
  type = "latex",
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  se = c(
    se_asym_2022_cl, se_asym_unemp_cl, se_asym_year_fe_cl
  ),
  dep.var.caption = "",
  dep.var.labels = "",
  title = "Additional robustness checks: ITC and 
  (1) Russia's invasion of Ukraine, 
  (2) the unemployment rate and (3) time-fixed effects",
  out = "./Tables/robustness_checks.tex"
)


#### Table A1 ####
# The symmetric ITC model with and without multiple responses
##### Only newest response ####
newest_res <- duplicated(estimation_data$User, fromLast = TRUE)

estimation_data_newest_res <- estimation_data[newest_res == FALSE,] %>% 
  mutate("pi_measure" = cpi_lag1_dev)

lpm_symmetry_newest <- lm(
  Cred ~ pi_measure
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_newest_res)

# Cluster standard errors
lpm_symmetry_newest_cl <- round(coeftest(
  lpm_symmetry_newest, 
  vcov = vcovCL(lpm_symmetry_newest, type = "HC0", cluster = ~year_month),
  df = lpm_symmetry_newest$df.residual), 3)

se_newest_cl <- list(lpm_symmetry_newest_cl[, 2])

##### Export with stargazer #####
stargazer(
  lpm_symmetry_cpi, lpm_symmetry_newest, 
  type = "text",
  se = c(se_sym_cpi_cl, se_newest_cl), 
  keep = c("pi_measure", keep_controls),
  keep.stat = c("n", "rsq"),
  column.labels = c("", ""),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = ""
)

stargazer(
  lpm_symmetry_cpi, lpm_symmetry_newest, 
  type = "latex",
  se = c(se_sym_cpi_cl, se_newest_cl), 
  keep = c("pi_measure", keep_controls),
  keep.stat = c("n", "rsq"),
  column.labels = c("", ""),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = "",
  title = "The symmetric ITC model with and without multiple responses",
  out = "./Tables/symmetry_results_newest_response.tex"
)

#### Table A2 ####
# The asymmetric ITC model for different measures of inflation
###### Euro area HICP ######
estimation_data <- estimation_data %>% 
  mutate("pi_measure_pos" = hicp_ea_lag1_dev_pos,
         "pi_measure_neg" = hicp_ea_lag1_dev_neg)

lpm_asymmetry_ea <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_ea_cl <- round(coeftest(
  lpm_asymmetry_ea, 
  vcov = vcovCL(lpm_asymmetry_ea, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_ea$df.residual), 3)

se_asym_ea_cl <- list(lpm_asymmetry_ea_cl[, 2])

linearHypothesis(
  lpm_asymmetry_ea,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_ea, type = "HC0", cluster = ~year_month))


###### Average over last 12 months ######
estimation_data <- estimation_data %>% 
  mutate("pi_measure_pos" = cpi_avg_lag1_dev_pos,
         "pi_measure_neg" = cpi_avg_lag1_dev_neg)

lpm_asymmetry_average <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_average_cl <- round(coeftest(
  lpm_asymmetry_average,
  vcov = vcovCL(lpm_asymmetry_average, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_average$df.residual), 3)

se_asym_avg_cl <- list(lpm_asymmetry_average_cl[, 2])

linearHypothesis(
  lpm_asymmetry_average, 
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_average, type = "HC0", cluster = ~year_month))


###### Core inflation ######
estimation_data <- estimation_data %>% 
  mutate("pi_measure_pos" = cpi_core_lag1_dev_pos,
         "pi_measure_neg" = cpi_core_lag1_dev_neg)

lpm_asymmetry_core <- lm(
  Cred ~ pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data)

# Cluster standard errors
lpm_asymmetry_core_cl <- round(coeftest(
  lpm_asymmetry_core,
  vcov = vcovCL(lpm_asymmetry_core, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_core$df.residual), 3)

se_asym_core_cl <- list(lpm_asymmetry_core_cl[, 2])

linearHypothesis(
  lpm_asymmetry_core,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_core, type = "HC0", cluster = ~year_month))


##### Export with stargazer #####
stargazer(
  lpm_asymmetry_cpi, lpm_asymmetry_ea, lpm_asymmetry_average, lpm_asymmetry_core,
  type = "text",
  se = c(se_asym_cpi_cl, se_asym_ea_cl, se_asym_ea_cl, se_asym_core_cl),
  column.labels = c("CPI", "EA HICP", "Average", "Core", "FROOPP"),
  keep = keep_controls,
  keep.stat = c("n", "rsq"),
  star.char = "*", 
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = ""
)

# Save stargazer tables as .tex file
stargazer(
  lpm_asymmetry_cpi, lpm_asymmetry_ea, lpm_asymmetry_average, lpm_asymmetry_core, type = "latex",
  se = c(se_asym_cpi_cl, se_asym_ea_cl, se_asym_ea_cl, se_asym_core_cl),
  column.labels = c("CPI", "EA HICP", "Average", "Core"),
  keep = c("pi_measure_pos","pi_measure_neg",keep_controls),
  keep.stat = c("n", "rsq"),
  star.char = "*", 
  notes = "Standard errors are clustered at the monthly level.",
  out = "./Tables/asymmetry_results_inflation_measures.tex",
  dep.var.caption = "",
  title = "The asymmetric ITC model for different measures of inflation"
)


#### Table A4 ####
# ITC and the upward adjustment of the inflation target in July 2021
threshold_param <- c(1.8, 1.9, 2)

# Number of months with inflation between 1.8 & 2% and 1.9 & 2%
macrodata %>% 
  filter(cpi_lag1 >= 1.8 & cpi_lag1 <= 2) %>%
  nrow()

macrodata %>% 
  filter(cpi_lag1 >= 1.9 & cpi_lag1 <= 2) %>%
  nrow()

##### Threshold: 1.8 #####
estimation_data_target <- estimation_data %>%
  mutate(
    "pi_measure_pos" = ifelse(
      Day < "2021-07-08", 
      ifelse(
        cpi_lag1 > threshold_param[1], 
        abs(cpi_lag1 - threshold_param[1]),
        0),
      ifelse(
        cpi_lag1 > threshold_param[3], 
        abs(cpi_lag1 - threshold_param[3]), 
        0)
    ),
    "pi_measure_neg" = ifelse(
      Day < "2021-07-08",
      ifelse(
        cpi_lag1 < threshold_param[1],
        abs(cpi_lag1 - threshold_param[1]),
        0),
      ifelse(
        cpi_lag1 < threshold_param[3],
        abs(cpi_lag1 - threshold_param[3]), 0))
  )

lpm_asymmetry_threshold18 <- lm(
  Cred ~  pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_target)

# Cluster standard errors
lpm_asymmetry_threshold18_cl <- round(coeftest(
  lpm_asymmetry_threshold18, 
  vcov = vcovCL(lpm_asymmetry_threshold18, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_threshold18$df.residual), 3)

se_asym_threshold18_cl <- list(lpm_asymmetry_threshold18_cl[, 2])


linearHypothesis(
  lpm_asymmetry_threshold18,
  c("pi_measure_pos = pi_measure_neg"), 
  vcov. = vcovCL(lpm_asymmetry_threshold18, type = "HC0", cluster = ~year_month))


##### Threshold: 1.9 #####
estimation_data_target <- estimation_data %>%
  mutate(
    "pi_measure_pos" = ifelse(
      Day < "2021-07-08", 
      ifelse(
        cpi_lag1 > threshold_param[2], 
        abs(cpi_lag1 - threshold_param[2]),
        0),
      ifelse(
        cpi_lag1 > threshold_param[3], 
        abs(cpi_lag1 - threshold_param[3]), 
        0)
    ),
    "pi_measure_neg" = ifelse(
      Day < "2021-07-08",
      ifelse(
        cpi_lag1 < threshold_param[2],
        abs(cpi_lag1 - threshold_param[2]),
        0),
      ifelse(
        cpi_lag1 < threshold_param[3],
        abs(cpi_lag1 - threshold_param[3]), 0))
  )

lpm_asymmetry_threshold19 <- lm(
  Cred ~  pi_measure_pos + pi_measure_neg 
  + MaritalStatus + JobPosition + EmploymentStatus
  + Gender + EastWest + Degree_dummy + Age50_dummy,
  weights = Weight, data = estimation_data_target)

# Cluster standard errors
lpm_asymmetry_threshold19_cl <- round(coeftest(
  lpm_asymmetry_threshold19, 
  vcov = vcovCL(lpm_asymmetry_threshold19, type = "HC0", cluster = ~year_month),
  df = lpm_asymmetry_threshold19$df.residual), 3)

se_asym_threshold19_cl <- list(lpm_asymmetry_threshold19_cl[, 2])


##### Export with stargazer #####
stargazer(
  lpm_asymmetry_threshold18, lpm_asymmetry_threshold19,
  type = "text", se = c(se_asym_threshold18_cl, se_asym_threshold19_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = "",
  dep.var.labels = ""
)

stargazer(
  lpm_asymmetry_threshold18, lpm_asymmetry_threshold19,
  type = "latex", se = c(se_asym_threshold18_cl, se_asym_threshold19_cl),
  keep = keep_controls, star.char = "*",
  keep.stat = c("n", "rsq"),
  notes = "Standard errors are clustered at the monthly level.",
  dep.var.caption = "",
  dep.var.labels = "",
  out = "./Tables/asymmetry_results_thresholds.tex",
  title = "Asymmetry estimation for different thresholds before the strategy revision",
  label = "tab:asymmetry_threshold_prechange"
)


