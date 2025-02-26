## Script to prepare data for analysis ##
#### Global settings ####
##### Packages and settings #####
rm(list = ls())
options(scipen = 999)
Sys.setlocale(category = "LC_ALL", locale = "en_US.UTF-8")
library(tidyverse)
# library(readxl)
# library(cowplot)
# library(reshape2)
# library(tikzDevice)
# library(stargazer)
# library(lmtest)
# library(sandwich)
# library(fixest)
# library(car)
# library(ggthemes)
# library(scales)
# library(stringr)

##### Functions #####
# latex_percent <- function(x) {
#   x <- plyr::round_any(x, scales:::precision(x)/100)
#   stringr::str_c(comma(x * 100), "\\%")
# }

lag <- dplyr::lag
summarize <- dplyr::summarize
recode <- dplyr::recode

#### Load Data ####
##### Macro data #####
macrodata <- read_csv("./Data/macrodata.csv") %>% 
  mutate(
    across(c(cpi, hicp_ea, hicp_de,cpi_avg, cpi_core), list(
      lag1 = ~lag(., 1)
    ), .names = "{.col}_{.fn}"),) %>% 
  mutate(
    across(c(cpi_lag1, hicp_ea_lag1, hicp_de_lag1, cpi_avg_lag1, cpi_core_lag1), list(
      dev = ~abs(. - 2),
      dev0 = ~abs(. - 0),
      dev4 = ~abs(. - 4),
      dev_pos = ~pmax(. - 2, 0),
      dev_neg = ~pmax(2 - ., 0),
      dev0_pos = ~pmax(. - 0, 0),
      dev0_neg = ~pmax(0 - ., 0),
      dev4_pos = ~pmax(. - 4, 0),
      dev4_neg = ~pmax(4 - ., 0)
    ), .names = "{.col}_{.fn}"),
    unemp_rate_lag1 = lag(unemp_rate, 1),
    cpi_above4 = ifelse(cpi_lag1 > 4, 1, 0),
    cpi_below0 = ifelse(cpi_lag1 < 0, 1, 0),
    delta_cpi_lag1 = c(NA, diff(cpi_lag1)),
    Day = as.Date(Day)
  ) %>%
  filter(Day >= "2019-01-01")

# Rearrange columns
macrodata <- macrodata %>% 
  select(sort(colnames(macrodata))) %>% 
  select(Day, everything()) %>% 
  relocate(cpi, .before = cpi_lag1)

save(macrodata, file = "./Data/macrodata.RData")

##### Survey Data #####
# Individual data
surveydata <- read_csv("./Data/civey_credibility.csv") %>%
  mutate("Day_as_dttme" = Day,
         Day = as.Date(Day),
         across(
           c(Response, Gender, ProfessionalEducation, Age, JobPosition, EmploymentStatus, MaritalStatus, EastWest), 
           ~factor(., ordered = FALSE))) %>% 
  mutate(
    Cred = as.integer(Response %in% c("C", "B")),
    Degree_dummy = as.integer(ProfessionalEducation == "Degree"),
    Age50_dummy = as.integer(Age %in% c("65 +", "50 - 64")),
    Age50_East = as.integer(EastWest == "East" & Age %in% c("65 +", "50 - 64")),
    Gender = relevel(Gender, ref = "Male"),
    EastWest = relevel(EastWest, ref = "West"),
    MaritalStatus = relevel(MaritalStatus, ref = "Single"),
    JobPosition = relevel(JobPosition, ref = "Not employed"),
    year_month = zoo::as.yearmon(Day)
  )

# Aggregate data
civey_expectations <- read_csv("./data/civey_expectations_agg.csv")

# European commission data
ec_expectations_de <- read_csv("./data/ec_expectations_de.csv")
ec_expectations_ea <- read_csv("./data/ec_expectations_ea.csv")

# Create dummies for Response
# model.matrix(~ Response - 1, surveydata)

# Data <- Data %>% select(-year_month_day, -isFemale, -vAfD, -age65, -Cred_B, -Weight_estimated)

# newest_res <- duplicated(Data$User, fromLast = TRUE)
# Data_newest_res <- Data[newest_res == FALSE,]


#### Prep data ####
macrodata_time <- tibble(
  "Day" = seq.Date(first(macrodata$Day), as.Date(last(surveydata$Day)), "days"))


#### Construct daily variables ####
# # List of columns to convert to daily
# columns_to_convert <- c(
#   "pi_yoy", "pi_yoy_lag1", "delta_pi_lag1", "pi_dev_lag1", "pi_dev_pos_lag1", "pi_dev_neg_lag1",
#   "pi_hicp_yoy_lag1", "pi_hicp_dev_lag1", "pi_hicp_dev_pos_lag1", "pi_hicp_dev_neg_lag1",
#   "pi_ea_yoy_lag1", "pi_ea_dev_lag1", "pi_ea_dev_pos_lag1", "pi_ea_dev_neg_lag1",
#   "pi_avg_lag1", "pi_avg_dev_lag1", "pi_avg_dev_pos_lag1", "pi_avg_dev_neg_lag1",
#   "pi_core_lag1", "pi_core_dev_lag1", "pi_core_dev_pos_lag1", "pi_core_dev_neg_lag1",
#   "pi_food_lag1", "pi_food_dev_lag1", "pi_food_dev_pos_lag1", "pi_food_dev_neg_lag1",
#   "pi_energy_lag1", "pi_energy_dev_lag1", "pi_energy_dev_pos_lag1", "pi_energy_dev_neg_lag1",
#   "pi_maxenfo_lag1", "pi_maxenfo_dev_lag1", "pi_maxenfo_dev_pos_lag1", "pi_maxenfo_dev_neg_lag1",
#   "pi_froopp_eu_lag1", "pi_froopp_eu_dev_lag1", "pi_froopp_eu_dev_pos_lag1", "pi_froopp_eu_dev_neg_lag1",
#   "pi_froopp_ea_lag1", "pi_froopp_ea_dev_lag1", "pi_froopp_ea_dev_pos_lag1", "pi_froopp_ea_dev_neg_lag1",
#   "unemp_rate", "unemp_rate_lag1"
# )

# Join and arrange data
macrodata_d <- macrodata_time %>%
  left_join(macrodata, by = "Day") %>%
  arrange(Day) %>% 
  fill(everything(), .direction = "down")  %>% 
  filter(Day >= first(surveydata[["Day"]])) # %>%
  # select(Day, all_of(columns_to_convert))

# Get months
# macrodata_months <- macrodata[["Day"]]

# 
# 
# Data_small <- Data %>%
#   select(Day, User, Response, Cred, A, D, ProfessionalEducation, Degree_dummy,
#          Age, Age50_dummy, Gender, EastWest, EmploymentStatus, JobPosition, 
#          MaritalStatus, Weight, year_month, wave_counter) %>% 
#   mutate(Day = as.Date(Day))

data <- left_join(
  surveydata, 
  macrodata_d %>% 
    select(
      -c(cpi_avg, cpi_avg_lag1, cpi_core, cpi_core_lag1,cpi,
        hicp_de, hicp_de_lag1, hicp_ea, hicp_ea_lag1, unemp_rate)
    ), by = "Day") %>% 
  arrange(Day) %>% 
  mutate(day_of_week = weekdays(Day))

weekday_order <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")

data <- data %>%
  mutate(Monday = ifelse(day_of_week == "Monday", 1, 0),
         Tuesday = ifelse(day_of_week == "Tuesday", 1, 0),
         Wednesday = ifelse(day_of_week == "Wednesday", 1, 0),
         Thursday = ifelse(day_of_week == "Thursday", 1, 0),
         Friday = ifelse(day_of_week == "Friday", 1, 0),
         Saturday = ifelse(day_of_week == "Saturday", 1, 0),
         Sunday = ifelse(day_of_week == "Sunday", 1, 0)) %>% 
  mutate(day_of_week = factor(day_of_week, levels = weekday_order))
# estimation_data$day_of_week <- factor(estimation_data$day_of_week, levels = weekday_order)

save(data, file = "./Data/data.RData")

# Combine civey and ec expectations

# Create new empty rows to make the two data sets compatible
fill_days <- seq(first(ec_expectations_de$Day), (first(civey_expectations$Day) - 1), by = "days")
new_rows <- tibble(Day = fill_days,
                   PP = rep(NA, length(fill_days)),
                   P = rep(NA, length(fill_days)),
                   E = rep(NA, length(fill_days)),
                   M = rep(NA, length(fill_days)),
                   MM = rep(NA, length(fill_days)),
                   N = rep(NA, length(fill_days)),
                   EB = rep(NA, length(fill_days)))
civey_expectations <- add_row(civey_expectations, .before = first(civey_expectations$Day), !!!new_rows) %>% 
  arrange(Day)

ec_expectations <- left_join(
  ec_expectations_de, ec_expectations_ea, 
  by = "Day", suffix = c("_EC_DE", "_EC_EA")) %>% 
  arrange(Day)

expectations <- left_join(
  civey_expectations,# %>% filter(Day <= last(ec_expectations_de$Day)), 
  ec_expectations, by = "Day", suffix = c("_Civey", "")) %>% 
  arrange(Day)

cols_to_round <- names(expectations)[9:22]

expectations <- expectations %>% 
  mutate(across(cols_to_round, zoo::na.approx)) %>% 
  filter(Day >= "2019-01-18" & Day <= "2024-11-27")

save(expectations, file = "./Data/expectations_data.RData")

# users <- Estimation_Data %>% select(User, Cred)


################################################################
#### Descriptive Statistics ####
##### Personal characteristics #####
###### Entire sample ######
# # Gender
# tab_gender <- as_tibble(Data_newest_res %>% select(Gender) %>% table()) %>% 
#   mutate(share = round(100 * n / sum(n), 1)) %>%  
#   dplyr::rename(PersonalCharacteristic = Gender) %>%
#   mutate("Population" = c(49.30, 50.70))
# 
# # East-West
# tab_eastwest <- as_tibble(Data_newest_res %>% select(EastWest) %>% table()) %>% 
#   mutate(share = round(100 * n / sum(n), 1)) %>%  
#   dplyr::rename(PersonalCharacteristic = EastWest) %>%
#   mutate("Population" = c(85, 15))
# 
# # Professional Education
# tab_profedu <- as_tibble(Data_newest_res %>% select(ProfessionalEducation) %>% table(useNA = "always")) %>% 
#   mutate(share = round(100 * n / sum(n), 1)) %>%  
#   dplyr::rename(PersonalCharacteristic = ProfessionalEducation) %>%
#   mutate(Group = case_when(
#     PersonalCharacteristic %in% c("None", "In education", "Vocational training") ~ "Else",
#     PersonalCharacteristic == "Degree" ~ "College",
#     TRUE ~ "NA"
#   )) %>%
#   group_by(Group) %>%
#   dplyr::summarize(n = sum(n),
#             share = sum(share)) %>% 
#   mutate("Population" = c(18.50, 81.50, 0)) %>% 
#   dplyr::rename(PersonalCharacteristic = Group)
# # Professional Education
# tab_age <- as_tibble(Data_newest_res %>% select(Age) %>% table()) %>% 
#   mutate(share = round(100 * n / sum(n), 1)) %>% 
#   dplyr::rename(PersonalCharacteristic = Age) %>% 
#   mutate(Group = case_when(
#     PersonalCharacteristic %in% c("18 - 29", "30 - 39", "40 - 49") ~ "< 50",
#     PersonalCharacteristic %in% c("50 - 64", "65 +") ~ ">= 50"
#   )) %>%
#   group_by(Group) %>%
#   dplyr::summarize(n = sum(n),
#             share = sum(share)) %>% 
#   mutate("Population" = c(55, 45)) %>% 
#   dplyr::rename(PersonalCharacteristic = Group)
# 
# # Combine all tibbles into one tibble
# tab_perschar <- bind_rows(tab_gender, tab_eastwest, tab_profedu, tab_age)
# 
# # put tables into stargazer
# stargazer(
#   as.data.frame(tab_perschar),
#   summary = FALSE, type = "text",
#   notes = "Total number of respondents: 142,632",
#   title = "Personal characteristics of survey respondents",
#   label = "tab:stats_raw_data"
# )
# 
# stargazer(
#   as.data.frame(tab_perschar),
#   summary = FALSE, type = "latex",
#   notes = "Total number of respondents: 142,632",
#   out = "./Outputs/table_personal_characteristics.tex",
#   title = "Personal characteristics of survey respondents",
#   label = "tab:stats_raw_data"
# )
# 
# ###### Throughout the week ######
# ordered_weekdays <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
# Data <- Data %>% 
#   mutate(Weekday = weekdays(Day)) %>% 
#   mutate(
#     Weekday = factor(
#       Weekday, 
#       levels = ordered_weekdays))
# 
# # Share of responses for each weekday
# (tab_weekday <- as_tibble(Data %>% select(Weekday) %>% table()) %>% 
#   mutate(Everyone = round(100 * n / sum(n), 1)) %>% 
#   select(-n)
# )
# 
# # Share of responses for each weekday for gender
# (tab_weekday_gender_m <- as_tibble(
#   Data %>% filter(Gender == "Male") %>% select(Weekday) %>% table()) %>% 
#   mutate(Male = round(100 * n / sum(n), 1)) %>%  
#   select(Male)
# )
# 
# (tab_weekday_gender_f <- as_tibble(
#   Data %>% filter(Gender == "Female") %>% select(Weekday) %>% table()) %>% 
#     mutate(Female = round(100 * n / sum(n), 1)) %>%  
#     select(Female)
# )
# 
# # Share of responses for each weekday for east-west
# (tab_weekday_eastwest_e <- as_tibble(
#   Data %>% filter(EastWest == "East") %>% select(Weekday) %>% table()) %>% 
#   mutate(East = round(100 * n / sum(n), 1)) %>%  
#   select(East)
# )
# 
# (tab_weekday_eastwest_w <- as_tibble(
#   Data %>% filter(EastWest == "West") %>% select(Weekday) %>% table()) %>% 
#     mutate(West = round(100 * n / sum(n), 1)) %>%  
#     select(West)
# )
# 
# # Share of responses for each weekday for professional education
# (tab_weekday_profedu_nocol <- as_tibble(
#   Data %>% filter(ProfessionalEducation != "Degree") %>% select(Weekday) %>% table()) %>% 
#     mutate("College Else" = round(100 * n / sum(n), 1)) %>%  
#     select(`College Else`)
# )
# 
# (tab_weekday_profedu_col <- as_tibble(
#   Data %>% filter(ProfessionalEducation == "Degree") %>% select(Weekday) %>% table()) %>% 
#   mutate(College = round(100 * n / sum(n), 1)) %>%  
#   select(College)
# )
# 
# # Share of responses for each weekday for age
# (tab_weekday_age_b50 <- as_tibble(
#   Data %>% filter(Age %in% c("18 - 29", "30 - 39", "40 - 49")) %>% select(Weekday) %>% table()) %>% 
#     mutate("< 50" = round(100 * n / sum(n), 1)) %>%  
#     select(`< 50`)
# )
# 
# (tab_weekday_age_a50 <- as_tibble(
#   Data %>% filter(Age %in% c("50 - 59", "65 +")) %>% select(Weekday) %>% table()) %>% 
#     mutate(">= 50" = round(100 * n / sum(n), 1)) %>%  
#     select(`>= 50`)
# )
# 
# # Combine the tables
# tab_weekday_perschar <- t(bind_cols(
#   tab_weekday, tab_weekday_gender_m, tab_weekday_gender_f,
#   tab_weekday_eastwest_e, tab_weekday_eastwest_w,
#   tab_weekday_profedu_nocol, tab_weekday_profedu_col,
#   tab_weekday_age_b50, tab_weekday_age_a50
# ))
# 
# # export with stargazer
# stargazer(
#   tab_weekday_perschar,
#   summary = FALSE, type = "latex",
#   notes = "Total number of responses: 142,632",
#   title = "Survey participation during the week",
#   label = "tab:demo_dow",
#   out = "./Outputs/demo_dow.tex"
# )
# 
# ##### Female share in 45 day windows #####
# # share of female participants in each 45-day window
# skip_days <- 9
# T_windows <- floor((T_days - skip_days) / 45)
# 
# RawData_Cred45 <- RawData_Cred %>% 
#   mutate(Day = as.Date(Day)) %>% 
#   filter(Day >= (first(Day) + skip_days))
# 
# 
# # share of Gender == "Female" in each 45-day window of RawData_45
# share_female <- vector("numeric", length = T_windows)
# for (t in 1:T_windows) {
#   window_start <- first(RawData_Cred45$Day) + 45 * t
#   window_end <- first(RawData_Cred45$Day) + 45 * (t + 1)
#   window_data <- RawData_Cred45 %>% 
#     filter(Day >= window_start & Day < window_end)
#   
#   # Assign value t + 1 to all onservations of RawData_45 in window_start:window_end
#   # RawData_Cred45$wave_counter[RawData_Cred45$Day >= window_start & RawData_Cred45$Day < window_end] <- t + 1
#   
#   n_window <- nrow(window_data)
#   window_females <- window_data %>% 
#     filter(Gender == "Female")
#   
#   share_female[t] <- 100 * nrow(window_females) / n_window
# }
# 
# plot(share_female, type = "h", xlab = "45-day window", ylab = "Share of female participants")
# 
# 
# 
# ##### Histogram of number of responses #####
# tikz(file = "./Figures/Tikz/hist_num_responses_new.tex", width = 6, height = 3)
# 
# Data %>%
#   select(User) %>% 
#   dplyr::count(User) %>%
#   mutate(numres = case_when(
#     n == 1 ~ 1, n == 2 ~ 2, n == 3 ~ 3, n == 4 ~ 4, n == 5 ~ 5, n > 5 ~ 6)) %>% 
#   ggplot() +
#   geom_bar(aes(x = numres, y = prop.table(after_stat(count))), 
#            stat = "count", fill = cbPalette[6]) + 
#   geom_text(
#     aes(x = numres, y = prop.table(after_stat(count)), 
#         label = latex_percent(round(prop.table(after_stat(count)),3))),
#     stat = "count", vjust = -0.5, size = 3.75
#   ) +
#   scale_y_continuous(limits = c(0,0.9),
#                      breaks = seq(0, 0.8, by = 0.1),
#                      labels = latex_percent) +
#   scale_x_continuous(breaks = 1:6, labels = c("1", "2", "3", "4", "5", "6+")) +
#   xlab(element_blank()) + ylab(element_blank()) +
#   theme_few() %+%
#   theme(text = element_text(size = 14))
# 
# dev.off()
# 
# 
# Data %>%
#   select(User) %>% 
#   dplyr::count(User) %>%
#   mutate(numres = case_when(
#     n == 1 ~ 1, n == 2 ~ 2, n == 3 ~ 3, n == 4 ~ 4, n == 5 ~ 5, n > 5 ~ 6)) %>% 
#   select(numres) %>% 
#   table()
#   
# Data %>%
#   select(User) %>% 
#   dplyr::count(User) %>%
#   select(n) %>% 
#   table()
# 
# 
# 
# #### Time series plots of macro vars ####
# # Data prep
# # CPI_daily <- CPI %>% complete(Day = seq.Date(from = min(Day), to = max(Day), by = "day")) 
# # CPI_daily[2,2:13] <- CPI_daily[1,2:13]
# # CPI_daily <- CPI_daily %>% filter(Day >= "2019-01-16") %>% mutate(pi_yoy = na.approx(pi_yoy))
# # names(CPI_daily) <- c("Day", "CPI_na", "pi_yoy_na", "pi_mom_na", "pi_avg_yoy_na", "pi_avg_yoy_rounded_na",
# #                       "pi_dev_na", "pi_dev_pos_na", "pi_dev_neg_na", "pi_yoy_lag1_na",
# #                       "pi_mom_lag1_na", "pi_dev_lag1_na", "pi_dev_pos_lag1_na", "pi_dev_neg_lag1_na")
# # 
# # Data_macro <- left_join(Data %>% mutate(Day = as.Date(Day)), CPI_daily, by = "Day") %>% 
# #   select(Day, pi_yoy_na, pi_dev_pos_na, pi_dev_neg_na, Perc_PP, Exp_PP, 
# #          Cred_ITC)
# # 
# # 
# # # Actual plot
# # tikz(file = "./Figures/Tikz/macro_vars.tex", width = 6, height = 3)
# # 
# # Data_macro %>% filter(is.na(Cred_ITC) == F) %>% 
# #   ggplot(aes(x = Day)) +
# #   geom_line(aes(y = pi_yoy_na, colour = "pi_yoy"), linewidth = 0.75) +
# #   # geom_line(aes(y = deposit_rate, colour = "deposit_rate"), linewidth = 0.75) +
# #   geom_line(aes(y = Cred_ITC * 10, colour = "Cred_ITC"), linewidth = 0.75) +
# #   geom_hline(yintercept = 0, color = "gray50", linewidth = 0.4) +
# #   geom_hline(yintercept = 2, linetype = "dashed", color = "gray75") +
# #   xlab(element_blank()) + 
# #   scale_x_date(date_labels = "%B %Y", date_breaks = "6 months", expand = c(0, 0)) +
# #   scale_y_continuous(
# #     name = "Percent",
# #     breaks = c(-1:10),
# #     sec.axis = sec_axis(trans = ~.*10, name = "Share"),
# #   ) +
# #   scale_colour_manual(
# #     values = c("pi_yoy" = cbPalette[[1]], "deposit_rate" = cbPalette[[4]], 
# #                "Cred_ITC" = cbPalette[[2]]),
# #     labels = c("pi_yoy" = "Inflation rate", "deposit_rate" = "Deposit rate",
# #                "Cred_ITC" = "Credibility")
# #   ) +
# #   guides(
# #     colour = guide_legend(override.aes = list(linewidth = 0.75)),
# #   ) +
# #   theme_few() +
# #   theme(axis.text = element_text(size = 14),
# #         legend.text = element_text(
# #           size = 11, margin = margin(r = 0.25, unit = "cm")),
# #         legend.spacing.x = unit(0.25, "cm"),
# #         legend.key.width = unit(1.75, "cm"),
# #         legend.key.height = unit(0.75, "cm"),
# #         legend.title = element_blank(),
# #         legend.position = "bottom") + 
# #   labs(shape = "Merged legend", colour = "Merged legend")
# # 
# # dev.off()
# 
# ##### Different CPI measures #####
# 
# ###### All inflation rates ######
# tikz(file = "./Figures/Tikz/inflation_measures.tex", width = 8, height = 5)
# 
# ggplot(data = macrodata, aes(x = Day)) +
#   geom_line(aes(y = pi_yoy, color = "pi_yoy", group = "pi_yoy"), linewidth = 0.75) +
#   geom_line(aes(y = hicp_ea_yoy, color = "pi_ea", group = "pi_ea"), linewidth = 0.75) +
#   geom_line(aes(y = cpi_core_yoy, color = "pi_core", group = "pi_core"), linewidth = 0.75) +
#   geom_line(aes(y = cpi_avg_yoy, color = "pi_avg", group = "pi_avg"), linewidth = 0.75) +
#   geom_line(aes(y = cpi_food_yoy, color = "pi_food", group = "pi_food"), linewidth = 0.75) +
#   geom_line(aes(y = cpi_energy_yoy, color = "pi_energy", group = "pi_energy"), linewidth = 0.75) +
#   geom_line(aes(y = froopp_eu, color = "froopp_eu", group = "froopp_eu"), linewidth = 0.75) +
#   geom_point(aes(y = pi_yoy, shape = "pi_yoy", color = "pi_yoy", group = "pi_yoy"), size = 2) +
#   geom_point(aes(y = hicp_ea_yoy, shape = "pi_ea", color = "pi_ea", group = "pi_ea"), size = 2) +
#   geom_point(aes(y = cpi_core_yoy, shape = "pi_core", color = "pi_core", group = "pi_core"), size = 2) +
#   geom_point(aes(y = cpi_avg_yoy, shape = "pi_avg", color = "pi_avg", group = "pi_avg"), size = 2) +
#   geom_point(aes(y = cpi_food_yoy, shape = "pi_food", color = "pi_food", group = "pi_food"), size = 2) +
#   geom_point(aes(y = cpi_energy_yoy, shape = "pi_energy", color = "pi_energy", group = "pi_energy"), size = 2) +
#   geom_point(aes(y = froopp_eu, shape = "froopp_eu", color = "froopp_eu", group = "froopp_eu"), size = 2) +
#   geom_hline(yintercept = 2, color = "gray60", alpha = 0.8, linetype = "longdash", linewidth = 0.5) +
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_color_manual(
#     values = c("pi_yoy" = cbPalette[[7]], "pi_ea" = cbPalette[[8]],
#                "pi_core" = cbPalette[[2]], "pi_avg" = cbPalette[[5]],
#                "pi_food" = cbPalette[[3]], "pi_energy" = cbPalette[[4]],
#                "froopp_eu" = cbPalette[[6]]),
#     labels = c("pi_yoy" = "Headline", "pi_ea" = "Euro area", "pi_core" = "Core",
#                "pi_avg" = "Average headline", "pi_food" = "Food", 
#                "pi_energy" = "Energy", "froopp_eu" = "FROOPP" ),
#     breaks = c("pi_yoy", "pi_ea", "pi_core", "pi_avg", "pi_food", "pi_energy", "froopp_eu")
#   ) +
#   scale_shape_manual(
#     values = c("pi_yoy" = 1, "pi_ea" = 2, "pi_core" = 0, "pi_avg" = 4, 
#                "pi_food" = 3, "pi_energy" = 6, "froopp_eu" = 5),
#     labels = c("pi_yoy" = "Headline", "pi_ea" = "Euro area", "pi_core" = "Core",
#                "pi_avg" = "Average headline", "pi_food" = "Food", 
#                "pi_energy" = "Energy", "froopp_eu" = "FROOPP"),
#     breaks = c("pi_yoy", "pi_ea", "pi_core", "pi_avg", "pi_food",
#                "pi_energy", "froopp_eu")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2))  # Adjust size as needed
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# ###### Excl. food and energy ######
# tikz(file = "./Figures/Tikz/inflation_measures_froopp.tex", width = 8, height = 4)
# 
# ggplot(data = macrodata, aes(x = Day)) +
#   geom_line(aes(y = pi_yoy, color = "pi_yoy", group = "pi_yoy"), linewidth = 0.75) +
#   geom_line(aes(y = hicp_ea_yoy, color = "pi_ea", group = "pi_ea"), linewidth = 0.75) +
#   geom_line(aes(y = cpi_core_yoy, color = "pi_core", group = "pi_core"), linewidth = 0.75) +
#   geom_line(aes(y = cpi_avg_yoy, color = "pi_avg", group = "pi_avg"), linewidth = 0.75) + 
#   geom_line(aes(y = froopp_eu, color = "froopp_eu", group = "froopp_eu"), linewidth = 0.75) +
#   geom_point(aes(y = froopp_eu, shape = "froopp_eu", color = "froopp_eu", group = "froopp_eu"), size = 2) +
#   geom_point(aes(y = pi_yoy, shape = "pi_yoy", color = "pi_yoy", group = "pi_yoy"), size = 2) +
#   geom_point(aes(y = hicp_ea_yoy, shape = "pi_ea", color = "pi_ea", group = "pi_ea"), size = 2) +
#   geom_point(aes(y = cpi_core_yoy, shape = "pi_core", color = "pi_core", group = "pi_core"), size = 2) +
#   geom_point(aes(y = cpi_avg_yoy, shape = "pi_avg", color = "pi_avg", group = "pi_avg"), size = 2) +
#   geom_hline(yintercept = 2, color = "gray50", alpha = 0.8, linetype = "longdash", linewidth = 0.5) +
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(date_labels = "%b %y", expand = c(0, -1), 
#                # breaks = c(as.Date("2019-06-15"), as.Date("2020-06-15"), 
#                #            as.Date("2021-06-15"), as.Date("2022-06-15"), 
#                #            as.Date("2023-06-15"), as.Date("2024-06-15")) 
#                date_breaks = "6 months"
#   ) +
#   scale_y_continuous(breaks = c(-1:13)) +
#   scale_color_manual(
#     values = c("pi_yoy" = cbPalette[[7]], "pi_ea" = cbPalette[[8]],
#                "pi_core" = cbPalette[[2]], "pi_avg" = cbPalette[[5]],
#                "froopp_eu" = cbPalette[[6]]),
#     labels = c("pi_yoy" = "Headline", "pi_ea" = "Euro area", "pi_core" = "Core",
#                "pi_avg" = "Average headline", "froopp_eu" = "FROOPP"),
#     breaks = c("pi_yoy", "pi_ea", "pi_core", "pi_avg", "froopp_eu")
#   ) +
#   scale_shape_manual(
#     values = c("pi_yoy" = 1, "pi_ea" = 2, "pi_core" = 0, 
#                "pi_avg" = 4, "froopp_eu" = 5),
#     labels = c("pi_yoy" = "Headline", "pi_ea" = "Euro area", "pi_core" = "Core",
#                "pi_avg" = "Average headline", "froopp_eu" = "FROOPP"),
#     breaks = c("pi_yoy", "pi_ea", "pi_core", "pi_avg", "froopp_eu")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2))  # Adjust size as needed
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         axis.text.x = element_text(size = 12),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# ###### Excl. froopp, food and energy ######
# tikz(file = "./Figures/Tikz/inflation_measures_wo_energyfood.tex", width = 8, height = 4)
# 
# ggplot(data = macrodata, aes(x = Day)) +
#   geom_line(aes(y = pi_yoy, color = "pi_yoy", group = "pi_yoy"), linewidth = 0.75) +
#   geom_line(aes(y = hicp_ea_yoy, color = "pi_ea", group = "pi_ea"), linewidth = 0.75) +
#   geom_line(aes(y = cpi_core_yoy, color = "pi_core", group = "pi_core"), linewidth = 0.75) +
#   geom_line(aes(y = cpi_avg_yoy, color = "pi_avg", group = "pi_avg"), linewidth = 0.75) +
#   geom_point(aes(y = pi_yoy, shape = "pi_yoy", color = "pi_yoy", group = "pi_yoy"), size = 2) +
#   geom_point(aes(y = hicp_ea_yoy, shape = "pi_ea", color = "pi_ea", group = "pi_ea"), size = 2) +
#   geom_point(aes(y = cpi_core_yoy, shape = "pi_core", color = "pi_core", group = "pi_core"), size = 2) +
#   geom_point(aes(y = cpi_avg_yoy, shape = "pi_avg", color = "pi_avg", group = "pi_avg"), size = 2) +
#   geom_hline(yintercept = 2, color = "gray50", alpha = 0.8, linetype = "longdash", linewidth = 0.5) +
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(date_labels = "%b %y", expand = c(0, -1), 
#                # breaks = c(as.Date("2019-06-15"), as.Date("2020-06-15"), 
#                #            as.Date("2021-06-15"), as.Date("2022-06-15"), 
#                #            as.Date("2023-06-15"), as.Date("2024-06-15")) 
#                date_breaks = "6 months"
#                ) +
#   scale_y_continuous(breaks = c(-1:12)) +
#   scale_color_manual(
#     values = c("pi_yoy" = cbPalette[[7]], "pi_ea" = cbPalette[[8]],
#                "pi_core" = cbPalette[[2]], "pi_avg" = cbPalette[[5]]),
#     labels = c("pi_yoy" = "Headline", "pi_ea" = "Euro area", "pi_core" = "Core",
#                "pi_avg" = "Average headline"),
#     breaks = c("pi_yoy", "pi_ea", "pi_core", "pi_avg")
#   ) +
#   scale_shape_manual(
#     values = c("pi_yoy" = 1, "pi_ea" = 2, "pi_core" = 0, "pi_avg" = 4),
#     labels = c("pi_yoy" = "Headline", "pi_ea" = "Euro area", "pi_core" = "Core",
#                "pi_avg" = "Average headline"),
#     breaks = c("pi_yoy", "pi_ea", "pi_core", "pi_avg")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2))  # Adjust size as needed
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         axis.text.x = element_text(size = 12),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# 
# ###### Only headline and froopps ######
# ggplot(data = macrodata, aes(x = Day)) +
#   geom_line(aes(y = pi_yoy, color = "pi_yoy", group = "pi_yoy"), linewidth = 0.75) +
#   geom_line(aes(y = froopp_ea, color = "froopp_ea", group = "froopp_ea"), linewidth = 0.75) +
#   geom_line(aes(y = froopp_eu, color = "froopp_eu", group = "froopp_eu"), linewidth = 0.75) +
#   geom_point(aes(y = froopp_eu, shape = "froopp_eu", color = "froopp_eu", group = "froopp_eu"), size = 2) +
#   geom_point(aes(y = pi_yoy, shape = "pi_yoy", color = "pi_yoy", group = "pi_yoy"), size = 2) +
#   geom_point(aes(y = froopp_ea, shape = "froopp_ea", color = "froopp_ea", group = "froopp_ea"), size = 2) +
#   geom_hline(yintercept = 2, color = "gray50", alpha = 0.8, linetype = "longdash", linewidth = 0.5) +
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(date_labels = "%b %y", expand = c(0, -1), 
#                # breaks = c(as.Date("2019-06-15"), as.Date("2020-06-15"), 
#                #            as.Date("2021-06-15"), as.Date("2022-06-15"), 
#                #            as.Date("2023-06-15"), as.Date("2024-06-15")) 
#                date_breaks = "6 months"
#   ) +
#   scale_y_continuous(breaks = c(-1:11)) +
#   scale_color_manual(
#     values = c("pi_yoy" = cbPalette[[7]], "froopp_ea" = cbPalette[[3]],
#                "pi_core" = cbPalette[[2]], "pi_avg" = cbPalette[[5]],
#                "froopp_eu" = cbPalette[[6]]),
#     labels = c("pi_yoy" = "Headline", "froopp_ea" = "FROOPP euro area", "pi_core" = "Core",
#                "pi_avg" = "Average headline", "froopp_eu" = "FROOPP EU"),
#     breaks = c("pi_yoy", "froopp_ea", "pi_core", "pi_avg", "froopp_eu")
#   ) +
#   scale_shape_manual(
#     values = c("pi_yoy" = 1, "froopp_ea" = 2, "pi_core" = 0, 
#                "pi_avg" = 4, "froopp_eu" = 5),
#     labels = c("pi_yoy" = "Headline", "froopp_ea" = "FROOPP euro area", "pi_core" = "Core",
#                "pi_avg" = "Average headline", "froopp_eu" = "FROOPP EU"),
#     breaks = c("pi_yoy", "froopp_ea", "pi_core", "pi_avg", "froopp_eu")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2))  # Adjust size as needed
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         axis.text.x = element_text(size = 12),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# 
# 
# 
# # Estimation_Data %>% 
# #   group_by(Day) %>% 
# #   dplyr::summarise(n()) %>%
# #   ggplot(aes(x = Day, y = `n()`)) +
# #   geom_line(color = "gray50", size = 0.5) +
# #   theme_few()
# # 
# # sample_dates <- Estimation_Data %>% 
# #   group_by(Day) %>% 
# #   dplyr::summarise(n())
# # 
# # complete_dates <- tibble(Day = seq.Date(first(Estimation_Data$Day), last(Estimation_Data$Day), by = "day"))
# # 
# # combined_dates <- left_join(complete_dates, sample_dates, by = "Day")
# 
# #### Linear equation ####
# # Stargazer controls
# keep_controls <- c("GenderFemale", "EastWestEast", "Degree_dummy", "Age50_dummy", "pi_measure")
# ###### Headline CPI ########
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_yoy_lag1)
# 
# lpm_inflation <- lm(
#   Cred ~ pi_measure + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight,
#   data = Estimation_Data)
# 
# linear_infl_cl <- round(
#   coeftest(lpm_inflation, vcov = vcovCL(lpm_inflation, type = "HC0", cluster = ~year_month),
#            df = lpm_inflation$df.residual), 3)
# se_linear_cl <- list(linear_infl_cl[, 2])
# stargazer(lpm_inflation, keep = keep_controls,  type = "text",
#           se = se_linear_cl, star.char = "*", keep.stat = c("n", "rsq"))
# 
# 
# #### Symmetric equation ####
# ###### Headline CPI ########
# # Deviation
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_dev_lag1)
# 
# lpm_symmetry <- lm(
#   Cred ~ pi_measure 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight,
#   data = Estimation_Data)
# # Model stats
# # stargazer(lpm_symmetry, type = "text", keep = c("pi_dev_lag1",keep_controls))
# 
# symmetry_cl <- round(
#   coeftest(lpm_symmetry, vcov = vcovCL(lpm_symmetry, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry$df.residual), 3)
# se_cl <- list(symmetry_cl[, 2])
# stargazer(lpm_symmetry, keep = keep_controls,  type = "text",
#           se = se_cl, star.char = "*", keep.stat = c("n", "rsq"))
# 
# # ttest <- linearHypothesis(lpm_symmetry, c("pi_measure = 0"), white.adjust = TRUE)
# # Model predictions
# # predictions <- predict(lpm_symmetry, newdata = Estimation_Data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]] + table(pred_tibble$pred_correct)[[2]]),2)
# # Export to .txt file
# # sink(file = "./Outputs/estimation_headline_symmetry.txt")
# #   lpm_symmetry$call
# #   round(
# #     coeftest(lpm_symmetry, vcov = vcovCL(lpm_symmetry, type = "HC0", cluster = ~year_month),
# #              df = lpm_symmetry$df.residual), 3)
# #   coeftest(lpm_symmetry, vcov = vcovHC(lpm_symmetry, type = "HC0"), cluster = ~year_month)
# #   cat("t-statistic of H0: gamma = 0 is", ttest$F[2], "with a p-value of", round(ttest$`Pr(>F)`[2], 6), "\n")
# #   cat("R-squared:", round(summary(lpm_symmetry)$r.squared * 100, 2), "\n")
# #   cat("AIC:", AIC(lpm_symmetry), "\n")
# #   cat("Accuracy: ", accuracy, "\n")
# #   cat("Observations: ", nobs(lpm_symmetry), "\n")
# # sink(file = NULL)
# 
# ###### Germany HICP ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_hicp_dev_lag1)
# 
# lpm_symmetry_hicp <- lm(
#   Cred ~ pi_measure
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# symmetry_cl_hicp <- round(
#   coeftest(lpm_symmetry_hicp, vcov = vcovCL(lpm_symmetry_hicp, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry_hicp$df.residual), 3)
# se_cl_hicp <- list(symmetry_cl_hicp[, 2])
# stargazer(lpm_symmetry_hicp, keep = keep_controls,  type = "text",
#           se = se_cl_hicp)
# 
# 
# ###### Euro area HICP ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_ea_dev_lag1)
# 
# lpm_symmetry_ea <- lm(
#   Cred ~ pi_measure
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# symmetry_cl_ea <- round(
#   coeftest(lpm_symmetry_ea, vcov = vcovCL(lpm_symmetry_ea, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry_ea$df.residual), 3)
# se_cl_ea <- list(symmetry_cl_ea[, 2])
# stargazer(lpm_symmetry_ea, keep = keep_controls,  type = "text",
#           se = se_cl_ea)
# 
# # # Model predictions
# # predictions <- predict(lpm_symmetry_ea, newdata = Estimation_Data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# 
# # Export to .txt file
# # sink(file = "./Outputs/estimation_euroarea_symmetry.txt")
#   # lpm_symmetry_ea$call
#   # 
#   # cat("R-squared:", round(summary(lpm_symmetry_ea)$r.squared * 100, 2), "\n")
#   # cat("AIC:", AIC(lpm_symmetry_ea), "\n")
#   # cat("Accuracy: ", accuracy, "\n")
# # sink(file = NULL)
# 
# ###### Average over last 12 months ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_avg_dev_lag1)
# 
# lpm_symmetry_average <- lm(
#   Cred ~ pi_measure
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_symmetry_average)
# 
# symmetry_cl_average <- round(
#   coeftest(lpm_symmetry_average, vcov = vcovCL(lpm_symmetry_average, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry_average$df.residual), 3)
# se_cl_average <- list(symmetry_cl_average[, 2])
# stargazer(lpm_symmetry_average, keep = keep_controls,  type = "text",
#           se = se_cl_average)
# 
# # predictions <- predict(lpm_symmetry_average, newdata = Estimation_Data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# 
# # Export to .txt file
# # sink(file = "./Outputs/estimation_average_symmetry.txt")
# #   lpm_symmetry_average$call
# #   round(
# #     coeftest(lpm_symmetry_average, vcov = vcovHC(lpm_symmetry_average, type = "HC0"),
# #              df = lpm_symmetry_average$df.residual), 3)
# #   cat("R-squared:", round(summary(lpm_symmetry_average)$r.squared * 100, 2), "\n")
# #   cat("AIC:", AIC(lpm_symmetry_average), "\n")
# #   cat("Accuracy: ", accuracy, "\n")
# # sink(file = NULL)
# 
# ###### Core inflation ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_core_dev_lag1)
# 
# lpm_symmetry_core <- lm(
#   Cred ~ pi_measure 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_symmetry_core)
# 
# symmetry_cl_core <- round(
#   coeftest(lpm_symmetry_core, vcov = vcovCL(lpm_symmetry_core, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry_core$df.residual), 3)
# se_cl_core <- list(symmetry_cl_core[, 2])
# stargazer(lpm_symmetry_core, keep = keep_controls,  type = "text",
#           se = se_cl_core)
# # # Model predictions
# # predictions <- predict(lpm_symmetry_core, newdata = Estimation_Data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# 
# # sink(file = "./Outputs/estimation_core_symmetry.txt")
# #   lpm_symmetry_core$call
# #   round(
# #     coeftest(lpm_symmetry_core, vcov = vcovHC(lpm_symmetry_core, type = "HC0"),
# #              df = lpm_symmetry_core$df.residual), 3)
# #   cat("R-squared:", round(summary(lpm_symmetry_core)$r.squared * 100, 2), "\n")
# #   cat("AIC:", AIC(lpm_symmetry_core), "\n")
# #   cat("Accuracy: ", accuracy, "\n")
# # sink(file = NULL)
# ###### FROOPP index ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_froopp_ea_dev_lag1)
# 
# lpm_symmetry_froopp <- lm(
#   Cred ~ pi_measure 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_symmetry_froopp)
# 
# symmetry_cl_froopp <- round(
#   coeftest(lpm_symmetry_froopp, vcov = vcovCL(lpm_symmetry_froopp, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry_froopp$df.residual), 3)
# se_cl_froopp <- list(symmetry_cl_froopp[, 2])
# stargazer(lpm_symmetry_froopp, keep = keep_controls,  type = "text",
#           se = se_cl_froopp)
# # # Model predictions
# # predictions <- predict(lpm_symmetry_froopp, newdata = Estimation_Data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# 
# 
# ###### Food inflation ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_food_dev_lag1)
# 
# lpm_symmetry_food <- lm(
#   Cred ~ pi_measure 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_symmetry_food)
# symmetry_cl_food <- round(
#   coeftest(lpm_symmetry_food, vcov = vcovCL(lpm_symmetry_food, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry_food$df.residual), 3)
# se_cl_food <- list(symmetry_cl_food[, 2])
# stargazer(lpm_symmetry_food, keep = keep_controls,  type = "text",
#           se = se_cl_food)
# 
# # # Model predictions
# # predictions <- predict(lpm_symmetry_food, newdata = Estimation_Data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# 
# # sink(file = "./Outputs/estimation_food_symmetry.txt")
# # lpm_symmetry_food$call
# # round(
# #   coeftest(lpm_symmetry_food, vcov = vcovHC(lpm_symmetry_food, type = "HC0"),
# #            df = lpm_symmetry_food$df.residual), 3)
# # cat("R-squared:", round(summary(lpm_symmetry_food)$r.squared * 100, 2), "\n")
# # cat("AIC:", AIC(lpm_symmetry_food), "\n")
# # cat("Accuracy: ", accuracy, "\n")
# # sink(file = NULL)
# # 
# ###### Energy inflation ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure" = pi_energy_dev_lag1)
# 
# lpm_symmetry_energy <- lm(
#   Cred ~ pi_measure
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   data = Estimation_Data)
# # Model stats
# summary(lpm_symmetry_energy)
# 
# symmetry_cl_energy <- round(
#   coeftest(lpm_symmetry_energy, vcov = vcovCL(lpm_symmetry_energy, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry_energy$df.residual), 3)
# se_cl_energy <- list(symmetry_cl_energy[, 2])
# stargazer(lpm_symmetry_energy, keep = keep_controls,  type = "text",
#           se = se_cl_energy)
# # # Model predictions
# # predictions <- predict(lpm_symmetry_energy, newdata = Estimation_Data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# 
# # sink(file = "./Outputs/estimation_energy_symmetry.txt")
# # lpm_symmetry_energy$call
# # round(
# #   coeftest(lpm_symmetry_energy, vcov = vcovHC(lpm_symmetry_energy, type = "HC0"),
# #            df = lpm_symmetry_energy$df.residual), 3)
# # cat("R-squared:", round(summary(lpm_symmetry_energy)$r.squared * 100, 2), "\n")
# # cat("AIC:", AIC(lpm_symmetry_energy), "\n")
# # cat("Accuracy: ", accuracy, "\n")
# # sink(file = NULL)
# 
# ###### Export results with stargazer #####
# stargazer(
#   lpm_symmetry, lpm_symmetry_hicp, lpm_symmetry_ea, lpm_symmetry_average, lpm_symmetry_core, lpm_symmetry_froopp,
#   type = "text",
#   se = c(se_cl, se_cl_hicp, se_cl_ea, se_cl_average, se_cl_core, se_cl_froopp), 
#   keep = c("pi_measure", keep_controls),
#   keep.stat = c("n", "rsq"),
#   column.labels = c("CPI", "DE HICP", "EA HICP", "Average", "Core", "FROOPP"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_symmetry, lpm_symmetry_ea, lpm_symmetry_average, lpm_symmetry_core, lpm_symmetry_froopp,
#   type = "latex",
#   se = c(se_cl, se_cl_ea, se_cl_average, se_cl_core, se_cl_froopp),
#   column.labels = c("CPI", "EA HICP", "Average", "Core", "FROOPP"),
#   keep = c("pi_measure_pos","pi_measure_neg",keep_controls),
#   keep.stat = c("n", "rsq"),
#   star.char = "*", 
#   notes = "Standard errors are clustered at the monthly level.",
#   out = "./Outputs/symmetry_results_clustered_errors_w_froopp.tex",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_symmetry, lpm_symmetry_hicp, lpm_symmetry_ea, lpm_symmetry_average, lpm_symmetry_core,
#   type = "latex",
#   se = c(se_cl, se_cl_hicp, se_cl_ea, se_cl_average, se_cl_core),
#   column.labels = c("CPI", "EA HICP", "Average", "Core"),
#   keep = c("pi_measure_pos","pi_measure_neg",keep_controls),
#   keep.stat = c("n", "rsq"),
#   star.char = "*", 
#   notes = "Standard errors are clustered at the monthly level.",
#   out = "./Outputs/symmetry_results_clustered_errors.tex",
#   dep.var.caption = ""
# )
# 
# ###### Max of food and energy inflation ######
# # lpm_maxenfo_symmetry <- lm(
# #   Cred ~ pi_maxenfo_dev_lag1
# #   + MaritalStatus + JobPosition + EmploymentStatus
# #   + Gender + EastWest + Degree_dummy + Age50_dummy,
# #   weights = Weight, data = Estimation_Data)
# # # # Model stats
# # summary(lpm_maxenfo_symmetry)
# 
# 
# 
# ###### 4 different cpi's ######
# # lpm_multiple_cpi_symmetry <- lm(
# #   Cred ~ MaritalStatus + JobPosition + EmploymentStatus + Gender + EastWest
# #   + Degree_dummy + Age50_dummy + pi_core_dev_lag1 + pi_dev_lag1 
# #   + pi_food_dev_lag1 + pi_energy_dev_lag1,
# #   weights = Weight, data = Estimation_Data)
# # # # Model stats
# # summary(lpm_multiple_cpi_symmetry)
# # # # Model predictions
# # predictions <- predict(lpm_multiple_cpi_symmetry, newdata = pred_data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# # 
# # sink(file = "./Outputs/estimation_multiple_cpi_symmetry.txt")
# # lpm_multiple_cpi_symmetry$call
# # round(coeftest(lpm_multiple_cpi_symmetry, vcov = vcovHC(lpm_multiple_cpi_symmetry, type = "HC0"), 
# #                df = lpm_multiple_cpi_symmetry$df.residual), 3)
# # cat("R-squared:", round(summary(lpm_multiple_cpi_symmetry)$r.squared * 100, 2), "\n")
# # cat("AIC:", AIC(lpm_multiple_cpi_symmetry), "\n")
# # cat("Accuracy: ", accuracy, "\n")
# # sink(file = NULL)
# 
# ##### Only newest response ####
# Data_newest_res <- Data_newest_res %>% 
#   mutate("pi_measure" = pi_dev_lag1)
# 
# lpm_symmetry_newest <- lm(
#   Cred ~ pi_measure
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_newest_res)
# # Model stats
# 
# symmetry_newest_cl <- round(
#   coeftest(lpm_symmetry_newest, vcov = vcovCL(lpm_symmetry_newest, type = "HC0", cluster = ~year_month),
#            df = lpm_symmetry_newest$df.residual), 3)
# se_newest_cl <- list(symmetry_newest_cl[, 2])
# stargazer(lpm_symmetry_newest, keep = keep_controls,  type = "text",
#           se = se_newest_cl, star.char = "*")
# 
# # ttest <- linearHypothesis(lpm_symmetry_newest, c("pi_measure = 0"), vcov = vcovHC(lpm_symmetry_newest, type = "HC0", cluster = ~year_month))
# # Model predictions
# # predictions <- predict(lpm_symmetry_newest, newdata = Data_newest_res, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# # Export Headline CPI and only newest response with stargazer
# stargazer(
#   lpm_symmetry, lpm_symmetry_newest, type = "text",
#   se = c(se_cl, se_newest_cl), 
#   keep = c("pi_measure", keep_controls),
#   keep.stat = c("n", "rsq"),
#   column.labels = c("", ""),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_symmetry, lpm_symmetry_newest, type = "latex",
#   se = c(se_cl, se_newest_cl), 
#   keep = c("pi_measure", keep_controls),
#   keep.stat = c("n", "rsq"),
#   column.labels = c("", ""),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = "",
#   out = "./Outputs/symmetry_results_newest_response.tex",
#   title = "The symmetric ITC model with and without multiple responses",
#   label = "tab:ITC_symmetric"
# )
# 
# ##### Threshold estimation ####
# ###### Threshold: 0 #####
# lpm_symmetry_0 <- lm(
#   Cred ~ MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy + pi_dev0,
#   weights = Weight, data = Estimation_Data)
# 
# # Model stats
# summary(lpm_symmetry_0)
# # ttest <- linearHypothesis(lpm_symmetry_0, c("pi_dev0 = 0"), white.adjust = TRUE)
# # 
# # # Model predictions
# # predictions <- predict(lpm_symmetry_0, newdata = pred_data, type = "response")
# # pred_tibble <- tibble(users, predictions)
# # 
# # pred_tibble <- pred_tibble %>% 
# #   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
# #          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# # 
# # accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# 
# # # Export to .txt file
# # sink(file = "./Outputs/estimation_dev_from_0.txt")
# # lpm_symmetry_0$call
# # round(
# #   coeftest(lpm_symmetry_0, vcov = vcovHC(lpm_symmetry_0, type = "HC0"),
# #            df = lpm_symmetry_0$df.residual), 3)
# # cat("t-statistic of H0: gamma = 0 is", ttest$F[2], "with a p-value of", round(ttest$`Pr(>F)`[2], 6), "\n")
# # cat("R-squared:", round(summary(lpm_symmetry_0)$r.squared * 100, 2), "\n")
# # cat("AIC:", AIC(lpm_symmetry_0), "\n")
# # cat("Accuracy: ", accuracy, "\n")
# # sink(file = NULL)
# 
# 
# ###### Threshold: 4 #####
# lpm_symmetry_4 <- lm(
#   Cred ~ MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy + pi_dev4,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_symmetry_4)
# 
# ##### Attention estimation ####
# ##### When pi < 4 ####
# Data_below4 <- Estimation_Data %>% 
#   filter(pi_yoy_lag1 < 4)
# 
# # Model Attention
# lpm_symmetry_attention <- lm(
#   Cred ~ pi_measure
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_below4)
# # Model stats
# summary(lpm_symmetry_attention)
# 
# 
# #### Asymmetric equation ####
# keep_controls <- c("Gender", "EastWest", "Degree_dummy", "Age50_dummy",
#                    "pi_measure_pos","pi_measure_neg")
# ##### Asymmetry wrt. 0 ####
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev0_pos,
#          "pi_measure_neg" = pi_dev0_neg)
# 
# lpm_asymmetry_0 <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# 
# asymmetry0_cl <- round(
#   coeftest(lpm_asymmetry_0, vcov = vcovCL(lpm_asymmetry_0, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_0$df.residual), 3)
# se_asym0_cl <- list(asymmetry0_cl[, 2])
# stargazer(lpm_asymmetry_0, keep = keep_controls,  type = "text",
#           se = se_asym0_cl, star.char = "*")
# 
# # f test using clustered errors
# ftest_cl <- linearHypothesis(
#   lpm_asymmetry_0, c("pi_measure_pos = pi_measure_neg"), 
#   vcov. = vcovCL(lpm_asymmetry_0, type = "HC0", cluster = ~year_month))
# 
# ##### Asymmetry wrt. 2 #####
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev_pos_lag1,
#          "pi_measure_neg" = pi_dev_neg_lag1)
# 
# lpm_asymmetry <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# 
# # Model stats
# 
# asymmetry_cl <- round(
#   coeftest(lpm_asymmetry, vcov = vcovCL(lpm_asymmetry, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry$df.residual), 3)
# se_asym_cl <- list(asymmetry_cl[, 2])
# stargazer(lpm_asymmetry, keep = keep_controls,  type = "text",
#           keep.stat = c("n", "rsq"), se = se_asym_cl, star.char = "*")
# 
# # Model predictions
# predictions <- predict(lpm_asymmetry, newdata = Estimation_Data, type = "response")
# pred_tibble <- tibble(users, predictions)
# 
# pred_tibble %>% filter(predictions < 0) %>% nrow()
# pred_tibble %>% filter(predictions > 1) %>% nrow()
# 
# (ftest <- linearHypothesis(
#   lpm_asymmetry, c("pi_measure_pos = pi_measure_neg"), 
#   vcov. = vcovCL(lpm_asymmetry, type = "HC0", cluster = ~year_month))
# )
# 
# # Obs (months) with pi > 2 and pi < 2
# (obs_above <- Estimation_Data %>% 
#   filter(pi_dev_pos_lag1 > 0) %>% 
#   nrow()
# )
# 
# (obs_below <- Estimation_Data %>% 
#   filter(pi_dev_neg_lag1 > 0) %>% 
#   arrange(desc(Day)) %>% 
#   nrow()
# )
# 
# (months_above <- macrodata %>% 
#   filter(pi_yoy_lag1 > 2) %>% 
#   nrow()
# )
# 
# (months_below <- macrodata %>% 
#   filter(pi_yoy_lag1 < 2) %>% 
#   nrow()
# )
# # Export to .txt file
# # sink(file = "./Outputs/estimation_headline_asymmetry.txt")
# # lpm_asymmetry$call
# # round(
# #   coeftest(lpm_asymmetry, vcov = vcovHC(lpm_asymmetry, type = "HC0"),
# #            df = lpm_asymmetry$df.residual), 3)
# # cat("F-statistic of H0: gamma^+ = gamma^- is", ftest$F[2], "with a p-value of", round(ftest$`Pr(>F)`[2], 6), "\n")
# # cat("R-squared:", round(summary(lpm_asymmetry)$r.squared * 100, 2), "\n")
# # cat("AIC:", AIC(lpm_asymmetry), "\n")
# # cat("Accuracy: ", accuracy, "\n")
# # cat("Observations: ", nobs(lpm_asymmetry), "\n")
# # sink(file = NULL)
# 
# ###### Additional pi > 4 dummy #####
# keep_controls <- c(
#   "Gender", "EastWest", "Degree_dummy", "Age50_dummy",
#   "pi_measure_pos","pi_measure_neg", 
#   "pi_above4_interaction", "pi_measure_above3",
#   "pi_below0_interaction",
#   "pi_negative_interaction"
#   )
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_above4_interaction" = pi_above4 * pi_dev_pos_lag1)
# 
# lpm_asymmetry_4dummy <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg + pi_above4_interaction
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# asymmetry4d_cl <- round(
#   coeftest(lpm_asymmetry_4dummy, vcov = vcovCL(lpm_asymmetry_4dummy, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_4dummy$df.residual), 3)
# se_asym4d_cl <- list(asymmetry4d_cl[, 2])
# stargazer(lpm_asymmetry_4dummy,  type = "text",
#           keep = keep_controls,
#           keep.stat = c("n", "rsq"),
#           se = se_asym4d_cl, star.char = "*")
# 
# (ftest <- linearHypothesis(
#   asymmetry4d_cl, 
#   c("pi_measure_pos + pi_above4_interaction = pi_measure_neg"), 
#   vcov. = vcovCL(lpm_asymmetry_4dummy, type = "HC0", cluster = ~year_month))
# )
# 
# # Obs (months) with pi > 2 and pi < 2
# (obs_above4 <- Estimation_Data %>% 
#   filter(
#     is.na(ProfessionalEducation) == F &
#       is.na(JobPosition) == F & 
#       is.na(EmploymentStatus) == F & 
#       is.na(MaritalStatus) == F
#     & pi_dev_pos_lag1 > 2
#   ) %>% 
#   nrow()
# )
# 
# (months_above4 <- macrodata %>% 
#   filter(pi_yoy_lag1 > 4) %>% 
#   nrow()
# )
# ###### Additional pi > 3 dummy #####
# # keep_controls <- c("Gender", "EastWest", "Degree_dummy", "Age50_dummy",
#                    # "pi_measure_pos","pi_measure_neg", "pi_measure_above3")
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_above3" = pi_above3 * pi_dev_pos_lag1)
# 
# lpm_asymmetry_3dummy <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg + pi_measure_above3 + pi_above3
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# asymmetry3d_cl <- round(
#   coeftest(lpm_asymmetry_3dummy, vcov = vcovCL(lpm_asymmetry_3dummy, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_3dummy$df.residual), 3)
# se_asym3d_cl <- list(asymmetry4d_cl[, 2])
# stargazer(lpm_asymmetry_3dummy,  type = "text",
#           keep = c(keep_controls, "pi_above3"),
#           keep.stat = c("n", "rsq"),
#           se = se_asym3d_cl, star.char = "*")
# 
# (ftest <- linearHypothesis(
#   asymmetry3d_cl, 
#   c("pi_measure_pos + pi_measure_above3 = pi_measure_neg"), 
#   vcov. = vcovCL(lpm_asymmetry_3dummy, type = "HC0", cluster = ~year_month)))
# 
# 
# ###### Additional pi < 0 * abs(pi - 2) ######
# 
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_below0" = ifelse(pi_yoy_lag1 < 0, 1, 0)) %>% 
#   mutate("pi_below0_interaction" = pi_below0 * abs(pi_yoy_lag1 - 2))
# 
# lpm_asymmetry_0dummy <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg + pi_below0_interaction
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# 
# asymmetry0d_cl <- round(
#   coeftest(lpm_asymmetry_0dummy, 
#            vcov = vcovCL(lpm_asymmetry_0dummy, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_0dummy$df.residual), 3)
# se_asym0d_cl <- list(asymmetry0d_cl[, 2])
# stargazer(lpm_asymmetry_0dummy, keep = keep_controls,  type = "text",
#           se = se_asym0d_cl, star.char = "*", keep.stat = c("rsq", "n"))
# 
# # Test whether pi_measure_neg and pi_below0_interaction are jointly significant
# (ftest <- linearHypothesis(
#   lpm_asymmetry_0dummy, 
#   c("pi_measure_neg + pi_below0_interaction = 0"), 
#   vcov. = vcovCL(lpm_asymmetry_0dummy, type = "HC0", cluster = ~year_month))
# )
# 
# (obs_below0 <- Estimation_Data %>% 
#   filter(
#     is.na(ProfessionalEducation) == F &
#       is.na(JobPosition) == F & 
#       is.na(EmploymentStatus) == F & 
#       is.na(MaritalStatus) == F &
#       pi_yoy_lag1 < 0
#   ) %>% 
#   nrow()
# )
# 
# (months_below0 <- macrodata %>% 
#   filter(pi_yoy_lag1 < 0) %>% 
#   nrow()
# )
# 
# ###### pi above 4 and pi below 0
# lpm_asymmetry_interaction <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg + pi_below0_interaction + pi_above4_interaction
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# 
# asymmetry_interaction_cl <- round(
#   coeftest(lpm_asymmetry_interaction, 
#            vcov = vcovCL(lpm_asymmetry_interaction, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_interaction$df.residual), 3)
# se_asym_interaction_cl <- list(asymmetry_interaction_cl[, 2])
# stargazer(lpm_asymmetry_interaction, keep = keep_controls,  type = "text",
#           se = se_asym_interaction_cl, star.char = "*", keep.stat = c("rsq", "n"))
# 
# 
# ###### Stargazer ######
# 
# 
# stargazer(
#   lpm_asymmetry, lpm_asymmetry_4dummy, lpm_asymmetry_0dummy, lpm_asymmetry_interaction,
#   type = "text",
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   se = c(se_asym_cl, se_asym4d_cl, se_asym0d_cl, se_asym_interaction_cl),
#   dep.var.caption = "",
#   title = "Asymmetric inflation target credibility",
#   label = "tab:ITC_asymmetry"
# )
# 
# stargazer(
#   lpm_asymmetry, lpm_asymmetry_4dummy, lpm_asymmetry_0dummy, lpm_asymmetry_interaction,
#   type = "latex",
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   se = c(se_asym_cl, se_asym4d_cl, se_asym0d_cl, se_asym_interaction_cl),
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_incl4dummy.tex",
#   title = "Asymmetric inflation target credibility",
#   label = "tab:ITC_asymmetry"
# )
# 
# ##### Asymmetry wrt. 4 ####
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev4_pos,
#          "pi_measure_neg" = pi_dev4_neg)
# 
# lpm_asymmetry_4 <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# asymmetry_4_cl <- round(
#   coeftest(lpm_asymmetry_4, vcov = vcovCL(lpm_asymmetry_4, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_4$df.residual), 3)
# se_asym_4_cl <- list(asymmetry_4_cl[, 2])
# stargazer(lpm_asymmetry_4, keep = keep_controls,  type = "text",
#           se = se_asym_4_cl, star.char = "*")
# 
# ftest <- linearHypothesis(lpm_asymmetry_4, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_4, type = "HC0", cluster = ~year_month))
# 
# 
# ##### Different CPI measures #####
# ###### Euro area HICP ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_ea_dev_pos_lag1,
#          "pi_measure_neg" = pi_ea_dev_neg_lag1)
# 
# lpm_asymmetry_ea <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# asymmetry_ea_cl <- round(
#   coeftest(lpm_asymmetry_ea, vcov = vcovCL(lpm_asymmetry_ea, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_ea$df.residual), 3)
# se_asym_ea_cl <- list(asymmetry_ea_cl[, 2])
# stargazer(lpm_asymmetry_ea, keep = keep_controls,  type = "text",
#           se = se_asym_ea_cl, star.char = "*")
# 
# ftest <- linearHypothesis(lpm_asymmetry_ea, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_ea, type = "HC0", cluster = ~year_month))
# 
# 
# ###### Average over last 12 months ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_avg_dev_pos_lag1,
#          "pi_measure_neg" = pi_avg_dev_neg_lag1)
# 
# lpm_asymmetry_average <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# 
# # Model stats
# asymmetry_avg_cl <- round(
#   coeftest(lpm_asymmetry_average, vcov = vcovCL(lpm_asymmetry_average, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_average$df.residual), 3)
# se_asym_avg_cl <- list(asymmetry_avg_cl[, 2])
# stargazer(lpm_asymmetry_average, keep = keep_controls,  type = "text",
#           se = se_asym_avg_cl, star.char = "*")
# 
# ftest <- linearHypothesis(lpm_asymmetry_average, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_average, type = "HC0", cluster = ~year_month))
# 
# ###### Core inflation ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_core_dev_pos_lag1,
#          "pi_measure_neg" = pi_core_dev_neg_lag1)
# 
# lpm_asymmetry_core <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# asymmetry_core_cl <- round(
#   coeftest(lpm_asymmetry_core, vcov = vcovCL(lpm_asymmetry_core, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_core$df.residual), 3)
# se_asym_core_cl <- list(asymmetry_core_cl[, 2])
# stargazer(lpm_asymmetry_core, keep = keep_controls,  type = "text",
#           se = se_asym_core_cl, star.char = "*")
# 
# ftest <- linearHypothesis(lpm_asymmetry_core, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_core, type = "HC0", cluster = ~year_month))
# 
# ###### Stargazer for cpi de, euro area hicp, average and core inflation ######
# stargazer(
#   lpm_asymmetry, lpm_asymmetry_ea, lpm_asymmetry_average, lpm_asymmetry_core,
#   type = "text",
#   se = c(se_asym_cl, se_asym_ea_cl, se_asym_ea_cl, se_asym_core_cl),
#   column.labels = c("CPI", "EA HICP", "Average", "Core", "FROOPP"),
#   keep = c("pi_measure_pos","pi_measure_neg",keep_controls),
#   keep.stat = c("n", "rsq"),
#   star.char = "*", 
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# # Save stargazer tables as .tex file
# stargazer(
#   lpm_asymmetry, lpm_asymmetry_ea, lpm_asymmetry_average, lpm_asymmetry_core, type = "latex",
#   se = c(se_asym_cl, se_asym_ea_cl, se_asym_ea_cl, se_asym_core_cl),
#   column.labels = c("CPI", "EA HICP", "Average", "Core"),
#   keep = c("pi_measure_pos","pi_measure_neg",keep_controls),
#   keep.stat = c("n", "rsq"),
#   star.char = "*", 
#   notes = "Standard errors are clustered at the monthly level.",
#   out = "./Outputs/asymmetry_results_clustered_errors.tex",
#   dep.var.caption = "",
#   title = "The asymmetric ITC model for different measures of inflation",
#   label = "tab:cpi_measures_asymetric"
# )
# 
# ###### FROOPP index ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_froopp_ea_dev_pos_lag1,
#          "pi_measure_neg" = pi_froopp_ea_dev_neg_lag1)
# 
# lpm_asymmetry_froopp <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# asymmetry_froopp_cl <- round(
#   coeftest(lpm_asymmetry_froopp, vcov = vcovCL(lpm_asymmetry_froopp, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_froopp$df.residual), 3)
# se_asym_froopp_cl <- list(asymmetry_froopp_cl[, 2])
# stargazer(lpm_asymmetry_froopp, keep = keep_controls,  type = "text",
#           se = se_asym_froopp_cl, star.char = "*")
# 
# ftest <- linearHypothesis(lpm_asymmetry_froopp, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_froopp, type = "HC0", cluster = ~year_month))
# 
# # Save stargazer tables as .tex file with FROOPP
# stargazer(
#   lpm_asymmetry, lpm_asymmetry_ea, lpm_asymmetry_average, lpm_asymmetry_core, lpm_asymmetry_froopp,
#   type = "latex",
#   se = c(se_asym_cl, se_asym_ea_cl, se_asym_ea_cl, se_asym_core_cl, se_asym_froopp_cl),
#   column.labels = c("CPI", "EA HICP", "Average", "Core", "FROOPP"),
#   keep = c("pi_measure_pos","pi_measure_neg",keep_controls),
#   keep.stat = c("n", "rsq"),
#   star.char = "*", 
#   notes = "Standard errors are clustered at the monthly level.",
#   out = "./Outputs/asymmetry_results_froopp_clustered_errors.tex",
#   dep.var.caption = "",
#   title = "The asymmetric ITC model for different measures of inflation",
#   label = "tab:cpi_measures_asymetric"
# )
# 
# 
# ###### Food inflation ######
# lpm_asymmetry_food <- lm(
#   Cred ~ MaritalStatus + JobPosition + EmploymentStatus + Gender + EastWest 
#   + Degree_dummy + Age50_dummy + pi_food_dev_pos_lag1 + pi_food_dev_neg_lag1,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_asymmetry_food)
# 
# ###### Energy inflation ######
# lpm_asymmetry_energy <- lm(
#   Cred ~ MaritalStatus + JobPosition + EmploymentStatus + Gender + EastWest
#   + Degree_dummy + Age50_dummy + pi_energy_dev_pos_lag1 + pi_energy_dev_neg_lag1,
#   data = Estimation_Data)
# # Model stats
# summary(lpm_asymmetry_energy)
# 
# 
# ##### For demographic groups #####
# ###### Gender ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev_pos_lag1,
#          "pi_measure_neg" = pi_dev_neg_lag1)
# Data_female <- Estimation_Data %>% 
#   filter(Gender == "Female")
# Data_male <- Estimation_Data %>% 
#   filter(Gender == "Male")
# keep_controls <- c("EastWest", "Degree_dummy", "Age50_dummy", "pi_measure_pos","pi_measure_neg")
# 
# # Model Female
# lpm_asymmetry_genderf <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_female)
# # Model stats
# asymmetry_genderf_cl <- round(
#   coeftest(lpm_asymmetry_genderf, vcov = vcovCL(lpm_asymmetry_genderf, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_genderf$df.residual), 3)
# se_asym_genderf_cl <- list(asymmetry_genderf_cl[, 2])
# stargazer(
#   lpm_asymmetry_genderf, type = "text", se = se_asym_genderf_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Female"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
#   )
# 
# ftest <- linearHypothesis(lpm_asymmetry_genderf, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_genderf, type = "HC0", cluster = ~year_month))
# 
# # Model Male
# lpm_asymmetry_genderm <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_male)
# # Model stats
# asymmetry_genderm_cl <- round(
#   coeftest(lpm_asymmetry_genderm, vcov = vcovCL(lpm_asymmetry_genderm, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_genderm$df.residual), 3)
# se_asym_genderm_cl <- list(asymmetry_genderm_cl[, 2])
# stargazer(
#   lpm_asymmetry_genderm, type = "text", se = se_asym_genderm_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Male"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_genderm, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_genderm, type = "HC0", cluster = ~year_month))
# 
# # Export Gender
# stargazer(
#   lpm_asymmetry_genderf, lpm_asymmetry_genderm, type = "text",
#   se = c(se_asym_genderf_cl, se_asym_genderm_cl), 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Female", "Male"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry_genderf, lpm_asymmetry_genderm, type = "latex",
#   se = c(se_asym_genderf_cl, se_asym_genderm_cl), 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Female", "Male"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_gender_clustered.tex"
# )
# 
# 
# ###### East-West ######
# Data_east <- Estimation_Data %>% 
#   filter(EastWest == "East")
# Data_west <- Estimation_Data %>% 
#   filter(EastWest == "West")
# keep_controls <- c("Gender", "Degree_dummy", "Age50_dummy", "pi_measure_pos","pi_measure_neg")
# 
# # East vs West
# lpm_asymmetry_east <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_east)
# # Model stats
# asymmetry_east_cl <- round(
#   coeftest(lpm_asymmetry_east, vcov = vcovCL(lpm_asymmetry_east, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_east$df.residual), 3)
# se_asym_east_cl <- list(asymmetry_east_cl[, 2])
# stargazer(
#   lpm_asymmetry_east, type = "text", se = se_asym_east_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("East"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_east, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_east, type = "HC0", cluster = ~year_month))
# 
# # West
# lpm_asymmetry_west <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_west)
# # Model stats
# asymmetry_west_cl <- round(
#   coeftest(lpm_asymmetry_west, vcov = vcovCL(lpm_asymmetry_west, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_west$df.residual), 3)
# se_asym_west_cl <- list(asymmetry_west_cl[, 2])
# stargazer(
#   lpm_asymmetry_west, type = "text", se = se_asym_west_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("West"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_west, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_west, type = "HC0", cluster = ~year_month))
# 
# # Export East-West
# stargazer(
#   lpm_asymmetry_east, lpm_asymmetry_west, type = "text", 
#   se = c(se_asym_east_cl, se_asym_west_cl), 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("East","West"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry_east, lpm_asymmetry_west, type = "latex", 
#   se = c(se_asym_east_cl, se_asym_west_cl), 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("East","West"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_eastwest_clustered.tex"
# )
# 
# ###### College ######
# Data_college <- Estimation_Data %>% 
#   filter(ProfessionalEducation == "Degree")
# Data_nocollege <- Estimation_Data %>% 
#   filter(ProfessionalEducation != "Degree")
# keep_controls <- c("Gender", "EastWest", "Age50_dummy", "pi_measure_pos","pi_measure_neg")
# 
# # Degree 
# lpm_asymmetry_college <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Age50_dummy,
#   weights = Weight, data = Data_college)
# # Model stats
# asymmetry_college_cl <- round(
#   coeftest(lpm_asymmetry_college, vcov = vcovCL(lpm_asymmetry_college, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_college$df.residual), 3)
# se_asym_college_cl <- list(asymmetry_college_cl[, 2])
# stargazer(
#   lpm_asymmetry_college, type = "text", se = se_asym_college_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Degree"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_college, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_college, type = "HC0", cluster = ~year_month))
# 
# # No degree
# lpm_asymmetry_nocollege <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Age50_dummy,
#   weights = Weight, data = Data_nocollege)
# # Model stats
# asymmetry_nocollege_cl <- round(
#   coeftest(lpm_asymmetry_nocollege, vcov = vcovCL(lpm_asymmetry_nocollege, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_nocollege$df.residual), 3)
# se_asym_nocollege_cl <- list(asymmetry_nocollege_cl[, 2])
# stargazer(
#   lpm_asymmetry_nocollege, type = "text", se = se_asym_nocollege_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("No degree"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_nocollege, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_nocollege, type = "HC0", cluster = ~year_month))
# 
# # Export College
# stargazer(
#   lpm_asymmetry_college, lpm_asymmetry_nocollege, type = "text", 
#   se = c(se_asym_college_cl, se_asym_nocollege_cl), 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Degree","No degree"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry_college, lpm_asymmetry_nocollege, type = "latex", 
#   se = c(se_asym_college_cl, se_asym_nocollege_cl), 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Degree","No degree"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_college_clustered.tex"
# )
# 
# ###### Age ######
# Data_above50 <- Estimation_Data %>% 
#   filter(Age == "65 +" | Age == "50 - 64")
# Data_below50 <- Estimation_Data %>% 
#   filter(Age != "65 +") %>% 
#   filter(Age != "50 - 64")
# keep_controls <- c("Gender", "EastWest", "Degree_dummy", "pi_measure_pos","pi_measure_neg")
# 
# # >= 50 
# lpm_asymmetry_age50a <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy,
#   weights = Weight, data = Data_above50)
# # Model stats
# asymmetry_age50a_cl <- round(
#   coeftest(lpm_asymmetry_age50a, vcov = vcovCL(lpm_asymmetry_age50a, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_age50a$df.residual), 3)
# se_asym_age50a_cl <- list(asymmetry_age50a_cl[, 2])
# stargazer(
#   lpm_asymmetry_age50a, type = "text", se = se_asym_age50a_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c(">= 50"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_age50a, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_age50a, type = "HC0", cluster = ~year_month))
# 
# # < 50
# lpm_asymmetry_age50b <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy,
#   weights = Weight, data = Data_below50)
# # Model stats
# asymmetry_age50b_cl <- round(
#   coeftest(lpm_asymmetry_age50b, vcov = vcovCL(lpm_asymmetry_age50b, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_age50b$df.residual), 3)
# se_asym_age50b_cl <- list(asymmetry_age50b_cl[, 2])
# stargazer(
#   lpm_asymmetry_age50b, type = "text", se = se_asym_age50b_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("< 50"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_age50b, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_age50b, type = "HC0", cluster = ~year_month))
# 
# # Export Age
# stargazer(
#   lpm_asymmetry_age50a, lpm_asymmetry_age50b, type = "text", 
#   se = c(se_asym_age50a_cl, se_asym_age50b_cl), 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c(">= 50","< 50"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry_age50a, lpm_asymmetry_age50b, type = "latex", 
#   se = c(se_asym_age50a_cl, se_asym_age50b_cl), 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c(">= 50","< 50"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_age_clustered.tex"
# )
# ###### Export demographics with stargazer ######
# keep_controls <- c("Gender", "EastWest", "Degree_dummy", "Age50_dummy",
#                    "pi_measure_pos","pi_measure_neg")
# stargazer(
#   lpm_asymmetry, lpm_asymmetry_genderf, lpm_asymmetry_genderm, lpm_asymmetry_east, lpm_asymmetry_west,
#   lpm_asymmetry_college, lpm_asymmetry_nocollege, lpm_asymmetry_age50a, lpm_asymmetry_age50b,
#   type = "text",
#   se = c(se_asym_cl, se_asym_genderf_cl, se_asym_genderm_cl, se_asym_east_cl, se_asym_west_cl,
#             se_asym_college_cl, se_asym_nocollege_cl, se_asym_age50a_cl, se_asym_age50b_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Baseline", "Female", "Male", "East", "West", "Degree", "No degree", ">= 50", "< 50"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry, lpm_asymmetry_genderf, lpm_asymmetry_genderm, lpm_asymmetry_east, lpm_asymmetry_west,
#   lpm_asymmetry_college, lpm_asymmetry_nocollege, lpm_asymmetry_age50a, lpm_asymmetry_age50b,
#   type = "latex",
#   se = c(se_asym_cl, se_asym_genderf_cl, se_asym_genderm_cl, se_asym_east_cl, se_asym_west_cl,
#          se_asym_college_cl, se_asym_nocollege_cl, se_asym_age50a_cl, se_asym_age50b_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Baseline", "Female", "Male", "East", "West", "Degree", "No degree", ">= 50", "< 50"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_demographics_clustered.tex",
#   title = "Asymmetric inflation target credibility: the role of personal characteristics",
#   label = "tab:ITC_asymmetry_subsample"
# )
# #### Robustness analysis ####
# ##### Day-of-week effects ####
# keep_controls <- c("Gender", "EastWest", "Degree_dummy", "Age50_dummy",
#                    "day_of_week", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday",
#                    "pi_measure_pos","pi_measure_neg")
# ###### Weekdays level controls #####
# lpm_asymmetry_dow <- lm(
#   Cred ~ # -1 + day_of_week + Monday + 
#     pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy
#   + Tuesday + Wednesday + Thursday + Friday + Saturday + Sunday,
#   weights = Weight, data = Estimation_Data)
# 
# lpm_asymmetry_dow_results <- summary(lpm_asymmetry_dow)
# # Model stats
# asymmetry_dow_cl <- round(
#   coeftest(lpm_asymmetry_dow, vcov = vcovCL(lpm_asymmetry_dow, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_dow$df.residual), 3)
# se_asym_dow_cl <- list(asymmetry_dow_cl[, 2])
# stargazer(
#   lpm_asymmetry_dow, type = "text", se = se_asym_dow_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Baseline"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_dow, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_dow, type = "HC0", cluster = ~year_month))
# 
# ###### Mondays ######
# Estimation_Data_Monday <- Estimation_Data %>%
#   filter(day_of_week == "Monday")
# 
# lpm_asymmetry_dow_mon <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_Monday)
# # Model stats
# asymmetry_dow_mon_cl <- round(
#   coeftest(lpm_asymmetry_dow_mon, vcov = vcovCL(lpm_asymmetry_dow_mon, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_dow_mon$df.residual), 3)
# se_asym_dow_mon_cl <- list(asymmetry_dow_mon_cl[, 2])
# stargazer(
#   lpm_asymmetry_dow_mon, type = "text", se = se_asym_dow_mon_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Mon"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_dow_mon, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_dow_mon, type = "HC0", cluster = ~year_month))
# 
# ###### Tuesday ######
# Estimation_Data_Tuesday <- Estimation_Data %>%
#   filter(day_of_week == "Tuesday")
# 
# lpm_asymmetry_dow_tue <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_Tuesday)
# # Model stats
# asymmetry_dow_tue_cl <- round(
#   coeftest(lpm_asymmetry_dow_tue, vcov = vcovCL(lpm_asymmetry_dow_tue, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_dow_tue$df.residual), 3)
# se_asym_dow_tue_cl <- list(asymmetry_dow_tue_cl[, 2])
# stargazer(
#   lpm_asymmetry_dow_tue, type = "text", se = se_asym_dow_tue_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Tue"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_dow_tue, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_dow_tue, type = "HC0", cluster = ~year_month))
# 
# ###### Wednesday ######
# Estimation_Data_Wednesday <- Estimation_Data %>%
#   filter(day_of_week == "Wednesday")
# 
# lpm_asymmetry_dow_wed <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_Wednesday)
# # Model stats
# asymmetry_dow_wed_cl <- round(
#   coeftest(lpm_asymmetry_dow_wed, vcov = vcovCL(lpm_asymmetry_dow_wed, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_dow_wed$df.residual), 3)
# se_asym_dow_wed_cl <- list(asymmetry_dow_wed_cl[, 2])
# stargazer(
#   lpm_asymmetry_dow_wed, type = "text", se = se_asym_dow_wed_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Wed"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_dow_wed, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_dow_wed, type = "HC0", cluster = ~year_month))
# 
# ###### Thursday ######
# Estimation_Data_Thursday <- Estimation_Data %>%
#   filter(day_of_week == "Thursday")
# 
# lpm_asymmetry_dow_thu <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_Thursday)
# # Model stats
# asymmetry_dow_thu_cl <- round(
#   coeftest(lpm_asymmetry_dow_thu, vcov = vcovCL(lpm_asymmetry_dow_thu, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_dow_thu$df.residual), 3)
# se_asym_dow_thu_cl <- list(asymmetry_dow_thu_cl[, 2])
# stargazer(
#   lpm_asymmetry_dow_thu, type = "text", se = se_asym_dow_thu_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Thu"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_dow_thu, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_dow_thu, type = "HC0", cluster = ~year_month))
# 
# ###### Friday ######
# Estimation_Data_Friday <- Estimation_Data %>%
#   filter(day_of_week == "Friday")
# 
# lpm_asymmetry_dow_fri <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_Friday)
# # Model stats
# asymmetry_dow_fri_cl <- round(
#   coeftest(lpm_asymmetry_dow_fri, vcov = vcovCL(lpm_asymmetry_dow_fri, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_dow_fri$df.residual), 3)
# se_asym_dow_fri_cl <- list(asymmetry_dow_fri_cl[, 2])
# stargazer(
#   lpm_asymmetry_dow_fri, type = "text", se = se_asym_dow_fri_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Fri"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_dow_fri, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_dow_fri, type = "HC0", cluster = ~year_month))
# 
# ###### Saturday ######
# Estimation_Data_Saturday <- Estimation_Data %>%
#   filter(day_of_week == "Saturday")
# 
# lpm_asymmetry_dow_sat <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_Saturday)
# # Model stats
# asymmetry_dow_sat_cl <- round(
#   coeftest(lpm_asymmetry_dow_sat, vcov = vcovCL(lpm_asymmetry_dow_sat, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_dow_sat$df.residual), 3)
# se_asym_dow_sat_cl <- list(asymmetry_dow_sat_cl[, 2])
# stargazer(
#   lpm_asymmetry_dow_sat, type = "text", se = se_asym_dow_sat_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Sat"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_dow_sat, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_dow_sat, type = "HC0", cluster = ~year_month))
# 
# ###### Sunday ######
# Estimation_Data_Sunday <- Estimation_Data %>%
#   filter(day_of_week == "Sunday")
# 
# lpm_asymmetry_dow_sun <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_Sunday)
# # Model stats
# asymmetry_dow_sun_cl <- round(
#   coeftest(lpm_asymmetry_dow_sun, vcov = vcovCL(lpm_asymmetry_dow_sun, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_dow_sun$df.residual), 3)
# se_asym_dow_sun_cl <- list(asymmetry_dow_sun_cl[, 2])
# stargazer(
#   lpm_asymmetry_dow_sun, type = "text", se = se_asym_dow_sun_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("Sun"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_dow_sun, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_dow_sun, type = "HC0", cluster = ~year_month))
# 
# ###### Export with stargazer ######
# stargazer(
#   lpm_asymmetry_dow, lpm_asymmetry_dow_mon, lpm_asymmetry_dow_tue, lpm_asymmetry_dow_wed, lpm_asymmetry_dow_thu, lpm_asymmetry_dow_fri, lpm_asymmetry_dow_sat, lpm_asymmetry_dow_sun,
#   type = "text", se = c(se_asym_dow_cl, se_asym_dow_mon_cl, se_asym_dow_tue_cl, se_asym_dow_wed_cl, se_asym_dow_thu_cl, se_asym_dow_fri_cl, se_asym_dow_sat_cl, se_asym_dow_sun_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("All", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry_dow, lpm_asymmetry_dow_mon, lpm_asymmetry_dow_tue, lpm_asymmetry_dow_wed, lpm_asymmetry_dow_thu, lpm_asymmetry_dow_fri, lpm_asymmetry_dow_sat, lpm_asymmetry_dow_sun,
#   type = "latex", se = c(se_asym_dow_cl, se_asym_dow_mon_cl, se_asym_dow_tue_cl, se_asym_dow_wed_cl, se_asym_dow_thu_cl, se_asym_dow_fri_cl, se_asym_dow_sat_cl, se_asym_dow_sun_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   column.labels = c("All", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_dow_clustered.tex",
#   title = "Asymmetric inflation target credibility: day of the week effects",
#   lable = "tab:ITC_asymmetry_weekdays"
# )
# ##### Delta pi > 0 #####
# keep_controls <- c("Gender", "EastWest", "Degree_dummy", "Age50_dummy",
#                    "pi_measure_pos","pi_measure_neg")
# ###### Everyone ######
# Data_deltapos <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) 
# 
# lpm_asymmetry_deltapos <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltapos)
# # Model stats
# asymmetry_deltapos_cl <- round(
#   coeftest(lpm_asymmetry_deltapos, vcov = vcovCL(lpm_asymmetry_deltapos, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos$df.residual), 3)
# se_asym_deltapos_cl <- list(asymmetry_deltapos_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos, type = "text", se = se_asym_deltapos_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   # column.labels = c("Sun"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos, type = "HC0", cluster = ~year_month))
# 
# ###### Gender ######
# # Female 
# Data_deltapos_f <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) %>% 
#   filter(Gender == "Female")
# 
# lpm_asymmetry_deltapos_f <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltapos_f)
# # Model stats
# asymmetry_deltapos_f_cl <- round(
#   coeftest(lpm_asymmetry_deltapos_f, vcov = vcovCL(lpm_asymmetry_deltapos_f, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos_f$df.residual), 3)
# se_asym_deltapos_f_cl <- list(asymmetry_deltapos_f_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos_f, type = "text", se = se_asym_deltapos_f_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos_f, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos_f, type = "HC0", cluster = ~year_month))
# 
# # Male
# Data_deltapos_m <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) %>% 
#   filter(Gender == "Male")
# 
# lpm_asymmetry_deltapos_m <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltapos_m)
# # Model stats
# asymmetry_deltapos_m_cl <- round(
#   coeftest(lpm_asymmetry_deltapos_m, vcov = vcovCL(lpm_asymmetry_deltapos_m, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos_m$df.residual), 3)
# se_asym_deltapos_m_cl <- list(asymmetry_deltapos_m_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos_m, type = "text", se = se_asym_deltapos_m_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos_m, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos_m, type = "HC0", cluster = ~year_month))
# 
# ###### East-West ######
# # East
# Data_deltapos_e <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) %>% 
#   filter(EastWest == "East")
# 
# lpm_asymmetry_deltapos_e <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltapos_e)
# # Model stats
# asymmetry_deltapos_e_cl <- round(
#   coeftest(lpm_asymmetry_deltapos_e, vcov = vcovCL(lpm_asymmetry_deltapos_e, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos_e$df.residual), 3)
# se_asym_deltapos_e_cl <- list(asymmetry_deltapos_e_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos_e, type = "text", se = se_asym_deltapos_e_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos_e, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos_e, type = "HC0", cluster = ~year_month))
# 
# # West
# Data_deltapos_w <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) %>% 
#   filter(EastWest == "West")
# 
# lpm_asymmetry_deltapos_w <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltapos_w)
# # Model stats
# asymmetry_deltapos_w_cl <- round(
#   coeftest(lpm_asymmetry_deltapos_w, vcov = vcovCL(lpm_asymmetry_deltapos_w, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos_w$df.residual), 3)
# se_asym_deltapos_w_cl <- list(asymmetry_deltapos_w_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos_w, type = "text", se = se_asym_deltapos_w_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos_w, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos_w, type = "HC0", cluster = ~year_month))
# 
# ###### College ######
# # No College
# Data_deltapos_noc <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) %>% 
#   filter(Degree_dummy == 0)
# 
# lpm_asymmetry_deltapos_noc <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Age50_dummy,
#   weights = Weight, data = Data_deltapos_noc)
# # Model stats
# asymmetry_deltapos_noc_cl <- round(
#   coeftest(lpm_asymmetry_deltapos_noc, vcov = vcovCL(lpm_asymmetry_deltapos_noc, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos_noc$df.residual), 3)
# se_asym_deltapos_noc_cl <- list(asymmetry_deltapos_noc_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos_noc, type = "text", se = se_asym_deltapos_noc_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos_noc, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos_noc, type = "HC0", cluster = ~year_month))
# 
# # College
# Data_deltapos_c <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) %>% 
#   filter(Degree_dummy == 1)
# 
# lpm_asymmetry_deltapos_c <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Age50_dummy,
#   weights = Weight, data = Data_deltapos_c)
# # Model stats
# asymmetry_deltapos_c_cl <- round(
#   coeftest(lpm_asymmetry_deltapos_c, vcov = vcovCL(lpm_asymmetry_deltapos_c, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos_c$df.residual), 3)
# se_asym_deltapos_c_cl <- list(asymmetry_deltapos_c_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos_c, type = "text", se = se_asym_deltapos_c_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos_c, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos_c, type = "HC0", cluster = ~year_month))
# 
# ###### Age ######
# # Below 50
# Data_deltapos_b50 <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) %>% 
#   filter(Age50_dummy == 0)
# 
# lpm_asymmetry_deltapos_b50 <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy,
#   weights = Weight, data = Data_deltapos_b50)
# # Model stats
# asymmetry_deltapos_b50_cl <- round(
#   coeftest(lpm_asymmetry_deltapos_b50, vcov = vcovCL(lpm_asymmetry_deltapos_b50, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos_b50$df.residual), 3)
# se_asym_deltapos_b50_cl <- list(asymmetry_deltapos_b50_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos_b50, type = "text", se = se_asym_deltapos_b50_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos_b50, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos_b50, type = "HC0", cluster = ~year_month))
# 
# # Above 50
# Data_deltapos_a50 <- Estimation_Data %>% 
#   filter(delta_pi_lag1 > 0) %>% 
#   filter(Age50_dummy == 1)
# 
# lpm_asymmetry_deltapos_a50 <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy,
#   weights = Weight, data = Data_deltapos_a50)
# # Model stats
# asymmetry_deltapos_a50_cl <- round(
#   coeftest(lpm_asymmetry_deltapos_a50, vcov = vcovCL(lpm_asymmetry_deltapos_a50, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltapos_a50$df.residual), 3)
# se_asym_deltapos_a50_cl <- list(asymmetry_deltapos_a50_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltapos_a50, type = "text", se = se_asym_deltapos_a50_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltapos_a50, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltapos_a50, type = "HC0", cluster = ~year_month))
# 
# ###### Export with stargazer ######
# stargazer(
#   lpm_asymmetry_deltapos, lpm_asymmetry_deltapos_f, lpm_asymmetry_deltapos_m, lpm_asymmetry_deltapos_e, lpm_asymmetry_deltapos_w,
#   lpm_asymmetry_deltapos_c, lpm_asymmetry_deltapos_noc, lpm_asymmetry_deltapos_a50, lpm_asymmetry_deltapos_b50, 
#   type = "text", se = c(se_asym_deltapos_cl, se_asym_deltapos_f_cl, se_asym_deltapos_m_cl, se_asym_deltapos_e_cl, se_asym_deltapos_w_cl,
#                        se_asym_deltapos_noc_cl, se_asym_deltapos_c_cl, se_asym_deltapos_a50_cl, se_asym_deltapos_b50_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.Estimation results for different personal characteristics including (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No College, (8) Age >= 50, (9) Age < 50.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry_deltapos, lpm_asymmetry_deltapos_f, lpm_asymmetry_deltapos_m, lpm_asymmetry_deltapos_e, lpm_asymmetry_deltapos_w,
#   lpm_asymmetry_deltapos_c, lpm_asymmetry_deltapos_noc, lpm_asymmetry_deltapos_a50, lpm_asymmetry_deltapos_b50, 
#   type = "latex", se = c(se_asym_deltapos_cl, se_asym_deltapos_f_cl, se_asym_deltapos_m_cl, se_asym_deltapos_e_cl, se_asym_deltapos_w_cl,
#                         se_asym_deltapos_noc_cl, se_asym_deltapos_c_cl, se_asym_deltapos_a50_cl, se_asym_deltapos_b50_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.Estimation results for different personal characteristics including (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No College, (8) Age >= 50, (9) Age < 50.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_deltapos_clustered.tex"
# )
# ##### Delta pi < 0 #####
# ###### Everyone ######
# Data_deltaneg <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0)
# 
# lpm_asymmetry_deltaneg <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltaneg)
# # Model stats
# asymmetry_deltaneg_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg, vcov = vcovCL(lpm_asymmetry_deltaneg, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg$df.residual), 3)
# se_asym_deltaneg_cl <- list(asymmetry_deltaneg_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg, type = "text", se = se_asym_deltaneg_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg, type = "HC0", cluster = ~year_month))
# 
# ###### Gender ######
# # Female 
# Data_deltaneg_f <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0) %>% 
#   filter(Gender == "Female")
# 
# lpm_asymmetry_deltaneg_f <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltaneg_f)
# # Model stats
# asymmetry_deltaneg_f_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg_f, vcov = vcovCL(lpm_asymmetry_deltaneg_f, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg_f$df.residual), 3)
# se_asym_deltaneg_f_cl <- list(asymmetry_deltaneg_f_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg_f, type = "text", se = se_asym_deltaneg_f_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg_f, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg_f, type = "HC0", cluster = ~year_month))
# 
# # Male
# Data_deltaneg_m <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0) %>% 
#   filter(Gender == "Male")
# 
# lpm_asymmetry_deltaneg_m <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltaneg_m)
# # Model stats
# asymmetry_deltaneg_m_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg_m, vcov = vcovCL(lpm_asymmetry_deltaneg_m, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg_m$df.residual), 3)
# se_asym_deltaneg_m_cl <- list(asymmetry_deltaneg_m_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg_m, type = "text", se = se_asym_deltaneg_m_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg_m, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg_m, type = "HC0", cluster = ~year_month))
# 
# ###### East-West ######
# # East
# Data_deltaneg_e <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0) %>% 
#   filter(EastWest == "East")
# 
# lpm_asymmetry_deltaneg_e <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltaneg_e)
# # Model stats
# asymmetry_deltaneg_e_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg_e, vcov = vcovCL(lpm_asymmetry_deltaneg_e, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg_e$df.residual), 3)
# se_asym_deltaneg_e_cl <- list(asymmetry_deltaneg_e_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg_e, type = "text", se = se_asym_deltaneg_e_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg_e, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg_e, type = "HC0", cluster = ~year_month))
# 
# # West
# Data_deltaneg_w <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0) %>% 
#   filter(EastWest == "West")
# 
# lpm_asymmetry_deltaneg_w <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Data_deltaneg_w)
# # Model stats
# asymmetry_deltaneg_w_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg_w, vcov = vcovCL(lpm_asymmetry_deltaneg_w, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg_w$df.residual), 3)
# se_asym_deltaneg_w_cl <- list(asymmetry_deltaneg_w_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg_w, type = "text", se = se_asym_deltaneg_w_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg_w, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg_w, type = "HC0", cluster = ~year_month))
# 
# ###### College ######
# # No College
# Data_deltaneg_noc <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0) %>% 
#   filter(Degree_dummy == 0)
# 
# lpm_asymmetry_deltaneg_noc <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Age50_dummy,
#   weights = Weight, data = Data_deltaneg_noc)
# # Model stats
# asymmetry_deltaneg_noc_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg_noc, vcov = vcovCL(lpm_asymmetry_deltaneg_noc, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg_noc$df.residual), 3)
# se_asym_deltaneg_noc_cl <- list(asymmetry_deltaneg_noc_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg_noc, type = "text", se = se_asym_deltaneg_noc_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg_noc, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg_noc, type = "HC0", cluster = ~year_month))
# 
# # College
# Data_deltaneg_c <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0) %>% 
#   filter(Degree_dummy == 1)
# 
# lpm_asymmetry_deltaneg_c <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Age50_dummy,
#   weights = Weight, data = Data_deltaneg_c)
# # Model stats
# asymmetry_deltaneg_c_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg_c, vcov = vcovCL(lpm_asymmetry_deltaneg_c, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg_c$df.residual), 3)
# se_asym_deltaneg_c_cl <- list(asymmetry_deltaneg_c_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg_c, type = "text", se = se_asym_deltaneg_c_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg_c, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg_c, type = "HC0", cluster = ~year_month))
# 
# ###### Age ######
# # Below 50
# Data_deltaneg_b50 <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0) %>% 
#   filter(Age50_dummy == 0)
# 
# lpm_asymmetry_deltaneg_b50 <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy,
#   weights = Weight, data = Data_deltaneg_b50)
# # Model stats
# asymmetry_deltaneg_b50_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg_b50, vcov = vcovCL(lpm_asymmetry_deltaneg_b50, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg_b50$df.residual), 3)
# se_asym_deltaneg_b50_cl <- list(asymmetry_deltaneg_b50_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg_b50, type = "text", se = se_asym_deltaneg_b50_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg_b50, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg_b50, type = "HC0", cluster = ~year_month))
# 
# # Above 50
# Data_deltaneg_a50 <- Estimation_Data %>% 
#   filter(delta_pi_lag1 <= 0) %>% 
#   filter(Age50_dummy == 1)
# 
# lpm_asymmetry_deltaneg_a50 <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy,
#   weights = Weight, data = Data_deltaneg_a50)
# # Model stats
# asymmetry_deltaneg_a50_cl <- round(
#   coeftest(lpm_asymmetry_deltaneg_a50, vcov = vcovCL(lpm_asymmetry_deltaneg_a50, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_deltaneg_a50$df.residual), 3)
# se_asym_deltaneg_a50_cl <- list(asymmetry_deltaneg_a50_cl[, 2])
# stargazer(
#   lpm_asymmetry_deltaneg_a50, type = "text", se = se_asym_deltaneg_a50_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# ftest <- linearHypothesis(lpm_asymmetry_deltaneg_a50, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_deltaneg_a50, type = "HC0", cluster = ~year_month))
# 
# ###### Export with stargazer ######
# stargazer(
#   lpm_asymmetry_deltaneg, lpm_asymmetry_deltaneg_f, lpm_asymmetry_deltaneg_m, lpm_asymmetry_deltaneg_e, lpm_asymmetry_deltaneg_w,
#   lpm_asymmetry_deltaneg_c, lpm_asymmetry_deltaneg_noc, lpm_asymmetry_deltaneg_a50, lpm_asymmetry_deltaneg_b50, 
#   type = "text", se = c(se_asym_deltaneg_cl, se_asym_deltaneg_f_cl, se_asym_deltaneg_m_cl, se_asym_deltaneg_e_cl, se_asym_deltaneg_w_cl,
#                         se_asym_deltaneg_noc_cl, se_asym_deltaneg_c_cl, se_asym_deltaneg_a50_cl, se_asym_deltaneg_b50_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.Estimation results for different personal characteristics including (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) No college, (7) College, (8) Age >= 50, (9) Age < 50.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry_deltaneg, lpm_asymmetry_deltaneg_f, lpm_asymmetry_deltaneg_m, lpm_asymmetry_deltaneg_e, lpm_asymmetry_deltaneg_w,
#   lpm_asymmetry_deltaneg_c, lpm_asymmetry_deltaneg_noc, lpm_asymmetry_deltaneg_a50, lpm_asymmetry_deltaneg_b50, 
#   type = "latex", se = c(se_asym_deltaneg_cl, se_asym_deltaneg_f_cl, se_asym_deltaneg_m_cl, se_asym_deltaneg_e_cl, se_asym_deltaneg_w_cl,
#                          se_asym_deltaneg_noc_cl, se_asym_deltaneg_c_cl, se_asym_deltaneg_a50_cl, se_asym_deltaneg_b50_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.Estimation results for different personal characteristics including (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) No college, (7) College, (8) Age >= 50, (9) Age < 50.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_deltaneg_clustered.tex"
# )
# 
# ##### Binary Choice #####
# ###### Logit Estimation ######
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev_pos_lag1,
#          "pi_measure_neg" = pi_dev_neg_lag1) %>% 
#   mutate(Weight_integer = round(Weight * 10), 0)
# 
# 
# logit_asymmetry <- glm(
#   Cred ~ pi_measure_pos + pi_measure_neg
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data,
#   family = binomial(link = "logit"))
# 
# # logit_asymmetry <- glm(
# #   Cred ~ pi_measure_pos + pi_measure_neg 
# #   + MaritalStatus + JobPosition + EmploymentStatus
# #   + Gender + EastWest + Degree_dummy + Age50_dummy,
# #   weights = Weight, data = Estimation_Data, 
# #   family = "quasibinomial")
# 
# summary(logit_asymmetry)
# 
# # Cluster logit_asymmetry standard errors at monthly level
# logit_asymmetry_cl <- round(coeftest(
#   logit_asymmetry, 
#   vcov = vcovCL(logit_asymmetry, type = "HC0", cluster = ~year_month), 
#   df = logit_asymmetry$df.residual),
#   3)
# se_asym_logit_cl <- list(logit_asymmetry_cl[, 2])
# 
# stargazer(
#   logit_asymmetry, type = "text", se = se_asym_logit_cl, 
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# linearHypothesis(
#   logit_asymmetry, 
#   "pi_measure_pos = pi_measure_neg",
#   vcov = vcovCL(logit_asymmetry, type = "HC0", cluster = ~year_month), 
#   )
# 
# ###### Marginal effects ######
# library(marginaleffects)
# mfx_logit <- marginaleffects(
#   logit_asymmetry, vcov = vcovCL(logit_asymmetry, type = "HC0", cluster = ~year_month))
# 
# mfx_atmean_logit <- marginaleffects(
#   logit_asymmetry, # vcov = vcovCL(logit_asymmetry, type = "HC0", cluster = ~year_month),
#   atmean = TRUE
# )
# 
# mfx_ame_logit <- avg_comparisons(
#   logit_asymmetry, vcov = vcovCL(logit_asymmetry, type = "HC0", cluster = ~year_month)
#   )
# 
# effects_pi_neg <- mfx_logit %>% 
#   filter(term == "pi_measure_neg") %>% 
#   filter(contrast == "dY/dX") %>% 
#   group_by(pi_measure_neg) %>%
#   summarise(
#     av_predicted = mean(predicted), 
#     av_predicted_lo = mean(predicted_lo),
#     av_predicted_hi = mean(predicted_hi),
#     av_estimate = mean(estimate),
#     av_conf_lo = mean(conf.low),
#     av_conf_hi = mean(conf.high)
#     )
# 
# effects_pi_pos <- mfx_logit %>% 
#   filter(term == "pi_measure_pos") %>% 
#   filter(contrast == "dY/dX") %>% 
#   group_by(pi_measure_pos) %>%
#   summarise(
#     av_predicted = mean(predicted), 
#     av_predicted_lo = mean(predicted_lo),
#     av_predicted_hi = mean(predicted_hi),
#     av_estimate = mean(estimate),
#     av_conf_lo = mean(conf.low),
#     av_conf_hi = mean(conf.high)
#     )
# 
# 
# 
# # Estimates
# (plot_me_neg <- effects_pi_neg %>% 
#     ggplot(aes(x = pi_measure_neg)) +
#     xlab(NULL) + ylab(NULL) +
#     ylim(-0.087, 0.027) +
#     geom_point(aes(y = av_estimate)) +
#     geom_errorbar(aes(ymin = av_conf_lo, ymax = av_conf_hi), width = 0.1) +
#     scale_x_reverse(limits = c(2.7, -0.1), breaks = c(2, 1, 0), labels = c(2, 1, 0)) +
#     theme_minimal()
# )
# 
# (plot_me_pos <- effects_pi_pos %>% 
#   ggplot(aes(x = pi_measure_pos)) +
#   xlab(NULL) + ylab(NULL) +
#   ylim(-0.087, 0.027) +
#   geom_point(aes(y = av_estimate)) +
#   geom_errorbar(aes(ymin = av_conf_lo, ymax = av_conf_hi), width = 0.1) +
#   theme_minimal()
# )
# 
# plot_estimates_logit <- gridExtra::grid.arrange(plot_me_neg, plot_me_pos, nrow = 1, ncol = 2)
# 
# ggsave("./Outputs/plot_estimates_logit.png", plot_estimates_logit, width = 5, height = 5, dpi = 600)
# 
# # Predicted
# plot_me_pred_neg <- effects_pi_neg %>% 
#   ggplot(aes(x = -1 * pi_measure_neg)) +
#   xlab(NULL) + ylab(NULL) +
#   ylim(0.12, 0.58) +
#   geom_point(aes(y = av_predicted)) +
#   scale_x_continuous(limits = c(-2.7, 0), breaks = c(-2, -1, 0), labels = c(2, 1, 0)) +
#   theme_minimal()
# 
# plot_me_pred_pos <- effects_pi_pos %>% 
#   ggplot(aes(x = pi_measure_pos)) +
#   xlab(NULL) + ylab(NULL) +
#   ylim(0.12, 0.58) +
#   geom_point(aes(y = av_predicted)) +
#   theme_minimal()
# 
# plot_predicted_logit <- gridExtra::grid.arrange(plot_me_pred_neg, plot_me_pred_pos, nrow = 1, ncol = 2)
# 
# ggsave("./Outputs/plot_predicted_logit.png", plot_predicted_logit, width = 5, height = 5, dpi = 600)
# 
# 
# ##### Only up to Feb 2022 ####
# Estimation_Data_2022 <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev_pos_lag1,
#          "pi_measure_neg" = pi_dev_neg_lag1) %>% 
#   filter(Day < "2022-02-24")
# 
# lpm_asymmetry_2022 <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_2022)
# 
# asymmetry_2022_cl <- round(
#   coeftest(lpm_asymmetry_2022, vcov = vcovCL(lpm_asymmetry_2022, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_2022$df.residual), 3)
# se_asym_2022_cl <- list(asymmetry_2022_cl[, 2])
# stargazer(lpm_asymmetry_2022, keep = keep_controls,  type = "text",
#           keep.stat = c("n", "rsq"), se = se_asym_2022_cl, star.char = "*")
# 
# # Test whether pi_measure_pos and pi_measure_neg are equal
# linearHypothesis(
#   lpm_asymmetry_2022, c("pi_measure_pos = pi_measure_neg"),
#   vcov. = vcovCL(lpm_asymmetry_2022, type = "HC0", cluster = ~year_month))
# 
# ##### Covid ####
# Estimation_Data_Covid <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev_pos_lag1,
#          "pi_measure_neg" = pi_dev_neg_lag1,
#          # "covid_pandemic" = ifelse(
#          #   Day >= "2020-01-27" & Day < "2023-03-01", 1, 0)
#          ) %>% 
#   filter(Day < "2020-03-01")
# 
# lpm_asymmetry_Covid <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg #+ covid_pandemic + year_fe
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_Covid)
# 
# asymmetry_Covid_cl <- round(
#   coeftest(lpm_asymmetry_Covid, vcov = vcovCL(lpm_asymmetry_Covid, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_Covid$df.residual), 3)
# se_asym_Covid_cl <- list(asymmetry_Covid_cl[, 2])
# stargazer(lpm_asymmetry_Covid, keep = keep_controls,  type = "text",
#           keep.stat = c("n", "rsq"), se = se_asym_Covid_cl, star.char = "*")
# 
# # Test whether pi_measure_pos and pi_measure_neg are equal
# linearHypothesis(
#   lpm_asymmetry_Covid, c("pi_measure_pos = pi_measure_neg"),
#   vcov. = vcovCL(lpm_asymmetry_Covid, type = "HC0", cluster = ~year_month))
# 
# ##### Including unemployment #####
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev_pos_lag1,
#          "pi_measure_neg" = pi_dev_neg_lag1,
#          "unemp" = unemp_rate_lag1)
# keep_controls <- c("Gender", "EastWest", "Degree_dummy", "Age50_dummy",
#                    "unemp", "pi_measure_pos","pi_measure_neg")
# 
# lpm_asymmetry_unemp <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg + unemp
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data)
# 
# # Model stats
# 
# asymmetry_unemp_cl <- round(
#   coeftest(lpm_asymmetry_unemp, vcov = vcovCL(lpm_asymmetry_unemp, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_unemp$df.residual), 3)
# se_asym_unemp_cl <- list(asymmetry_unemp_cl[, 2])
# stargazer(lpm_asymmetry_unemp, keep = keep_controls,  type = "text",
#           keep.stat = c("n", "rsq"), se = se_asym_unemp_cl, star.char = "*")
# 
# # Test whether pi_measure_pos and pi_measure_neg are equal
# linearHypothesis(
#   lpm_asymmetry_unemp, c("pi_measure_pos = pi_measure_neg"),
#   vcov. = vcovCL(lpm_asymmetry_unemp, type = "HC0", cluster = ~year_month))
# 
# ##### Including wave & time dummies #####
# Estimation_Data <- Estimation_Data %>% 
#   mutate("pi_measure_pos" = pi_dev_pos_lag1,
#          "pi_measure_neg" = pi_dev_neg_lag1,
#          wave_counter = as.factor(wave_counter),
#          year_fe = relevel(as.factor(year(Day)), ref = "2019"))
# keep_controls <- c(
#   "Gender", "EastWest", "Degree_dummy", "Age50_dummy",
#   "year_fe", "wave_counter", "pi_measure_pos","pi_measure_neg")
# 
# lpm_asymmetry_wave <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy + wave_counter,
#   weights = Weight, data = Estimation_Data)
# 
# # Model stats
# 
# asymmetry_wave_cl <- round(
#   coeftest(lpm_asymmetry_wave, vcov = vcovCL(lpm_asymmetry_wave, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_wave$df.residual), 3)
# se_asym_wave_cl <- list(asymmetry_wave_cl[, 2])
# stargazer(lpm_asymmetry_wave, keep = keep_controls,  type = "text",
#           keep.stat = c("n", "rsq"), se = se_asym_wave_cl, star.char = "*")
# 
# # Test whether pi_measure_pos and pi_measure_neg are equal
# linearHypothesis(
#   lpm_asymmetry_wave, c("pi_measure_pos = pi_measure_neg"),
#   vcov. = vcovCL(lpm_asymmetry_wave, type = "HC0", cluster = ~year_month))
# 
# # Year FE
# lpm_asymmetry_year_fe <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy + year_fe,
#   weights = Weight, data = Estimation_Data)
# 
# # Model stats
# 
# asymmetry_year_fe_cl <- round(
#   coeftest(lpm_asymmetry_year_fe, vcov = vcovCL(lpm_asymmetry_year_fe, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_year_fe$df.residual), 3)
# se_asym_year_fe_cl <- list(asymmetry_year_fe_cl[, 2])
# stargazer(lpm_asymmetry_year_fe, keep = keep_controls,  type = "text",
#           keep.stat = c("n", "rsq"), se = se_asym_year_fe_cl, star.char = "*")
# 
# # Test whether pi_measure_pos and pi_measure_neg are equal
# linearHypothesis(
#   lpm_asymmetry_year_fe, c("pi_measure_pos = pi_measure_neg"),
#   vcov. = vcovCL(lpm_asymmetry_year_fe, type = "HC0", cluster = ~year_month))
# 
# # Year & wave FE
# lpm_asymmetry_wave_year_fe <- lm(
#   Cred ~ pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy + year_fe + wave_counter,
#   weights = Weight, data = Estimation_Data)
# 
# # Model stats
# 
# asymmetry_wave_year_fe_cl <- round(
#   coeftest(lpm_asymmetry_wave_year_fe, vcov = vcovCL(lpm_asymmetry_wave_year_fe, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_wave_year_fe$df.residual), 3)
# se_asym_wave_year_fe_cl <- list(asymmetry_wave_year_fe_cl[, 2])
# stargazer(lpm_asymmetry_wave_year_fe, keep = keep_controls,  type = "text",
#           keep.stat = c("n", "rsq"), se = se_asym_wave_year_fe_cl, star.char = "*")
# 
# # Test whether pi_measure_pos and pi_measure_neg are equal
# linearHypothesis(
#   lpm_asymmetry_wave_year_fe, c("pi_measure_pos = pi_measure_neg"),
#   vcov. = vcovCL(lpm_asymmetry_wave_year_fe, type = "HC0", cluster = ~year_month))
# 
# ##### Controlling for delta pi #####
# 
# Estimation_Data <- Estimation_Data %>% 
#   mutate("delta_pi_pos_lag1" = ifelse(delta_pi_lag1 > 0, 1, 0),
#          "delta_pi_neg_lag1" = ifelse(delta_pi_lag1 < 0, 1, 0))
# lpm_asymmetry_delta <- lm(
#   Cred ~ MaritalStatus + JobPosition + EmploymentStatus + Gender + EastWest 
#   + Degree_dummy + pi_dev_pos_lag1*delta_pi_pos_lag1 + pi_dev_neg_lag1*delta_pi_pos_lag1,
#   weights = Weight, data = Estimation_Data)
# 
# summary(lpm_asymmetry_delta)
# round(coeftest(lpm_asymmetry_delta, vcov = vcovHC(lpm_asymmetry_delta, type = "HC0"),
#                df = lpm_asymmetry_delta$df.residual), 3)
# 
# # 
# lpm_asymmetry_delta <- lm(
#   Cred ~ MaritalStatus + JobPosition + EmploymentStatus + Gender + EastWest
#   + Degree_dummy + Age50_dummy + 
#     pi_dev_pos_lag1*delta_pi_pos_lag1 + pi_dev_neg_lag1*delta_pi_pos_lag1 +
#     pi_dev_pos_lag1*delta_pi_neg_lag1 + pi_dev_neg_lag1*delta_pi_neg_lag1,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_asymmetry_delta)
# ftest <- linearHypothesis(lpm_asymmetry_delta, 
#                           c("pi_dev_pos_lag1 = pi_dev_neg_lag1"),
#                           white.adjust = TRUE)
# # Model predictions
# predictions <- predict(lpm_asymmetry_delta, newdata = Estimation_Data, type = "response")
# pred_tibble <- tibble(users, predictions)
# 
# pred_tibble <- pred_tibble %>% 
#   mutate("pred_outcome" = ifelse(predictions >= 0.5, 1, 0),
#          "pred_correct" = ifelse(Cred == pred_outcome, 1, 0))
# 
# accuracy <- round(100 * table(pred_tibble$pred_correct)[[2]]/(table(pred_tibble$pred_correct)[[1]]+table(pred_tibble$pred_correct)[[2]]),2)
# 
# ##### Monetary policy strategy revision #####
# ##### Asymmetry target change #####
# ###### Asymmetry wrt. 1.8 pre change ######
# # create variable that is 1.8 before "2021-07-08" and 2 after
# threshold_param <- c(1.8, 1.9, 2)
# Estimation_Data_target <- Estimation_Data %>%
#   mutate(
#     "pi_measure_pos" = ifelse(
#       Day < "2021-07-08", 
#       ifelse(
#         pi_yoy_lag1 > threshold_param[1], 
#         abs(pi_yoy_lag1 - threshold_param[1]),
#         0),
#       ifelse(
#         pi_yoy_lag1 > threshold_param[3], 
#         abs(pi_yoy_lag1 - threshold_param[3]), 
#         0)
#       ),
#     "pi_measure_neg" = ifelse(
#       Day < "2021-07-08",
#       ifelse(
#         pi_yoy_lag1 < threshold_param[1],
#         abs(pi_yoy_lag1 - threshold_param[1]),
#         0),
#       ifelse(
#         pi_yoy_lag1 < threshold_param[3],
#         abs(pi_yoy_lag1 - threshold_param[3]), 0))
#     )
# 
# Estimation_Data_target %>% ggplot(aes(x = Day)) +
#   geom_line(aes(y = pi_measure_pos), color = "blue") +
#   geom_line(aes(y = pi_dev_pos_lag1), color = "darkblue", linetype = "dashed") +
#   geom_line(aes(y = pi_measure_neg), color = "red") +
#   geom_line(aes(y = pi_dev_neg_lag1), color = "darkred", linetype = "dashed") +
#   geom_vline(xintercept = as.numeric(as.Date("2021-07-08")), linetype = "dashed") +
#   labs(title = NULL, x = "Date", y = "Asymmetry measure") +
#   theme_minimal()
# 
# # View(Estimation_Data_target %>% 
# #   filter(duplicated(Day) == FALSE) %>%  select(Day, pi_yoy_lag1)) %>% 
# #   ggplot(aes(x = Day)) +
# #   geom_line(aes(y = pi_yoy_lag1), color = "blue") +
# #   labs(title = NULL, x = "Date", y = "Asymmetry measure") +
# #   theme_minimal()
# 
# lpm_asymmetry_threshold18 <- lm(
#   Cred ~  pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_target)
# # Model stats
# asymmetry_threshold18_cl <- round(
#   coeftest(lpm_asymmetry_threshold18, vcov = vcovCL(lpm_asymmetry_threshold18, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_threshold18$df.residual), 3)
# se_asym_threshold18_cl <- list(asymmetry_threshold18_cl[, 2])
# stargazer(lpm_asymmetry_threshold18, keep = keep_controls,  type = "text",
#           se = se_asym_threshold18_cl, star.char = "*")
# 
# ftest <- linearHypothesis(lpm_asymmetry_threshold18, c("pi_measure_pos = pi_measure_neg"), 
#                           vcov. = vcovCL(lpm_asymmetry_threshold18, type = "HC0", cluster = ~year_month))
# # 1.9
# Estimation_Data_target <- Estimation_Data %>%
#   mutate(
#     "pi_measure_pos" = ifelse(
#       Day < "2021-07-08", 
#       ifelse(
#         pi_yoy_lag1 > threshold_param[2], 
#         abs(pi_yoy_lag1 - threshold_param[2]),
#         0),
#       ifelse(
#         pi_yoy_lag1 > threshold_param[3], 
#         abs(pi_yoy_lag1 - threshold_param[3]), 
#         0)
#     ),
#     "pi_measure_neg" = ifelse(
#       Day < "2021-07-08",
#       ifelse(
#         pi_yoy_lag1 < threshold_param[2],
#         abs(pi_yoy_lag1 - threshold_param[2]),
#         0),
#       ifelse(
#         pi_yoy_lag1 < threshold_param[3],
#         abs(pi_yoy_lag1 - threshold_param[3]), 0))
#   )
# 
# lpm_asymmetry_threshold19 <- lm(
#   Cred ~  pi_measure_pos + pi_measure_neg 
#   + MaritalStatus + JobPosition + EmploymentStatus
#   + Gender + EastWest + Degree_dummy + Age50_dummy,
#   weights = Weight, data = Estimation_Data_target)
# # Model stats
# asymmetry_threshold19_cl <- round(
#   coeftest(lpm_asymmetry_threshold19, vcov = vcovCL(lpm_asymmetry_threshold19, type = "HC0", cluster = ~year_month),
#            df = lpm_asymmetry_threshold19$df.residual), 3)
# se_asym_threshold19_cl <- list(asymmetry_threshold19_cl[, 2])
# stargazer(lpm_asymmetry_threshold19, keep = keep_controls,  type = "text",
#           se = se_asym_threshold19_cl, star.char = "*")
# 
# # Number of months with inflation between 1.8 and 2%
# macrodata %>% 
#   filter(pi_yoy_lag1 >= 1.8 & pi_yoy_lag1 <= 2) %>%
#   nrow()
# 
# macrodata %>% 
#   filter(pi_yoy_lag1 >= 1.9 & pi_yoy_lag1 <= 2) %>%
#   nrow()
# 
# ####### Export with stargazer #####
# stargazer(
#   lpm_asymmetry_threshold18, lpm_asymmetry_threshold19,
#   type = "text", se = c(se_asym_threshold18_cl, se_asym_threshold19_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = ""
# )
# 
# stargazer(
#   lpm_asymmetry_threshold18, lpm_asymmetry_threshold19,
#   type = "latex", se = c(se_asym_threshold18_cl, se_asym_threshold19_cl),
#   keep = keep_controls, star.char = "*",
#   keep.stat = c("n", "rsq"),
#   notes = "Standard errors are clustered at the monthly level.",
#   dep.var.caption = "",
#   out = "./Outputs/asymmetry_results_threshold_clustered.tex",
#   title = "Asymmetry estimation for different thresholds before the strategy revision",
#   label = "tab:asymmetry_threshold_prechange"
# )
# 
# 
# 
# 
# 
# ##### Nonlinear model #####
# lpm_nonlinear <- lm(
#   Cred ~ MaritalStatus + JobPosition + EmploymentStatus + Gender + EastWest
#   + Degree_dummy + Age50_dummy 
#   + pi_yoy_lag1 + I(pi_yoy_lag1^2) + I(pi_yoy_lag1^3),
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_nonlinear)
# ftest <- linearHypothesis(lpm_nonlinear, c(
#   "pi_yoy_lag1 + I(pi_yoy_lag1^2) + I(pi_yoy_lag1^3) = 0"), white.adjust = TRUE)
# 
# ##### Effects on A and D #####
# 
# lpm_asymmetry_A <- lm(
#   A ~ MaritalStatus + JobPosition + EmploymentStatus + Gender + EastWest
#   + Degree_dummy + Age50_dummy + pi_dev_pos_lag1 + pi_dev_neg_lag1,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_asymmetry_A)
# ftest <- linearHypothesis(lpm_asymmetry_A, 
#                           c("pi_dev_pos_lag1 = pi_dev_neg_lag1"),
#                           white.adjust = TRUE)
# 
# # Export to .txt file
# # sink(file = "./Outputs/estimation_asymmetry_A.txt")
# lpm_asymmetry_A$call
# round(
#   coeftest(lpm_asymmetry_A, vcov = vcovHC(lpm_asymmetry_A, type = "HC0"),
#            df = lpm_asymmetry_A$df.residual), 3)
# cat("F-statistic of H0: gamma^+ = gamma^- is", ftest$F[2], "with a p-value of", round(ftest$`Pr(>F)`[2], 6), "\n")
# cat("R-squared:", round(summary(lpm_asymmetry_A)$r.squared * 100, 2), "\n")
# cat("AIC:", AIC(lpm_asymmetry_A), "\n")
# # cat("Accuracy: ", accuracy, "\n")
# cat("Observations: ", nobs(lpm_asymmetry_A), "\n")
# # sink(file = NULL)
# 
# lpm_asymmetry_D <- lm(
#   D ~ MaritalStatus + JobPosition + EmploymentStatus + Gender + EastWest
#   + Degree_dummy + Age50_dummy + pi_dev_pos_lag1 + pi_dev_neg_lag1,
#   weights = Weight, data = Estimation_Data)
# # Model stats
# summary(lpm_asymmetry_D)
# ftest <- linearHypothesis(lpm_asymmetry_D, 
#                           c("pi_dev_pos_lag1 = pi_dev_neg_lag1"),
#                           white.adjust = TRUE)
# 
# # Export to .txt file
# # sink(file = "./Outputs/estimation_headline_asymmetry.txt")
# lpm_asymmetry_D$call
# round(
#   coeftest(lpm_asymmetry_D, vcov = vcovHC(lpm_asymmetry_D, type = "HC0"),
#            df = lpm_asymmetry_D$df.residual), 3)
# cat("F-statistic of H0: gamma^+ = gamma^- is", ftest$F[2], "with a p-value of", round(ftest$`Pr(>F)`[2], 6), "\n")
# cat("R-squared:", round(summary(lpm_asymmetry_D)$r.squared * 100, 2), "\n")
# cat("AIC:", AIC(lpm_asymmetry_D), "\n")
# # cat("Accuracy: ", accuracy, "\n")
# cat("Observations: ", nobs(lpm_asymmetry_D), "\n")
# # sink(file = NULL)
# #### Figures ####
# ##### Civey & EC comparison #####
# ###### Data #####
# civey_expectations <- read_excel("./Data/Civey4433.xlsx", sheet = 2, skip = 7)
# civey_expectations <- civey_expectations[,c(1,5:10)]
# names(civey_expectations) <- c("Day", "PP", "P", "E", "M", "MM", "N")
# civey_expectations <- civey_expectations %>% 
#   mutate("EB" = 100 * (PP + 0.5*P - 0.5*M - MM),
#          PP = 100*PP, P = 100*P, E = 100*E, M = 100*M, MM = 100*MM, N = 100*N,
#          Day = as.Date(Day, format = "%d.%m.%Y")) %>% 
#   arrange(Day)
# 
# ec_expectations <- read_excel("./Data/consumer_subsectors_nsa_q6_nace2.xlsx", sheet = "TOT")
# ec_expectations_de <- ec_expectations[,c(1,51:57)]
# ec_expectations_ea <- ec_expectations[,c(1,11:17)]
# names(ec_expectations_de) <- c("Day", "PP", "P", "E", "M", "MM", "N", "EB")
# names(ec_expectations_ea) <- c("Day", "PP", "P", "E", "M", "MM", "N", "EB")
# ec_expectations_de <- ec_expectations_de %>% 
#   mutate(Day = as.Date(Day)) %>% 
#   filter(Day >= "2018-12-01")
# ec_expectations_ea <- ec_expectations_ea %>% 
#   mutate(Day = as.Date(Day)) %>% 
#   filter(Day >= "2018-12-01")
# 
# ec_last_obs <- last(ec_expectations_de$Day)
# 
# fill_days <- seq(first(ec_expectations_de$Day), (first(civey_expectations$Day) - 1), by = "days")
# new_rows <- tibble(Day = fill_days,
#                    PP = rep(NA, length(fill_days)),
#                    P = rep(NA, length(fill_days)),
#                    E = rep(NA, length(fill_days)),
#                    M = rep(NA, length(fill_days)),
#                    MM = rep(NA, length(fill_days)),
#                    N = rep(NA, length(fill_days)),
#                    EB = rep(NA, length(fill_days)))
# civey_expectations <- add_row(civey_expectations, .before = first(civey_expectations$Day), !!!new_rows) %>% 
#   arrange(Day)
# 
# Expectations_EC <- left_join(
#   ec_expectations_de, ec_expectations_ea, by = "Day", suffix = c("_EC_DE", "_EC_EA")) %>% 
#   arrange(Day)
# 
# Expectations <- left_join(
#   civey_expectations %>% filter(Day <= ec_last_obs), 
#   Expectations_EC, by = "Day", suffix = c("_Civey", "")) %>% 
#   arrange(Day) #%>% filter(Day <= "2024-03-31")
# 
# Expectations_interpol <- Expectations %>% 
#   mutate(
#     EB_EC_DE = na.approx(EB_EC_DE),
#     EB_EC_EA = na.approx(EB_EC_EA)
#     ) %>% 
#   filter(Day >= "2019-01-18" & Day <= "2024-11-27")
# 
# ###### Figures ######
# # Just Civey and EC for DE
# tikz("./Figures/Tikz/ts_plot_civey_ec_eb.tex", width = 8, height = 3.5)
# 
# ggplot(Expectations_interpol, aes(x = Day)) +
#   geom_line(aes(y = EB, color = "EB_Civey"), linewidth = 0.75) + 
#   geom_line(aes(y = EB_EC_DE, color = "EB_EC_DE"), linewidth = 0.75) + 
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_y_continuous(limits = c(0, 100)) +
#   scale_color_manual(
#     values = c("EB_Civey" = cbPalette[[7]], "EB_EC_DE" = cbPalette[[6]]),
#     labels = c("EB_Civey" = "Civey Expectations Balance", "EB_EC_DE" = "EC Expectations Balance"),
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2))  
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# # Civey, EC for DE and EC for EA
# tikz("./Figures/Tikz/eb_civey_de_ea.tex", width = 8, height = 3.5)
# 
# ggplot(Expectations_interpol, aes(x = Day)) +
#   geom_line(aes(y = EB_EC_DE, color = "EB_EC_DE"), linewidth = 0.75) + 
#   geom_line(aes(y = EB_EC_EA, color = "EB_EC_EA"), linewidth = 0.75) + 
#   geom_line(aes(y = EB, color = "EB_Civey"), linewidth = 0.75) + 
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(
#     date_labels = "%b %Y", 
#     date_breaks = "12 months", 
#     expand = c(0, 0)) +
#   scale_y_continuous(limits = c(0, 100)) +
#   scale_color_manual(
#     values = c(
#       "EB_EC_DE" = cbPalette[["blue"]], 
#       "EB_EC_EA" = cbPalette[["paleblue"]], 
#       "EB_Civey" = cbPalette[["orange"]]),
#     labels = c(
#       "EB_EC_DE" = "EC Expectations Balance (DE)", 
#       "EB_EC_EA" = "EC Expectations Balance (EA)", 
#       "EB_Civey" = "Civey Expectations Balance"
#       ),
#     breaks = c("EB_EC_DE", "EB_EC_EA", "EB_Civey")
#   ) +
#   guides(
#     color = guide_legend(
#       override.aes = list(linewidth = 0.75), nrow = 2, ncol = 2),
#     shape = guide_legend(
#       override.aes = list(size = 2), nrow = 2, ncol = 2)  
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# 
# ##### Representative data #####
# civey_repr <- read_excel("./Data/Civey4417.xlsx", sheet = 11, skip = 7) %>% 
#   select(Tag, `Deutlich über 2%`, `Etwas über 2%`, `Nahe 2%`, `Deutlich unter 2%`, `Weiß nicht`)
# names(civey_repr) <- c("Day", "A", "B", "C", "D", "N")
# 
# civey_repr <- civey_repr %>% 
#   mutate("CI" = 100*(C + 0.5 * B), "ITC" = 100*(C + B), A = 100 * A) %>% 
#   mutate(Day = as.Date(Day, format = "%d.%m.%Y")) %>% 
#   arrange(Day)
# ###### ITC and CI #####
# tikz(file = "./Figures/Tikz/CI_ITC_representative.tex", width = 8, height = 3.5)
# 
# ggplot(data = civey_repr, aes(x = Day)) +
#   geom_line(aes(y = CI, color = "ci", group = "ci"), linewidth = 0.75) +
#   geom_line(aes(y = ITC, color = "itc", group = "itc"), linewidth = 0.75) +
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_color_manual(
#     values = c("itc" = cbPalette[[9]], "ci" = cbPalette[[7]]),
#     labels = c("ci" = "CI", "itc" = "ITC")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2)) 
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# ###### ITC, CI and C #####
# tikz(file = "./Figures/Tikz/CI_ITC_C_representative.tex", width = 8, height = 3.5)
# 
# ggplot(data = civey_repr, aes(x = Day)) +
#   geom_line(aes(y = CI, color = "ci", group = "ci"), linewidth = 0.75) +
#   geom_line(aes(y = ITC, color = "itc", group = "itc"), linewidth = 0.75) +
#   geom_line(aes(y = 100*C, color = "c", group = "c"), linewidth = 0.75) +
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_color_manual(
#     values = c("itc" = cbPalette[[9]], "ci" = cbPalette[[7]], "c" = cbPalette[[3]]),
#     labels = c("ci" = "CI", "itc" = "ITC", "c" = "C"),
#     breaks = c("itc", "ci", "c")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2)) 
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# 
# dev.off()
# 
# ###### A Representative #####
# tikz(file = "./Figures/Tikz/A_representative.tex", width = 8, height = 2.5)
# 
# ggplot(data = civey_repr, aes(x = Day)) +
#   geom_line(aes(y = A, color = "A", group = "A"), linewidth = 0.75) +
#   xlab(NULL) + ylab(NULL) + scale_y_continuous(limits = c(0, 100)) +
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_color_manual(
#     values = c("A" = cbPalette[[9]]),
#     labels = c("A" = "Share of A responses")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2)) 
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# ###### A Gender #####
# civey_repr_gender <- read_excel("./Data/Civey4417.xlsx", sheet = "Geschlecht", skip = 7) %>% 
#   select(Tag, Geschlecht, `Deutlich über 2%`, `Etwas über 2%`, `Nahe 2%`, `Deutlich unter 2%`, `Weiß nicht`)
# names(civey_repr_gender) <- c("Day", "Gender", "A", "B", "C", "D", "N")
# 
# civey_repr_gender <- civey_repr_gender %>% 
#   mutate("CI" = 100*(C + 0.5*B), "ITC" = 100*(C + B), A = A * 100) %>%
#   mutate(Day = as.Date(Day, format = "%d.%m.%Y")) %>% 
#   arrange(Day)
# 
# tikz(file = "./Figures/Tikz/A_gender.tex", width = 8, height = 2.5)
# 
# ggplot(data = civey_repr_gender, aes(x = Day)) +
#   geom_line(aes(y = A, color = Gender, group = Gender), linewidth = 0.75) +
#   xlab(NULL) + ylab(NULL) + scale_y_continuous(limits = c(0, 100)) +
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_color_manual(
#     values = c(cbPalette[[7]], cbPalette[[6]]),
#     labels = c("Female", "Male")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2)) 
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# ###### A East West #####
# civey_repr_east <- read_excel("./Data/Civey4417.xlsx", sheet = "OstWest", skip = 7) %>% 
#   select(Tag, `Ost/West`, `Deutlich über 2%`, `Etwas über 2%`, `Nahe 2%`, `Deutlich unter 2%`, `Weiß nicht`)
# names(civey_repr_east) <- c("Day", "EastWest", "A", "B", "C", "D", "N")
# 
# civey_repr_east <- civey_repr_east %>% 
#   mutate("CI" = 100*(C + 0.5*B), "ITC" = 100*(C+B), A = A * 100) %>% 
#   mutate(Day = as.Date(Day, format = "%d.%m.%Y")) %>% 
#   arrange(Day)
# 
# tikz(file = "./Figures/Tikz/A_eastwest.tex", width = 8, height = 2.5)
# 
# ggplot(data = civey_repr_east, aes(x = Day)) +
#   geom_line(aes(y = A, color = EastWest, group = EastWest), linewidth = 0.75) +
#   xlab(NULL) + ylab(NULL) + scale_y_continuous(limits = c(0, 100)) +
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_color_manual(
#     values = c(cbPalette[[7]], cbPalette[[6]]),
#     labels = c("East", "West")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2)) 
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# ###### A Professional Education #####
# civey_repr_profedu <- read_excel("./Data/Civey4417.xlsx", sheet = "Berufsbildung", skip = 7) %>% 
#   select(Tag, Berufsbildung, `Deutlich über 2%`, `Etwas über 2%`, `Nahe 2%`, `Deutlich unter 2%`, `Weiß nicht`)
# names(civey_repr_profedu) <- c("Day", "ProfessionalEducation", "A", "B", "C", "D", "N")
# 
# civey_repr_profedu <- civey_repr_profedu %>% 
#   mutate("CI" = 100*(C + 0.5*B), "ITC" = 100*(C+B), A = A * 100) %>% 
#   mutate(Day = as.Date(Day, format = "%d.%m.%Y")) %>% 
#   arrange(Day)
# 
# civey_repr_profedu <- left_join(civey_repr, 
#   civey_repr_profedu %>% select(Day, A, ProfessionalEducation) %>% 
#     filter(ProfessionalEducation == "Studium oder höher"),
#   by = "Day", suffix = c("", "_profedu"))
# 
# 
# tikz(file = "./Figures/Tikz/A_professionaleducation.tex", width = 8, height = 2.5)
# 
# ggplot(data = civey_repr_profedu, aes(x = Day)) +
#   geom_line(aes(y = A_profedu, color = "college", group = "college"), linewidth = 0.75) +
#   geom_line(aes(y = A, color = "repr", group = "repr"), linewidth = 0.75) +
#   xlab(NULL) + ylab(NULL) + scale_y_continuous(limits = c(0, 100)) +
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_color_manual(
#     values = c(cbPalette[[7]], cbPalette[[6]]),
#     labels = c("College", "Everyone")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2)) 
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# ###### A Age #####
# civey_repr_age_all <- read_excel("./Data/Civey4417.xlsx", sheet = "Alter", skip = 7) %>% 
#   select(Tag, Alter, `Deutlich über 2%`, `Etwas über 2%`, `Nahe 2%`, `Deutlich unter 2%`, `Weiß nicht`)
# names(civey_repr_age_all) <- c("Day", "Age", "A", "B", "C", "D", "N")
# 
# civey_repr_age_all <- civey_repr_age_all %>% 
#   mutate("CI" = 100*(C + 0.5 * B), "ITC" = 100*(C + B), A = A * 100) %>% 
#   mutate(Day = as.Date(Day, format = "%d.%m.%Y")) %>% 
#   arrange(Day)
# 
# civey_repr_above50 <- civey_repr_age_all %>%
#   select(Day, A, Age) %>% 
#   filter(Age == "50 - 64" | Age == "65 +") %>% 
#   group_by(Day) %>% 
#   dplyr::summarise(A_avg = mean(A, na.rm = TRUE)) %>% 
#   ungroup()
# 
# civey_repr_age <- left_join(civey_repr, civey_repr_above50,
#                             by = "Day", suffix = c("", "_age"))
# 
# tikz(file = "./Figures/Tikz/A_age.tex", width = 8, height = 2.5)
# 
# ggplot(data = civey_repr_age, aes(x = Day)) +
#   geom_line(aes(y = A_avg, color = "above50", group = "above50"), linewidth = 0.75) +
#   geom_line(aes(y = A, color = "repr", group = "repr"), linewidth = 0.75) +
#   xlab(NULL) + ylab(NULL) + scale_y_continuous(limits = c(0, 100)) +
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   scale_color_manual(
#     values = c(cbPalette[[7]], cbPalette[[6]]),
#     labels = c("Above 50", "Everyone")
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2)) 
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
# 
# ###### A and CPI #####
# macrodata_m <- left_join(civey_repr %>% select(Day), macrodata, by = "Day") %>% 
#   arrange(Day)
# macrodata_m[1,2] <- macrodata %>% filter(Day == "2019-01-01") %>% pull(pi_yoy)
#   
# ITC <- left_join(civey_repr, macrodata_m, by = "Day", suffix = c("", "_CPI")) %>% 
#   arrange(Day)
# 
# tikz("./Figures/Tikz/A_CPI.tex", width = 8, height = 3.5)
# 
# ITC %>% filter(Day <= "2024-11-01") %>% 
#   ggplot(aes(x = Day)) +
#   geom_line(aes(y = A/10, color = "A"), linewidth = 0.75) + 
#   geom_line(aes(y = na.approx(pi_yoy), color = "pi_yoy"), linewidth = 0.75) + 
#   geom_hline(yintercept = 0, color = "gray50", linewidth = 0.4) +
#   geom_hline(yintercept = 2, linetype = "dashed", color = "gray75") +
#   xlab(NULL) + ylab(NULL) + 
#   scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0)) +
#   # scale_y_continuous(limits = c(0, 100)) +
#   scale_y_continuous(
#     name = "Inflation",
#     breaks = -1:10,
#     sec.axis = sec_axis(~./ 0.1, name = "Share of A")
#   ) +
#   scale_color_manual(
#     values = c("A" = cbPalette[[7]], "pi_yoy" = cbPalette[[6]]),
#     labels = c("A" = "Share of A answers", "pi_yoy" = "CPI Inflation Rate"),
#   ) +
#   guides(
#     color = guide_legend(override.aes = list(linewidth = 0.75)),
#     shape = guide_legend(override.aes = list(size = 2))  
#   ) +
#   theme_few() +
#   theme(axis.text = element_text(size = 14),
#         legend.text = element_text(
#           size = 11, margin = margin(r = 0.25, unit = "cm")),
#         legend.spacing.x = unit(0.25, "cm"),
#         legend.key.width = unit(1.75, "cm"),
#         legend.key.height = unit(0.75, "cm"),
#         legend.title = element_blank(),
#         legend.position = "bottom") + 
#   labs(shape = "Merged legend", colour = "Merged legend")
# 
# dev.off()
