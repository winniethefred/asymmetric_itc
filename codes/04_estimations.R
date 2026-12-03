# =============================================================================
# 04_estimations.R
# Tables 2-8 and A1, A2, A4, plus the estimation results quoted in the text and
# footnotes. Tables are written to tables/; plain-text versions of the tables
# and the numbers quoted in the text are printed to the console.
#
# All models are weighted linear probability models of ITC_it (= 1 if the
# response is B or C) with Civey's survey weights. Unless stated otherwise,
# standard errors are clustered at the monthly level.
# =============================================================================

estimation_data <- readRDS(file.path(dir_derived, "estimation_data.rds")) |>
  arrange(Day)
macrodata <- readRDS(file.path(dir_derived, "macrodata.rds"))

# ---- Specification ----------------------------------------------------------
# X_i: personal characteristics. In subgroup regressions the variable that
# defines the subgroup is dropped.
controls_all <- c("MaritalStatus", "JobPosition", "EmploymentStatus",
                  "Gender", "EastWest", "Degree_dummy", "Age50_dummy")

itc_formula <- function(regressors, drop = NULL, extra = NULL) {
  reformulate(c(regressors, extra, setdiff(controls_all, drop)), response = "Cred")
}
asym <- c("pi_measure_pos", "pi_measure_neg")

# Subgroups used in Tables 4, 6 and 7: list(name = list(filter, dropped control))
subgroups <- list(
  "Female"     = list(quote(Gender == "Female"), "Gender"),
  "Male"       = list(quote(Gender == "Male"), "Gender"),
  "East"       = list(quote(EastWest == "East"), "EastWest"),
  "West"       = list(quote(EastWest == "West"), "EastWest"),
  "College"    = list(quote(Degree_dummy == 1), "Degree_dummy"),
  "No college" = list(quote(Degree_dummy == 0), "Degree_dummy"),
  "Age >= 50"  = list(quote(Age50_dummy == 1), "Age50_dummy"),
  "Age < 50"   = list(quote(Age50_dummy == 0), "Age50_dummy")
)

fit_subgroups <- function(data, regressors, extra = NULL, cluster = ~year_month) {
  lapply(subgroups, function(g) {
    fit_itc(itc_formula(regressors, drop = g[[2]], extra = extra),
            filter(data, !!g[[1]]), cluster = cluster)
  })
}

rows_personal <- c(GenderFemale = "Female", EastWestEast = "East",
                   Degree_dummy = "College", Age50_dummy = "Age $\\geq$ 50")
rows_sym  <- c(pi_measure = "$|\\pi_{t}-2|$", rows_personal)
rows_asym <- c(pi_measure_pos = "$|\\pi_{t}-2|^+$",
               pi_measure_neg = "$|\\pi_{t}-2|^-$", rows_personal)

note_cl <- "$ITC = 1$ if the survey response is $C$ or $B$. Additional controls: job position, employment status and marital status. Standard errors clustered at the monthly level in parentheses. Bold: significant at the 1\\% level; $^{**}$ 5\\%; $^{*}$ 10\\%."

symmetry_row <- function(fits) {
  vapply(fits, function(f) {
    if (is.null(f$symmetry)) "" else sprintf("%.3f", f$symmetry[["p.value"]])
  }, character(1))
}

log_symmetry <- function(fits, table) {
  for (nm in names(fits)) {
    if (!is.null(fits[[nm]]$symmetry)) {
      s <- fits[[nm]]$symmetry
      log_result(sprintf("%s, %s: Wald test gamma+ = gamma- (F, p)", table, nm),
                 sprintf("F = %.2f, p = %.4f", s[["F"]], s[["p.value"]]))
    }
  }
}

with_measure <- function(data, measure) {
  mutate(data,
         pi_measure     = .data[[paste0(measure, "_lag1_dev")]],
         pi_measure_pos = .data[[paste0(measure, "_lag1_dev_pos")]],
         pi_measure_neg = .data[[paste0(measure, "_lag1_dev_neg")]])
}

measures <- c("CPI" = "cpi", "HICP" = "hicp_ea", "Average" = "cpi_avg", "Core" = "cpi_core")
est_cpi <- with_measure(estimation_data, "cpi")

# =============================================================================
# Table 2: symmetric ITC model, different inflation measures
# =============================================================================
tab2 <- lapply(measures, function(m) {
  fit_itc(itc_formula("pi_measure"), with_measure(estimation_data, m))
})
print_fits(tab2, rows_sym, "Table 2")
write_itc_table(tab2, rows_sym, "symmetry_results_clustered_errors.tex",
                "Inflation target credibility and target deviations of inflation",
                "tab:cpi_measures_results_ex_energy", notes = note_cl)

log_section("Section 3.2")
log_result("Table 2 (1): gamma for German CPI", round(coef(tab2$CPI$model)[["pi_measure"]], 3))

# =============================================================================
# Table 3: asymmetric ITC model
# =============================================================================
est_cpi <- est_cpi |>
  mutate(cpi_above4_interaction = cpi_above4 * cpi_lag1_dev_pos,
         cpi_below0_interaction = cpi_below0 * cpi_lag1_dev_neg)

# (1) Linear probability model
t3_lpm <- fit_itc(itc_formula(asym), est_cpi)

# (2) Logit model: average marginal effects (dY/dX averaged over the sample;
#     for the factors Gender and EastWest, the discrete change) and McFadden's R^2
t3_logit <- fit_itc(itc_formula(asym), est_cpi, family = binomial(link = "logit"))
t3_logit$model$call$data <- quote(est_cpi)  # lets marginaleffects find the data
ame <- avg_slopes(
  t3_logit$model,
  variables = c(asym, "Gender", "EastWest", "Degree_dummy", "Age50_dummy"),
  vcov = t3_logit$vcov,
  newdata = est_cpi
)
ame_term <- c(pi_measure_pos = "pi_measure_pos", pi_measure_neg = "pi_measure_neg",
              Gender = "GenderFemale", EastWest = "EastWestEast",
              Degree_dummy = "Degree_dummy", Age50_dummy = "Age50_dummy")
ame_coef <- cbind(Estimate = ame$estimate, `Std. Error` = ame$std.error,
                  z = ame$statistic, p = ame$p.value)
rownames(ame_coef) <- ame_term[ame$term]
t3_ame <- list(model = t3_logit$model, coef = ame_coef)

# (3) Inflation (in)attention threshold at 4%
t3_above4 <- fit_itc(itc_formula(asym, extra = "cpi_above4_interaction"), est_cpi)
# (4) Deflation: inflation below 0%
t3_below0 <- fit_itc(itc_formula(asym, extra = "cpi_below0_interaction"), est_cpi)

tab3 <- list("(1)" = t3_lpm, "(2)" = t3_ame, "(3)" = t3_above4, "(4)" = t3_below0)
rows_tab3 <- c(rows_asym[asym],
               cpi_above4_interaction = "$\\mathbb{1}(\\pi_{t} > 4) \\cdot |\\pi_{t}-2|$",
               cpi_below0_interaction = "$\\mathbb{1}(\\pi_{t} < 0) \\cdot |\\pi_{t}-2|$",
               rows_personal)

# Observations and months with inflation above / below the thresholds
obs_months <- function(cond) {
  d <- filter(est_cpi, !!cond)
  sprintf("%s (%d)", format(nrow(d), big.mark = ","), n_distinct(d$year_month))
}
extra_tab3 <- list(
  "Obs. (months) $\\pi_{t} < 2$" = c(obs_months(quote(cpi_lag1 < 2)), "", "", ""),
  "Obs. (months) $\\pi_{t} > 2$" = c(obs_months(quote(cpi_lag1 > 2)), "", "", ""),
  "Obs. (months) $\\pi_{t} > 4$" = c("", "", obs_months(quote(cpi_lag1 > 4)), ""),
  "Obs. (months) $\\pi_{t} < 0$" = c("", "", "", obs_months(quote(cpi_lag1 < 0)))
)

print_fits(tab3, rows_tab3, "Table 3")
write_itc_table(tab3, rows_tab3, "asymmetry_results_incl4dummy.tex",
                "Asymmetric inflation target credibility", "tab:ITC_asymmetry",
                extra = extra_tab3,
                notes = paste("Column (1): OLS. Column (2): average marginal effects of the logit model and McFadden's pseudo $R^2$. Column (3) adds an (in)attention threshold at 4\\%, column (4) an interaction for deflationary periods.", note_cl))

log_section("Section 4 (Table 3)")
log_result("Table 3 (1): gamma+", round(coef(t3_lpm$model)[["pi_measure_pos"]], 3))
log_result("Table 3 (1): gamma-", round(coef(t3_lpm$model)[["pi_measure_neg"]], 3))
log_symmetry(list("(1) LPM" = t3_lpm), "Table 3")
log_result("Table 3 (2): Wald test gamma+ = gamma- in the logit model (p)",
           signif(wald_test(t3_logit$model, t3_logit$vcov,
                            c(pi_measure_pos = 1, pi_measure_neg = -1))[["p.value"]], 3))
log_result("Table 3 (3): Wald test gamma+ + interaction = gamma- (p)",
           signif(wald_test(t3_above4$model, t3_above4$vcov,
                            c(pi_measure_pos = 1, cpi_above4_interaction = 1, pi_measure_neg = -1))[["p.value"]], 3))
b4 <- coef(t3_below0$model)
log_result("Table 3 (4): total effect below 0% (gamma- + interaction)",
           round(b4[["pi_measure_neg"]] + b4[["cpi_below0_interaction"]], 3))
log_result("Months with German inflation below zero (survey sample)",
           n_distinct(filter(est_cpi, cpi_lag1 < 0)$year_month))

# Footnote: predicted probabilities of the linear model outside [0, 1]
pred <- fitted(t3_lpm$model)
log_result("Footnote (Table 3): LPM predictions above one", sum(pred > 1))
log_result("Footnote (Table 3): LPM predictions below zero", sum(pred < 0))
log_result("Footnote (Table 3): share of predictions below zero (%)",
           round(100 * mean(pred < 0), 2))

# Footnote (Section 2.1): main results with unweighted data
unweighted <- lm(itc_formula(asym), data = est_cpi)
uw_ct <- coeftest(unweighted, vcov. = vcovCL(unweighted, type = "HC0", cluster = ~year_month))
log_result("Footnote (Section 2.1): unweighted gamma+ (se)",
           sprintf("%.3f (%.3f)", uw_ct["pi_measure_pos", 1], uw_ct["pi_measure_pos", 2]))
log_result("Footnote (Section 2.1): unweighted gamma- (se)",
           sprintf("%.3f (%.3f)", uw_ct["pi_measure_neg", 1], uw_ct["pi_measure_neg", 2]))
log_result("Footnote (Section 2.1): unweighted Wald test gamma+ = gamma- (p)",
           signif(wald_test(unweighted, vcovCL(unweighted, type = "HC0", cluster = ~year_month),
                            c(pi_measure_pos = 1, pi_measure_neg = -1))[["p.value"]], 3))

# =============================================================================
# Table 4: asymmetric ITC and personal characteristics
# =============================================================================
tab4 <- c(list("Everyone" = t3_lpm), fit_subgroups(est_cpi, asym))
print_fits(tab4, rows_asym, "Table 4")
write_itc_table(tab4, rows_asym, "asymmetry_results_demographics_clustered.tex",
                "Asymmetric inflation target credibility: the role of personal characteristics",
                "tab:ITC_asymmetry_subsample",
                col_labels = sprintf("(%d)", seq_along(tab4)),
                extra = list("$p$-value $\\gamma^+ = \\gamma^-$" = symmetry_row(tab4)),
                notes = paste("(1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No college, (8) Age $\\geq$ 50, (9) Age $<$ 50.", note_cl))
log_section("Section 4.4 (Table 4)")
log_symmetry(tab4, "Table 4")

# =============================================================================
# Table 5: day-of-week effects
# =============================================================================
weekdays_en <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
t5_all <- fit_itc(itc_formula(asym, extra = weekdays_en[-1]), est_cpi)
t5_days <- lapply(setNames(weekdays_en, substr(weekdays_en, 1, 3)), function(d) {
  fit_itc(itc_formula(asym), filter(est_cpi, day_of_week == d))
})
tab5 <- c(list("All" = t5_all), t5_days)
rows_tab5 <- c(rows_asym, setNames(weekdays_en[-1], weekdays_en[-1]))
print_fits(tab5, rows_tab5, "Table 5")
write_itc_table(tab5, rows_tab5, "asymmetry_results_dow_clustered.tex",
                "Asymmetric inflation target credibility throughout the week",
                "tab:ITC_asymmetry_weekdays",
                extra = list("$p$-value $\\gamma^+ = \\gamma^-$" = symmetry_row(tab5)),
                notes = paste("Column (1) adds day-of-week dummies (Monday is the reference day); the remaining columns are estimated for each weekday separately.", note_cl))
log_section("Section 5.1 (Table 5)")
log_symmetry(tab5, "Table 5")

# =============================================================================
# Table 6: rising and falling inflation (being on the right track)
# =============================================================================
# Panel (b) contains all months in which inflation did not rise (Delta pi <= 0),
# so that panels (a) and (b) add up to the full sample.
fit_delta <- function(d) c(list("Everyone" = fit_itc(itc_formula(asym), d)), fit_subgroups(d, asym))
tab6a <- fit_delta(filter(est_cpi, delta_cpi_lag1 > 0))
tab6b <- fit_delta(filter(est_cpi, delta_cpi_lag1 <= 0))
print_fits(tab6a, rows_asym, "Table 6 (a): rising inflation")
print_fits(tab6b, rows_asym, "Table 6 (b): falling inflation")
note6 <- paste("(1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No college, (8) Age $\\geq$ 50, (9) Age $<$ 50.", note_cl)
write_itc_table(tab6a, rows_asym, "asymmetry_results_deltapi_pos.tex",
                "Asymmetric ITC and the change of inflation: rising inflation ($\\Delta \\pi > 0$)",
                "tab:ITC_asymmetry_delta_pi_pos", col_labels = sprintf("(%d)", 1:9),
                extra = list("$p$-value $\\gamma^+ = \\gamma^-$" = symmetry_row(tab6a)), notes = note6)
write_itc_table(tab6b, rows_asym, "asymmetry_results_deltapi_neg.tex",
                "Asymmetric ITC and the change of inflation: falling inflation ($\\Delta \\pi \\leq 0$)",
                "tab:ITC_asymmetry_delta_pi_neg", col_labels = sprintf("(%d)", 1:9),
                extra = list("$p$-value $\\gamma^+ = \\gamma^-$" = symmetry_row(tab6b)), notes = note6)
log_section("Section 5.2 (Table 6)")
log_symmetry(tab6a, "Table 6 (a)")
log_symmetry(tab6b, "Table 6 (b)")

# =============================================================================
# Table 7: the introduction of the new inflation target (event study)
# =============================================================================
# 45-day data window July 6 - August 20, 2021. E_t = 1 for July 6-10, 2021.
# A_it = 1 if the response was submitted after the start of the ECB press
# conference (July 8, 2021, 2:30 pm Frankfurt time) and before the end of the
# event window.
#
# Time zone: the clock times are compared with the response timestamps as they
# are written in the data file, i.e. the timestamps are treated as German local
# time. All times are created in the same time zone as the timestamps, so
# results do not depend on the time zone of the computer.
tz_data <- attr(est_cpi$Timestamp, "tzone")
announcement_day <- as.Date("2021-07-08")
press_release    <- as.POSIXct("2021-07-08 14:15:00", tz = tz_data)
press_conference <- as.POSIXct("2021-07-08 14:30:00", tz = tz_data)
end_window       <- as.POSIXct("2021-07-10 23:59:00", tz = tz_data)

event_data <- est_cpi |>
  filter(Day >= as.Date("2021-07-06"), Day <= as.Date("2021-08-20")) |>
  mutate(
    revision_window = as.integer(Day >= announcement_day - 2 & Day <= announcement_day + 2),
    post_announcement = as.integer(Timestamp >= press_conference & Timestamp <= end_window),
    post_press_release = as.integer(Timestamp >= press_release & Timestamp <= end_window)
  )

event_regs <- c("pi_measure_pos", "revision_window", "post_announcement")
t7_all <- fit_itc(itc_formula(event_regs), event_data, cluster = NULL)
tab7 <- c(list("Everyone" = t7_all), fit_subgroups(event_data, event_regs, cluster = NULL))
rows_tab7 <- c(post_announcement = "$\\hat{\\delta}_{EA}$")
print_fits(tab7, rows_tab7, "Table 7")
write_itc_table(tab7, rows_tab7, "revision_45days_demographics.tex",
                "The effect of the new inflation target on ITC", "tab:revision_event_study",
                col_labels = sprintf("(%d)", 1:9),
                notes = "Estimates of $\\delta_{EA}$ in Eq.\\ (5) for (1) Everyone, (2) Female, (3) Male, (4) East, (5) West, (6) College, (7) No college, (8) Age $\\geq$ 50, (9) Age $<$ 50. Sample period: July 6 to August 20, 2021. Robust (HC0) standard errors in parentheses.")

log_section("Section 5.3 (Table 7)")
log_result("Responses in the 45-day window (regression sample)", nrow(event_data))
log_result("Responses in the 5-day event window", sum(event_data$revision_window))
log_result("Responses in the 5-day event window, all responses (incl. incomplete profiles)",
           sum(readRDS(file.path(dir_derived, "survey.rds"))$Day %in%
                 seq(announcement_day - 2, announcement_day + 2, by = "day")))
log_result("Responses after the press conference within the event window",
           sum(event_data$post_announcement))
t7_pr <- fit_itc(itc_formula(c("pi_measure_pos", "revision_window", "post_press_release")),
                 event_data, cluster = NULL)
log_result("Footnote (Table 7): delta_EA with A_it defined by the 2:15 pm press release (se)",
           sprintf("%.3f (%.3f)", t7_pr$coef["post_press_release", 1], t7_pr$coef["post_press_release", 2]))
log_result("Minimum of pi_t in the 45-day window (inflation above target throughout)",
           min(event_data$cpi_lag1))

# =============================================================================
# Table 8: further robustness checks
# =============================================================================
t8_prewar <- fit_itc(itc_formula(asym), filter(est_cpi, Day < as.Date("2022-02-24")))
t8_yearfe <- fit_itc(itc_formula(asym, extra = "year_fe"),
                     mutate(est_cpi, year_fe = relevel(factor(format(Day, "%Y")), ref = "2019")))
t8_unemp  <- fit_itc(itc_formula(asym, extra = "unemp_rate_lag1"), est_cpi)
tab8 <- list("(1)" = t8_prewar, "(2)" = t8_yearfe, "(3)" = t8_unemp)
rows_tab8 <- c(rows_asym[asym], unemp_rate_lag1 = "$u_{t}$", rows_personal)
print_fits(tab8, rows_tab8, "Table 8")
write_itc_table(tab8, rows_tab8, "robustness_results.tex",
                "Additional robustness checks: ITC and (1) Russia's invasion of Ukraine, (2) time-fixed effects and (3) the unemployment rate",
                "tab:ITC_robustness",
                extra = list("$p$-value $\\gamma^+ = \\gamma^-$" = symmetry_row(tab8)),
                notes = paste("Column (1): pre-war period ending on February 23, 2022. Column (2): year-fixed effects. Column (3): unemployment rate of the previous month as an additional control.", note_cl))
log_section("Section 5.4 (Table 8)")
log_symmetry(tab8, "Table 8")

# =============================================================================
# Table A1: symmetric model with and without multiple responses
# =============================================================================
newest <- est_cpi |> filter(!duplicated(User, fromLast = TRUE)) |> with_measure("cpi")
tabA1 <- list("All responses" = tab2$CPI,
              "Newest response" = fit_itc(itc_formula("pi_measure"), newest))
print_fits(tabA1, rows_sym, "Table A1")
write_itc_table(tabA1, rows_sym, "symmetry_results_newest_response.tex",
                "The symmetric ITC model with and without multiple responses",
                "tab:ITC_symmetric",
                notes = paste("Column (2) only includes the most recent response of each participant.", note_cl))

# =============================================================================
# Table A2: asymmetric model, different inflation measures
# =============================================================================
tabA2 <- lapply(measures, function(m) fit_itc(itc_formula(asym), with_measure(estimation_data, m)))
print_fits(tabA2, rows_asym, "Table A2")
write_itc_table(tabA2, rows_asym, "asymmetry_results_clustered_errors.tex",
                "The asymmetric ITC model for different measures of inflation",
                "tab:cpi_measures_asymetric",
                extra = list("$p$-value $\\gamma^+ = \\gamma^-$" = symmetry_row(tabA2)),
                notes = note_cl)
log_section("Appendix (Table A2)")
log_symmetry(tabA2, "Table A2")

# =============================================================================
# Table A4: inflation targets below, but close to 2% before July 2021
# =============================================================================
# Before July 8, 2021, target deviations are measured relative to 1.8% or 1.9%.
with_threshold <- function(data, pre_target, change_day = as.Date("2021-07-08")) {
  target <- ifelse(data$Day < change_day, pre_target, 2)
  mutate(data,
         pi_measure_pos = pmax(cpi_lag1 - target, 0),
         pi_measure_neg = pmax(target - cpi_lag1, 0))
}
tabA4 <- list("1.8\\%" = fit_itc(itc_formula(asym), with_threshold(est_cpi, 1.8)),
              "1.9\\%" = fit_itc(itc_formula(asym), with_threshold(est_cpi, 1.9)))
print_fits(tabA4, rows_asym, "Table A4")
write_itc_table(tabA4, rows_asym, "asymmetry_results_threshold_clustered.tex",
                "ITC and the upward adjustment of the inflation target in July 2021",
                "tab:asymmetry_threshold_prechange",
                col_labels = c("$\\pi^*_t = 1.8$", "$\\pi^*_t = 1.9$"),
                extra = list("$p$-value $\\gamma^+ = \\gamma^-$" = symmetry_row(tabA4)),
                notes = paste("Target deviations before the strategy review in July 2021 are measured relative to $\\pi^*_t$, afterwards relative to 2\\%.", note_cl))

log_section("Appendix (Table A4)")
log_symmetry(tabA4, "Table A4")
pre <- filter(macrodata, Day >= as.Date("2019-01-01"), Day <= as.Date("2021-07-01"))
log_result("Months Jan 2019 - Jul 2021 with 1.8 <= pi_t <= 2 (pi_t = lagged CPI)",
           sum(pre$cpi_lag1 >= 1.8 & pre$cpi_lag1 <= 2))
log_result("Months Jan 2019 - Jul 2021 with 1.9 <= pi_t <= 2 (pi_t = lagged CPI)",
           sum(pre$cpi_lag1 >= 1.9 & pre$cpi_lag1 <= 2))
log_result("Months Jan 2019 - Jul 2021 with 1.8 <= CPI <= 2 (same month)",
           sum(pre$cpi >= 1.8 & pre$cpi <= 2))
log_result("Months Jan 2019 - Jul 2021 with 1.9 <= CPI <= 2 (same month)",
           sum(pre$cpi >= 1.9 & pre$cpi <= 2))

# Keep the fitted objects for inspection in interactive sessions
saveRDS(list(tab2 = tab2, tab3 = tab3, tab4 = tab4, tab5 = tab5, tab6a = tab6a,
             tab6b = tab6b, tab7 = tab7, tab8 = tab8, tabA1 = tabA1, tabA2 = tabA2,
             tabA4 = tabA4) |>
          lapply(function(t) lapply(t, function(f) f[c("coef", "symmetry")])),
        file.path(dir_derived, "estimation_results.rds"))
