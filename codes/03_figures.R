# =============================================================================
# 03_figures.R
# Figure 2   Expectations balances from Civey and the EC's consumer survey
# Figure 3   The credibility of the ECB's inflation target
# Figure 4   Inflation measures
# Figure A1  Share of "clearly above 2%" (A) responses by personal characteristics
# (Figure 1 is produced in 02_descriptives.R.)
# All figures are written as TikZ code to figures/ and are \input in the paper.
# =============================================================================

theme_paper <- theme_few() +
  theme(
    text = element_text(size = 14),
    axis.text = element_text(size = 14),
    legend.text = element_text(size = 11, margin = margin(r = 0.25, unit = "cm")),
    legend.spacing.x = unit(0.25, "cm"),
    legend.key.width = unit(1.75, "cm"),
    legend.key.height = unit(0.75, "cm"),
    legend.title = element_blank(),
    legend.position = "bottom"
  )

x_years <- scale_x_date(date_labels = "%b %Y", date_breaks = "12 months", expand = c(0, 0))

save_tikz <- function(plot, file, width = 8, height = 3.5) {
  tikz(file.path(dir_figures, file), width = width, height = height)
  print(plot)
  invisible(dev.off())
}

read_agg <- function(file) {
  read_csv(file.path(dir_data, file), show_col_types = FALSE)
}

# ---- Figure 2 ----------------------------------------------------------------
expectations <- readRDS(file.path(dir_derived, "expectations.rds"))

fig2 <- expectations |>
  pivot_longer(c(EB_EC_DE, EB_EC_EA, EB), names_to = "series") |>
  mutate(series = factor(series, levels = c("EB_EC_DE", "EB_EC_EA", "EB"))) |>
  ggplot(aes(x = Day, y = value, colour = series)) +
  geom_line(linewidth = 0.75, na.rm = TRUE) +
  x_years +
  scale_y_continuous(limits = c(0, 100)) +
  scale_colour_manual(
    values = c(EB_EC_DE = cbPalette[["blue"]], EB_EC_EA = cbPalette[["paleblue"]],
               EB = cbPalette[["orange"]]),
    labels = c(EB_EC_DE = "EC Expectations Balance (DE)",
               EB_EC_EA = "EC Expectations Balance (EA)",
               EB = "Civey Expectations Balance")
  ) +
  guides(colour = guide_legend(nrow = 2, ncol = 2)) +
  labs(x = NULL, y = NULL) +
  theme_paper

save_tikz(fig2, "eb_civey_de_ea.tex")

# ---- Figure 3 ----------------------------------------------------------------
civey_agg <- read_agg("civey_credibility_agg.csv")

fig3 <- civey_agg |>
  pivot_longer(c(ITC, CI, C), names_to = "series") |>
  mutate(series = factor(series, levels = c("ITC", "CI", "C"))) |>
  ggplot(aes(x = Day, y = value, colour = series)) +
  geom_line(linewidth = 0.75, na.rm = TRUE) +
  x_years +
  scale_colour_manual(values = c(ITC = cbPalette[["black"]], CI = cbPalette[["orange"]],
                                 C = cbPalette[["lightblue"]])) +
  labs(x = NULL, y = NULL) +
  theme_paper

save_tikz(fig3, "CI_ITC_C_representative.tex")

# ---- Figure 4 ----------------------------------------------------------------
macro <- read_csv(file.path(dir_data, "macrodata.csv"), show_col_types = FALSE) |>
  filter(Day >= as.Date("2019-01-01"), Day <= as.Date("2024-11-30")) |>
  pivot_longer(c(cpi, hicp_ea, cpi_core, cpi_avg), names_to = "series") |>
  mutate(series = factor(series, levels = c("cpi", "hicp_ea", "cpi_core", "cpi_avg")))

infl_labels <- c(cpi = "Headline", hicp_ea = "Euro area", cpi_core = "Core",
                 cpi_avg = "Average headline")

fig4 <- ggplot(macro, aes(x = Day, y = value, colour = series, shape = series)) +
  geom_line(linewidth = 0.75) +
  geom_point(size = 2) +
  geom_hline(yintercept = 2, colour = "gray50", alpha = 0.8,
             linetype = "longdash", linewidth = 0.5) +
  scale_x_date(date_labels = "%b %y", date_breaks = "6 months", expand = c(0, -1)) +
  scale_y_continuous(breaks = -1:12) +
  scale_colour_manual(values = c(cpi = cbPalette[["orange"]], hicp_ea = cbPalette[["pink"]],
                                 cpi_core = cbPalette[["yellow"]],
                                 cpi_avg = cbPalette[["brightyellow"]]),
                      labels = infl_labels) +
  scale_shape_manual(values = c(cpi = 1, hicp_ea = 2, cpi_core = 0, cpi_avg = 4),
                     labels = infl_labels) +
  labs(x = NULL, y = NULL) +
  theme_paper

save_tikz(fig4, "inflation_measures_wo_energyfood.tex", height = 4)

# ---- Figure A1 ---------------------------------------------------------------
plot_A <- function(d, group, values, labels) {
  ggplot(d, aes(x = Day, y = A, colour = .data[[group]])) +
    geom_line(linewidth = 0.75, na.rm = TRUE) +
    x_years +
    scale_y_continuous(limits = c(0, 100)) +
    scale_colour_manual(values = values, labels = labels) +
    labs(x = NULL, y = NULL) +
    theme_paper
}
# Colours and labels are matched by name: the first group in orange, the
# comparison group in blue.
two_cols <- function(first, second) setNames(unname(cbPalette[c("orange", "blue")]), c(first, second))

# (a) Gender, (b) Location
save_tikz(plot_A(read_agg("civey_credibility_gender.csv"), "Gender",
                 two_cols("Female", "Male"), c(Female = "Female", Male = "Male")),
          "A_gender.tex", height = 2.5)
save_tikz(plot_A(read_agg("civey_credibility_east.csv"), "EastWest",
                 two_cols("East", "West"), c(East = "East", West = "West")),
          "A_eastwest.tex", height = 2.5)

# (c) Education: respondents with a college degree vs. everyone
edu <- bind_rows(
  read_agg("civey_credibility_profedu.csv") |>
    filter(ProfessionalEducation == "Degree") |>
    transmute(Day, A, group = "college"),
  civey_agg |> transmute(Day, A, group = "agg")
)
save_tikz(plot_A(edu, "group", two_cols("college", "agg"),
                 c(college = "College", agg = "Everyone")),
          "A_professionaleducation.tex", height = 2.5)

# (d) Age: simple average of the age groups 50-64 and 65+ vs. everyone
age <- bind_rows(
  read_agg("civey_credibility_age.csv") |>
    filter(Age %in% c("50 - 64", "65 +")) |>
    group_by(Day) |>
    summarise(A = mean(A, na.rm = TRUE)) |>
    mutate(group = "above50"),
  civey_agg |> transmute(Day, A, group = "agg")
)
save_tikz(plot_A(age, "group", two_cols("above50", "agg"),
                 c(above50 = "Above 50", agg = "Everyone")),
          "A_age.tex", height = 2.5)
