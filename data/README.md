# Data

All files are comma-separated, UTF-8, with a header row. Missing values are `NA`.
Dates are `YYYY-MM-DD`.

## `civey_credibility.csv`: individual survey responses

One row per response, 250,703 responses from 142,632 participants, January 16,
2019 to November 28, 2024. Collected by Civey for the authors.

Question: *"In what range do you think the annual inflation rate will be over
the medium term?"* It will be ...

| Variable | Description |
|---|---|
| `Day` | Time stamp of the response (German time) |
| `User` | Pseudonymised participant identifier (hash provided by Civey). Links repeat responses of the same participant; contains no personal information. |
| `Response` | `A` clearly above 2%; `B` slightly above 2%; `C` (below, but) close to 2% (wording "below, but" removed in July 2021); `D` clearly below 2%; `N` do not know |
| `Age` | Age group: `18 - 29`, `30 - 39`, `40 - 49`, `50 - 64`, `65 +` |
| `Gender` | `Male`, `Female` |
| `EastWest` | Place of residence, East or West Germany, derived from the postcode by Civey |
| `ProfessionalEducation` | `Degree` (university degree), `Vocational training`, `In education`, `None` |
| `JobPosition` | `Not employed`, `Employee`, `Self-employed`, `Manager`, `Civil servant`, `Blue-collar` |
| `MaritalStatus` | `Married`, `Single`, `Divorced` |
| `EmploymentStatus` | `Employed`, `Self-employed`, `Retired`, `Not employed`, `Students` |
| `Weight` | Civey's survey weight, computed for each 45-day data window to match official socio-demographic data |

Personal characteristics come from the participant's Civey profile.

## Civey representative results (Figures 2, 3 and A1)

Daily representative results computed by Civey from the responses of the
preceding window, in per cent.

| File | Content |
|---|---|
| `civey_credibility_agg.csv` | Shares of answers `A`, `B`, `C`, `D`, `N`; `CI = C + B/2`; `ITC = C + B` (everyone) |
| `civey_credibility_gender.csv` | Same, by `Gender` |
| `civey_credibility_east.csv` | Same, by `EastWest` |
| `civey_credibility_profedu.csv` | Same, by `ProfessionalEducation` |
| `civey_credibility_age.csv` | Same, by `Age` |
| `civey_expectations_agg.csv` | Civey survey on short-term price expectations: answer shares `PP`, `P`, `E`, `M`, `MM`, `N` (EC categories: increase more rapidly, increase at the same rate, increase at a slower rate, stay about the same, fall, don't know.) and the expectations balance `EB` |

## `ec_expectations_de.csv`, `ec_expectations_ea.csv`: EC consumer survey

Monthly answer shares to question Q6 (price expectations over the next 12
months) of the European Commission's Business and Consumer Survey, not
seasonally adjusted, for Germany and the euro area, with the expectations
balance `EB` (same answer categories as above). The date is the last day of
the month.

Source: European Commission, DG ECFIN, Business and Consumer Surveys,
<https://economy-finance.ec.europa.eu/economic-forecast-and-surveys/business-and-consumer-surveys_en>.

## `macrodata.csv`: monthly macroeconomic data

The date is the first day of the reference month. All rates in per cent.

| Variable | Description |
|---|---|
| `cpi` | German consumer price index (CPI), annual rate of change |
| `hicp_ea` | Euro area HICP, annual rate of change |
| `cpi_avg` | Average of `cpi` over the past 12 months |
| `cpi_core` | German CPI excluding food and energy, annual rate of change |
| `unemp_rate` | German unemployment rate |

Sources: Federal Statistical Office of Germany (Destatis) for the CPI series,
Eurostat for the HICP,
Bundesagentur fuer Arbeit, for the unemployment rate.

In the regressions, every series enters with a one-month lag (`pi_t` = inflation
rate of the month before the response).
