# Asymmetric Inflation Target Credibility: replication package

Data and R code to reproduce all tables, figures and in-text results of

> Coleman, Winnie and Dieter Nautz (2025): "Asymmetric Inflation Target Credibility",
> *Journal of International Money and Finance* 157, 103382.
> <https://doi.org/10.1016/j.jimonfin.2025.103382>

## Quick start

1. Install R (tested with R 4.6.2 on macOS; any recent R version should work).
2. Clone this repository and set the working directory to the repository root.
3. Install the package versions recorded in `renv.lock`:
   ```r
   install.packages("renv")
   renv::restore()
   ```
4. Run everything:
   ```r
   source("run_all.R")
   ```
   or from a terminal: `Rscript run_all.R`.

Outputs are written to `tables/` and `figures/`. Intermediate data sets go to `derived/`, which is not tracked by git.

## Repository structure

```
asymmetric_itc/
├── run_all.R               master script: runs codes/00-04 in order
├── codes/
│   ├── 00_setup.R          packages, paths, estimation and table helpers
│   ├── 01_data_prep.R      builds the analysis data from data/
│   ├── 02_descriptives.R   Table 1, Table A3, Figure 1, sample statistics
│   ├── 03_figures.R        Figures 2, 3, 4, A1
│   └── 04_estimations.R    Tables 2-8, A1, A2, A4, numbers in text and footnotes
├── data/                   input data (see data/README.md)
├── tables/                 LaTeX tables (generated)
├── figures/                TikZ figures (generated)
├── renv.lock, renv/        package versions (renv)
├── CITATION.cff
└── LICENSE                 CC BY 4.0
```

## Where each result comes from

| Paper | Content | Script | Output |
|---|---|---|---|
| Table 1 | Personal characteristics of respondents | `02_descriptives.R` | `tables/table_personal_characteristics.tex` |
| Figure 1 | Number of responses per respondent | `02_descriptives.R` | `figures/hist_num_responses_new.tex` |
| Figure 2 | Expectations balances, Civey and EC | `03_figures.R` | `figures/eb_civey_de_ea.tex` |
| Figure 3 | C, CI and ITC (representative) | `03_figures.R` | `figures/CI_ITC_C_representative.tex` |
| Figure 4 | Inflation measures | `03_figures.R` | `figures/inflation_measures_wo_energyfood.tex` |
| Table 2 | Symmetric ITC model, inflation measures | `04_estimations.R` | `tables/symmetry_results_clustered_errors.tex` |
| Table 3 | Asymmetric ITC model (LPM, logit, 4% threshold, deflation) | `04_estimations.R` | `tables/asymmetry_results_incl4dummy.tex` |
| Table 4 | Asymmetric ITC by personal characteristics | `04_estimations.R` | `tables/asymmetry_results_demographics_clustered.tex` |
| Table 5 | Day-of-week effects | `04_estimations.R` | `tables/asymmetry_results_dow_clustered.tex` |
| Table 6 | Rising (a) and falling (b) inflation | `04_estimations.R` | `tables/asymmetry_results_deltapi_pos.tex`, `tables/asymmetry_results_deltapi_neg.tex` |
| Table 7 | Introduction of the new target (event study) | `04_estimations.R` | `tables/revision_45days_demographics.tex` |
| Table 8 | Pre-war sample, year fixed effects, unemployment | `04_estimations.R` | `tables/robustness_results.tex` |
| Table A1 | Symmetric model without repeat responses | `04_estimations.R` | `tables/symmetry_results_newest_response.tex` |
| Table A2 | Asymmetric model, inflation measures | `04_estimations.R` | `tables/asymmetry_results_clustered_errors.tex` |
| Table A3 | Survey participation during the week | `02_descriptives.R` | `tables/demo_dow.tex` |
| Table A4 | Targets of 1.8% / 1.9% before July 2021 | `04_estimations.R` | `tables/asymmetry_results_threshold_clustered.tex` |
| Figure A1 | Share of A answers by personal characteristics | `03_figures.R` | `figures/A_gender.tex`, `A_eastwest.tex`, `A_professionaleducation.tex`, `A_age.tex` |
| Text and footnotes | Sample size, repeat participants, Wald tests, LPM predictions outside [0, 1], unweighted results, event-window counts, press-release timing, months near the target | `02_descriptives.R`, `04_estimations.R` | printed to the console |

The generated tables reproduce the numbers of the paper's tables. The layout
is simpler than in the typeset paper, where the tables were formatted by hand.
Figures are TikZ code; include them with `\input{figures/<name>}` and
`\usepackage{tikz}`. The tables need `booktabs`, `amsmath` and `amssymb`.

## Data

All input data are in `data/`; see [`data/README.md`](data/README.md) for
sources, variable definitions and licences. The survey data were collected by
[Civey](https://civey.com) on behalf of the authors. Individual responses are
pseudonymised: the file contains no names, e-mail addresses, postcodes or other
direct identifiers, and only the variables used in the analysis.

## Licence

The code and data are licensed under the [Creative Commons Attribution 4.0
International License (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/).
You are free to share and adapt them provided appropriate credit is given by
citing the paper below. Third-party data (EC consumer survey, Destatis,
Eurostat) remain subject to the terms of their original providers, see
[`data/README.md`](data/README.md).

## Citation

If you use the code or data, please cite the paper (see also `CITATION.cff`):

```bibtex
@article{ColemanNautz2025,
  author  = {Coleman, Winnie and Nautz, Dieter},
  title   = {Asymmetric Inflation Target Credibility},
  journal = {Journal of International Money and Finance},
  year    = {2025},
  volume  = {157},
  pages   = {103382},
  doi     = {10.1016/j.jimonfin.2025.103382}
}
```

The survey and the credibility indicator were introduced in Coleman and Nautz
(2023), "Inflation Expectations, Inflation Target Credibility, and the COVID-19
Pandemic: Evidence from Germany", *Journal of Money, Credit and Banking* 55(7),
1937-1953, <https://doi.org/10.1111/jmcb.12998>.

## Contact

Winnie Coleman, winnie.coleman@fau.de
