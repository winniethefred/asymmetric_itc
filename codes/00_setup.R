# =============================================================================
# 00_setup.R
# Packages, paths and helper functions shared by all scripts.
#
# Coleman, W. and Nautz, D. (2025): "Asymmetric Inflation Target Credibility",
# Journal of International Money and Finance 157, 103382.
# =============================================================================

options(scipen = 999, dplyr.summarise.inform = FALSE)
invisible(Sys.setlocale("LC_TIME", "C"))  # English month and weekday names

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(ggthemes)
  library(tikzDevice)
  library(sandwich)
  library(lmtest)
  library(marginaleffects)
})

# ---- Paths ------------------------------------------------------------------
# All paths are relative to the repository root (see run_all.R).
dir_data    <- "data"
dir_derived <- "derived"
dir_tables  <- "tables"
dir_figures <- "figures"
for (d in c(dir_derived, dir_tables, dir_figures)) {
  dir.create(d, showWarnings = FALSE)
}

# ---- Numbers quoted in the paper's text and footnotes (printed to console) ---
log_result <- function(label, value) {
  cat(sprintf("%-75s %s", label, format(value, big.mark = ",")), "\n")
}

log_section <- function(title) {
  cat(paste0("\n## ", title), "\n")
}

# ---- Colour palette (colour-blind friendly) ----------------------------------
cbPalette <- c(
  gray = "#999999", yellow = "#E69F00", lightblue = "#56B4E9",
  brightgreen = "#009E73", brightyellow = "#F0E442", blue = "#0072B2",
  orange = "#D55E00", pink = "#CC79A7", black = "#000000",
  paleblue = "#88CCEE"
)

latex_percent <- function(x) paste0(formatC(100 * x, format = "f", digits = 1), "\\%")

# ---- Estimation helpers -----------------------------------------------------
# All ITC regressions are weighted linear probability models with standard
# errors clustered at the monthly level (HC0, sandwich::vcovCL defaults).
#
# fit_itc() returns a list with the fitted model, the coefficient table with
# clustered standard errors and, if both deviation terms are in the model, a
# Wald test of symmetry (gamma^+ = gamma^-).

fit_itc <- function(formula, data, cluster = ~year_month, family = NULL) {
  if (is.null(family)) {
    model <- lm(formula, data = data, weights = Weight)
  } else {
    model <- suppressWarnings(  # non-integer weights in a binomial glm
      glm(formula, data = data, weights = Weight, family = family)
    )
  }
  if (is.null(cluster)) {
    vc <- vcovCL(model, type = "HC0", cluster = NULL)
  } else {
    # Pass the cluster variable as a vector (rows used in the estimation)
    cl <- data[[all.vars(cluster)]]
    if (!is.null(model$na.action)) cl <- cl[-model$na.action]
    vc <- vcovCL(model, type = "HC0", cluster = cl)
  }
  ct <- coeftest(model, vcov. = vc, df = model$df.residual)
  out <- list(model = model, vcov = vc, coef = ct)
  if (all(c("pi_measure_pos", "pi_measure_neg") %in% names(coef(model)))) {
    out$symmetry <- wald_test(model, vc, c(pi_measure_pos = 1, pi_measure_neg = -1))
  }
  out
}

# Wald test of H0: sum_k r_k * beta_k = 0 (one restriction) using a given vcov.
# Equivalent to car::linearHypothesis(model, ..., vcov. = vc) with test = "F".
wald_test <- function(model, vc, r) {
  b <- coef(model)[names(r)]
  est <- sum(r * b)
  se <- sqrt(drop(t(r) %*% vc[names(r), names(r)] %*% r))
  f <- (est / se)^2
  df2 <- if (inherits(model, "glm")) Inf else model$df.residual
  p <- if (is.finite(df2)) pf(f, 1, df2, lower.tail = FALSE) else pchisq(f, 1, lower.tail = FALSE)
  c(estimate = est, F = f, p.value = p)
}

r2_pct <- function(fit) {
  m <- fit$model
  if (inherits(m, "glm")) {
    # McFadden's pseudo R^2
    100 * (1 - m$deviance / m$null.deviance)
  } else {
    100 * summary(m)$r.squared
  }
}

# ---- LaTeX table writer -------------------------------------------------------
# Writes a booktabs table that mirrors the layout of the tables in the paper:
# coefficients with clustered standard errors in parentheses below, bold font
# for significance at the 1% level and stars for the 5% and 10% levels.
#
# fits:  named list of fit_itc() results (one per column) or, for the logit
#        column, a list(coef = <matrix with Estimate, Std. Error, p>) element.
# rows:  named character vector, names = coefficient names, values = labels.
# extra: named list of character vectors with additional rows (one entry per
#        column), e.g. list("Obs. (months) pi < 2" = c("94,911 (28)", "", ...)).

fmt_num <- function(x, digits = 3) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

cell <- function(est, se, p) {
  if (is.na(est)) return("")
  e <- fmt_num(est)
  if (p < 0.01) e <- paste0("\\mathbf{", e, "}")
  stars <- if (p < 0.01) "" else if (p < 0.05) "^{**}" else if (p < 0.1) "^{*}" else ""
  sprintf("$\\underset{(%s)}{%s}%s$", fmt_num(se), e, stars)
}

get_coef <- function(fit, term) {
  ct <- fit$coef
  if (!term %in% rownames(ct)) return(c(NA, NA, NA))
  unname(ct[term, c(1, 2, ncol(ct))])
}

write_itc_table <- function(fits, rows, file, caption, label,
                            col_labels = names(fits), extra = list(),
                            notes = NULL, show_r2 = TRUE) {
  n <- length(fits)
  header <- paste0(" & ", paste(col_labels, collapse = " & "), " \\\\")
  body <- vapply(names(rows), function(term) {
    cells <- vapply(fits, function(f) {
      x <- get_coef(f, term)
      cell(x[1], x[2], x[3])
    }, character(1))
    paste0(rows[[term]], " & ", paste(cells, collapse = " & "), " \\\\[2mm]")
  }, character(1))
  stats <- c()
  if (show_r2) {
    r2 <- vapply(fits, function(f) if (is.null(f$model)) "" else fmt_num(r2_pct(f), 1), character(1))
    stats <- c(stats, paste0("$R^2$ (\\%) & ", paste(r2, collapse = " & "), " \\\\"))
  }
  obs <- vapply(fits, function(f) if (is.null(f$model)) "" else format(nobs(f$model), big.mark = ","), character(1))
  stats <- c(stats, paste0("Obs. & ", paste(obs, collapse = " & "), " \\\\"))
  for (nm in names(extra)) {
    stats <- c(stats, paste0(nm, " & ", paste(extra[[nm]], collapse = " & "), " \\\\"))
  }
  tex <- c(
    "% Generated by the replication code of Coleman and Nautz (2025). Do not edit by hand.",
    "\\begin{table}[htbp]",
    "\\centering",
    sprintf("\\caption{%s}\\label{%s}", caption, label),
    sprintf("\\begin{tabular}{l%s}", strrep("c", n)),
    "\\toprule",
    header,
    "\\midrule",
    body,
    "\\midrule",
    stats,
    "\\bottomrule",
    "\\end{tabular}",
    if (!is.null(notes)) sprintf("\\par\\smallskip\\begin{minipage}{0.95\\linewidth}\\footnotesize Note. %s\\end{minipage}", notes),
    "\\end{table}"
  )
  writeLines(tex, file.path(dir_tables, file))
  invisible(tex)
}

# Plain-text version of a set of fits for the console.
print_fits <- function(fits, rows, title) {
  terms <- names(rows)
  tab <- sapply(fits, function(f) {
    vapply(terms, function(t) {
      x <- get_coef(f, t)
      if (is.na(x[1])) "" else sprintf("%7.3f (%5.3f)%s", x[1], x[2],
        if (x[3] < 0.01) "***" else if (x[3] < 0.05) "** " else if (x[3] < 0.1) "*  " else "   ")
    }, character(1))
  })
  tab <- rbind(tab,
    "R2 (%)" = vapply(fits, function(f) if (is.null(f$model)) "" else fmt_num(r2_pct(f), 1), character(1)),
    "Obs." = vapply(fits, function(f) if (is.null(f$model)) "" else format(nobs(f$model), big.mark = ","), character(1)))
  rownames(tab)[seq_along(terms)] <- unname(rows)
  cat("\n====", title, "====\n")
  print(noquote(tab))
  invisible(tab)
}
