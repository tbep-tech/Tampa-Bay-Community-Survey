library(tidyverse)
library(survey)


################## CREATE FUNCTIONS FOR LESS REPETITIVE ANALYSES ##################

# Create function that formats a confidence interval as "lower – upper"
fmt_ci <- function(lower, upper, digits = 1) {
  sprintf(paste0("%.", digits, "f – %.", digits, "f"), lower, upper)
}

# Create a function that compares the weighted % in each category between years,
# plus any combined categories, plus a test of the overall distribution.
#   dataweighted:     the survey design
#   var:     name of a categorical variable, in quotes
#   levels:  category order for the table (optional)
#   combine: named list of categories to group, e.g.
#            list("Agree or Strongly agree" = c("Agree", "Strongly agree"))
compare_categories <- function(dataweighted, var, levels = NULL, combine = list()) {
  # Keep only respondents who answered this question
  x  <- dataweighted$variables[[var]]
  dv <- dataweighted[!is.na(x) & x != "", ]
  x  <- as.character(dv$variables[[var]])
  if (is.null(levels)) levels <- sort(unique(x))
  groups <- c(setNames(as.list(levels), levels), combine)
  n <- table(dv$variables$WAVE)
  # One row per category (and per combined group)
  category_rows <- imap_dfr(groups, function(vals, label) {
    dv$variables$ind_ <- as.numeric(x %in% vals)   # 1 = in this category, 0 = not
    est <- as.data.frame(svyby(~ind_, ~WAVE, dv, svyciprop, vartype = "ci"))
    e24 <- est[est$WAVE == "2024", ]
    e26 <- est[est$WAVE == "2026", ]
    tt  <- svyttest(ind_ ~ WAVE, design = dv)
    tibble(Row          = if (label %in% names(combine)) "Combined" else "Category",
           Category     = label,
           n_2024       = n[["2024"]],
           pct_2024     = round(100 * e24$ind_, 2),
           ci_low_2024  = round(100 * e24$ci_l, 2),
           ci_high_2024 = round(100 * e24$ci_u, 2),
           n_2026       = n[["2026"]],
           pct_2026     = round(100 * e26$ind_, 2),
           ci_low_2026  = round(100 * e26$ci_l, 2),
           ci_high_2026 = round(100 * e26$ci_u, 2),
           diff_pts     = round(100 * unname(tt$estimate), 2),
           diff_ci_low  = round(100 * tt$conf.int[1], 2),
           diff_ci_high = round(100 * tt$conf.int[2], 2),
           p_value      = round(tt$p.value, 3))
  })
  # Test of whether the whole distribution shifted between years
  chi <- svychisq(as.formula(paste0("~", var, " + WAVE")), dv)
  overall_row <- tibble(Row      = "Overall",
                        Category = "All categories (distribution)",
                        n_2024   = n[["2024"]],
                        n_2026   = n[["2026"]],
                        p_value  = round(chi$p.value, 3))
  bind_rows(category_rows, overall_row) %>%
    mutate(Variable = var, .before = 1)
}


# Create a function that compares weighted means between years for one or more variables.
#   dataweighted:  the survey design
#   vars: one or more numeric variable names, in quotes
compare_means <- function(dataweighted, vars) {
  map_dfr(vars, function(v) {
    # Keep only respondents who answered this question
    dv <- dataweighted[!is.na(dataweighted$variables[[v]]), ]
    f  <- as.formula(paste0("~", v))
    est <- svyby(f, ~WAVE, dv, svymean)
    ci  <- confint(est)
    tt  <- svyttest(as.formula(paste0(v, " ~ WAVE")), design = dv)
    sd_pooled <- sqrt(as.numeric(coef(svyvar(f, dv)))[1])
    n <- table(dv$variables$WAVE)
    tibble(Variable     = v,
           n_2024       = n[["2024"]],
           mean_2024    = round(coef(est)[["2024"]], 2),
           ci_low_2024  = round(ci["2024", 1], 2),
           ci_high_2024 = round(ci["2024", 2], 2),
           n_2026       = n[["2026"]],
           mean_2026    = round(coef(est)[["2026"]], 2),
           ci_low_2026  = round(ci["2026", 1], 2),
           ci_high_2026 = round(ci["2026", 2], 2),
           diff         = round(unname(tt$estimate), 2),
           diff_ci_low  = round(tt$conf.int[1], 2),
           diff_ci_high = round(tt$conf.int[2], 2),
           p_value      = round(tt$p.value, 3),
           effect_size  = round(unname(tt$estimate) / sd_pooled, 2))
  })
}


################## DATA PREP ##################

quant <- read.csv("tbcs-trends/temporal_data/tbcs_quant_2024-2026.csv") %>%
  mutate(WAVE = factor(WAVE))
#qual <- read.csv("tbcs-trends/temporal_data/tbcs_qual_2024-2026.csv") %>%
#  mutate(WAVE = factor(WAVE))

dataweighted <- svydesign(ids = ~1, data = quant, weights = ~WEIGHT)


################## DATA PREP ##################

# Example 1: eco-anxiety categories
ecoanx_table <- compare_categories(
  dataweighted, "ECOANXIETY_CAT",
  levels  = c("Low", "Mild", "Moderate", "Severe"),
  combine = list("Moderate or Severe" = c("Moderate", "Severe")))
ecoanx_table

# Example 2: nature relatedness
nr_table <- compare_means(dataweighted, "NRELATEDNESS")
nr_table



