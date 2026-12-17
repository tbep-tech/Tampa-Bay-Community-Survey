library(tidyverse)
library(survey)


################## PUBLIC AUDIENCE ##################


################## * CREATE FUNCTIONS FOR LESS REPETITIVE ANALYSES ##################

# Create function that formats a confidence interval as "lower – upper"
fmt_ci <- function(lower, upper, digits = 1) {
  sprintf(paste0("%.", digits, "f – %.", digits, "f"), lower, upper)
}

# Create a function that compares the weighted % in each category between years,
# plus any combined categories, plus a test of the overall distribution.
#   qualweighted:     the survey design
#   var:     name of a categorical variable, in quotes
#   levels:  category order for the table (optional)
#   combine: named list of categories to group, e.g.
#            list("Agree or Strongly agree" = c("Agree", "Strongly agree"))
compare_categories <- function(qualweighted, var, levels = NULL, combine = list()) {
  # Keep only respondents who answered this question
  x  <- qualweighted$variables[[var]]
  dv <- qualweighted[!is.na(x) & x != "", ]
  x  <- as.character(dv$variables[[var]])
  if (is.null(levels)) levels <- sort(unique(x))
  groups <- c(setNames(as.list(levels), levels), combine)
  n <- table(dv$variables$WAVE)
  # One row per category (and per combined group)
  category_rows <- imap_dfr(groups, function(vals, label) {
    dv$variables$ind_ <- as.numeric(x %in% vals)   # 1 = in this category, 0 = not
    est <- as.data.frame(svyby(~ind_, ~WAVE, dv, svyciprop, vartype = "ci", method = "beta"))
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
compare_categories_quant <- function(quantweighted, var, levels = NULL, combine = list()) {
  # Keep only respondents who answered this question
  x  <- quantweighted$variables[[var]]
  dv <- quantweighted[!is.na(x) & x != "", ]
  x  <- as.character(dv$variables[[var]])
  if (is.null(levels)) levels <- sort(unique(x))
  groups <- c(setNames(as.list(levels), levels), combine)
  n <- table(dv$variables$WAVE)
  # One row per category (and per combined group)
  category_rows <- imap_dfr(groups, function(vals, label) {
    dv$variables$ind_ <- as.numeric(x %in% vals)   # 1 = in this category, 0 = not
    est <- as.data.frame(svyby(~ind_, ~WAVE, dv, svyciprop, vartype = "ci", method = "beta"))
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

# Compares the weighted % coded 1 between 2024 and 2026, for one or more 1/0 columns.
#   qualweighted:    the survey design
#   vars:   one or more 1/0 column names, in quotes
#   labels: display names for the table (optional; defaults to the column names)
#   adjust: add Benjamini-Hochberg adjusted p-values when testing several columns
compare_indicators <- function(qualweighted, vars, labels = vars, adjust = TRUE) {
  out <- map2_dfr(vars, labels, function(v, label) {
    # Keep only respondents who answered this question
    dv <- qualweighted[!is.na(qualweighted$variables[[v]]), ]
    dv$variables$ind_ <- as.numeric(dv$variables[[v]])
    n <- table(dv$variables$WAVE)
    est <- as.data.frame(svyby(~ind_, ~WAVE, dv, svyciprop, vartype = "ci", method = "beta"))
    e24 <- est[est$WAVE == "2024", ]
    e26 <- est[est$WAVE == "2026", ]
    tt  <- svyttest(ind_ ~ WAVE, design = dv)
    tibble(Variable     = v,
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
           p_raw        = tt$p.value)
  })
  out <- out %>% mutate(p_value = round(p_raw, 3))
  if (adjust && nrow(out) > 1) {
    out <- out %>% mutate(p_adj = round(p.adjust(p_raw, method = "BH"), 3))
  }
  select(out, -p_raw)
}

# Create a function that compares weighted means between years for one or more variables.
#   quantweighted:  the survey design
#   vars: one or more numeric variable names, in quotes
compare_means <- function(quantweighted, vars) {
  map_dfr(vars, function(v) {
    # Keep only respondents who answered this question
    dv <- quantweighted[!is.na(quantweighted$variables[[v]]), ]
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


################## * DATA PREP ##################

quant <- read.csv("tbcs-trends/temporal_data/tbcs_quant_2024-2026.csv") %>%
  mutate(WAVE = factor(WAVE)) %>%
  mutate(across(where(is.character), ~ na_if(trimws(.x), "")))
qual <- read.csv("tbcs-trends/temporal_data/tbcs_qual_2024-2026.csv") %>%
  mutate(WAVE = factor(WAVE)) %>%
  mutate(across(where(is.character), ~ na_if(trimws(.x), "")))

### Add indicator fields for responses with more than one answer allowed
qual$SGLOSS_BOAT <- ifelse(is.na(qual$KNOWLEDGE_SGLOSS), NA, ifelse(grepl("propeller", qual$KNOWLEDGE_SGLOSS), 1, 0))
qual$SGLOSS_TEMP <- ifelse(is.na(qual$KNOWLEDGE_SGLOSS), NA, ifelse(grepl("ocean", qual$KNOWLEDGE_SGLOSS), 1, 0))
qual$SGLOSS_MICR <- ifelse(is.na(qual$KNOWLEDGE_SGLOSS), NA, ifelse(grepl("Microplastics", qual$KNOWLEDGE_SGLOSS), 1, 0))
qual$SGLOSS_NUTR <- ifelse(is.na(qual$KNOWLEDGE_SGLOSS), NA, ifelse(grepl("Nutrient", qual$KNOWLEDGE_SGLOSS), 1, 0))

### Add "correct answer" indicator fields for knowledge questions that:
#  - Can change correct answers over time
#  - Have more than 1 correct answer
qual$WQTRND_CORRECT <- ifelse(is.na(qual$KNOWLEDGE_WQTRND), NA,
                              ifelse(qual$WAVE == "2024" & qual$KNOWLEDGE_WQTRND == "Improved", 1,
                                     ifelse(qual$WAVE == "2026" & qual$KNOWLEDGE_WQTRND == "Remained about the same", 1, 0)))
qual$SGLOSS_CORRECT <- ifelse(is.na(qual$KNOWLEDGE_SGLOSS), NA, 
                                   ifelse(qual$SGLOSS_BOAT == 1 & qual$SGLOSS_NUTR == 1 & qual$SGLOSS_TEMP == 0 & qual$SGLOSS_MICR == 0, 1, 0))


### Create composite behavior metrics that aren't in the data fields
# Reverse code behaviors so they measure pro-environmental tendencies
quant$BEHAVIOR_FERTLZ.R <- ifelse(is.na(quant$BEHAVIOR_FERTLZ), NA, 
                                      ifelse(quant$BEHAVIOR_FERTLZ == 0, 4,
                                             ifelse(quant$BEHAVIOR_FERTLZ == 1, 3,
                                                    ifelse(quant$BEHAVIOR_FERTLZ == 2, 2,
                                                           ifelse(quant$BEHAVIOR_FERTLZ == 3, 1,
                                                                  ifelse(quant$BEHAVIOR_FERTLZ == 4, 0,NA))))))
quant$BEHAVIOR_WATER.R <- ifelse(is.na(quant$BEHAVIOR_WATER), NA, 
                                     ifelse(quant$BEHAVIOR_WATER == 0, 4,
                                            ifelse(quant$BEHAVIOR_WATER == 1, 3,
                                                   ifelse(quant$BEHAVIOR_WATER == 2, 2,
                                                          ifelse(quant$BEHAVIOR_WATER == 3, 1,
                                                                 ifelse(quant$BEHAVIOR_WATER == 4, 0,NA))))))
quant$BEHAVIOR_CLPPNG.R <- ifelse(is.na(quant$BEHAVIOR_CLPPNG), NA, 
                                      ifelse(quant$BEHAVIOR_CLPPNG == 0, 4,
                                             ifelse(quant$BEHAVIOR_CLPPNG == 1, 3,
                                                    ifelse(quant$BEHAVIOR_CLPPNG == 2, 2,
                                                           ifelse(quant$BEHAVIOR_CLPPNG == 3, 1,
                                                                  ifelse(quant$BEHAVIOR_CLPPNG == 4, 0,NA))))))
quant$BEHAVIOR_GRNINF2 <- quant$BEHAVIOR_GRNINF
quant$BEHAVIOR_NODRIV2 <- quant$BEHAVIOR_NODRIV
quant$BEHAVIOR_RECYCL2 <- quant$BEHAVIOR_RECYCL
quant$BEHAVIOR_PLNTFF2 <- quant$BEHAVIOR_PLNTFF
quant$BEHAVIOR_RESTOR2 <- quant$BEHAVIOR_RESTOR

quant <- quant %>%
  mutate(BEHAVIOR_GENPEB = apply(quant[,210:213], MARGIN = 1, FUN = mean, na.rm = TRUE),
         BEHAVIOR_GENPEB = na_if(BEHAVIOR_GENPEB, -Inf),
         BEHAVIOR_GENPEB = ifelse(BEHAVIOR_GENPEB=="NaN",NA,BEHAVIOR_GENPEB),
         BEHAVIOR_HOWPEB = apply(quant[,206:209], MARGIN = 1, FUN = mean, na.rm = TRUE),
         BEHAVIOR_HOWPEB = na_if(BEHAVIOR_HOWPEB, -Inf),
         BEHAVIOR_HOWPEB = ifelse(BEHAVIOR_HOWPEB=="NaN",NA,BEHAVIOR_HOWPEB))


### Create weighted survey design needed for package analyses
quantweighted <- svydesign(ids = ~1, data = quant, weights = ~WEIGHT)
qualweighted <- svydesign(ids = ~1, data = qual, weights = ~WEIGHT)



################## * CONTINUOUS (ONLY) METRICS ##################

### Knowledge Score
table_KNOWLEDGE_SCORE <- compare_means(quantweighted, "KNOWLEDGE_SCORE")

### Knowledge Grade
table_KNOWLEDGE_SCORE_Pct <- compare_means(quantweighted, "KNOWLEDGE_SCORE_Pct")

### Confidence - Water Quality Trends
table_KNOWLEDGE_WQTRND_C <- compare_means(quantweighted, "KNOWLEDGE_WQTRND_C")

### Confidence - Water Quality Stressors
table_KNOWLEDGE_NUTRNT_C <- compare_means(quantweighted, "KNOWLEDGE_NUTRNT_C")

### Confidence - Sources of Nutrient Pollution
table_KNOWLEDGE_SOURCE_C <- compare_means(quantweighted, "KNOWLEDGE_SOURCE_C")

### Confidence - Fertilizer Application
table_KNOWLEDGE_FRTSSN_C <- compare_means(quantweighted, "KNOWLEDGE_FRTSSN_C")

### Confidence - Causes of Seagrass Loss
table_KNOWLEDGE_SGLOSS_C <- compare_means(quantweighted, "KNOWLEDGE_SGLOSS_C")

### Active Nature Engagement - Count
table_ACTIVE_COUNT <- compare_means(quantweighted, "ACTIVE_COUNT")

### Active Nature Engagement - Frequency
table_ACTIVE_AVG <- compare_means(quantweighted, "ACTIVE_AVG")

### Passive Nature Engagement - Count
table_PASSIVE_COUNT <- compare_means(quantweighted, "PASSIVE_COUNT")

### Passive Nature Engagement - Frequency
table_PASSIVE_AVG <- compare_means(quantweighted, "PASSIVE_AVG")

### Nature-based Attractions - Count
table_ATTRACT_COUNT <- compare_means(quantweighted, "ATTRACT_COUNT")

### Nature-based Attractions - Frequency
table_ATTRACT_AVG <- compare_means(quantweighted, "ATTRACT_AVG")

### General PEB Score
table_BEHAVIOR_GENPEB <- compare_means(quantweighted, "BEHAVIOR_GENPEB")

### Homeowner PEB Score
table_BEHAVIOR_HOWPEB <- compare_means(quantweighted, "BEHAVIOR_HOWPEB")

### Environmental Priorities
table_PRIORITY_ENVIRON <- compare_means(quantweighted, "PRIORITY_ENVIRON")

### Economic Priorities
table_PRIORITY_ECONOMY <- compare_means(quantweighted, "PRIORITY_ECONOMY")

### Infrastructure Priorities
table_PRIORITY_INFRAST <- compare_means(quantweighted, "PRIORITY_INFRAST")

### Social Services Priorities
table_PRIORITY_SOCSERV <- compare_means(quantweighted, "PRIORITY_SOCSERV")

### Place Identity
table_PIDENTITY <- compare_means(quantweighted, "PIDENTITY")

### Nature Relatedness
table_NRELATEDNESS <- compare_means(quantweighted, "NRELATEDNESS")

### Hope Pathways - Self Efficacy
table_HOPEPATH_SELFEFF <- compare_means(quantweighted, "HOPEPATH_SELFEFF")

### Hope Pathways - Response Efficacy
table_HOPEPATH_RESPEFF <- compare_means(quantweighted, "HOPEPATH_RESPEFF")

### Solastalgia
table_SOLASTALGIA <- compare_means(quantweighted, "SOLASTALGIA")

### Environmental Justice
table_JUSTICE <- compare_means(quantweighted, "JUSTICE")

### Subjective Wellbeing
table_SWELLBEING <- compare_means(quantweighted, "SWELLBEING")

### Eco-anxiety Score
table_ECOANXIETY_SCORE <- compare_means(quantweighted, "ECOANXIETY_SCORE")





################## * FREQUENCY (ONLY) METRICS ##################

### Knowledge - Water Quality Trends
table_KNOWLEDGE_WQTRND <- compare_categories(
  qualweighted, "KNOWLEDGE_WQTRND",
  levels  = c("Declined", "Remained about the same", "Improved"))
table_KNOWLEDGE_WQTRND_CORRECT <- compare_indicators(
  qualweighted, "WQTRND_CORRECT", "Correct answer")

### Knowledge - Water Quality Stressors
table_KNOWLEDGE_NUTRNT <- compare_categories(
  qualweighted, "KNOWLEDGE_NUTRNT",
  levels  = c("Carbon", "Nitrogen", "Phosphorus", "Silica"))

### Knowledge - Sources of Nutrient Pollution
table_KNOWLEDGE_SOURCE <- compare_categories(
  qualweighted, "KNOWLEDGE_SOURCE",
  levels  = c("Industrial discharges into the bay", "Stormwater runoff", "Vehicle emissions", "Wastewater"))

### Knowledge - Fertilizer Application
table_KNOWLEDGE_FRTSSN <- compare_categories(
  qualweighted, "KNOWLEDGE_FRTSSN",
  levels  = c("Spring (March - May)", "Summer (June - September)", "Fall (October - November)", "Winter (December - February)"))

### Knowledge - Causes of Seagrass Loss
table_KNOWLEDGE_SGLOSS <- compare_indicators(
  qualweighted, 
  vars   = c("SGLOSS_BOAT", "SGLOSS_TEMP", "SGLOSS_MICR", "SGLOSS_NUTR", "SGLOSS_CORRECT"),
  labels = c("Boat propeller blades", "Increased ocean temperature", "Microplastics",
             "Nutrient pollution", "Fully correct"))

### Sources of Information
table_SOURCES <- compare_indicators(
  qualweighted,
  vars   = c("INFO_TV", "INFO_RADIO", "INFO_PERIOD", "INFO_SOCIAL", "INFO_MAILE",
             "INFO_GOV", "INFO_NGO", "INFO_PUBLIC", "INFO_WORD", "INFO_OWN"),
  labels = c("Television", "Radio", "Periodicals", "Social media", "Mail or email",
             "Government", "Nonprofits", "Public meetings", "Word of mouth", "Own observations"))

### Behavior - Fertilize in Summer
table_FERTLZ_SUMMER <- compare_indicators(
  qualweighted, "FERTLZ_SUMMER", "Fertilize in Summer")

### Group Involvement - Environmental Group
table_GROUP_ENVPRT <- compare_categories(
  qualweighted, "GROUP_ENVPRT",
  levels  = c("No, not involved", "Yes, a little involved", "Yes, very involved"),
  combine = list("Involved" = c("Yes, a little involved", "Yes, very involved")))

### Eco-anxiety Symptoms
table_ECOANXIETY_CAT <- compare_categories_quant(
  quantweighted, "ECOANXIETY_CAT",
  levels  = c("Low", "Mild", "Moderate", "Severe"),
  combine = list("Moderate or Severe" = c("Moderate", "Severe")))


################## * FREQUENCY & CONTINUOUS METRICS ##################

### Activities - Camping, Hiking (Active)
table_ACTIVITY_CMPHIK <- compare_means(quantweighted, "ACTIVITY_CMPHIK")
table_ACTIVITY_CMPHIK_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_CMPHIK",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Paddling, Boating (Active)
table_ACTIVITY_PADBOT <- compare_means(quantweighted, "ACTIVITY_PADBOT")
table_ACTIVITY_PADBOT_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_PADBOT",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Swimming, Diving (Active)
table_ACTIVITY_SWIMDV <- compare_means(quantweighted, "ACTIVITY_SWIMDV")
table_ACTIVITY_SWIMDV_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_SWIMDV",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Wildlife Viewing (Active)
table_ACTIVITY_BWATCH <- compare_means(quantweighted, "ACTIVITY_BWATCH")
table_ACTIVITY_BWATCH_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_BWATCH",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Gardening (Active)
table_ACTIVITY_GARDEN <- compare_means(quantweighted, "ACTIVITY_GARDEN")
table_ACTIVITY_GARDEN_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_GARDEN",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Fishing (Active)
table_ACTIVITY_FISHNG <- compare_means(quantweighted, "ACTIVITY_FISHNG")
table_ACTIVITY_FISHNG_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_FISHNG",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Exercising (Passive)
table_ACTIVITY_EXRCSO <- compare_means(quantweighted, "ACTIVITY_EXRCSO")
table_ACTIVITY_EXRCSO_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_EXRCSO",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Relaxing (Passive)
table_ACTIVITY_RELAXO <- compare_means(quantweighted, "ACTIVITY_RELAXO")
table_ACTIVITY_RELAXO_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_RELAXO",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Eating (Passive)
table_ACTIVITY_PICNIC <- compare_means(quantweighted, "ACTIVITY_PICNIC")
table_ACTIVITY_PICNIC_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_PICNIC",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Playground (Attractions)
table_ACTIVITY_PLYGND <- compare_means(quantweighted, "ACTIVITY_PLYGND")
table_ACTIVITY_PLYGND_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_PLYGND",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Zoo, Aquarium (Attractions)
table_ACTIVITY_ZOOAQU <- compare_means(quantweighted, "ACTIVITY_ZOOAQU")
table_ACTIVITY_ZOOAQU_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_ZOOAQU",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Parks (Attractions)
table_ACTIVITY_LSNPRK <- compare_means(quantweighted, "ACTIVITY_LSNPRK")
table_ACTIVITY_LSNPRK_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_LSNPRK",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Historical Sites (Attractions)
table_ACTIVITY_HSTSIT <- compare_means(quantweighted, "ACTIVITY_HSTSIT")
table_ACTIVITY_HSTSIT_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_HSTSIT",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Beach (Attractions)
table_ACTIVITY_BEACH <- compare_means(quantweighted, "ACTIVITY_BEACH")
table_ACTIVITY_BEACH_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_BEACH",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Pier (Attractions)
table_ACTIVITY_PIER <- compare_means(quantweighted, "ACTIVITY_PIER")
table_ACTIVITY_PIER_FREQ <- compare_categories(
  qualweighted, "ACTIVITY_PIER",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Driving Alternatives (General)
table_BEHAVIOR_NODRIV <- compare_means(quantweighted, "BEHAVIOR_NODRIV")
table_BEHAVIOR_NODRIV_FREQ <- compare_categories(
  qualweighted, "BEHAVIOR_NODRIV",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Recycling (General)
table_BEHAVIOR_RECYCL <- compare_means(quantweighted, "BEHAVIOR_RECYCL")
table_BEHAVIOR_RECYCL_FREQ <- compare_categories(
  qualweighted, "BEHAVIOR_RECYCL",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Native Planting (General)
table_BEHAVIOR_PLNTFF <- compare_means(quantweighted, "BEHAVIOR_PLNTFF")
table_BEHAVIOR_PLNTFF_FREQ <- compare_categories(
  qualweighted, "BEHAVIOR_PLNTFF",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Restoration (General)
table_BEHAVIOR_RESTOR <- compare_means(quantweighted, "BEHAVIOR_RESTOR")
table_BEHAVIOR_RESTOR_FREQ <- compare_categories(
  qualweighted, "BEHAVIOR_RESTOR",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Fertilizing (Homeowner)
table_BEHAVIOR_FERTLZ <- compare_means(quantweighted, "BEHAVIOR_FERTLZ")
table_BEHAVIOR_FERTLZ_FREQ <- compare_categories(
  qualweighted, "BEHAVIOR_FERTLZ",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Watering (Homeowner)
table_BEHAVIOR_WATER <- compare_means(quantweighted, "BEHAVIOR_WATER")
table_BEHAVIOR_WATER_FREQ <- compare_categories(
  qualweighted, "BEHAVIOR_WATER",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Grass Clippings (Homeowner)
table_BEHAVIOR_CLPPNG <- compare_means(quantweighted, "BEHAVIOR_CLPPNG")
table_BEHAVIOR_CLPPNG_FREQ <- compare_categories(
  qualweighted, "BEHAVIOR_CLPPNG",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Green Infrastructure (Homeowner)
table_BEHAVIOR_GRNINF <- compare_means(quantweighted, "BEHAVIOR_GRNINF")
table_BEHAVIOR_GRNINF_FREQ <- compare_categories(
  qualweighted, "BEHAVIOR_GRNINF",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Priorities - Green Space (Environmental)
table_PRIORITY_ACSNAT <- compare_means(quantweighted, "PRIORITY_ACSNAT")
table_PRIORITY_ACSNAT_FREQ <- compare_categories(
  qualweighted, "PRIORITY_ACSNAT",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Trash (Environmental)
table_PRIORITY_TRASH <- compare_means(quantweighted, "PRIORITY_TRASH")
table_PRIORITY_TRASH_FREQ <- compare_categories(
  qualweighted, "PRIORITY_TRASH",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Air Quality (Environmental)
table_PRIORITY_AIRQTY <- compare_means(quantweighted, "PRIORITY_AIRQTY")
table_PRIORITY_AIRQTY_FREQ <- compare_categories(
  qualweighted, "PRIORITY_AIRQTY",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Water Quality (Environmental)
table_PRIORITY_WTRQTY <- compare_means(quantweighted, "PRIORITY_WTRQTY")
table_PRIORITY_WTRQTY_FREQ <- compare_categories(
  qualweighted, "PRIORITY_WTRQTY",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Number of Jobs (Economic)
table_PRIORITY_JOBINC <- compare_means(quantweighted, "PRIORITY_JOBINC")
table_PRIORITY_JOBINC_FREQ <- compare_categories(
  qualweighted, "PRIORITY_JOBINC",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Wages (Economic)
table_PRIORITY_WAGINC <- compare_means(quantweighted, "PRIORITY_WAGINC")
table_PRIORITY_WAGINC_FREQ <- compare_categories(
  qualweighted, "PRIORITY_WAGINC",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Cost of Living (Economic)
table_PRIORITY_CSTLIV <- compare_means(quantweighted, "PRIORITY_CSTLIV")
table_PRIORITY_CSTLIV_FREQ <- compare_categories(
  qualweighted, "PRIORITY_CSTLIV",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Job Diversity (Economic)
table_PRIORITY_JOBDIV <- compare_means(quantweighted, "PRIORITY_JOBDIV")
table_PRIORITY_JOBDIV_FREQ <- compare_categories(
  qualweighted, "PRIORITY_JOBDIV",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Pedestrian Friendly (Infrastructure)
table_PRIORITY_PEDCYC <- compare_means(quantweighted, "PRIORITY_PEDCYC")
table_PRIORITY_PEDCYC_FREQ <- compare_categories(
  qualweighted, "PRIORITY_PEDCYC",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Roads, Bridges (Infrastructure)
table_PRIORITY_RODBRG <- compare_means(quantweighted, "PRIORITY_RODBRG")
table_PRIORITY_RODBRG_FREQ <- compare_categories(
  qualweighted, "PRIORITY_RODBRG",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Utilities (Infrastructure)
table_PRIORITY_UTILTY <- compare_means(quantweighted, "PRIORITY_UTILTY")
table_PRIORITY_UTILTY_FREQ <- compare_categories(
  qualweighted, "PRIORITY_UTILTY",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Flood Protection (Infrastructure)
table_PRIORITY_FLDPRT <- compare_means(quantweighted, "PRIORITY_FLDPRT")
table_PRIORITY_FLDPRT_FREQ <- compare_categories(
  qualweighted, "PRIORITY_FLDPRT",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Education (Social Services)
table_PRIORITY_ACSEDU <- compare_means(quantweighted, "PRIORITY_ACSEDU")
table_PRIORITY_ACSEDU_FREQ <- compare_categories(
  qualweighted, "PRIORITY_ACSEDU",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Health Services (Social Services)
table_PRIORITY_ACSHLT <- compare_means(quantweighted, "PRIORITY_ACSHLT")
table_PRIORITY_ACSHLT_FREQ <- compare_categories(
  qualweighted, "PRIORITY_ACSHLT",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Affordable Housing (Social Services)
table_PRIORITY_HOUSNG <- compare_means(quantweighted, "PRIORITY_HOUSNG")
table_PRIORITY_HOUSNG_FREQ <- compare_categories(
  qualweighted, "PRIORITY_HOUSNG",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Public Transportation (Social Services)
table_PRIORITY_PUBTRN <- compare_means(quantweighted, "PRIORITY_PUBTRN")
table_PRIORITY_PUBTRN_FREQ <- compare_categories(
  qualweighted, "PRIORITY_PUBTRN",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Perceptions - Bay Linkage
table_ATTITUDE_BAYLNK <- compare_means(quantweighted, "ATTITUDE_BAYLNK")
table_ATTITUDE_BAYLNK_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_BAYLNK",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Bay Importance
table_ATTITUDE_BAYIMP <- compare_means(quantweighted, "ATTITUDE_BAYIMP")
table_ATTITUDE_BAYIMP_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_BAYIMP",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Biodiversity
table_ATTITUDE_BIODIV <- compare_means(quantweighted, "ATTITUDE_BIODIV")
table_ATTITUDE_BIODIV_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_BIODIV",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Satisfaction
table_ATTITUDE_OPPSAT <- compare_means(quantweighted, "ATTITUDE_OPPSAT")
table_ATTITUDE_OPPSAT_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_OPPSAT",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Outdoor Safety
table_ATTITUDE_SAFOUT <- compare_means(quantweighted, "ATTITUDE_SAFOUT")
table_ATTITUDE_SAFOUT_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_SAFOUT",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Outdoor Inclusion
table_ATTITUDE_OUTWEL <- compare_means(quantweighted, "ATTITUDE_OUTWEL")
table_ATTITUDE_OUTWEL_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_OUTWEL",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Safety for Swimming
table_ATTITUDE_SWMSAF <- compare_means(quantweighted, "ATTITUDE_SWMSAF")
table_ATTITUDE_SWMSAF_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_SWMSAF",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Change in Fish/Wildlife
table_ATTITUDE_CHNGFW <- compare_means(quantweighted, "ATTITUDE_CHNGFW")
table_ATTITUDE_CHNGFW_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_CHNGFW",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Change in Rainfall
table_ATTITUDE_CHNGRN <- compare_means(quantweighted, "ATTITUDE_CHNGRN")
table_ATTITUDE_CHNGRN_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_CHNGRN",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Change in Temperature
table_ATTITUDE_CHNGTP <- compare_means(quantweighted, "ATTITUDE_CHNGTP")
table_ATTITUDE_CHNGTP_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_CHNGTP",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Change in Historical Sites
table_ATTITUDE_CHNGHS <- compare_means(quantweighted, "ATTITUDE_CHNGHS")
table_ATTITUDE_CHNGHS_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_CHNGHS",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Climate Change Threat
table_ATTITUDE_CCTHRT <- compare_means(quantweighted, "ATTITUDE_CCTHRT")
table_ATTITUDE_CCTHRT_FREQ <- compare_categories(
  qualweighted, "ATTITUDE_CCTHRT",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Justice - Agency
table_JUSTICE_AGN <- compare_means(quantweighted, "JUSTICE_AGN")
table_JUSTICE_AGN_FREQ <- compare_categories(
  qualweighted, "JUSTICE_AGN",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Justice - Distributive
table_JUSTICE_DIST <- compare_means(quantweighted, "JUSTICE_DIST")
table_JUSTICE_DIST_FREQ <- compare_categories(
  qualweighted, "JUSTICE_DIST",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Justice - Procedural
table_JUSTICE_PRO <- compare_means(quantweighted, "JUSTICE_PRO")
table_JUSTICE_PRO_FREQ <- compare_categories(
  qualweighted, "JUSTICE_PRO",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Justice - Recognitional
table_JUSTICE_REC <- compare_means(quantweighted, "JUSTICE_REC")
table_JUSTICE_REC_FREQ <- compare_categories(
  qualweighted, "JUSTICE_REC",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))




################## * COMBINE RESULTS INTO ONE TABLE FOR EASE ##################

# Puts percentage and mean tables on the same column names
standardize_results <- function(df) {
  measure <- if ("mean_2024" %in% names(df)) "Mean" else "Percent"
  df %>%
    rename_with(~ str_replace(.x, "^(pct|mean)_", "est_")) %>%   # pct_2024 / mean_2024 -> est_2024
    rename(any_of(c(diff = "diff_pts"))) %>%                     # diff_pts -> diff
    mutate(Measure = measure)
}

# List every results table
all_results <- mget(ls(pattern = "^table_")) %>%
  set_names(~ str_remove(.x, "^table_")) %>%
  map(standardize_results) %>%
  bind_rows(.id = "Question") %>%
  relocate(any_of(c("Question", "Variable", "Measure", "Row", "Category")), .before = 1)

#write.csv(all_results, file = 'C:/Users/~/TBCS/Trends/2024-2026/Results/trendresults.csv', row.names = FALSE)





################## IN-NETWORK AUDIENCE ##################
#
# Each in-network function reports the change between waves two ways:
#   - Observed change: same columns as the public-sample functions
#       (diff_pts / diff, diff_ci_low, diff_ci_high, p_value)
#   - Change controlling for demographics: the "_ctrl" columns
#     This is the change estimated as if both waves had the same mix of age,
#     education, income, and political leaning, so it reflects changed responses
#     rather than a change in who took the survey. This is the primary result.
#
# Some people likely took both surveys, but responses can't be linked across
# waves. The tests treat the waves as independent, which makes them slightly
# conservative (p-values a little too large, not too small).



################## * CREATE FUNCTIONS FOR LESS REPETITIVE ANALYSES ##################

# Demographics held constant in the "_ctrl" results (grouped versions, created in the data prep below).
innet_covars <- c("AGE_GRP", "EDUC_GRP", "INCOME_GRP", "POLI_GRP")

# Create a helper function to estimate change between waves, controlling for demographics
# Fits the regression  y ~ WAVE + AGE_GRP + EDUC_GRP + INCOME_GRP + POLI_GRP
# The WAVE2026 coefficient is the change from 2024 to 2026 among people with the same demographics
# For 0/1 outcomes this is a "linear probability model", so the coefficient is the change in proportion (x 100 = percentage points)
# If the model can't be fit (e.g., a question answered by very few people), the "_ctrl" columns come back as NA
ctrl_change <- function(dv, y, covars) {
  tryCatch({
    m  <- svyglm(reformulate(c("WAVE", covars), response = y), design = dv)
    ci <- confint(m)["WAVE2026", ]
    list(est  = unname(coef(m)["WAVE2026"]),
         low  = unname(ci[1]),
         high = unname(ci[2]),
         p    = summary(m)$coefficients["WAVE2026", "Pr(>|t|)"])
  }, error = function(e) {
    message("Controlled model could not be fit for ", y, ": ", conditionMessage(e))
    list(est = NA_real_, low = NA_real_, high = NA_real_, p = NA_real_)
  })
}

# Create a function that compares the % in each category between years,
# plus any combined categories, plus a test of the overall distribution,
# both observed and after controlling for demographics
#   design:  the survey design (qualinnet or quantinnet)
#   var:     name of a categorical variable, in quotes
#   levels:  category order for the table (optional)
#   combine: named list of categories to group, e.g.
#            list("Agree or Strongly agree" = c("Agree", "Strongly agree"))
#   covars:  demographics to hold constant (defaults to innet_covars)
compare_categories_ctrl <- function(design, var, levels = NULL, combine = list(), covars = innet_covars) {
  # Keep only respondents who answered this question
  x  <- design$variables[[var]]
  dv <- design[!is.na(x) & x != "", ]
  x  <- as.character(dv$variables[[var]])
  if (is.null(levels)) levels <- sort(unique(x))
  groups <- c(setNames(as.list(levels), levels), combine)
  n <- table(dv$variables$WAVE)
  # One row per category (and per combined group)
  category_rows <- imap_dfr(groups, function(vals, label) {
    dv$variables$ind_ <- as.numeric(x %in% vals)   # 1 = in this category, 0 = not
    est <- as.data.frame(svyby(~ind_, ~WAVE, dv, svyciprop, vartype = "ci", method = "beta"))
    e24 <- est[est$WAVE == "2024", ]
    e26 <- est[est$WAVE == "2026", ]
    tt  <- svyttest(ind_ ~ WAVE, design = dv)     # observed change
    cc  <- ctrl_change(dv, "ind_", covars)        # change controlling for demographics
    tibble(Row               = if (label %in% names(combine)) "Combined" else "Category",
           Category          = label,
           n_2024            = n[["2024"]],
           pct_2024          = round(100 * e24$ind_, 2),
           ci_low_2024       = round(100 * e24$ci_l, 2),
           ci_high_2024      = round(100 * e24$ci_u, 2),
           n_2026            = n[["2026"]],
           pct_2026          = round(100 * e26$ind_, 2),
           ci_low_2026       = round(100 * e26$ci_l, 2),
           ci_high_2026      = round(100 * e26$ci_u, 2),
           diff_pts          = round(100 * unname(tt$estimate), 2),
           diff_ci_low       = round(100 * tt$conf.int[1], 2),
           diff_ci_high      = round(100 * tt$conf.int[2], 2),
           p_value           = round(tt$p.value, 3),
           diff_ctrl         = round(100 * cc$est, 2),
           diff_ctrl_ci_low  = round(100 * cc$low, 2),
           diff_ctrl_ci_high = round(100 * cc$high, 2),
           p_value_ctrl      = round(cc$p, 3))
  })
  # Test of whether the whole distribution shifted between years (observed only)
  chi <- svychisq(as.formula(paste0("~", var, " + WAVE")), dv)
  overall_row <- tibble(Row      = "Overall",
                        Category = "All categories (distribution)",
                        n_2024   = n[["2024"]],
                        n_2026   = n[["2026"]],
                        p_value  = round(chi$p.value, 3))
  bind_rows(category_rows, overall_row) %>%
    mutate(Variable = var, .before = 1)
}

# Compares the % coded 1 between 2024 and 2026, for one or more 1/0 columns,
# both observed and after controlling for demographics
#   design:    the survey design
#   vars:   one or more 1/0 column names, in quotes
#   labels: display names for the table (optional; defaults to the column names)
#   adjust: add Benjamini-Hochberg adjusted p-values when testing several columns
#           (p_adj for the observed change, p_adj_ctrl for the controlled change)
compare_indicators_ctrl <- function(design, vars, labels = vars, adjust = TRUE, covars = innet_covars) {
  out <- map2_dfr(vars, labels, function(v, label) {
    # Keep only respondents who answered this question
    dv <- design[!is.na(design$variables[[v]]), ]
    dv$variables$ind_ <- as.numeric(dv$variables[[v]])
    n <- table(dv$variables$WAVE)
    est <- as.data.frame(svyby(~ind_, ~WAVE, dv, svyciprop, vartype = "ci", method = "beta"))
    e24 <- est[est$WAVE == "2024", ]
    e26 <- est[est$WAVE == "2026", ]
    tt  <- svyttest(ind_ ~ WAVE, design = dv)
    cc  <- ctrl_change(dv, "ind_", covars)
    tibble(Variable          = v,
           Category          = label,
           n_2024            = n[["2024"]],
           pct_2024          = round(100 * e24$ind_, 2),
           ci_low_2024       = round(100 * e24$ci_l, 2),
           ci_high_2024      = round(100 * e24$ci_u, 2),
           n_2026            = n[["2026"]],
           pct_2026          = round(100 * e26$ind_, 2),
           ci_low_2026       = round(100 * e26$ci_l, 2),
           ci_high_2026      = round(100 * e26$ci_u, 2),
           diff_pts          = round(100 * unname(tt$estimate), 2),
           diff_ci_low       = round(100 * tt$conf.int[1], 2),
           diff_ci_high      = round(100 * tt$conf.int[2], 2),
           p_raw             = tt$p.value,
           diff_ctrl         = round(100 * cc$est, 2),
           diff_ctrl_ci_low  = round(100 * cc$low, 2),
           diff_ctrl_ci_high = round(100 * cc$high, 2),
           p_raw_ctrl        = cc$p)
  })
  out <- out %>% mutate(p_value = round(p_raw, 3), p_value_ctrl = round(p_raw_ctrl, 3))
  if (adjust && nrow(out) > 1) {
    out <- out %>% mutate(p_adj      = round(p.adjust(p_raw,      method = "BH"), 3),
                          p_adj_ctrl = round(p.adjust(p_raw_ctrl, method = "BH"), 3))
  }
  select(out, -p_raw, -p_raw_ctrl)
}

# Create a function that compares  means between years for one or more variables,
# both observed and after controlling for demographics
#   design:  the survey design
#   vars: one or more numeric variable names, in quotes
#   effect_size_ctrl = controlled change / pooled SD
compare_means_ctrl <- function(design, vars, covars = innet_covars) {
  map_dfr(vars, function(v) {
    # Keep only respondents who answered this question
    dv <- design[!is.na(design$variables[[v]]), ]
    f  <- as.formula(paste0("~", v))
    est <- svyby(f, ~WAVE, dv, svymean)
    ci  <- confint(est)
    tt  <- svyttest(as.formula(paste0(v, " ~ WAVE")), design = dv)
    cc  <- ctrl_change(dv, v, covars)
    sd_pooled <- sqrt(as.numeric(coef(svyvar(f, dv)))[1])
    n <- table(dv$variables$WAVE)
    tibble(Variable          = v,
           n_2024            = n[["2024"]],
           mean_2024         = round(coef(est)[["2024"]], 2),
           ci_low_2024       = round(ci["2024", 1], 2),
           ci_high_2024      = round(ci["2024", 2], 2),
           n_2026            = n[["2026"]],
           mean_2026         = round(coef(est)[["2026"]], 2),
           ci_low_2026       = round(ci["2026", 1], 2),
           ci_high_2026      = round(ci["2026", 2], 2),
           diff              = round(unname(tt$estimate), 2),
           diff_ci_low       = round(tt$conf.int[1], 2),
           diff_ci_high      = round(tt$conf.int[2], 2),
           p_value           = round(tt$p.value, 3),
           effect_size       = round(unname(tt$estimate) / sd_pooled, 2),
           diff_ctrl         = round(cc$est, 2),
           diff_ctrl_ci_low  = round(cc$low, 2),
           diff_ctrl_ci_high = round(cc$high, 2),
           p_value_ctrl      = round(cc$p, 3),
           effect_size_ctrl  = round(cc$est / sd_pooled, 2))
  })
}



################## * DATA PREP ##################

quant_in <- read.csv("tbcs-trends/temporal_data/tbcs_quant_innetwork_2024-2026.csv") %>%
  mutate(WAVE = factor(WAVE)) %>%
  mutate(across(where(is.character), ~ na_if(trimws(.x), "")))
qual_in <- read.csv("tbcs-trends/temporal_data/tbcs_qual_innetwork_2024-2026.csv") %>%
  mutate(WAVE = factor(WAVE)) %>%
  mutate(across(where(is.character), ~ na_if(trimws(.x), "")))

### Grouped demographics to hold constant (sparse categories combined).
# Respondents missing a demographic get a "Missing" group so they aren't dropped from the controlled models
make_innet_covars <- function(df) {
  df %>%
    mutate(
      AGE_GRP    = case_when(AGE %in% c("18 - 24", "25 - 34", "35 - 44") ~ "18 - 44",
                             AGE %in% c("45 - 54", "55 - 64")            ~ "45 - 64",
                             AGE == "65 or older"                        ~ "65 or older"),
      EDUC_GRP   = case_when(EDUCATION %in% c("Master's degree", "Doctoral degree") ~ "Graduate degree",
                             EDUCATION == "Bachelor's degree"                      ~ "Bachelor's degree",
                             !is.na(EDUCATION)                                     ~ "No bachelor's degree"),
      INCOME_GRP = case_when(HHINCOME %in% c("Less than $25,000", "$25,000 - $49,999") ~ "Under $50,000",
                             HHINCOME %in% c("$50,000 - $74,999", "$75,000 - $99,999") ~ "$50,000 - $99,999",
                             HHINCOME == "$100,000 or more"                            ~ "$100,000 or more"),
      # "Strongly liberal" stays its own group because it shifted most between waves
      POLI_GRP   = case_when(POLITICS == "Strongly liberal"                              ~ "Strongly liberal",
                             POLITICS %in% c("Moderately liberal", "Slightly liberal")   ~ "Moderately or slightly liberal",
                             !is.na(POLITICS)                                            ~ "Neutral or conservative"),
      # Add a "Missing" group only where someone is actually missing
      across(all_of(innet_covars), ~ if (anyNA(.x)) fct_na_value_to_level(factor(.x), level = "Missing") else factor(.x)))
}
quant_in <- make_innet_covars(quant_in)
qual_in  <- make_innet_covars(qual_in)

### Add indicator fields for responses with more than one answer allowed
qual_in$SGLOSS_BOAT <- ifelse(is.na(qual_in$KNOWLEDGE_SGLOSS), NA, ifelse(grepl("propeller", qual_in$KNOWLEDGE_SGLOSS), 1, 0))
qual_in$SGLOSS_TEMP <- ifelse(is.na(qual_in$KNOWLEDGE_SGLOSS), NA, ifelse(grepl("ocean", qual_in$KNOWLEDGE_SGLOSS), 1, 0))
qual_in$SGLOSS_MICR <- ifelse(is.na(qual_in$KNOWLEDGE_SGLOSS), NA, ifelse(grepl("Microplastics", qual_in$KNOWLEDGE_SGLOSS), 1, 0))
qual_in$SGLOSS_NUTR <- ifelse(is.na(qual_in$KNOWLEDGE_SGLOSS), NA, ifelse(grepl("Nutrient", qual_in$KNOWLEDGE_SGLOSS), 1, 0))

### Add "correct answer" indicator fields
qual_in$WQTRND_CORRECT <- ifelse(is.na(qual_in$KNOWLEDGE_WQTRND), NA,
                                 ifelse(qual_in$WAVE == "2024" & qual_in$KNOWLEDGE_WQTRND == "Improved", 1,
                                        ifelse(qual_in$WAVE == "2026" & qual_in$KNOWLEDGE_WQTRND == "Remained about the same", 1, 0)))
qual_in$SGLOSS_CORRECT <- ifelse(is.na(qual_in$KNOWLEDGE_SGLOSS), NA,
                                 ifelse(qual_in$SGLOSS_BOAT == 1 & qual_in$SGLOSS_NUTR == 1 & qual_in$SGLOSS_TEMP == 0 & qual_in$SGLOSS_MICR == 0, 1, 0))

### Composite behavior metrics
quant_in <- quant_in %>%
  mutate(BEHAVIOR_FERTLZ.R = if_else(BEHAVIOR_FERTLZ %in% 0:4, 4 - BEHAVIOR_FERTLZ, NA_real_),
         BEHAVIOR_WATER.R  = if_else(BEHAVIOR_WATER  %in% 0:4, 4 - BEHAVIOR_WATER,  NA_real_),
         BEHAVIOR_CLPPNG.R = if_else(BEHAVIOR_CLPPNG %in% 0:4, 4 - BEHAVIOR_CLPPNG, NA_real_),
         # Homeowner PEB: fertilizing, watering, clippings (reversed) + green infrastructure
         BEHAVIOR_HOWPEB = rowMeans(across(c(BEHAVIOR_FERTLZ.R, BEHAVIOR_WATER.R,
                                             BEHAVIOR_CLPPNG.R, BEHAVIOR_GRNINF)), na.rm = TRUE),
         # General PEB: driving alternatives, recycling, native planting, restoration
         BEHAVIOR_GENPEB = rowMeans(across(c(BEHAVIOR_NODRIV, BEHAVIOR_RECYCL,
                                             BEHAVIOR_PLNTFF, BEHAVIOR_RESTOR)), na.rm = TRUE),
         # rowMeans returns NaN when every item is missing; make those NA
         across(c(BEHAVIOR_HOWPEB, BEHAVIOR_GENPEB), ~ if_else(is.nan(.x), NA_real_, .x)))



### Create composite behavior metrics that aren't in the data fields
# Reverse code behaviors so they measure pro-environmental tendencies
quant_in$BEHAVIOR_FERTLZ.R <- ifelse(is.na(quant_in$BEHAVIOR_FERTLZ), NA, 
                                  ifelse(quant_in$BEHAVIOR_FERTLZ == 0, 4,
                                         ifelse(quant_in$BEHAVIOR_FERTLZ == 1, 3,
                                                ifelse(quant_in$BEHAVIOR_FERTLZ == 2, 2,
                                                       ifelse(quant_in$BEHAVIOR_FERTLZ == 3, 1,
                                                              ifelse(quant_in$BEHAVIOR_FERTLZ == 4, 0,NA))))))
quant_in$BEHAVIOR_WATER.R <- ifelse(is.na(quant_in$BEHAVIOR_WATER), NA, 
                                 ifelse(quant_in$BEHAVIOR_WATER == 0, 4,
                                        ifelse(quant_in$BEHAVIOR_WATER == 1, 3,
                                               ifelse(quant_in$BEHAVIOR_WATER == 2, 2,
                                                      ifelse(quant_in$BEHAVIOR_WATER == 3, 1,
                                                             ifelse(quant_in$BEHAVIOR_WATER == 4, 0,NA))))))
quant_in$BEHAVIOR_CLPPNG.R <- ifelse(is.na(quant_in$BEHAVIOR_CLPPNG), NA, 
                                  ifelse(quant_in$BEHAVIOR_CLPPNG == 0, 4,
                                         ifelse(quant_in$BEHAVIOR_CLPPNG == 1, 3,
                                                ifelse(quant_in$BEHAVIOR_CLPPNG == 2, 2,
                                                       ifelse(quant_in$BEHAVIOR_CLPPNG == 3, 1,
                                                              ifelse(quant_in$BEHAVIOR_CLPPNG == 4, 0,NA))))))
quant_in$BEHAVIOR_GRNINF2 <- quant_in$BEHAVIOR_GRNINF
quant_in$BEHAVIOR_NODRIV2 <- quant_in$BEHAVIOR_NODRIV
quant_in$BEHAVIOR_RECYCL2 <- quant_in$BEHAVIOR_RECYCL
quant_in$BEHAVIOR_PLNTFF2 <- quant_in$BEHAVIOR_PLNTFF
quant_in$BEHAVIOR_RESTOR2 <- quant_in$BEHAVIOR_RESTOR

quant_in <- quant_in %>%
  mutate(BEHAVIOR_GENPEB = apply(quant_in[,211:214], MARGIN = 1, FUN = mean, na.rm = TRUE),
         BEHAVIOR_GENPEB = na_if(BEHAVIOR_GENPEB, -Inf),
         BEHAVIOR_GENPEB = ifelse(BEHAVIOR_GENPEB=="NaN",NA,BEHAVIOR_GENPEB),
         BEHAVIOR_HOWPEB = apply(quant_in[,207:210], MARGIN = 1, FUN = mean, na.rm = TRUE),
         BEHAVIOR_HOWPEB = na_if(BEHAVIOR_HOWPEB, -Inf),
         BEHAVIOR_HOWPEB = ifelse(BEHAVIOR_HOWPEB=="NaN",NA,BEHAVIOR_HOWPEB))


### Create survey designs (everyone weighted equally)
quantinnet <- svydesign(ids = ~1, data = quant_in, weights = ~1)
qualinnet  <- svydesign(ids = ~1, data = qual_in,  weights = ~1)




################## * CONTINUOUS (ONLY) METRICS ##################

### Knowledge Score
innet_table_KNOWLEDGE_SCORE <- compare_means_ctrl(quantinnet, "KNOWLEDGE_SCORE")

### Knowledge Grade
innet_table_KNOWLEDGE_SCORE_Pct <- compare_means_ctrl(quantinnet, "KNOWLEDGE_SCORE_Pct")

### Confidence - Water Quality Trends
innet_table_KNOWLEDGE_WQTRND_C <- compare_means_ctrl(quantinnet, "KNOWLEDGE_WQTRND_C")

### Confidence - Water Quality Stressors
innet_table_KNOWLEDGE_NUTRNT_C <- compare_means_ctrl(quantinnet, "KNOWLEDGE_NUTRNT_C")

### Confidence - Sources of Nutrient Pollution
innet_table_KNOWLEDGE_SOURCE_C <- compare_means_ctrl(quantinnet, "KNOWLEDGE_SOURCE_C")

### Confidence - Fertilizer Application
innet_table_KNOWLEDGE_FRTSSN_C <- compare_means_ctrl(quantinnet, "KNOWLEDGE_FRTSSN_C")

### Confidence - Causes of Seagrass Loss
innet_table_KNOWLEDGE_SGLOSS_C <- compare_means_ctrl(quantinnet, "KNOWLEDGE_SGLOSS_C")

### Active Nature Engagement - Count
innet_table_ACTIVE_COUNT <- compare_means_ctrl(quantinnet, "ACTIVE_COUNT")

### Active Nature Engagement - Frequency
innet_table_ACTIVE_AVG <- compare_means_ctrl(quantinnet, "ACTIVE_AVG")

### Passive Nature Engagement - Count
innet_table_PASSIVE_COUNT <- compare_means_ctrl(quantinnet, "PASSIVE_COUNT")

### Passive Nature Engagement - Frequency
innet_table_PASSIVE_AVG <- compare_means_ctrl(quantinnet, "PASSIVE_AVG")

### Nature-based Attractions - Count
innet_table_ATTRACT_COUNT <- compare_means_ctrl(quantinnet, "ATTRACT_COUNT")

### Nature-based Attractions - Frequency
innet_table_ATTRACT_AVG <- compare_means_ctrl(quantinnet, "ATTRACT_AVG")

### General PEB Score
innet_table_BEHAVIOR_GENPEB <- compare_means_ctrl(quantinnet, "BEHAVIOR_GENPEB")

### Homeowner PEB Score
innet_table_BEHAVIOR_HOWPEB <- compare_means_ctrl(quantinnet, "BEHAVIOR_HOWPEB")

### Environmental Priorities
innet_table_PRIORITY_ENVIRON <- compare_means_ctrl(quantinnet, "PRIORITY_ENVIRON")

### Economic Priorities
innet_table_PRIORITY_ECONOMY <- compare_means_ctrl(quantinnet, "PRIORITY_ECONOMY")

### Infrastructure Priorities
innet_table_PRIORITY_INFRAST <- compare_means_ctrl(quantinnet, "PRIORITY_INFRAST")

### Social Services Priorities
innet_table_PRIORITY_SOCSERV <- compare_means_ctrl(quantinnet, "PRIORITY_SOCSERV")

### Place Identity
innet_table_PIDENTITY <- compare_means_ctrl(quantinnet, "PIDENTITY")

### Nature Relatedness
innet_table_NRELATEDNESS <- compare_means_ctrl(quantinnet, "NRELATEDNESS")

### Hope Pathways - Self Efficacy
innet_table_HOPEPATH_SELFEFF <- compare_means_ctrl(quantinnet, "HOPEPATH_SELFEFF")

### Hope Pathways - Response Efficacy
innet_table_HOPEPATH_RESPEFF <- compare_means_ctrl(quantinnet, "HOPEPATH_RESPEFF")

### Solastalgia
innet_table_SOLASTALGIA <- compare_means_ctrl(quantinnet, "SOLASTALGIA")

### Environmental Justice
innet_table_JUSTICE <- compare_means_ctrl(quantinnet, "JUSTICE")

### Subjective Wellbeing
innet_table_SWELLBEING <- compare_means_ctrl(quantinnet, "SWELLBEING")

### Eco-anxiety Score
innet_table_ECOANXIETY_SCORE <- compare_means_ctrl(quantinnet, "ECOANXIETY_SCORE")





################## * FREQUENCY (ONLY) METRICS ##################

### Knowledge - Water Quality Trends
innet_table_KNOWLEDGE_WQTRND <- compare_categories_ctrl(
  qualinnet, "KNOWLEDGE_WQTRND",
  levels  = c("Declined", "Remained about the same", "Improved"))
innet_table_KNOWLEDGE_WQTRND_CORRECT <- compare_indicators_ctrl(
  qualinnet, "WQTRND_CORRECT", "Correct answer")

### Knowledge - Water Quality Stressors
innet_table_KNOWLEDGE_NUTRNT <- compare_categories_ctrl(
  qualinnet, "KNOWLEDGE_NUTRNT",
  levels  = c("Carbon", "Nitrogen", "Phosphorus", "Silica"))

### Knowledge - Sources of Nutrient Pollution
innet_table_KNOWLEDGE_SOURCE <- compare_categories_ctrl(
  qualinnet, "KNOWLEDGE_SOURCE",
  levels  = c("Industrial discharges into the bay", "Stormwater runoff", "Vehicle emissions", "Wastewater"))

### Knowledge - Fertilizer Application
innet_table_KNOWLEDGE_FRTSSN <- compare_categories_ctrl(
  qualinnet, "KNOWLEDGE_FRTSSN",
  levels  = c("Spring (March - May)", "Summer (June - September)", "Fall (October - November)", "Winter (December - February)"))

### Knowledge - Causes of Seagrass Loss
innet_table_KNOWLEDGE_SGLOSS <- compare_indicators_ctrl(
  qualinnet, 
  vars   = c("SGLOSS_BOAT", "SGLOSS_TEMP", "SGLOSS_MICR", "SGLOSS_NUTR", "SGLOSS_CORRECT"),
  labels = c("Boat propeller blades", "Increased ocean temperature", "Microplastics",
             "Nutrient pollution", "Fully correct"))

### Sources of Information
innet_table_SOURCES <- compare_indicators_ctrl(
  qualinnet,
  vars   = c("INFO_TV", "INFO_RADIO", "INFO_PERIOD", "INFO_SOCIAL", "INFO_MAILE",
             "INFO_GOV", "INFO_NGO", "INFO_PUBLIC", "INFO_WORD", "INFO_OWN"),
  labels = c("Television", "Radio", "Periodicals", "Social media", "Mail or email",
             "Government", "Nonprofits", "Public meetings", "Word of mouth", "Own observations"))

### Behavior - Fertilize in Summer
innet_table_FERTLZ_SUMMER <- compare_indicators_ctrl(
  qualinnet, "FERTLZ_SUMMER", "Fertilize in Summer")

### Group Involvement - Environmental Group
innet_table_GROUP_ENVPRT <- compare_categories_ctrl(
  qualinnet, "GROUP_ENVPRT",
  levels  = c("No, not involved", "Yes, a little involved", "Yes, very involved"),
  combine = list("Involved" = c("Yes, a little involved", "Yes, very involved")))

### Eco-anxiety Symptoms
innet_table_ECOANXIETY_CAT <- compare_categories_ctrl(
  quantinnet, "ECOANXIETY_CAT",
  levels  = c("Low", "Mild", "Moderate", "Severe"),
  combine = list("Moderate or Severe" = c("Moderate", "Severe")))


################## * FREQUENCY & CONTINUOUS METRICS ##################

### Activities - Camping, Hiking (Active)
innet_table_ACTIVITY_CMPHIK <- compare_means_ctrl(quantinnet, "ACTIVITY_CMPHIK")
innet_table_ACTIVITY_CMPHIK_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_CMPHIK",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Paddling, Boating (Active)
innet_table_ACTIVITY_PADBOT <- compare_means_ctrl(quantinnet, "ACTIVITY_PADBOT")
innet_table_ACTIVITY_PADBOT_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_PADBOT",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Swimming, Diving (Active)
innet_table_ACTIVITY_SWIMDV <- compare_means_ctrl(quantinnet, "ACTIVITY_SWIMDV")
innet_table_ACTIVITY_SWIMDV_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_SWIMDV",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Wildlife Viewing (Active)
innet_table_ACTIVITY_BWATCH <- compare_means_ctrl(quantinnet, "ACTIVITY_BWATCH")
innet_table_ACTIVITY_BWATCH_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_BWATCH",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Gardening (Active)
innet_table_ACTIVITY_GARDEN <- compare_means_ctrl(quantinnet, "ACTIVITY_GARDEN")
innet_table_ACTIVITY_GARDEN_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_GARDEN",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Fishing (Active)
innet_table_ACTIVITY_FISHNG <- compare_means_ctrl(quantinnet, "ACTIVITY_FISHNG")
innet_table_ACTIVITY_FISHNG_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_FISHNG",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Exercising (Passive)
innet_table_ACTIVITY_EXRCSO <- compare_means_ctrl(quantinnet, "ACTIVITY_EXRCSO")
innet_table_ACTIVITY_EXRCSO_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_EXRCSO",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Relaxing (Passive)
innet_table_ACTIVITY_RELAXO <- compare_means_ctrl(quantinnet, "ACTIVITY_RELAXO")
innet_table_ACTIVITY_RELAXO_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_RELAXO",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Eating (Passive)
innet_table_ACTIVITY_PICNIC <- compare_means_ctrl(quantinnet, "ACTIVITY_PICNIC")
innet_table_ACTIVITY_PICNIC_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_PICNIC",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Playground (Attractions)
innet_table_ACTIVITY_PLYGND <- compare_means_ctrl(quantinnet, "ACTIVITY_PLYGND")
innet_table_ACTIVITY_PLYGND_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_PLYGND",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Zoo, Aquarium (Attractions)
innet_table_ACTIVITY_ZOOAQU <- compare_means_ctrl(quantinnet, "ACTIVITY_ZOOAQU")
innet_table_ACTIVITY_ZOOAQU_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_ZOOAQU",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Parks (Attractions)
innet_table_ACTIVITY_LSNPRK <- compare_means_ctrl(quantinnet, "ACTIVITY_LSNPRK")
innet_table_ACTIVITY_LSNPRK_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_LSNPRK",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Historical Sites (Attractions)
innet_table_ACTIVITY_HSTSIT <- compare_means_ctrl(quantinnet, "ACTIVITY_HSTSIT")
innet_table_ACTIVITY_HSTSIT_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_HSTSIT",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Beach (Attractions)
innet_table_ACTIVITY_BEACH <- compare_means_ctrl(quantinnet, "ACTIVITY_BEACH")
innet_table_ACTIVITY_BEACH_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_BEACH",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Activities - Pier (Attractions)
innet_table_ACTIVITY_PIER <- compare_means_ctrl(quantinnet, "ACTIVITY_PIER")
innet_table_ACTIVITY_PIER_FREQ <- compare_categories_ctrl(
  qualinnet, "ACTIVITY_PIER",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Driving Alternatives (General)
innet_table_BEHAVIOR_NODRIV <- compare_means_ctrl(quantinnet, "BEHAVIOR_NODRIV")
innet_table_BEHAVIOR_NODRIV_FREQ <- compare_categories_ctrl(
  qualinnet, "BEHAVIOR_NODRIV",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Recycling (General)
innet_table_BEHAVIOR_RECYCL <- compare_means_ctrl(quantinnet, "BEHAVIOR_RECYCL")
innet_table_BEHAVIOR_RECYCL_FREQ <- compare_categories_ctrl(
  qualinnet, "BEHAVIOR_RECYCL",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Native Planting (General)
innet_table_BEHAVIOR_PLNTFF <- compare_means_ctrl(quantinnet, "BEHAVIOR_PLNTFF")
innet_table_BEHAVIOR_PLNTFF_FREQ <- compare_categories_ctrl(
  qualinnet, "BEHAVIOR_PLNTFF",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Restoration (General)
innet_table_BEHAVIOR_RESTOR <- compare_means_ctrl(quantinnet, "BEHAVIOR_RESTOR")
innet_table_BEHAVIOR_RESTOR_FREQ <- compare_categories_ctrl(
  qualinnet, "BEHAVIOR_RESTOR",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Fertilizing (Homeowner)
innet_table_BEHAVIOR_FERTLZ <- compare_means_ctrl(quantinnet, "BEHAVIOR_FERTLZ")
innet_table_BEHAVIOR_FERTLZ_FREQ <- compare_categories_ctrl(
  qualinnet, "BEHAVIOR_FERTLZ",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Watering (Homeowner)
innet_table_BEHAVIOR_WATER <- compare_means_ctrl(quantinnet, "BEHAVIOR_WATER")
innet_table_BEHAVIOR_WATER_FREQ <- compare_categories_ctrl(
  qualinnet, "BEHAVIOR_WATER",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Grass Clippings (Homeowner)
innet_table_BEHAVIOR_CLPPNG <- compare_means_ctrl(quantinnet, "BEHAVIOR_CLPPNG")
innet_table_BEHAVIOR_CLPPNG_FREQ <- compare_categories_ctrl(
  qualinnet, "BEHAVIOR_CLPPNG",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Behaviors - Green Infrastructure (Homeowner)
innet_table_BEHAVIOR_GRNINF <- compare_means_ctrl(quantinnet, "BEHAVIOR_GRNINF")
innet_table_BEHAVIOR_GRNINF_FREQ <- compare_categories_ctrl(
  qualinnet, "BEHAVIOR_GRNINF",
  levels  = c("Never", "A few times", "About once a month", "About once a week", "Multiple times per week"))

### Priorities - Green Space (Environmental)
innet_table_PRIORITY_ACSNAT <- compare_means_ctrl(quantinnet, "PRIORITY_ACSNAT")
innet_table_PRIORITY_ACSNAT_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_ACSNAT",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Trash (Environmental)
innet_table_PRIORITY_TRASH <- compare_means_ctrl(quantinnet, "PRIORITY_TRASH")
innet_table_PRIORITY_TRASH_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_TRASH",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Air Quality (Environmental)
innet_table_PRIORITY_AIRQTY <- compare_means_ctrl(quantinnet, "PRIORITY_AIRQTY")
innet_table_PRIORITY_AIRQTY_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_AIRQTY",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Water Quality (Environmental)
innet_table_PRIORITY_WTRQTY <- compare_means_ctrl(quantinnet, "PRIORITY_WTRQTY")
innet_table_PRIORITY_WTRQTY_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_WTRQTY",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Number of Jobs (Economic)
innet_table_PRIORITY_JOBINC <- compare_means_ctrl(quantinnet, "PRIORITY_JOBINC")
innet_table_PRIORITY_JOBINC_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_JOBINC",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Wages (Economic)
innet_table_PRIORITY_WAGINC <- compare_means_ctrl(quantinnet, "PRIORITY_WAGINC")
innet_table_PRIORITY_WAGINC_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_WAGINC",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Cost of Living (Economic)
innet_table_PRIORITY_CSTLIV <- compare_means_ctrl(quantinnet, "PRIORITY_CSTLIV")
innet_table_PRIORITY_CSTLIV_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_CSTLIV",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Job Diversity (Economic)
innet_table_PRIORITY_JOBDIV <- compare_means_ctrl(quantinnet, "PRIORITY_JOBDIV")
innet_table_PRIORITY_JOBDIV_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_JOBDIV",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Pedestrian Friendly (Infrastructure)
innet_table_PRIORITY_PEDCYC <- compare_means_ctrl(quantinnet, "PRIORITY_PEDCYC")
innet_table_PRIORITY_PEDCYC_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_PEDCYC",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Roads, Bridges (Infrastructure)
innet_table_PRIORITY_RODBRG <- compare_means_ctrl(quantinnet, "PRIORITY_RODBRG")
innet_table_PRIORITY_RODBRG_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_RODBRG",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Utilities (Infrastructure)
innet_table_PRIORITY_UTILTY <- compare_means_ctrl(quantinnet, "PRIORITY_UTILTY")
innet_table_PRIORITY_UTILTY_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_UTILTY",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Flood Protection (Infrastructure)
innet_table_PRIORITY_FLDPRT <- compare_means_ctrl(quantinnet, "PRIORITY_FLDPRT")
innet_table_PRIORITY_FLDPRT_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_FLDPRT",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Education (Social Services)
innet_table_PRIORITY_ACSEDU <- compare_means_ctrl(quantinnet, "PRIORITY_ACSEDU")
innet_table_PRIORITY_ACSEDU_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_ACSEDU",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Health Services (Social Services)
innet_table_PRIORITY_ACSHLT <- compare_means_ctrl(quantinnet, "PRIORITY_ACSHLT")
innet_table_PRIORITY_ACSHLT_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_ACSHLT",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Affordable Housing (Social Services)
innet_table_PRIORITY_HOUSNG <- compare_means_ctrl(quantinnet, "PRIORITY_HOUSNG")
innet_table_PRIORITY_HOUSNG_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_HOUSNG",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Priorities - Public Transportation (Social Services)
innet_table_PRIORITY_PUBTRN <- compare_means_ctrl(quantinnet, "PRIORITY_PUBTRN")
innet_table_PRIORITY_PUBTRN_FREQ <- compare_categories_ctrl(
  qualinnet, "PRIORITY_PUBTRN",
  levels  = c("Not a priority", "Low priority", "Moderate priority", "High priority", "Top priority"))

### Perceptions - Bay Linkage
innet_table_ATTITUDE_BAYLNK <- compare_means_ctrl(quantinnet, "ATTITUDE_BAYLNK")
innet_table_ATTITUDE_BAYLNK_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_BAYLNK",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Bay Importance
innet_table_ATTITUDE_BAYIMP <- compare_means_ctrl(quantinnet, "ATTITUDE_BAYIMP")
innet_table_ATTITUDE_BAYIMP_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_BAYIMP",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Biodiversity
innet_table_ATTITUDE_BIODIV <- compare_means_ctrl(quantinnet, "ATTITUDE_BIODIV")
innet_table_ATTITUDE_BIODIV_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_BIODIV",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Satisfaction
innet_table_ATTITUDE_OPPSAT <- compare_means_ctrl(quantinnet, "ATTITUDE_OPPSAT")
innet_table_ATTITUDE_OPPSAT_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_OPPSAT",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Outdoor Safety
innet_table_ATTITUDE_SAFOUT <- compare_means_ctrl(quantinnet, "ATTITUDE_SAFOUT")
innet_table_ATTITUDE_SAFOUT_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_SAFOUT",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Outdoor Inclusion
innet_table_ATTITUDE_OUTWEL <- compare_means_ctrl(quantinnet, "ATTITUDE_OUTWEL")
innet_table_ATTITUDE_OUTWEL_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_OUTWEL",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Safety for Swimming
innet_table_ATTITUDE_SWMSAF <- compare_means_ctrl(quantinnet, "ATTITUDE_SWMSAF")
innet_table_ATTITUDE_SWMSAF_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_SWMSAF",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Change in Fish/Wildlife
innet_table_ATTITUDE_CHNGFW <- compare_means_ctrl(quantinnet, "ATTITUDE_CHNGFW")
innet_table_ATTITUDE_CHNGFW_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_CHNGFW",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Change in Rainfall
innet_table_ATTITUDE_CHNGRN <- compare_means_ctrl(quantinnet, "ATTITUDE_CHNGRN")
innet_table_ATTITUDE_CHNGRN_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_CHNGRN",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Change in Temperature
innet_table_ATTITUDE_CHNGTP <- compare_means_ctrl(quantinnet, "ATTITUDE_CHNGTP")
innet_table_ATTITUDE_CHNGTP_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_CHNGTP",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Change in Historical Sites
innet_table_ATTITUDE_CHNGHS <- compare_means_ctrl(quantinnet, "ATTITUDE_CHNGHS")
innet_table_ATTITUDE_CHNGHS_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_CHNGHS",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Perceptions - Climate Change Threat
innet_table_ATTITUDE_CCTHRT <- compare_means_ctrl(quantinnet, "ATTITUDE_CCTHRT")
innet_table_ATTITUDE_CCTHRT_FREQ <- compare_categories_ctrl(
  qualinnet, "ATTITUDE_CCTHRT",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Justice - Agency
innet_table_JUSTICE_AGN <- compare_means_ctrl(quantinnet, "JUSTICE_AGN")
innet_table_JUSTICE_AGN_FREQ <- compare_categories_ctrl(
  qualinnet, "JUSTICE_AGN",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Justice - Distributive
innet_table_JUSTICE_DIST <- compare_means_ctrl(quantinnet, "JUSTICE_DIST")
innet_table_JUSTICE_DIST_FREQ <- compare_categories_ctrl(
  qualinnet, "JUSTICE_DIST",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Justice - Procedural
innet_table_JUSTICE_PRO <- compare_means_ctrl(quantinnet, "JUSTICE_PRO")
innet_table_JUSTICE_PRO_FREQ <- compare_categories_ctrl(
  qualinnet, "JUSTICE_PRO",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))

### Justice - Recognitional
innet_table_JUSTICE_REC <- compare_means_ctrl(quantinnet, "JUSTICE_REC")
innet_table_JUSTICE_REC_FREQ <- compare_categories_ctrl(
  qualinnet, "JUSTICE_REC",
  levels  = c("Not true at all", "A little true", "Moderately true", "Very true", "Completely true"))




################## * COMBINE RESULTS INTO ONE TABLE ##################

# Same as the public combined table; the "_ctrl" columns come along automatically
innet_results <- mget(ls(pattern = "^innet_table_")) %>%
  set_names(~ str_remove(.x, "^innet_table_")) %>%
  map(standardize_results) %>%
  bind_rows(.id = "Question") %>%
  relocate(any_of(c("Question", "Variable", "Measure", "Row", "Category")), .before = 1)

#write.csv(innet_results, file = 'C:/Users/~/TBCS/Trends/2024-2026/Results/trendresults_innetwork.csv', row.names = FALSE)




################## SPATIAL METRICS ##################

library(sf)         
library(mgcv)        
library(spdep)      
library(patchwork) 


######### * SETUP ######### 

# Set coordinate system: EPSG 6443 (units: US feet)
crs_points <- 6443

# Variables to analyze
map_vars <- c(
  NRELATEDNESS     = "Nature relatedness",
  PRIORITY_ENVIRON = "Environmental priorities",
  PRIORITY_ECONOMY = "Economic priorities",
  PRIORITY_INFRAST = "Infrastructure priorities",
  PRIORITY_SOCSERV = "Social services priorities",
  JUSTICE          = "Environmental justice",
  ATTITUDE_CCTHRT  = "Climate change threat",
  ATTITUDE_OPPSAT  = "Satisfaction with opportunities",
  ACTIVE_AVG       = "Active nature engagement",
  FERTLZ_SUMMER    = "Summer fertilizer use")

# Demographics to report how much of a pattern reflects who lives where
demo_vars <- c("AGE", "GENDER", "RACE_CAT", "HHINCOME", "EDUCATION")

grid_cell_ft   <- 2640       # map resolution: 0.5 mile (2,640 feet)
max_dist_ft    <- 5280 * 3   # leave blank any grid cell > 3 miles from a respondent
k_spatial      <- 50         # maximum flexibility of the spatial smooth
min_cell       <- 15         # combine ages 18-24 and 25-34 if any gender x age cell is smaller
pct_meaningful <- 2          # % of variation explained by location to call a pattern "meaningful"

### Prep data

# Load population targets saved from the weighting script
margins <- readRDS("tbcs-trends/population_data/raking_margins.rds")

# Make sure ZIP aggregate is a character string like in the margins
quant <- quant %>%
  mutate(ZIP_AGG = as.character(ZIP_AGG))

# Load watershed boundary for masking (land only; bay is excluded)
boundary <- st_read("tbcs-trends/spatial_data/watershed_boundary.shp", quiet = TRUE) %>%
  st_transform(crs_points) %>%  
  st_make_valid() %>% 
  st_union() %>%
  st_sf() # store it as a spatial data frame (needed for plotting)



######### * RE-RAKE THE POPULATION WITH POINT LOCATIONS ######### 

pts_all <- quant %>% filter(!is.na(POINT_X), !is.na(POINT_Y))

# Create function to combine smallest age groups if any combo cell has fewer than min_cell respondents
collapse_young <- function(x) str_replace(x, "18 - 24|25 - 34", "18 - 34")
if (min(table(pts_all$GENDERAGE, pts_all$WAVE)) < min_cell) {
  message("Thin gender x age cells in the point subset: combining ages 18-24 and 25-34 for raking.")
  pts_all   <- pts_all %>% mutate(GENDERAGE_RAKE = collapse_young(GENDERAGE))
  margin_ga <- margins$genderage %>%
    mutate(GENDERAGE_RAKE = collapse_young(GENDERAGE)) %>%
    group_by(GENDERAGE_RAKE) %>%
    summarise(Population = sum(Population), .groups = "drop")
} else {
  pts_all   <- pts_all %>% mutate(GENDERAGE_RAKE = GENDERAGE)
  margin_ga <- margins$genderage %>% rename(GENDERAGE_RAKE = GENDERAGE)
}
# Convert population counts into target counts that add up to the sample size, so all three margins agree with each other and the weights average 1
to_freq <- function(margin, n) {
  margin %>% mutate(Freq = Population / sum(Population) * n) %>% select(-Population)
}

# Create function to rake one wave's respondents to the three margins
rake_points <- function(df) {
  # Raking fails if a target category has no respondents, so check first
  missing <- c(setdiff(margins$area$ZIP_AGG,     df$ZIP_AGG),
               setdiff(margin_ga$GENDERAGE_RAKE, df$GENDERAGE_RAKE),
               setdiff(margins$race$RACE_CAT,    df$RACE_CAT))
  if (length(missing) > 0) stop("No respondents with points in category: ", paste(missing, collapse = ", "))
  n   <- nrow(df)
  quantweighted <- svydesign(ids = ~1, data = df, weights = ~1)   # start with everyone weighted equally
  r   <- rake(quantweighted,
              sample.margins     = list(~ZIP_AGG, ~GENDERAGE_RAKE, ~RACE_CAT),
              population.margins = list(to_freq(margins$area, n),
                                        to_freq(margin_ga, n),
                                        to_freq(margins$race, n)),
              control = list(maxit = 100, epsilon = 1e-6))
  # Trim only if a weight falls outside the usual 0.2-5 range
  w <- weights(r)
  if (min(w) < 0.2 || max(w) > 5) {
    message("Wave ", df$WAVE[1], ": trimming weights to 0.2-5.")
    r <- trimWeights(r, lower = 0.2, upper = 5, strict = TRUE)
  }
  r
}

# Make a list with one dataframe per wave and rake each one
pts_by_wave <- split(pts_all, pts_all$WAVE)
raked_pts   <- map(pts_by_wave, rake_points)

#Attach the new weights to each wave and stack into one dataframe
pts_all <- map2_dfr(pts_by_wave, raked_pts, ~ mutate(.x, WEIGHT_PTS = weights(.y)))

# Weight diagnostics for the point subset
pts_weight_summary <- map_dfr(raked_pts, function(r) {
  w <- weights(r)
  tibble(n = length(w), min = min(w), max = max(w), mean = mean(w),
         n_eff = sum(w)^2 / sum(w^2),
         deff  = length(w) / (sum(w)^2 / sum(w^2)))
}, .id = "wave")

# Confirm that no weight is outside of 0.2-5
pts_weight_summary

#write.csv(pts_weight_summary,"C:/Users/~/TBCS/Trends/2024-2026/Results/sampleweights_spatial.csv", row.names = FALSE)




######### * RUN SPATIAL STATISTICS ######### 

# Convert respondents into spatial points
pts_sf <- st_as_sf(pts_all, coords = c("POINT_X", "POINT_Y"), crs = crs_points, remove = FALSE)

# Identify how many points fall outside the boundary (they stay in the models, just won't be in map)
message(sum(lengths(st_intersects(pts_sf, boundary)) == 0), " respondent points fall outside the boundary.")

# Model data
mod_df <- pts_all %>%
  mutate(X = POINT_X, Y = POINT_Y,
         w = WEIGHT_PTS / mean(WEIGHT_PTS)) # weight rescaled to average 1

# Create function to measure and test for significant changes between waves
add_owave <- function(df) {
  df$oWAVE <- ordered(df$WAVE, levels = c("2024", "2026"))
  contrasts(df$oWAVE) <- "contr.treatment"
  df
}

# Create helper functions to handle variables that are 0/1 versus continuous (i.e., scores)
is_binary  <- function(y) all(y %in% c(0, 1)) # TRUE for 0/1 variables
family_for <- function(y) if (is_binary(y)) quasibinomial() else gaussian() # what model to use

# Calculate extra % of variation (deviance) explained by a bigger model compared with a smaller one
# Measures how much adding location (or a change surface) explains
dev_gain <- function(big, small) 100 * (summary(big)$dev.expl - summary(small)$dev.expl)

# Fit a weighted GAM. REML is the standard, reliable way to decide how smooth each surface should be
fit_gam <- function(formula, data, fam) {
  gam(formula, data = data, weights = w, family = fam, method = "REML")
}
spatial_analysis_one <- function(v) {
  # Respondents who answered this question
  df  <- mod_df %>% filter(!is.na(.data[[v]])) %>% mutate(y = .data[[v]]) %>% add_owave()
  fam <- family_for(df$y)
  
  # --- Moran's I ---
  # Two respondents share identical coordinates, so shift duplicates by up to 1 foot
  xy  <- cbind(df$X, df$Y)
  dup <- duplicated(xy) | duplicated(xy, fromLast = TRUE)
  xy[dup, ] <- xy[dup, ] + runif(sum(dup) * 2, -1, 1)
  # Use each respondent's 8 nearest neighbors
  lw <- nb2listw(knn2nb(knearneigh(xy, k = 8)), style = "W")
  mi <- moran.mc(df$y, lw, nsim = 999) # permutation test (999 shuffles)
  
  # --- Pooled surface ---
  # Wave only
  g0 <- fit_gam(y ~ WAVE, df, fam)
  # Wave + a smooth surface over location
  g1 <- fit_gam(y ~ WAVE + s(X, Y, k = k_spatial), df, fam)
  
  # --- Change surface ---
  # Calculate the smoothed difference between waves
  g2 <- fit_gam(y ~ oWAVE + s(X, Y, k = k_spatial) + s(X, Y, by = oWAVE, k = k_spatial), df, fam)
  
  # --- Calculate influence of location after accounting for demographics ---
  # Exclude those without demographic info
  dd <- df %>% 
    drop_na(all_of(demo_vars))
  # Build models with demographics (i.e., y ~ WAVE + AGE + GENDER + ...)
  f_demo <- reformulate(c("WAVE", demo_vars), response = "y")  # builds y ~ WAVE + AGE + ...
  d0 <- fit_gam(f_demo, dd, fam)
  d1 <- fit_gam(update(f_demo, . ~ . + s(X, Y, k = k_spatial)), dd, fam)
  
  # Build summary table of results
  tibble(
    Variable       = v,
    Label          = map_vars[[v]],
    Type           = if (is_binary(df$y)) "0/1" else "Score",
    n_points       = nrow(df),
    morans_I       = unname(mi$statistic),
    morans_p       = mi$p.value,
    pct_space      = dev_gain(g1, g0),
    space_edf      = summary(g1)$s.table[1, "edf"],
    space_p        = summary(g1)$s.table[1, "p-value"],
    pct_space_demo = dev_gain(d1, d0),
    space_demo_p   = summary(d1)$s.table[1, "p-value"],
    pct_change     = dev_gain(g2, g1),
    change_edf     = summary(g2)$s.table[2, "edf"],
    change_p       = summary(g2)$s.table[2, "p-value"])
}

set.seed(1614) # make the Moran's I reproducible
spatial_analysis_raw <- map_dfr(names(map_vars), function(v) {
  message("Analyzing ", v, " ...")
  spatial_analysis_one(v)
})

# Adjust p-values for the number of variables analyzed (Benjamini-Hochberg)
spatial_analysis <- spatial_analysis_raw %>%
  mutate(across(c(morans_p, space_p, space_demo_p, change_p),
                ~ p.adjust(.x, method = "BH"), .names = "{.col}_adj")) %>%
  mutate(pattern = case_when(space_p_adj < .05 & pct_space >= pct_meaningful ~ "Meaningful pattern", 
                             space_p_adj < .05 ~ "Small pattern", 
                             TRUE ~ "No pattern"),
         change_pattern = case_when(change_p_adj < .05 ~ "Change varied by location",
                                    TRUE ~ "No evidence"))

# Create tidy reporting table (pmax shows tiny negative values (model-fitting noise) as 0).
spatial_analysis_report <- spatial_analysis %>%
  transmute(
    Variable                          = Label,
    `Respondents with points`         = n_points,
    `Location explains (%)`           = round(pct_space, 2),
    `Spatial p (adj.)`                = round(space_p_adj, 3),
    `Location after demographics (%)` = round(pmax(pct_space_demo, 0), 2),
    `p after demographics (adj.)`     = round(space_demo_p_adj, 3),
    `Moran's I`                       = round(morans_I, 3),
    `Moran's I p (adj.)`              = round(morans_p_adj, 3),
    `Location pattern`                = pattern,
    `Change: location explains (%)`   = round(pmax(pct_change, 0), 2),
    `Change p (adj.)`                 = round(change_p_adj, 3),
    `Change pattern`                  = change_pattern)

#write.csv(spatial_analysis_report, "C:/Users/~/TBCS/Trends/2024-2026/Results/spatialresults.csv", row.names = FALSE)



######### * CREATE PREDICTIVE SURFACES ######### 

# Create prediction grid (centers of the 0.5-mile cells)
grid_sf <- st_make_grid(boundary, cellsize = grid_cell_ft, what = "centers") %>%
  st_sf() %>%
  st_filter(boundary) # used as a visual mask, not a physical boundary to neighbors

# Create table of coordinates
grid_df <- as_tibble(st_coordinates(grid_sf))

# Create function to calculate distance (in ft) from each grid cell to the nearest respondent
nearest_dist <- function(p) {
  idx <- st_nearest_feature(grid_sf, p)
  as.numeric(st_distance(grid_sf, p[idx, ], by_element = TRUE))
}
grid_df$dist_all  <- nearest_dist(pts_sf)                          # any respondent
grid_df$dist_2024 <- nearest_dist(filter(pts_sf, WAVE == "2024"))  # 2024 respondents
grid_df$dist_2026 <- nearest_dist(filter(pts_sf, WAVE == "2026"))  # 2026 respondents

# Create function to generate smoothed surface
predict_surfaces <- function(v) {
  df     <- mod_df %>% filter(!is.na(.data[[v]])) %>% mutate(y = .data[[v]]) %>% add_owave()
  fam    <- family_for(df$y)
  # Show 0/1 outcomes in percentage points, not score points
  binary <- is_binary(df$y)
  scale  <- if (binary) 100 else 1
  
  # Same weighted GAMs as before
  g1 <- fit_gam(y ~ WAVE + s(X, Y, k = k_spatial), df, fam)
  g2 <- fit_gam(y ~ oWAVE + s(X, Y, k = k_spatial) + s(X, Y, by = oWAVE, k = k_spatial), df, fam)
  
  # The grids for predicting
  nd  <- function(wave) mutate(grid_df, WAVE  = factor(wave, levels = c("2024", "2026")))
  ndo <- function(wave) mutate(grid_df, oWAVE = ordered(wave, levels = c("2024", "2026")))
  
  # Pooled surface: average of the two waves' predictions, using values from their original scales
  pooled   <- (predict(g1, nd("2024"), type = "response") +
                 predict(g1, nd("2026"), type = "response")) / 2
  # Calculate the weighted regional average for comparison
  regional <- weighted.mean(df$y, df$w)
  
  # Change surface: predicted 2026 minus predicted 2024
  change <- predict(g2, ndo("2026"), type = "response") -
    predict(g2, ndo("2024"), type = "response")
  
  # Blank out cells too far from respondents
  grid_df %>%
    mutate(Variable = v,
           relative = if_else(dist_all > max_dist_ft, NA_real_,
                              as.numeric(pooled - regional) * scale),
           # For calculating changes, cells without neighbors in BOTH years become blank
           change   = if_else(dist_2024 > max_dist_ft | dist_2026 > max_dist_ft, NA_real_,
                              as.numeric(change) * scale),
           regional = regional * scale)
}

# Run for all variables of interest
surfaces <- map_dfr(names(map_vars), function(v) {
  message("Predicting surfaces for ", v, " ...")
  predict_surfaces(v)
})


######### * MAP PREDICTIVE SURFACES ######### 

### Basemap and map extent

# How far the map extends beyond the watershed's bounding box (feet)
extent_pad_ft <- 5280 * 4   # 4 miles

# The watershed's bounding box, expanded by the padding on every side.
bb <- st_bbox(boundary)
map_xlim <- c(bb[["xmin"]] - extent_pad_ft, bb[["xmax"]] + extent_pad_ft)
map_ylim <- c(bb[["ymin"]] - extent_pad_ft, bb[["ymax"]] + extent_pad_ft)

# Florida basemap
florida <- st_read("tbcs-trends/spatial_data/Florida_boundary.shp", quiet = TRUE) %>%
  st_transform(crs_points) %>%
  st_make_valid() %>%
  st_crop(c(xmin = map_xlim[1], ymin = map_ylim[1], xmax = map_xlim[2], ymax = map_ylim[2]))
basemap_fill   <- "#dcdcdc"
basemap_border <- "#c4c4c4"

# Basemap layer, added first to every map so it sits underneath the surface
basemap_layer <- geom_sf(data = florida, fill = basemap_fill, color = basemap_border, linewidth = 0.2)

# Watershed outline layer, added on top of the surface
outline_layer <- geom_sf(data = boundary, fill = NA, color = "grey30", linewidth = 0.3)

# Map frame: coordinate system and extent
map_coord <- coord_sf(crs = crs_points, xlim = map_xlim, ylim = map_ylim, expand = FALSE, datum = NA)

# Scale bar
scalebar_miles <- 10
sb_x0 <- map_xlim[1] + 0.05 * diff(map_xlim)   # 5% in from the left edge
sb_y0 <- map_ylim[1] + 0.05 * diff(map_ylim)   # 5% up from the bottom edge

# North arrow
na_x  <- sb_x0 + 0.04 * diff(map_xlim)
na_y0 <- sb_y0 + 0.08 * diff(map_ylim)

# List of layers
map_furniture <- list(
  # Scale bar: a line exactly scalebar_miles long, with a label
  annotate("segment", x = sb_x0, xend = sb_x0 + scalebar_miles * 5280,
           y = sb_y0, yend = sb_y0, linewidth = 0.8, color = "grey15"),
  annotate("text", x = sb_x0 + scalebar_miles * 5280 / 2, y = sb_y0,
           label = paste(scalebar_miles, "mi"), vjust = -0.6, size = 2.5, color = "grey15"),
  # North arrow: an upward arrow with an "N". In this coordinate system, up is
  # (very nearly) true north.
  annotate("segment", x = na_x, xend = na_x, y = na_y0, yend = na_y0 + 0.07 * diff(map_ylim),
           arrow = arrow(length = unit(0.18, "cm"), type = "closed"),
           linewidth = 0.6, color = "grey15"),
  annotate("text", x = na_x, y = na_y0 + 0.07 * diff(map_ylim), label = "N",
           vjust = -0.5, size = 2.8, fontface = "bold", color = "grey15"))

# Default color ramp (diverging: blue = lower, light gray = average, red = higher)
map_colors <- c("#0f4a96", "#519ced", "white", "#f07a7b", "#b3292a")
#map_colors <- c("#0f4a96", "#519ced", "#efefef", "#f07a7b", "#b3292a")
#map_colors <- c("#0f4a96", "#519ced", "#faf8bb", "#f07a7b", "#b3292a")
#map_colors <- c("#3f8088", "#679b99", "#96b7a9", "#c6d8b5", "#faf8bb", "#e2cb92", "#c59f6d", "#ae7749", "#92572c")

# Default color scale range (continuous)
lim_score <- surfaces %>%
  filter(Variable != "FERTLZ_SUMMER") %>%
  summarise(m = max(abs(c(relative, change)), na.rm = TRUE)) %>%
  pull(m) %>%
  { ceiling(. * 10) / 10 }
lim_score

# Default color scale range (binary, percentage points)
lim_fert <- surfaces %>%
  filter(Variable == "FERTLZ_SUMMER") %>%
  # Use the largest difference found in ANY map
  summarise(m = max(abs(c(relative, change)), na.rm = TRUE)) %>%
  pull(m) %>%
  ceiling()
lim_fert

# Shared theme for all maps: blank background, legend at the bottom
map_theme <- theme_void(base_size = 9) +
  theme(legend.position  = "bottom",
        legend.title     = element_text(size = 7.5, color = "grey20", hjust = 0.5),
        legend.text      = element_text(size = 7,   color = "grey20"),
        legend.key.width = unit(1.1, "cm"),
        legend.key.height = unit(0.25, "cm"))

# Saved file size (inches)
save_width  <- 6.5
save_height <- 4.25
save_dpi    <- 300


######### * -- Nature relatedness ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "NRELATEDNESS"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "NRELATEDNESS"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_NRELATEDNESS.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")



######### * -- Environmental priorities ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "PRIORITY_ENVIRON"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "PRIORITY_ENVIRON"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_PRIORITY_ENVIRON.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")



######### * -- Economic priorities ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "PRIORITY_ECONOMY"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "PRIORITY_ECONOMY"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_PRIORITY_ECONOMY.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")


######### * -- Infrastructure priorities ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "PRIORITY_INFRAST"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "PRIORITY_INFRAST"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_PRIORITY_INFRAST.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")


######### * -- Social services priorities ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "PRIORITY_SOCSERV"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "PRIORITY_SOCSERV"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_PRIORITY_SOCSERV.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")



######### * -- Comparison of priorities ######### 

# Reshape to one row per grid cell per panel
pri_dat <- surfaces %>%
  filter(Variable %in% c("PRIORITY_ENVIRON", "PRIORITY_ECONOMY", "PRIORITY_INFRAST", "PRIORITY_SOCSERV")) %>%
  mutate(Priority = factor(map_vars[Variable],          # labels, in the order shown top to bottom
                           levels = c("Environmental priorities", "Economic priorities",
                                      "Infrastructure priorities", "Social services priorities"))) %>%
  pivot_longer(c(relative, change), names_to = "Measure", values_to = "value") %>%
  mutate(Measure = factor(Measure, levels = c("relative", "change"),
                          labels = c("Both years combined", "Change, 2024 to 2026")))

map_priorities <- ggplot() +
  basemap_layer +
  geom_tile(data = pri_dat, aes(x = X, y = Y, fill = value),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish,
                       na.value = "transparent",
                       name     = "Difference from regional average (left) or change (right), points on 0-4 scale") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  facet_grid(rows = vars(Priority), cols = vars(Measure)) +
  map_theme +
  theme(strip.text   = element_blank(),
        panel.spacing = unit(0.15, "cm"),
        legend.key.width = unit(2, "cm"))


#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_priorities.png", map_priorities, width = 6.5, height = 9, dpi = save_dpi, bg = "white")



######### * -- Justice ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "JUSTICE"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "JUSTICE"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_JUSTICE.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")


######### * -- Climate change threat ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "ATTITUDE_CCTHRT"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "ATTITUDE_CCTHRT"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_ATTITUDE_CCTHRT.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")


######### * -- Satisfaction with outdoor opportunities ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "ATTITUDE_OPPSAT"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "ATTITUDE_OPPSAT"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_ATTITUDE_OPPSAT.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")



######### * -- Active nature engagement ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "ACTIVE_AVG"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "ACTIVE_AVG"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_score, lim_score),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (points, 0-4 scale)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_ACTIVE_AVG.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")



######### * -- Summer fertilizer use ######### 

map_pooled <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "FERTLZ_SUMMER"), 
            aes(x = X, y = Y, fill = relative),
            width = grid_cell_ft, height = grid_cell_ft) +   # one colored square per grid cell
  outline_layer +                                            # watershed outline on top
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_fert, lim_fert),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Difference from regional average (percentage points)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme
map_change <- ggplot() +
  basemap_layer +
  geom_tile(data = filter(surfaces, Variable == "FERTLZ_SUMMER"), 
            aes(x = X, y = Y, fill = change),
            width = grid_cell_ft, height = grid_cell_ft) +
  outline_layer +
  scale_fill_gradientn(colours  = map_colors,
                       limits   = c(-lim_fert, lim_fert),
                       breaks   = waiver(),
                       oob      = scales::squish, # values beyond the limits take the end color
                       na.value = "transparent",
                       name     = "Change, 2024 to 2026 (percentage points)") +
  guides(fill = guide_colorbar(title.position = "top")) +
  map_furniture +
  map_coord +
  map_theme

map_panel <- map_pooled | map_change

#ggsave("C:/Users/~/TBCS/Trends/2024-2026/Results/map_FERTLZ_SUMMER.png", map_panel, width = save_width, height = save_height, dpi = save_dpi, bg = "white")






