library(tidyverse)
library(survey)


################## CREATE FUNCTIONS FOR LESS REPETITIVE ANALYSES ##################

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
    est <- as.data.frame(svyby(~ind_, ~WAVE, dv, svyciprop, vartype = "ci"))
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


################## DATA PREP ##################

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



################## CONTINUOUS (ONLY) METRICS ##################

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





################## FREQUENCY (ONLY) METRICS ##################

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


################## FREQUENCY & CONTINUOUS METRICS ##################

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




################## SPATIAL METRICS ##################


################## COMBINE RESULTS INTO ONE TABLE FOR EASE ##################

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

#write.csv(all_results, file = '~/TBCS/Trends/2024-2026/Results/trendresults.csv', row.names = FALSE)



