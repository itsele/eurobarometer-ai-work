# Eurobarometer 101.4 (ZA8844): AI-based management and European workers
# Eleonora Volpe
#
# Data: Eurobarometer 101.4 (April-May 2024), GESIS ZA8844, https://doi.org/10.4232/1.14471
# Download the SPSS file from GESIS and save it in the project folder.

library(haven)
library(labelled)
library(survey)
library(srvyr)
library(tidyverse)
library(scales)
library(broom)


# ---- Load the data ----------------------------------------------------------

# user_na = TRUE keeps the "Inap." (not asked) codes visible, so routing can be checked
eb <- read_sav("ZA8844_v1-0-0.sav", user_na = TRUE)
dim(eb)   # 26,404 respondents, 349 variables


# ---- Codebook ---------------------------------------------------------------
# The questionnaire shows what was asked, not how answers are stored in the file

dir.create("output", showWarnings = FALSE)

codebook <- tibble(
    variable     = names(eb),
    question     = map_chr(eb, ~ var_label(.x) %||% NA_character_),
    missing      = map_int(eb, ~ sum(is.na(.x))),   # includes "Inap." (not asked)
    value_labels = map_chr(eb, function(x) {
        labs <- val_labels(x)
        if (is.null(labs)) NA_character_
        else paste0("[", labs, "] ", names(labs), collapse = "; ")
    })
)
write_excel_csv2(codebook, "output/codebook.csv")


# ---- Data checks ------------------------------------------------------------

# d15a_r1: 1 = self-employed, 2 = employed, 3 = not working
# (house persons, students, unemployed, retired)
table(eb$d15a_r1)   # 1,979 / 11,904 / 12,521

# Routing: questions for workers only should have no answers in column 3
table(eb$qb1_4, eb$d15a_r1, useNA = "ifany")   # problem: 12,521 non-workers answered
table(eb$qb3,   eb$d15a_r1, useNA = "ifany")   # correct (employees only)
table(eb$qb4,   eb$d15a_r1, useNA = "ifany")   # correct (employees only)
table(eb$qb9.1, eb$d15a_r1, useNA = "ifany")   # correct (employees only)

# Fix: QB1 item 4 ("impact on your current job") only applies to people in work
eb <- eb %>%
    mutate(qb1_4 = if_else(d15a_r1 %in% 1:2, qb1_4, NA))
table(eb$qb1_4, eb$d15a_r1, useNA = "ifany")   # column 3 now all NA

# Duplicates
anyDuplicated(eb$serialid)   # 0 = no duplicate respondents

# Undefined codes: values not listed in the value labels
eb %>%
    zap_missing() %>%
    select(where(is.labelled)) %>%
    map_dfr(~ tibble(n_undefined = sum(!is.na(.x) & !(.x %in% val_labels(.x)))),
            .id = "variable") %>%
    filter(n_undefined > 0)
# Only d11 (age) and d8 (age at end of education) are flagged: both are numeric,
# with only endpoints or special codes labelled. Categorical variables are clean.


# ---- Analysis dataset -------------------------------------------------------
# Only the AI and work questions (QB), identifiers, weights and demographics

eb_ai <- eb %>%
    select(serialid, country, isocntry, w1, w1de, w22, w92,
           d11, d11r1, d10, d8r2, d15a, d15a_r1, d15a_r2, d15b,
           sd28, sd29, d25, d60, d63, starts_with("qb")) %>%
    zap_missing() %>%                                              # "Inap." -> NA
    mutate(
        qb5_pos = as.numeric(qb5 %in% 1:2),                        # 1 = very/fairly positive, 0 = rest (DK kept in base)
        cntry   = if_else(isocntry %in% c("DE-W", "DE-E"), "DE", isocntry)   # united Germany
    )

# Which weight? w22 ("EU27") is the pre-2013 EU27 and is missing for all of Croatia,
# so w92 is used for EU27 figures, and w1de for country figures
table(eb_ai$isocntry, is.na(eb_ai$w22))

eu  <- eb_ai %>% as_survey_design(weights = w92)
cty <- eb_ai %>% as_survey_design(weights = w1de)


# ---- Validation against the official report (Special Eurobarometer 554) ------

# QB5: robots and AI at work seen positively, EU27 (report: 62%)
eu %>% summarise(pos = survey_mean(qb5_pos, vartype = "ci"))

eu_avg <- eu %>% summarise(v = survey_mean(qb5_pos, vartype = NULL)) %>% pull(v)

# QB7: activity done by digital tech "all the time" or "often", among those who ever worked
# (report: hiring 18, tasks 22, schedules 29, monitoring 24, assessing 21, safety 30)
eb_ai %>%
    filter(!is.na(qb7_1)) %>%
    mutate(
        hiring     = if_else(qb7_1 %in% c(1, 2), 1, 0),
        tasks      = if_else(qb7_2 %in% c(1, 2), 1, 0),
        schedules  = if_else(qb7_3 %in% c(1, 2), 1, 0),
        monitoring = if_else(qb7_4 %in% c(1, 2), 1, 0),
        assessing  = if_else(qb7_5 %in% c(1, 2), 1, 0),
        safety     = if_else(qb7_6 %in% c(1, 2), 1, 0)
    ) %>%
    as_survey_design(weights = w92) %>%
    summarise(across(c(hiring, tasks, schedules, monitoring, assessing, safety),
                     ~ survey_mean(.x, vartype = NULL)))

# QB9: employees informed by their employer (report: 49 any, 16 no details, 18 detailed)
eb_ai %>%
    filter(!is.na(qb9t)) %>%
    mutate(
        any_yes   = if_else(qb9t == 1, 1, 0),
        no_detail = if_else(`qb9.1` == 1, 1, 0),
        detailed  = if_else(`qb9.2` == 1, 1, 0)
    ) %>%
    as_survey_design(weights = w92) %>%
    summarise(across(c(any_yes, no_detail, detailed), ~ survey_mean(.x, vartype = NULL)))

# QB1 item 4: positive impact on own job, workers only (report: 66%)
eb_ai %>%
    filter(d15a_r1 %in% 1:2) %>%
    mutate(qb1_4_pos = if_else(qb1_4 %in% c(1, 2), 1, 0)) %>%
    as_survey_design(weights = w92) %>%
    summarise(pos = survey_mean(qb1_4_pos, vartype = NULL))

# QB11: rule "very" or "somewhat important" (report: 82, 74, 72, 75, 77)
eb_ai %>%
    mutate(
        privacy      = if_else(qb11_1 %in% c(1, 2), 1, 0),
        autodecision = if_else(qb11_2 %in% c(1, 2), 1, 0),
        monitoring   = if_else(qb11_3 %in% c(1, 2), 1, 0),
        transparency = if_else(qb11_4 %in% c(1, 2), 1, 0),
        involve      = if_else(qb11_5 %in% c(1, 2), 1, 0)
    ) %>%
    as_survey_design(weights = w92) %>%
    summarise(across(c(privacy, autodecision, monitoring, transparency, involve),
                     ~ survey_mean(.x, vartype = NULL)))

# Group and country figures are validated in the next two sections.


# ---- Countries --------------------------------------------------------------

by_country <- cty %>%
    group_by(cntry) %>%
    summarise(pos = survey_mean(qb5_pos, vartype = "ci"))

by_country %>% arrange(desc(pos)) %>% print(n = Inf)
# Denmark 85% (report 86), Portugal and Greece about 48% (report 48)

p1 <- ggplot(by_country, aes(x = pos, y = reorder(cntry, pos))) +
    geom_vline(xintercept = eu_avg, linetype = "dashed", colour = "#666666", linewidth = 0.4) +
    annotate("text", x = eu_avg, y = -Inf,
             label = paste0(" EU27 average (", percent(eu_avg, accuracy = 1), ")"),
             hjust = 0, vjust = -0.6, size = 3.2, colour = "#666666") +
    geom_linerange(aes(xmin = pos_low, xmax = pos_upp), colour = "#84b9f3", linewidth = 1.2) +
    geom_point(colour = "#257de0", size = 2.5) +
    scale_x_continuous(labels = percent_format(accuracy = 1), breaks = seq(0.4, 0.9, 0.1)) +
    labs(
        title    = "Who sees robots and AI at work positively?",
        subtitle = "Share answering 'very' or 'fairly positively' (QB5), with 95% confidence intervals",
        x = NULL, y = NULL,
        caption  = paste0("Source: Eurobarometer 101.4 (Apr-May 2024), GESIS ZA8844. ",
                          "Weighted (w1de). Don't know kept in the base.\n",
                          "Intervals assume simple random sampling (sampling points not released).")
    ) +
    theme_minimal(base_size = 11) +
    theme(
        panel.grid.major.y    = element_blank(),
        panel.grid.minor      = element_blank(),
        panel.grid.major.x    = element_line(colour = "#e6e6e6", linewidth = 0.3),
        plot.title            = element_text(face = "bold", colour = "#191919"),
        plot.subtitle         = element_text(colour = "#666666"),
        plot.caption          = element_text(colour = "#666666", hjust = 0, size = 8),
        axis.text             = element_text(colour = "#191919"),
        plot.title.position   = "plot",
        plot.caption.position = "plot"
    )

p1
ggsave("fig_qb5_by_country.png", p1, width = 7, height = 7.5, dpi = 300, bg = "white")


# ---- Groups -----------------------------------------------------------------

# Weighted share positive for each category of a variable, with the number of respondents
breakdown <- function(var, label) {
    eu %>%
        mutate(group = as_factor({{ var }})) %>%   # labels instead of codes
        group_by(group) %>%
        summarise(pos = survey_mean(qb5_pos, vartype = "ci"),
                  n   = unweighted(n())) %>%
        mutate(dimension = label, group = as.character(group))
}

by_group <- bind_rows(
    breakdown(d10,     "Gender"),
    breakdown(d15a_r1, "Work status"),
    breakdown(d11r1,   "Age"),
    breakdown(d8r2,    "Education\n(age finished)"),
    breakdown(d15a_r2, "Occupation"),
    breakdown(d60,     "Difficulty\npaying bills"),
    breakdown(sd29,    "Workplace\nsize"),
    breakdown(sd28,    "Sector")
)

print(by_group, n = Inf)   # compare with the report

# Chart: drop people not asked, groups under 100 respondents, DK and refusals
plot_groups <- by_group %>%
    filter(!dimension %in% c("Gender", "Work status"),
           !is.na(group), group != "NA",
           n >= 100,
           !str_detect(group, "Don't know|DK|Refusal|SPONT")) %>%
    mutate(
        group = str_remove(group, " \\(.*\\)$"),   # drop "(5 to 9 in d15a)" etc.
        group = case_when(
            group == "1"                 ~ "1 person",
            group == "55-98"             ~ "55+",
            str_starts(group, "Service") ~ "Services",
            TRUE                         ~ group
        ),
        group     = fct_rev(fct_inorder(group)),   # natural order, top to bottom
        dimension = fct_inorder(dimension)
    )

p2 <- ggplot(plot_groups, aes(x = pos, y = group)) +
    geom_vline(xintercept = eu_avg, linetype = "dashed", colour = "#666666", linewidth = 0.4) +
    geom_linerange(aes(xmin = pos_low, xmax = pos_upp), colour = "#84b9f3", linewidth = 1.2) +
    geom_point(colour = "#257de0", size = 2.5) +
    facet_grid(rows = vars(dimension), scales = "free_y", space = "free_y", switch = "y") +
    scale_x_continuous(labels = percent_format(accuracy = 1)) +
    labs(
        title    = "Younger, more educated and better-off Europeans view AI at work most positively",
        subtitle = paste0("Share seeing robots and AI at work 'very' or 'fairly positively' (QB5), EU27, ",
                          "with 95% CIs.\nDashed line = EU27 average (", percent(eu_avg, accuracy = 1), ")"),
        x = NULL, y = NULL,
        caption  = paste0("Source: Eurobarometer 101.4 (Apr-May 2024), GESIS ZA8844. Weighted (w92). ",
                          "Groups under 100 respondents, DK and refusals not shown.\n",
                          "Workplace size and sector: currently working respondents only.")
    ) +
    theme_minimal(base_size = 11) +
    theme(
        panel.grid.major.y    = element_blank(),
        panel.grid.minor      = element_blank(),
        panel.grid.major.x    = element_line(colour = "#e6e6e6", linewidth = 0.3),
        strip.placement       = "outside",
        strip.text.y.left     = element_text(angle = 0, hjust = 1, face = "bold", colour = "#191919"),
        panel.spacing.y       = unit(0.8, "lines"),
        plot.title            = element_text(face = "bold", colour = "#191919"),
        plot.subtitle         = element_text(colour = "#666666"),
        plot.caption          = element_text(colour = "#666666", hjust = 0, size = 8),
        axis.text             = element_text(colour = "#191919"),
        plot.title.position   = "plot",
        plot.caption.position = "plot"
    )

p2
ggsave("fig_qb5_by_group.png", p2, width = 8, height = 9, dpi = 300, bg = "white")


# ---- Who is positive among workers: regression m1 ----------------------------

# Workers only: workplace size and sector were only asked to people in work
workers <- eb_ai %>%
    filter(d15a_r1 %in% 1:2) %>%   # self-employed + employed
    zap_labels() %>%               # plain numbers, easier to recode
    mutate(
        female = case_when(d10 == 2 ~ 1, d10 == 1 ~ 0),
        age    = factor(d11r1, levels = 1:4, labels = c("15-24", "25-39", "40-54", "55+")),
        educ   = factor(d8r2,  levels = 1:3, labels = c("Up to 15", "16-19", "20+")),
        occ    = factor(d15a_r2, levels = c(4, 1, 2, 3),
                        labels = c("Manual workers", "Self-employed", "Managers", "Other white collars")),
        bills  = factor(d60, levels = 1:3,
                        labels = c("Most of the time", "From time to time", "Almost never/never")),
        size   = factor(case_when(sd29 %in% c(1, 2, 6) ~ "1-9",   # 6 = "DK but fewer than 10"
                                  sd29 == 3 ~ "10-49",
                                  sd29 == 4 ~ "50-250",
                                  sd29 == 5 ~ "250+"),
                        levels = c("1-9", "10-49", "50-250", "250+")),
        sector = factor(sd28, levels = c(2, 1, 3, 4, 5),
                        labels = c("Manufacturing", "Agriculture", "Logistics", "Services", "Public sector"))
    )

# Keep only workers with an answer on every variable
reg_data <- workers %>%
    drop_na(qb5_pos, female, age, educ, occ, bills, size, sector)

nrow(workers)    # 13,883
nrow(reg_data)   # 12,967

des <- reg_data %>% as_survey_design(weights = w92)

# Weighted linear probability model with country fixed effects:
# coefficients are differences in percentage points from the reference group
m1 <- svyglm(qb5_pos ~ female + age + educ + occ + bills + size + sector + cntry,
             design = des)

tidy(m1, conf.int = TRUE) %>%
    filter(term != "(Intercept)", !str_starts(term, "cntry")) %>%   # country terms are controls
    mutate(across(c(estimate, conf.low, conf.high), ~ round(.x * 100, 1)),
           p.value = round(p.value, 3)) %>%
    select(term, estimate, conf.low, conf.high, p.value) %>%
    print(n = Inf)

# Chart: coefficients with readable labels, reference groups shown at 0
coefs <- tidy(m1, conf.int = TRUE) %>%
    filter(term != "(Intercept)", !str_starts(term, "cntry")) %>%
    mutate(
        variable = case_when(
            term == "female"           ~ "Gender",
            str_starts(term, "age")    ~ "Age",
            str_starts(term, "educ")   ~ "Education\n(age finished)",
            str_starts(term, "occ")    ~ "Occupation",
            str_starts(term, "bills")  ~ "Difficulty\npaying bills",
            str_starts(term, "size")   ~ "Workplace\nsize",
            str_starts(term, "sector") ~ "Sector"
        ),
        level = if_else(term == "female", "Woman",
                        str_remove(term, "^(age|educ|occ|bills|size|sector)")),
        ref = FALSE
    ) %>%
    select(variable, level, estimate, conf.low, conf.high, ref)

refs <- tibble(
    variable = c("Gender", "Age", "Education\n(age finished)", "Occupation",
                 "Difficulty\npaying bills", "Workplace\nsize", "Sector"),
    level    = c("Man", "15-24", "Up to 15", "Manual workers", "Most of the time", "1-9", "Manufacturing"),
    estimate = 0, conf.low = NA, conf.high = NA, ref = TRUE
)

plot_m1 <- bind_rows(refs, coefs) %>%
    mutate(variable = factor(variable, levels = refs$variable)) %>%
    arrange(variable) %>%                                  # reference first in each panel
    mutate(level = if_else(ref, paste0(level, " (ref.)"), level),
           level = fct_rev(fct_inorder(level)),
           across(c(estimate, conf.low, conf.high), ~ .x * 100))   # to percentage points

p3 <- ggplot(plot_m1, aes(x = estimate, y = level)) +
    geom_vline(xintercept = 0, colour = "#666666", linewidth = 0.4) +
    geom_linerange(aes(xmin = conf.low, xmax = conf.high), colour = "#84b9f3", linewidth = 1.2, na.rm = TRUE) +
    geom_point(data = filter(plot_m1, !ref), colour = "#257de0", size = 2.5) +
    geom_point(data = filter(plot_m1, ref), shape = 21, fill = "white", colour = "#666666", size = 2.5) +
    facet_grid(rows = vars(variable), scales = "free_y", space = "free_y", switch = "y") +
    scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, " pp")) +
    labs(
        title    = "Among workers, occupation matters most for views of AI at work",
        subtitle = paste0("Difference in probability of seeing robots and AI at work positively (QB5),\n",
                          "compared with the reference group, holding all other factors and country constant"),
        x = NULL, y = NULL,
        caption  = paste0("Source: Eurobarometer 101.4 (Apr-May 2024), GESIS ZA8844. ",
                          "Currently working respondents, n = 12,967.\n",
                          "Weighted linear probability model (w92) with country fixed effects; 95% confidence intervals.")
    ) +
    theme_minimal(base_size = 11) +
    theme(
        panel.grid.major.y    = element_blank(),
        panel.grid.minor      = element_blank(),
        panel.grid.major.x    = element_line(colour = "#e6e6e6", linewidth = 0.3),
        strip.placement       = "outside",
        strip.text.y.left     = element_text(angle = 0, hjust = 1, face = "bold", colour = "#191919"),
        panel.spacing.y       = unit(0.8, "lines"),
        plot.title            = element_text(face = "bold", colour = "#191919"),
        plot.subtitle         = element_text(colour = "#666666"),
        plot.caption          = element_text(colour = "#666666", hjust = 0, size = 8),
        axis.text             = element_text(colour = "#191919"),
        plot.title.position   = "plot",
        plot.caption.position = "plot"
    )

p3
ggsave("fig_qb5_regression.png", p3, width = 8, height = 8.5, dpi = 300, bg = "white")


# ---- Exposure to AI-based management (QB7) ------------------------------------

reg_data <- reg_data %>%
    mutate(
        # One yes/no column per activity: 1 = "yes, all the time" or "yes, often"
        hiring     = if_else(qb7_1 %in% c(1, 2), 1, 0),
        tasks      = if_else(qb7_2 %in% c(1, 2), 1, 0),
        schedules  = if_else(qb7_3 %in% c(1, 2), 1, 0),
        monitoring = if_else(qb7_4 %in% c(1, 2), 1, 0),
        assessing  = if_else(qb7_5 %in% c(1, 2), 1, 0),
        safety     = if_else(qb7_6 %in% c(1, 2), 1, 0),   # protects rather than manages: kept separate

        # How many of the five management activities apply (0 to 5)
        alg_n = hiring + tasks + schedules + monitoring + assessing,

        # Grouped into three levels ("None" = reference group)
        alg_cat = case_when(
            alg_n == 0 ~ "None",
            alg_n <= 2 ~ "1-2 activities",
            alg_n >= 3 ~ "3-5 activities"
        ),
        alg_cat = factor(alg_cat, levels = c("None", "1-2 activities", "3-5 activities"))
    )

table(reg_data$alg_n)

des <- reg_data %>% as_survey_design(weights = w92)

# Who is exposed? Share with at least one activity, by occupation
des %>%
    mutate(exposed_any = if_else(alg_n > 0, 1, 0)) %>%
    group_by(occ) %>%
    summarise(share_exposed  = survey_mean(exposed_any, vartype = NULL),
              avg_activities = survey_mean(alg_n, vartype = NULL))

# m2: does the amount of exposure matter? (safety as a control)
m2 <- svyglm(qb5_pos ~ female + age + educ + occ + bills + size + sector +
                 alg_cat + safety + cntry,
             design = des)

tidy(m2, conf.int = TRUE) %>%
    filter(str_detect(term, "^(occ|alg|safety)")) %>%
    mutate(across(c(estimate, conf.low, conf.high), ~ round(.x * 100, 1)),
           p.value = round(p.value, 3)) %>%
    select(term, estimate, conf.low, conf.high, p.value)

# m3: which activities matter? The six activities as separate variables in the same model
m3 <- svyglm(qb5_pos ~ female + age + educ + occ + bills + size + sector +
                 hiring + tasks + schedules + monitoring + assessing + safety + cntry,
             design = des)

tidy(m3, conf.int = TRUE) %>%
    filter(term %in% c("hiring", "tasks", "schedules", "monitoring", "assessing", "safety")) %>%
    mutate(across(c(estimate, conf.low, conf.high), ~ round(.x * 100, 1)),
           p.value = round(p.value, 3)) %>%
    select(term, estimate, conf.low, conf.high, p.value)

# Chart: exposure and occupation from m2 (model also controls for safety)
coefs_m2 <- tidy(m2, conf.int = TRUE) %>%
    filter(str_detect(term, "^(occ|alg_cat)")) %>%
    mutate(
        variable = case_when(
            str_starts(term, "alg_cat") ~ "AI-based management\nat own workplace",
            str_starts(term, "occ")     ~ "Occupation"
        ),
        level = str_remove(term, "^(alg_cat|occ)"),
        ref = FALSE
    ) %>%
    select(variable, level, estimate, conf.low, conf.high, ref)

refs_m2 <- tibble(
    variable = c("AI-based management\nat own workplace", "Occupation"),
    level    = c("None", "Manual workers"),
    estimate = 0, conf.low = NA, conf.high = NA, ref = TRUE
)

plot_m2 <- bind_rows(refs_m2, coefs_m2) %>%
    mutate(variable = factor(variable, levels = refs_m2$variable)) %>%
    arrange(variable) %>%
    mutate(level = if_else(ref, paste0(level, " (ref.)"), level),
           level = fct_rev(fct_inorder(level)),
           across(c(estimate, conf.low, conf.high), ~ .x * 100))

p5 <- ggplot(plot_m2, aes(x = estimate, y = level)) +
    geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.4) +
    geom_linerange(aes(xmin = conf.low, xmax = conf.high), colour = "#84b9f3", linewidth = 1.2, na.rm = TRUE) +
    geom_point(data = filter(plot_m2, !ref), colour = "#257de0", size = 2.5) +
    geom_point(data = filter(plot_m2, ref), shape = 21, fill = "white", colour = "grey40", size = 2.5) +
    facet_grid(rows = vars(variable), scales = "free_y", space = "free_y", switch = "y") +
    scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, " pp")) +
    labs(
        title    = "Workers exposed to AI-based management are much more positive about AI at work",
        subtitle = paste0("Difference in probability of seeing robots and AI at work positively (QB5),\n",
                          "compared with the reference group, holding other factors and country constant"),
        x = NULL, y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
        panel.grid.major.y  = element_blank(),
        panel.grid.minor    = element_blank(),
        plot.title          = element_text(face = "bold"),
        plot.subtitle       = element_text(colour = "grey40"),
        strip.placement     = "outside",
        strip.text.y.left   = element_text(angle = 0, hjust = 1, face = "bold"),
        plot.title.position = "plot"
    )

p5
ggsave("fig_exposure_regression.png", p5, width = 8, height = 4.5, dpi = 300, bg = "white")


# ---- Experience vs opinion of the same use (QB7 x QB8) -----------------------

# Each QB7 experience is matched with the QB8 opinion on the same use.
# QB8: 1-2 = positive, 3-4 = negative, 5 = don't know
pairs <- tribble(
    ~experience,  ~opinion, ~activity,
    "hiring",     "qb8_2",  "Hiring",
    "tasks",      "qb8_3",  "Allocating tasks",
    "schedules",  "qb8_3",  "Work schedules",
    "monitoring", "qb8_6",  "Monitoring",
    "assessing",  "qb8_7",  "Assessing performance",
    "safety",     "qb8_5",  "Safety"
)

# One regression per pair: opinion of the use ~ experience of that use + controls.
# dk_excluded = TRUE compares only people who gave an opinion (main result);
# FALSE keeps "don't know" in the base as "not positive" (robustness check).
run_pair <- function(experience, opinion, activity, dk_excluded = TRUE) {
    d <- reg_data %>%
        mutate(op_pos = if (dk_excluded) {
            case_when(.data[[opinion]] %in% 1:2 ~ 1,
                      .data[[opinion]] %in% 3:4 ~ 0,
                      TRUE ~ NA_real_)
        } else {
            if_else(.data[[opinion]] %in% 1:2, 1, 0)
        })
    f <- as.formula(paste("op_pos ~ female + age + educ + occ + bills + size + sector + cntry +",
                          experience))
    m <- svyglm(f, design = as_survey_design(d, weights = w92))
    tidy(m, conf.int = TRUE) %>%
        filter(term == experience) %>%
        mutate(activity = activity)
}

gaps    <- pmap_dfr(pairs, run_pair, dk_excluded = TRUE)
gaps_dk <- pmap_dfr(pairs, run_pair, dk_excluded = FALSE)

# Main result and "don't know" check side by side: the gaps barely change
left_join(
    gaps    %>% transmute(activity, dk_excluded = round(estimate * 100, 1)),
    gaps_dk %>% transmute(activity, dk_kept     = round(estimate * 100, 1)),
    by = "activity"
)

# Raw weighted shares positive, exposed vs not exposed (DK excluded), for the chart
shares_pair <- function(experience, opinion, activity) {
    reg_data %>%
        mutate(op_pos  = case_when(.data[[opinion]] %in% 1:2 ~ 1,
                                   .data[[opinion]] %in% 3:4 ~ 0,
                                   TRUE ~ NA_real_),
               exposed = .data[[experience]]) %>%
        filter(!is.na(op_pos)) %>%
        as_survey_design(weights = w92) %>%
        group_by(exposed) %>%
        summarise(share = survey_mean(op_pos, vartype = NULL)) %>%
        mutate(activity = activity)
}

shares <- pmap_dfr(pairs, shares_pair)
print(shares, n = Inf)   # e.g. monitoring: about 25% (not exposed) vs under 60% (exposed)

wide <- shares %>%
    mutate(exposed = if_else(exposed == 1, "yes", "no")) %>%
    pivot_wider(names_from = exposed, values_from = share) %>%
    left_join(select(gaps, activity, estimate), by = "activity") %>%
    mutate(activity = fct_reorder(activity, estimate))   # biggest gap at the top

long <- shares %>%
    mutate(group    = factor(if_else(exposed == 1, "Used at own workplace", "Not used at own workplace"),
                             levels = c("Not used at own workplace", "Used at own workplace")),
           activity = factor(activity, levels = levels(wide$activity)))

p4 <- ggplot() +
    geom_segment(data = wide, aes(x = no, xend = yes, y = activity, yend = activity),
                 colour = "#cccccc", linewidth = 1.2) +
    geom_point(data = long, aes(x = share, y = activity, colour = group), size = 3) +
    geom_text(data = wide, aes(x = 1.1, y = activity, label = paste0("+", round(estimate * 100), " pp")),
              hjust = 1, size = 3.4, colour = "#191919") +
    annotate("text", x = 1.1, y = nrow(wide) + 0.7, label = "Adjusted gap",
             hjust = 1, size = 3.2, fontface = "bold", colour = "#191919") +
    scale_colour_manual(values = c("Not used at own workplace" = "#f47230",
                                   "Used at own workplace"     = "#257de0"),
                        name = NULL) +
    scale_x_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1.12), breaks = seq(0, 1, 0.2)) +
    scale_y_discrete(expand = expansion(add = c(0.6, 1.1))) +
    labs(
        title    = "Workers who experience AI-based management view it far more positively",
        subtitle = paste0("Share viewing each use of digital technology/AI at work positively (QB8),\n",
                          "by whether that use occurs at their own workplace (QB7)"),
        x = NULL, y = NULL,
        caption  = paste0("Source: Eurobarometer 101.4 (Apr-May 2024), GESIS ZA8844. Currently working respondents; ",
                          "'don't know' excluded. Weighted (w92).\n",
                          "Dots: raw weighted shares. Adjusted gap: linear probability model controlling for gender, age, ",
                          "education, occupation,\nbills difficulty, workplace size, sector and country.")
    ) +
    theme_minimal(base_size = 11) +
    theme(
        legend.position       = "top",
        legend.justification  = "left",
        legend.text           = element_text(colour = "#191919"),
        panel.grid.major.y    = element_blank(),
        panel.grid.minor      = element_blank(),
        panel.grid.major.x    = element_line(colour = "#e6e6e6", linewidth = 0.3),
        plot.title            = element_text(face = "bold", colour = "#191919"),
        plot.subtitle         = element_text(colour = "#666666"),
        plot.caption          = element_text(colour = "#666666", hjust = 0, size = 8),
        axis.text             = element_text(colour = "#191919"),
        plot.title.position   = "plot",
        plot.caption.position = "plot"
    )

p4
ggsave("fig_qb7_qb8_experience.png", p4, width = 8.5, height = 5.5, dpi = 300, bg = "white")


# ---- Support for rules by exposure (QB11) -------------------------------------
# QB11 codes: 1 very important, 2 somewhat, 3 not very, 4 not at all, 5 don't know

reg_data <- reg_data %>%
    mutate(
        # "Important" = very or somewhat important (1 or 2)
        privacy_imp       = if_else(qb11_1 %in% c(1, 2), 1, 0),
        autodecision_imp  = if_else(qb11_2 %in% c(1, 2), 1, 0),
        monitoring_imp    = if_else(qb11_3 %in% c(1, 2), 1, 0),
        transparency_imp  = if_else(qb11_4 %in% c(1, 2), 1, 0),
        involve_imp       = if_else(qb11_5 %in% c(1, 2), 1, 0),

        # "Very important" only (1)
        privacy_very      = if_else(qb11_1 == 1, 1, 0),
        autodecision_very = if_else(qb11_2 == 1, 1, 0),
        monitoring_very   = if_else(qb11_3 == 1, 1, 0),
        transparency_very = if_else(qb11_4 == 1, 1, 0),
        involve_very      = if_else(qb11_5 == 1, 1, 0)
    )

des <- reg_data %>% as_survey_design(weights = w92)

# % "important", by exposure level
des %>%
    group_by(alg_cat) %>%
    summarise(across(ends_with("_imp"), ~ survey_mean(.x, vartype = NULL)))

# % "very important", by exposure level
des %>%
    group_by(alg_cat) %>%
    summarise(across(ends_with("_very"), ~ survey_mean(.x, vartype = NULL)))

# Full answer distribution for "limiting automated monitoring"
des %>%
    mutate(answer = factor(qb11_3, levels = 1:5,
                           labels = c("Very important", "Somewhat important", "Not very important",
                                      "Not at all important", "Don't know"))) %>%
    group_by(alg_cat, answer) %>%
    summarise(share = survey_mean(vartype = NULL))
