# -----------------------------------------------------------------------------
# Script: 07_referee_revision.R
# Purpose: Additional analyses for the Oxford Open Economics revision
#          (OXECON-2026-067, Reviewer 1)
#
#   Comment 1: timing of marriage relative to schooling
#     R1  Distribution of age at first marriage (<15, 15-17, 18-20, 21-24, 25+)
#     R2  Schooling attainment by marriage-age group (<15, 15-17, 18+, never married)
#     R3  Grade-for-age bound: could attainment have been reached before marriage?
#     F1  Figure: distribution of age at first marriage, by region
#   Comment 2: employment and occupational sorting
#     R4  Work status of all women 18-64 by marriage-age group (+ adjusted gaps)
#     R5  Employer type and industry of wage earners by child marriage
#     R6  Child-marriage wage penalty with and without job controls
#     R8  Occupational group of wage earners; penalty with occupation controls
#
# Run from the project root:  Rscript code/07_referee_revision.R
# Outputs: outputs/referee/  (CSV tables, PNG figure, console log)
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
})
if (!requireNamespace("survey", quietly = TRUE)) install.packages("survey", repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(library(survey))
options(survey.lonely.psu = "adjust")
`%||%` <- function(a, b) if (is.null(a)) b else a

base_path <- getwd()
if (basename(base_path) == "code") { base_path <- dirname(base_path); setwd(base_path) }
out_dir <- file.path(base_path, "outputs", "referee")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
sink(file.path(out_dir, "referee_log.txt"), split = TRUE)

hr <- function(x) cat("\n", strrep("=", 78), "\n", x, "\n", strrep("=", 78), "\n", sep = "")

# ==============================================================================
# 1. LOAD DATA (keep value labels for the job variables before zapping)
# ==============================================================================
raw <- read_dta(file.path(base_path, "data/NLSS_analysis.dta"))

hr("Labels of key variables (check these)")
for (v in c("age_of_marriage", "marital_status", "child_marriage", "employer_main_job",
            "activity_main_job", "worked_wage_job_final", "ever_attended_school",
            "hgstlvl_i", "apprentice_job")) {
  if (v %in% names(raw)) {
    cat("\n--", v, ":", attr(raw[[v]], "label") %||% "(no label)", "\n")
    lb <- attr(raw[[v]], "labels")
    if (!is.null(lb) && length(lb) <= 40) print(lb)
  } else cat("\n--", v, ": NOT IN DATA\n")
}

# Labelled job variables as text
lab_text <- function(x) if (inherits(x, "haven_labelled")) as.character(as_factor(x, levels = "labels")) else as.character(x)
job_vars <- raw %>%
  transmute(hhid, indiv,
            employer_lab = if ("employer_main_job" %in% names(raw)) lab_text(employer_main_job) else NA_character_,
            activity_lab = if ("activity_main_job" %in% names(raw)) lab_text(activity_main_job) else NA_character_)

df <- raw %>% zap_labels() %>% zap_formats() %>% mutate(across(where(is.numeric), as.numeric)) %>%
  left_join(job_vars %>% mutate(across(c(hhid, indiv), as.numeric)), by = c("hhid", "indiv"))

# Schooling fix, identical to 03_analysis_NLSS_Final.R: drop the three nursery years
# (Primary 6 = 6, JS3 = 9, SS3 = 12, Bachelors-4yr = 16) and rebuild experience.
exp_rule <- function(age, yrs) ifelse(yrs > 0, pmax(age - yrs - 6, 0), pmax(age - 10, 0))
df <- df %>% mutate(years_of_schooling = ifelse(years_of_schooling >= 4, years_of_schooling - 3, 0),
                    experience = exp_rule(age, years_of_schooling))

# ==============================================================================
# 2. SAME SAMPLE AS THE PAPER (women 18-64, cleaning as in 03_analysis_NLSS_Final.R)
# ==============================================================================
has_marital <- "marital_status" %in% names(df)
df <- df %>%
  filter(sex == 2, age >= 18, age <= 64) %>%
  mutate(
    has_wage_job = as.numeric(worked_wage_job_final),
    ln_wage_final = ln_wage,
    is_rural = ifelse(sector == 0, 1, 0),
    is_literate = ifelse(literate == 1, 1, 0),
    currently_married = if (has_marital) ifelse(!is.na(marital_status) & marital_status %in% c(1, 2), 1, 0) else 0,
    edu_primary = as.numeric(years_of_schooling >= 1 & years_of_schooling <= 6),
    edu_secondary = as.numeric(years_of_schooling >= 7 & years_of_schooling <= 12),
    edu_higher = as.numeric(years_of_schooling >= 13),
    father_edu_fac = as.factor(father_edu_cat), mother_edu_fac = as.factor(mother_edu_cat),
    religion_fac = as.factor(religion), state_fac = as.factor(state), sector_fac = as.factor(sector),
    wt_norm = wt_final / mean(wt_final, na.rm = TRUE)
  )
m_s <- mean(df$years_of_schooling, na.rm = TRUE); m_e <- mean(df$experience, na.rm = TRUE)
df <- df %>% mutate(years_c = years_of_schooling - m_s, years_c2 = years_c^2,
                    exp_c = experience - m_e, exp_c2 = exp_c^2)

# --- Marriage-age groups ------------------------------------------------------
df <- df %>% mutate(
  age_mar = ifelse(!is.na(age_of_marriage) & age_of_marriage >= 5 & age_of_marriage <= age, age_of_marriage, NA_real_),
  ever_married = as.numeric(!is.na(age_mar)),
  mar_grp = case_when(
    !is.na(age_mar) & age_mar < 15 ~ "Married <15",
    !is.na(age_mar) & age_mar < 18 ~ "Married 15-17",
    !is.na(age_mar)                ~ "Married 18+",
    TRUE                           ~ "Never married"),
  mar_grp = factor(mar_grp, levels = c("Married <15", "Married 15-17", "Married 18+", "Never married")),
  mar_band = cut(age_mar, c(-Inf, 14, 17, 20, 24, Inf), labels = c("<15", "15-17", "18-20", "21-24", "25+")),
  # Attainment markers on the corrected scale (completed formal grades; 0 = none/Quranic only)
  formal_grades = years_of_schooling,
  ever_school   = as.numeric(formal_grades >= 1),  # entered primary
  primary_comp  = as.numeric(formal_grades >= 6),  # completed Primary 6
  jss_comp      = as.numeric(formal_grades >= 9),  # completed JS3
  sss_comp      = as.numeric(formal_grades >= 12), # completed SS3
  tertiary      = as.numeric(formal_grades >= 15)
)


hr("Check: child_marriage in data vs age-at-marriage groups (unweighted)")
print(table(df$mar_grp, df$child_marriage, useNA = "ifany"))

clean_for_heckman <- function(data, y, facs) {
  for (f in facs) {
    if (length(unique(data[[f]])) < 2) next
    bad <- data %>% group_by(.data[[f]]) %>% summarize(m = mean(.data[[y]], na.rm = TRUE), .groups = "drop") %>%
      filter(m == 0 | m == 1) %>% pull(.data[[f]])
    if (length(bad)) data <- data %>% filter(!.data[[f]] %in% bad) %>% mutate(!!sym(f) := droplevels(.data[[f]]))
  }
  data
}
preds <- c("has_wage_job", "years_c", "years_c2", "exp_c", "exp_c2", "child_marriage", "is_rural",
           "state_fac", "sector_fac", "father_edu_fac", "mother_edu_fac", "religion_fac", "wt_norm",
           "edu_primary", "edu_secondary", "edu_higher", "is_literate", "currently_married")

make_samples <- function(d) {
  seq <- d %>% drop_na(all_of(preds)) %>%
    clean_for_heckman("has_wage_job", c("state_fac", "sector_fac", "religion_fac", "father_edu_fac"))
  list(full = seq, work = seq %>% filter(has_wage_job == 1, !is.na(ln_wage_final)))
}
samples <- list(National = make_samples(df), `Northern Nigeria` = make_samples(df %>% filter(zone < 4)))
for (r in names(samples)) cat(sprintf("%s: full sample N = %s; wage earners N = %s\n", r,
                                      nrow(samples[[r]]$full), nrow(samples[[r]]$work)))

des <- function(d) svydesign(ids = ~ea, strata = ~state, weights = ~wt_final, data = d, nest = TRUE)

# Weighted share/mean + SE for a set of 0/1 (or numeric) outcomes by group
wtab <- function(d, vars, by, region, sample_lab) {
  dz <- des(d)
  map_dfr(vars, function(v) {
    f <- as.formula(paste0("~", v)); b <- as.formula(paste0("~", by))
    est <- svyby(f, b, dz, svymean, na.rm = TRUE, keep.var = TRUE)
    tibble(region = region, sample = sample_lab, group = as.character(est[[by]]), variable = v,
           estimate = as.numeric(coef(est)), se = as.numeric(SE(est)))
  }) %>% left_join(d %>% count(group = as.character(.data[[by]]), name = "n_unweighted"), by = "group")
}

# ==============================================================================
# R1. DISTRIBUTION OF AGE AT FIRST MARRIAGE
# ==============================================================================
hr("R1. Age at first marriage, ever-married women 18-64")
r1 <- map_dfr(names(samples), function(r) {
  bind_rows(
    full = samples[[r]]$full, work = samples[[r]]$work, .id = "s") %>%
    filter(ever_married == 1) %>%
    group_by(s) %>% group_modify(function(d, k) {
      dd <- des(d)
      shares <- svymean(~mar_band, dd, na.rm = TRUE)
      q <- svyquantile(~age_mar, dd, 0.5, na.rm = TRUE)
      tibble(band = sub("mar_band", "", names(coef(shares))), share = 100 * as.numeric(coef(shares)), se = 100 * as.numeric(SE(shares)),
             median_age = as.numeric(coef(q))[1], mean_age = as.numeric(coef(svymean(~age_mar, dd))),
             n_ever_married = nrow(d))
    }) %>% ungroup() %>%
    mutate(region = r, sample = recode(s, full = "All women 18-64", work = "Wage earners")) %>% select(-s)
})
print(r1, n = Inf)
write_csv(r1, file.path(out_dir, "R1_age_at_first_marriage.csv"))

# Share of child marriages that happened before 15
r1b <- map_dfr(names(samples), function(r) {
  d <- samples[[r]]$full %>% filter(!is.na(age_mar), age_mar < 18) %>% mutate(lt15 = as.numeric(age_mar < 15))
  e <- svymean(~lt15, des(d))
  tibble(region = r, share_of_child_marriages_before_15 = 100 * as.numeric(coef(e)), se = 100 * as.numeric(SE(e)), n = nrow(d))
})
print(r1b); write_csv(r1b, file.path(out_dir, "R1b_share_child_marriages_before15.csv"))

# F1. Figure: weighted distribution of age at first marriage
fig_d <- map_dfr(names(samples), ~ samples[[.x]]$full %>% filter(ever_married == 1) %>%
                   transmute(region = .x, age_mar = pmin(age_mar, 35), wt_final)) %>%
  group_by(region, age_mar) %>% summarise(w = sum(wt_final), .groups = "drop_last") %>%
  mutate(pct = 100 * w / sum(w), band = case_when(age_mar < 15 ~ "Before 15", age_mar < 18 ~ "15-17", TRUE ~ "18 or older")) %>%
  ungroup() %>% mutate(band = factor(band, c("Before 15", "15-17", "18 or older")))
p <- ggplot(fig_d, aes(age_mar, pct, fill = band)) +
  geom_col(width = 0.85) +
  geom_vline(xintercept = 17.5, linetype = "dashed", linewidth = 0.4, colour = "grey30") +
  facet_wrap(~region, ncol = 2) +
  scale_fill_manual(values = c("Before 15" = "#B2182B", "15-17" = "#EF8A62", "18 or older" = "#9E9E9E"), name = NULL) +
  scale_x_continuous(breaks = seq(10, 35, 5), labels = c(seq(10, 30, 5), "35+")) +
  labs(x = "Age at first marriage (years)", y = "Share of ever-married women (%)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"))
ggsave(file.path(out_dir, "Figure_A7_Age_at_First_Marriage.png"), p, width = 8, height = 4, dpi = 300)

# ==============================================================================
# R2. SCHOOLING ATTAINMENT BY MARRIAGE-AGE GROUP
# ==============================================================================
hr("R2. Schooling by marriage-age group (all women 18-64)")
att_vars <- c("ever_school", "primary_comp", "jss_comp", "sss_comp", "tertiary", "formal_grades")
r2 <- map_dfr(names(samples), ~ bind_rows(
  wtab(samples[[.x]]$full, att_vars, "mar_grp", .x, "All women 18-64"),
  wtab(samples[[.x]]$work, att_vars, "mar_grp", .x, "Wage earners")))
r2 <- r2 %>% mutate(across(c(estimate, se), ~ ifelse(variable == "formal_grades", .x, 100 * .x)))
print(r2 %>% filter(sample == "All women 18-64") %>% select(region, group, variable, estimate, n_unweighted) %>%
        pivot_wider(names_from = variable, values_from = estimate), n = Inf)
write_csv(r2, file.path(out_dir, "R2_schooling_by_marriage_age.csv"))

# ==============================================================================
# R3. GRADE-FOR-AGE BOUND
#   With entry at age 6 and one grade per year, a girl who married at age a could
#   have completed at most (a - 6) grades by then. Attainment above that bound means
#   schooling continued past the age of marriage. Entry at 5 is a conservative check.
# ==============================================================================
hr("R3. Attainment relative to the most a girl could have completed by her marriage age")
r3_data <- function(d, entry) d %>% filter(ever_married == 1, age_mar < 18) %>%
  mutate(max_by_marriage = pmax(age_mar - entry, 0),
         none          = as.numeric(formal_grades == 0),
         within_bound  = as.numeric(formal_grades > 0 & formal_grades <= max_by_marriage),
         beyond_bound  = as.numeric(formal_grades > max_by_marriage),
         grp = ifelse(age_mar < 15, "Married <15", "Married 15-17"))
r3 <- map_dfr(names(samples), function(r) map_dfr(c(6, 5), function(e) {
  d <- r3_data(samples[[r]]$full, e)
  wtab(d, c("none", "within_bound", "beyond_bound"), "grp", r, paste0("Entry age ", e))
})) %>% mutate(across(c(estimate, se), ~ 100 * .x))
print(r3 %>% select(region, sample, group, variable, estimate, n_unweighted) %>%
        pivot_wider(names_from = variable, values_from = estimate), n = Inf)
write_csv(r3, file.path(out_dir, "R3_grade_for_age_bound.csv"))

# By single year of marriage age: attainment vs. maximum possible (entry at 6)
r3b <- map_dfr(names(samples), function(r) samples[[r]]$full %>%
  filter(ever_married == 1, age_mar >= 10, age_mar <= 20) %>%
  group_by(age_mar) %>%
  summarise(region = r, n = n(), max_grades_entry6 = first(age_mar) - 6,
            mean_grades = weighted.mean(formal_grades, wt_final),
            pct_none = 100 * weighted.mean(formal_grades == 0, wt_final),
            pct_primary_comp = 100 * weighted.mean(primary_comp, wt_final), .groups = "drop"))
print(r3b, n = Inf)
write_csv(r3b, file.path(out_dir, "R3b_attainment_by_single_year_marriage_age.csv"))

# ==============================================================================
# R4. WORK STATUS OF ALL WOMEN 18-64 (raw labour module, past 7 days)
# ==============================================================================
hr("R4. Work status by marriage-age group")
lab_path <- file.path(base_path, "data/NGA_2018_LSS_v01_M_CSV/Household/sect4a1_labour.csv")
labour <- read_csv(lab_path, col_types = cols(.default = "c")) %>% rename_with(tolower) %>%
  transmute(hhid = as.numeric(hhid), indiv = as.numeric(indiv),
            w7_wage = as.numeric(s04aq04 %in% "1"), w7_farm = as.numeric(s04aq06 %in% "1"),
            w7_nfe = as.numeric(s04aq09 %in% "1"), w7_appr = as.numeric(s04aq11 %in% c("1", "2"))) %>%
  distinct(hhid, indiv, .keep_all = TRUE)
cat("Raw labour codes (unweighted counts):\n")
print(read_csv(lab_path, col_types = cols(.default = "c"), col_select = c(s04aq04, s04aq06, s04aq09, s04aq11)) %>%
        pivot_longer(everything()) %>% count(name, value))

add_work <- function(d) d %>% left_join(labour, by = c("hhid", "indiv")) %>%
  mutate(across(starts_with("w7_"), ~ replace_na(.x, 0)),
         status = case_when(has_wage_job == 1 ~ "Wage employment",
                            w7_nfe == 1 ~ "Household non-farm enterprise",
                            w7_farm == 1 ~ "Household farm",
                            w7_appr == 1 ~ "Apprenticeship",
                            w7_wage == 1 ~ "Other paid work",
                            TRUE ~ "Not working"),
         any_work = as.numeric(status != "Not working"),
         s_wage = as.numeric(status == "Wage employment"),
         s_nfe = as.numeric(status == "Household non-farm enterprise"),
         s_farm = as.numeric(status == "Household farm"),
         s_none = as.numeric(status == "Not working"),
         cm_lt15 = as.numeric(mar_grp == "Married <15"),
         cm_1517 = as.numeric(mar_grp == "Married 15-17"),
         age2 = age^2)
for (r in names(samples)) samples[[r]]$full <- add_work(samples[[r]]$full)

r4 <- map_dfr(names(samples), ~ wtab(samples[[.x]]$full, c("any_work", "s_wage", "s_nfe", "s_farm", "s_none"),
                                     "mar_grp", .x, "All women 18-64")) %>% mutate(across(c(estimate, se), ~ 100 * .x))
print(r4 %>% select(region, group, variable, estimate, n_unweighted) %>%
        pivot_wider(names_from = variable, values_from = estimate), n = Inf)
write_csv(r4, file.path(out_dir, "R4_work_status_by_marriage_age.csv"))

# Adjusted gaps (linear probability). Controls match the paper's selection equation:
# schooling and experience (quadratics), rural, parental education, state FE, sector FE.
# Reference group: married at 18+ and never married. Weighted (survey design) and unweighted.
ctrl <- "+ years_c + years_c2 + exp_c + exp_c2 + is_rural + father_edu_fac + mother_edu_fac + state_fac + sector_fac"
r4_adj <- map_dfr(names(samples), function(r) {
  d <- samples[[r]]$full; dz <- des(d)
  map_dfr(c("any_work", "s_wage", "s_nfe", "s_farm"), function(y) {
    f <- as.formula(paste(y, "~ cm_lt15 + cm_1517", ctrl))
    mw <- summary(svyglm(f, dz))$coefficients[c("cm_lt15", "cm_1517"), , drop = FALSE]
    mu <- summary(lm(f, data = d))$coefficients[c("cm_lt15", "cm_1517"), , drop = FALSE]
    bind_rows(
      tibble(weights = "Survey weights", term = rownames(mw), estimate_pp = 100 * mw[, 1], se_pp = 100 * mw[, 2], p = mw[, 4]),
      tibble(weights = "Unweighted",     term = rownames(mu), estimate_pp = 100 * mu[, 1], se_pp = 100 * mu[, 2], p = mu[, 4])) %>%
      mutate(region = r, outcome = y, .before = 1)
  })
})
print(r4_adj, n = Inf)
write_csv(r4_adj, file.path(out_dir, "R4b_work_status_adjusted_gaps.csv"))

# ==============================================================================
# R5. JOB TYPE OF WAGE EARNERS BY CHILD MARRIAGE
# ==============================================================================
hr("R5. Employer type of wage earners")
emp_code <- function(d) {
  e7  <- if ("employer_main_job" %in% names(d)) d$employer_main_job else NA_real_
  e12 <- if ("employer_12_months" %in% names(d)) d$employer_12_months else NA_real_
  coalesce(e7, e12)
}
add_emp <- function(d) d %>% mutate(
  emp = emp_code(d),
  employer = factor(case_when(emp %in% 1:3 ~ "Government (federal, state, local)",
                              emp == 5     ~ "Private sector",
                              emp %in% 6:10 ~ "NGO, cooperative, religious or other",
                              TRUE         ~ "Not reported"),
                    levels = c("Government (federal, state, local)", "Private sector",
                               "NGO, cooperative, religious or other", "Not reported")),
  cm = ifelse(child_marriage == 1, "Married before 18", "Not married before 18"))
for (r in names(samples)) samples[[r]]$work <- add_emp(samples[[r]]$work)
cat("Employer code source check (unweighted):\n")
for (r in names(samples)) { cat(r, "\n"); print(table(samples[[r]]$work$emp, useNA = "ifany")) }
r5 <- map_dfr(names(samples), function(r) {
  d <- samples[[r]]$work
  all  <- d %>% count(cm, employer, wt = wt_final) %>% group_by(cm) %>% mutate(pct_all = 100 * n / sum(n)) %>% ungroup() %>% select(-n)
  rep_ <- d %>% filter(employer != "Not reported") %>% count(cm, employer, wt = wt_final) %>% group_by(cm) %>%
    mutate(pct_of_reported = 100 * n / sum(n)) %>% ungroup() %>% select(-n)
  all %>% left_join(rep_, by = c("cm", "employer")) %>%
    left_join(d %>% count(cm, employer, name = "n_unweighted"), by = c("cm", "employer")) %>% mutate(region = r, .before = 1)
})
print(r5, n = Inf)
write_csv(r5, file.path(out_dir, "R5_job_type_wage_earners.csv"))

# ==============================================================================
# R6. WAGE PENALTY WITH AND WITHOUT JOB CONTROLS (Table 2/3 column 3 specification)
# ==============================================================================
hr("R6. Child-marriage coefficient, baseline vs. job controls")
base_f <- "ln_wage_final ~ years_c + years_c2 + exp_c + exp_c2 + child_marriage + is_rural + currently_married + state_fac"
r6 <- map_dfr(names(samples), function(r) {
  d <- samples[[r]]$work
  specs <- list("Baseline (paper, col. 3)" = base_f,
                "+ employer type" = paste(base_f, "+ employer"),
                "Baseline, employer reported only" = base_f,
                "+ employer type, employer reported only" = paste(base_f, "+ employer"))
  imap_dfr(specs, function(f, nm) {
    dd <- if (grepl("reported only", nm)) d %>% filter(employer != "Not reported") %>% mutate(employer = droplevels(employer)) else d
    m <- lm(as.formula(f), data = dd, weights = wt_norm)
    co <- summary(m)$coefficients["child_marriage", ]
    tibble(region = r, spec = nm, beta = co[1], se = co[2], p = co[4],
           pct_effect = 100 * (exp(co[1]) - 1), n = nobs(m), r2 = summary(m)$r.squared)
  })
})
print(r6, n = Inf)
write_csv(r6, file.path(out_dir, "R6_penalty_with_job_controls.csv"))

# ==============================================================================
# R7. PARTICIPATION GAP: PROBIT vs LOGIT vs LPM (paper's probit specification, unweighted)
# ==============================================================================
hr("R7. Child marriage and Pr(wage employment): probit vs logit vs LPM")
if (!requireNamespace("marginaleffects", quietly = TRUE)) install.packages("marginaleffects", repos = "https://cloud.r-project.org")
f_sel <- has_wage_job ~ years_c + years_c2 + exp_c + exp_c2 + child_marriage + is_rural + father_edu_fac + mother_edu_fac + state_fac
r7 <- map_dfr(names(samples), function(r) {
  d <- samples[[r]]$full
  mods <- list(Probit = glm(f_sel, data = d, family = binomial("probit")),
               Logit  = glm(f_sel, data = d, family = binomial("logit")),
               LPM    = lm(f_sel, data = d))
  base <- mean(d$has_wage_job)
  imap_dfr(mods, function(m, nm) {
    a <- marginaleffects::avg_comparisons(m, variables = "child_marriage")
    tibble(region = r, model = nm, ame_pp = 100 * a$estimate, se_pp = 100 * a$std.error, p = a$p.value,
           baseline_pct = 100 * base, pct_of_baseline = 100 * a$estimate / base, n = nobs(m))
  })
})
print(r7, n = Inf)
write_csv(r7, file.path(out_dir, "R7_participation_probit_logit_lpm.csv"))

# ==============================================================================
# R8. OCCUPATIONAL GROUP OF WAGE EARNERS BY CHILD MARRIAGE (raw labour module)
#   Occupation codes: s04aq28b (main job, past 7 days), else s04aq49b (main job,
#   past 12 months). Codes follow ISCO-88; the first digit is the major group.
# ==============================================================================
hr("R8. Occupational group of wage earners")
occ_raw <- read_csv(lab_path, col_types = cols(.default = "c")) %>% rename_with(tolower) %>%
  transmute(hhid = as.numeric(hhid), indiv = as.numeric(indiv),
            occ_code = coalesce(suppressWarnings(as.numeric(s04aq28b)), suppressWarnings(as.numeric(s04aq49b)))) %>%
  distinct(hhid, indiv, .keep_all = TRUE)
occ_levels <- c("Managers and senior officials", "Professionals", "Technicians and associate professionals",
                "Clerical, service and sales workers", "Agricultural, craft and machine-operating workers",
                "Elementary occupations", "Not reported")
add_occ <- function(d) d %>% select(-any_of(c("occ_code", "occ_major", "occupation"))) %>%
  left_join(occ_raw, by = c("hhid", "indiv")) %>%
  mutate(occ_major = case_when(is.na(occ_code)  ~ NA_real_,
                               occ_code == 313  ~ 9,   # building construction labourers
                               occ_code == 812  ~ 8,   # cement and mineral machine operators
                               occ_code >= 1000 ~ floor(occ_code / 1000),
                               TRUE             ~ NA_real_),
         occupation = factor(case_when(occ_major == 1      ~ occ_levels[1],
                                       occ_major == 2      ~ occ_levels[2],
                                       occ_major == 3      ~ occ_levels[3],
                                       occ_major %in% 4:5  ~ occ_levels[4],
                                       occ_major %in% 6:8  ~ occ_levels[5],
                                       occ_major == 9      ~ occ_levels[6],
                                       TRUE                ~ occ_levels[7]), levels = occ_levels))
stopifnot(all(c("hhid", "indiv") %in% names(samples[[1]]$work)))
for (r in names(samples)) samples[[r]]$work <- add_occ(samples[[r]]$work)
cat("Occupation major group by child marriage status (unweighted counts):\n")
for (r in names(samples)) { cat(r, "\n"); print(table(samples[[r]]$work$occ_major, samples[[r]]$work$cm, useNA = "ifany")) }
r8 <- map_dfr(names(samples), function(r) {
  d <- samples[[r]]$work
  d %>% count(cm, occupation, wt = wt_final, .drop = FALSE) %>% group_by(cm) %>%
    mutate(pct = 100 * n / sum(n)) %>% ungroup() %>% select(-n) %>%
    left_join(d %>% count(cm, occupation, name = "n_unweighted", .drop = FALSE), by = c("cm", "occupation")) %>%
    mutate(region = r, .before = 1)
})
print(r8, n = Inf)
write_csv(r8, file.path(out_dir, "R8_occupation_wage_earners.csv"))

# Child-marriage coefficient with occupation controls (same baseline as R6)
r8b <- map_dfr(names(samples), function(r) {
  d <- samples[[r]]$work %>% mutate(occupation = droplevels(occupation), employer = droplevels(employer))
  specs <- list("Baseline (paper, col. 3)" = base_f,
                "+ occupational group" = paste(base_f, "+ occupation"),
                "+ occupational group and employer type" = paste(base_f, "+ occupation + employer"))
  imap_dfr(specs, function(f, nm) {
    m <- lm(as.formula(f), data = d, weights = wt_norm)
    co <- summary(m)$coefficients["child_marriage", ]
    tibble(region = r, spec = nm, beta = co[1], se = co[2], p = co[4],
           pct_effect = 100 * (exp(co[1]) - 1), n = nobs(m), r2 = summary(m)$r.squared)
  })
})
print(r8b, n = Inf)
write_csv(r8b, file.path(out_dir, "R8b_penalty_with_occupation.csv"))

hr("DONE. Files in outputs/referee/")
print(list.files(out_dir))
sink()
