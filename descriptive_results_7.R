# ==============================================================================
# descriptive_results_7.R
#
# Step 7 of the pipeline. Produces the descriptive results on who emigrated:
# (1) the composition of emigrants and stayers on background, education,
# family, attitudes and employment; (2) the gaps between emigrants and stayers
# in TIMSS 2011 and PISA 2012 test scores; (3) the probability of emigration
# along the test-score distribution. Writes the tables the paper and the
# descriptive report read, and draws three figures.
#
# Usage:   Rscript descriptive_results_7.R     (from the project root; about
#          three minutes on a laptop, most of it building replicate weights
#          and refitting the curves)
#
# Inputs:  data_cleaned/df_migration_recoded.csv   analysis file, one row per
#            member of the original TIMSS 2011 sample (written by
#            variable_recoding_5.R)
#          data_cleaned/df_all_waves_joined.rds    the full joined panel; used
#            here only for the five "plausible values" of each test score
#
# Outputs: results/composition_shares.csv
#            one row per characteristic x category x group (emigrant, stayer):
#            variable, variable_label, category, group, share, ci_lower,
#            ci_upper, n_valid, n_category, n_missing, a_priori, sheet,
#            in_figure, variable_order
#          results/descriptive_extras.csv
#            further results quoted in the paper's text (section 3b):
#            item, group, estimate, ci_lower, ci_upper, n_valid, n_category
#          results/test_score_gaps.csv
#            one row per test x treatment of the plausible values:
#            test, assessment, subject, treatment, n_emigrants, n_stayers,
#            mean_emigrants, mean_stayers, gap, se, ci_lower, ci_upper, t,
#            share_variance_between_pv, sd_international, sd_cohort,
#            gap_in_sd_international, se_in_sd_international,
#            gap_in_sd_cohort, se_in_sd_cohort
#          results/emigration_test_score_curves.csv
#            var, percentile, fit, lo, hi, label, source
#          results/session_info_script7.txt        R and package versions
#          graphs/emigration_composition_sheet1.jpg, _sheet2.jpg
#          graphs/emigration_test_scores.{pdf,png,jpg}
#          paper/figures/composition_sheet1.jpg, composition_sheet2.jpg,
#          test_scores.jpg                         copies for the paper
#
# Depends: tidyverse, survey, haven, scales.
#
# Rewritten November 2026 (formerly graphs_emigration_dotplot_7.R): the
# composition table and figures moved here from the descriptive report;
# occupation now uses a priori ISCO major groups; test-score gaps added with
# plausible values handled properly; bands of the test-score curves corrected;
# the two emigration-rate dot plots dropped.
# ==============================================================================
#
# ==============================================================================
# GUIDE FOR READERS
# ==============================================================================
# Why this script exists. The paper describes how emigrants differ from those
# who stayed. Every number in that description has to come from one place, so
# that the table, the figures and the text cannot disagree. This script is
# that place.
#
# The sample throughout is the one used for the emigration rate in
# emigrants_estimate_6.R: panel members who lived in Russia in 2021, whose
# residence in 2022-23 is known, and who answered wave 12 (2023) and so have
# the wave-12 weight. That is about 3,000 people, some 80 of them emigrants;
# the exact numbers are printed at the end of the run. (A few more emigrants
# are known but did not answer in 2023; they have no weight and cannot enter
# weighted results.)
#
# The sampling design. The panel descends from the Russian TIMSS 2011 sample
# (210 schools in 42 regions). For variance estimation TIMSS supplies
#   JKZONE  63 "jackknife zones", each pairing schools that were adjacent in
#           the sampling list, and
#   JKREP   the two halves of each zone (126 half-zones).
# Treating zones as strata and half-zones as the sampled units reproduces the
# variance of the real design. They are not literal strata and schools.
#
# Part 1, composition. For each characteristic (say, mother's education) and
# each of its categories, the script computes the weighted share of emigrants
# in that category and the weighted share of stayers in it, each with a 95%
# confidence interval. Shares are among people with a valid answer; the
# number without one is reported next to them, separately for emigrants and
# stayers, because with about 80 emigrants a variable that half of them did not
# answer rests on about 40 people.
#   A note on occupation. Two classifications are in the output. The one used
#   in the paper is "a priori": the ten major groups of ISCO-08 (the first
#   digit of the occupation code) plus "not employed". The older grouping
#   isco_group_wave10 split professionals into bands ordered by emigration
#   rate, i.e. it was formed with the outcome, and the industry grouping was
#   hand-picked partly on emigration rates. Both are kept for the descriptive
#   report and flagged a_priori = FALSE; they should not be read as evidence
#   of which occupations emigrate, because the categories were drawn to make
#   the differences large.
#
# Part 2, test-score gaps. Mean score of emigrants minus mean score of
# stayers, for five tests, with standard errors that allow both for the
# sampling design and for the fact that an individual's score is itself
# uncertain ("plausible values"; explained in section 5).
#
# Part 3, test-score curves. The share emigrating at each point of the score
# distribution, as a smooth curve, with 95% bands from replicate weights
# (explained in section 6).
#
# Steps, in order (section numbers match the dividers below):
#   1. Set-up
#   2. Data, derived variables and survey design
#   3. Composition of emigrants and stayers (table)
#   4. Composition figures (two sheets)
#   5. Test-score gaps
#   6. Test-score curves and figure
#   7. Save results and session information
# ==============================================================================


# ---- 1. set-up ---------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)  # data manipulation and plotting
  library(survey)     # design-based estimation, replicate weights
})

# why: the seed fixes the random draws behind the replicate weights, so the
# bands of the test-score figure are identical on every run.
seed <- 20261115
n_replicates <- 1000

# why: several estimates are made within one group (the emigrants) or
# among people with a valid answer. A zone can then be left with one of its
# two halves. "adjust" lets the survey package still compute a (conservative)
# variance instead of stopping with an error.
options(survey.lonely.psu = "adjust")


# ---- 2. data, derived variables and survey design ----------------------------

df_all <- read_csv("data_cleaned/df_migration_recoded.csv",
                   show_col_types = FALSE, guess_max = 5000)
stopifnot(is.character(df_all$isco08_code_wave10))  # codes keep leading zeros

# --- occupation in 2021 by ISCO-08 major group (a priori) ---
# The ISCO-08 code has four digits; the first is the major group. Rules, the
# same as in feature_curation_9.R (section 3):
#   - code "0000" is what isco_coding_4.py gives to answers it could not
#     classify. It is treated as missing; taken at face value its first digit,
#     0, would put these people in the armed forces;
#   - a code that does not have four digits is treated as missing;
#   - people without a code who said in wave 10 that they were not working,
#     or were on parental or unpaid leave, are "Not employed": that is their
#     answer, not missing data;
#   - everyone else without a code is missing.
isco_major_labels <- c(
  "1" = "1 Managers",
  "2" = "2 Professionals",
  "3" = "3 Technicians and associate professionals",
  "4" = "4 Clerical support workers",
  "5" = "5 Service and sales workers",
  "6" = "6 Skilled agricultural workers",
  "7" = "7 Craft and related trades workers",
  "8" = "8 Plant and machine operators",
  "9" = "9 Elementary occupations",
  "0" = "0 Armed forces occupations"
)
not_working_answers <- c(
  "не работаю",                                                         # not working
  "нахожусь в отпуске – декретном или по уходу за ребёнком до 3-х лет", # parental leave
  "нахожусь в неоплачиваемом отпуске"                                   # unpaid leave
)

df_all <- df_all |>
  mutate(
    isco4_clean = if_else(!is.na(isco08_code_wave10) &
                            (isco08_code_wave10 == "0000" | nchar(isco08_code_wave10) != 4),
                          NA_character_, isco08_code_wave10),
    isco_major_wave10 = case_when(
      !is.na(isco4_clean) ~ unname(isco_major_labels[substr(isco4_clean, 1, 1)]),
      employment_status_wave10 %in% not_working_answers ~ "Not employed",
      TRUE ~ NA_character_
    ),

    # --- "Is Russia heading in the right direction?" (wave 11, autumn 2022) ---
    # Five answers collapsed to three. "Hard to say" is an answer respondents
    # chose, not a refusal, so it is a category and not missing.
    # NB: this was asked in 2022, when some emigrants had already left.
    russia_direction3_wave11 = case_when(
      str_detect(russia_direction_wave11_en, "wrong") ~ "Wrong direction",
      str_detect(russia_direction_wave11_en, "right") ~ "Right direction",
      russia_direction_wave11_en == "hard to say"     ~ "Hard to say"
    ),

    # --- readiness to move abroad (wave 10, 2021) ---
    # The question asked where the respondent would be ready to move. "Ready
    # to move abroad" = "to another country" or "ready to move anywhere", the
    # definition used for the benchmark model in feature_curation_9.R.
    # "Hard to say" (затрудняюсь ответить) is missing; all other answers are
    # "Not ready". why (changed 18 November 2026): "hard to say" used to count
    # as "Not ready" here but as missing in the regression, so Table 1 and
    # Table 3 of the paper used two definitions of one variable. The number
    # who found it hard to say is exported in section 3b.
    ready_abroad_wave10 = case_when(
      is.na(emigration_readiness_wave10) ~ NA_character_,
      emigration_readiness_wave10 == "затрудняюсь ответить" ~ NA_character_,
      emigration_readiness_wave10 %in% c("в другую страну",
                                         "готов(-а) переехать куда угодно") ~
        "Ready to move abroad",
      TRUE ~ "Not ready to move abroad"
    ),

    # --- work in the army, police or security services (wave 10, 2021) ---
    # The wave-10 question on the industry of the main job offered the answer
    # "армия, МВД, органы безопасности" (army, Ministry of the Interior,
    # security agencies). The indicator below is 1 for that answer and 0 for
    # any other industry. why this is "a priori": the category is the
    # questionnaire's own, so it is defined without looking at emigration
    # (unlike the seven-industry grouping industry_group_wave10, whose list
    # of industries was chosen partly on their emigration rates).
    # Respondents with no answer on industry (mostly those not in work) are
    # missing; "hard to say" counts as another industry, as in the grouping.
    army_police_wave10 = case_when(
      is.na(industry_q60_wave10) ~ NA_character_,
      industry_q60_wave10 == "армия, МВД, органы безопасности" ~
        "Army, police or security services",
      TRUE ~ "Other industry"
    )
  )

# --- analytic sample and design ---
df <- df_all |>
  filter(!is.na(jcompweight_norm12), !is.na(emigrant_2022_or_2023)) |>
  mutate(group = if_else(emigrant_2022_or_2023 == 1, "Emigrant", "Stayer"))
# Sizes of the two groups, used in the checks below. (Until 18 November 2026
# the script stopped unless they were exactly 82 and 2,929, the values of the
# data as they then stood; a correction to the outcome made that check fail
# for the wrong reason. The checks now ask only that the sample is of the
# expected order of size and that every respondent is in one of the groups.)
n_group <- c(Emigrant = sum(df$group == "Emigrant"), Stayer = sum(df$group == "Stayer"))
stopifnot(nrow(df) > 2900, n_group[["Emigrant"]] > 70, sum(n_group) == nrow(df),
          !anyDuplicated(df$idstud))
n_analytic <- nrow(df)

# --- plausible values of the test scores (for section 5) ---
# They are joined now so that one survey design carries every variable.
# Column names: TIMSS maths BSMMAT01-05 and science BSSSCI01-05 (from the
# TIMSS achievement file); PISA PV1MATH-PV5MATH, PV1READ-, PV1SCIE-.
pv_columns <- list(
  timss_math = paste0("timss_achieve.BSMMAT0", 1:5),
  timss_sci  = paste0("timss_achieve.BSSSCI0", 1:5),
  pisa_math  = paste0("PV", 1:5, "MATH"),
  pisa_read  = paste0("PV", 1:5, "READ"),
  pisa_sci   = paste0("PV", 1:5, "SCIE")
)
df_pv <- readRDS("data_cleaned/df_all_waves_joined.rds")
stopifnot(all(unlist(pv_columns) %in% names(df_pv)))
df_pv <- df_pv[, c("idstud", unlist(pv_columns))] |>
  as_tibble() |>
  # why this conversion: the PISA columns are stored with SPSS value labels;
  # zap_labels() removes them and as.numeric(as.character()) guarantees plain
  # numbers whatever the stored type.
  mutate(across(-idstud, \(x) as.numeric(as.character(haven::zap_labels(x)))))
# Short, syntactic names for use in formulas: timss_math_pv1 ... pisa_sci_pv5
pv_names <- map(names(pv_columns), \(t) paste0(t, "_pv", 1:5)) |> set_names(names(pv_columns))
names(df_pv) <- c("idstud", unlist(pv_names))
# The mean of the five values, for the comparison of treatments
for (t in names(pv_names)) df_pv[[paste0(t, "_pvmean")]] <- rowMeans(df_pv[, pv_names[[t]]])

df <- df |> left_join(df_pv, by = "idstud")
stopifnot(nrow(df) == n_analytic)   # the join must not add or drop anyone

# svydesign() records how the sample was drawn, so that standard errors and
# intervals allow for it. nest = TRUE: the half-zone codes repeat in each zone.
design <- svydesign(id = ~JKREP, strata = ~JKZONE, weights = ~jcompweight_norm12,
                    data = df, nest = TRUE)
design_df <- degf(design)   # degrees of freedom: 126 half-zones - 63 zones = 63


# ---- 3. composition of emigrants and stayers ---------------------------------
# One row of this table per characteristic:
#   var             column in the data
#   variable_label  name used in tables and figures
#   a_priori        TRUE if the categories were defined without looking at
#                   emigration; FALSE for the two groupings formed with it
#   sheet           figure in which the characteristic is drawn (1, 2 or NA)
#   focal           for a two-category characteristic drawn in a figure, the
#                   one category that is plotted (NA = plot every category)
# All categories of every characteristic go into the output file; `sheet` and
# `focal` only decide what the figures show.

composition_config <- tribble(
  ~var,                                  ~variable_label,                              ~a_priori, ~sheet, ~focal,
  # -- origin (measured 2011-12) --
  "sex_timss",                           "Sex (2011)",                                 TRUE,  1,  "male",
  "ethnic_russian_wave1",                "Ethnicity (2011/12)",                        TRUE,  1,  "not ethnic Russian",
  "mother_education_timss",              "Mother's education (2011)",                  TRUE,  1,  "higher education",
  "father_education_timss",              "Father's education (2011)",                  TRUE,  NA, NA,
  "managerial_professional_mother_pisa", "Mother's occupation (2012)",                 TRUE,  1,  "managerial / professional",
  "managerial_professional_father_pisa", "Father's occupation (2012)",                 TRUE,  NA, NA,
  "family_income_wave1_en",              "Family income (2011/12)",                    TRUE,  1,  "50k+ rub",
  # -- adult life before the war (2016-21) --
  "marital_status_wave10_en",            "Marital status (2021)",                      TRUE,  1,  "married",
  "has_children_wave10",                 "Children (2021)",                            TRUE,  NA, NA,
  "education_level_wave10_en",           "Education (2021)",                           TRUE,  1,  NA,
  "top_50_university_ever",              "Top-50 university (2016-21)",                TRUE,  1,  "Yes",
  "top_100_university_ever",             "Top-100 university (2016-21)",               TRUE,  NA, NA,
  "army_service_2019",                   "Military service (2016-19)",                 TRUE,  1,  "Yes",
  "moscow_spb_wave10",                   "Location (2021)",                            TRUE,  1,  "Moscow / St Petersburg",
  "income_group_wave10",                 "Income (2021)",                              TRUE,  1,  "Top (>= 80th pct)",
  "subjective_status_group_wave10",      "Subjective status (2021)",                   TRUE,  1,  "Top (>= 80th pct)",
  # -- attitudes --
  "ready_abroad_wave10",                 "Readiness to move abroad (2021)",            TRUE,  NA, NA,
  "russia_direction3_wave11",            "Is Russia heading in the right direction? (2022)", TRUE, 1, "Wrong direction",
  # -- employment in 2021 --
  "isco_major_wave10",                   "Occupation: ISCO-08 major group (2021)",     TRUE,  2,  NA,
  "industry_group_wave10",               "Industry group (2021)",                      FALSE, 2,  NA,
  "sector_wave10",                       "Sector (2021)",                              TRUE,  2,  NA,
  "army_police_wave10",                  "Army, police or security services (2021)",   TRUE,  NA, NA,
  "isco_group_wave10",                  "Occupation: ISCO groups formed with the outcome (2021)", FALSE, NA, NA
) |>
  mutate(variable_order = row_number())
stopifnot(all(composition_config$var %in% names(df)))

#' Weighted shares of one group (emigrants or stayers) across the categories
#' of one characteristic, with 95% confidence intervals.
#'
#' Intervals are computed on the logit scale: the share p is transformed to
#' log(p / (1 - p)), a symmetric interval is formed there with the design-based
#' standard error, and its ends are transformed back. why: with about 80 emigrants
#' many shares are close to 0 or 1, where "estimate +/- 2 SE" can run outside
#' 0-100%. The logit interval cannot, and is asymmetric as it should be.
#' A category that nobody (or everybody) in the group falls into has a share
#' of exactly 0 (or 1) and no interval: the method has nothing to work with.
#'
#' @return tibble: category, group, share, ci_lower, ci_upper, n_valid,
#'   n_category, n_missing (the three counts are unweighted).
composition_one <- function(var, group_name, categories) {
  in_group <- df$group == group_name
  valid    <- in_group & !is.na(df[[var]])
  # design[rows, ] keeps the full design information, so the variance is that
  # of an estimate for a subgroup, not of a separate small survey
  design_sub <- design[valid, ]

  map_dfr(categories, function(cat) {
    n_category <- sum(df[[var]][valid] == cat)
    n_valid    <- sum(valid)
    form <- as.formula(sprintf("~I(%s == %s)", var, deparse(cat)))
    if (n_category == 0 || n_category == n_valid) {
      share <- n_category / n_valid; ci <- c(NA_real_, NA_real_)
    } else {
      est   <- svyciprop(form, design_sub, method = "logit", level = 0.95)
      share <- as.numeric(est); ci <- as.numeric(confint(est))
    }
    tibble(category = cat, group = group_name, share = share,
           ci_lower = ci[1], ci_upper = ci[2],
           n_valid = n_valid, n_category = n_category,
           n_missing = sum(in_group) - n_valid)
  })
}

# Run it for every characteristic and both groups. pmap_dfr() takes each row
# of the configuration table in turn and stacks the results.
composition <- pmap_dfr(composition_config, function(var, variable_label, a_priori,
                                                     sheet, focal, variable_order) {
  categories <- sort(unique(na.omit(as.character(df[[var]]))))
  map_dfr(c("Emigrant", "Stayer"), \(g) composition_one(var, g, categories)) |>
    mutate(variable = var, variable_label = variable_label, a_priori = a_priori,
           sheet = sheet,
           # in_figure: is this row drawn in a figure?
           in_figure = !is.na(sheet) & (is.na(focal) | category == focal),
           variable_order = variable_order)
}) |>
  select(variable, variable_label, category, group, share, ci_lower, ci_upper,
         n_valid, n_category, n_missing, a_priori, sheet, in_figure, variable_order) |>
  arrange(variable_order, category, group)

# Checks: within each characteristic and group the shares add up to one and
# the category counts add up to the valid N.
composition_checks <- composition |>
  summarise(total_share = sum(share), total_n = sum(n_category),
            n_valid = first(n_valid), n_missing = first(n_missing),
            .by = c(variable, group))
stopifnot(all(abs(composition_checks$total_share - 1) < 1e-8),
          all(composition_checks$total_n == composition_checks$n_valid),
          all(composition_checks$n_valid + composition_checks$n_missing ==
                n_group[composition_checks$group]))


# ---- 3b. further descriptive results quoted in the paper ---------------------
# Six small results that the paper states in words and that do not fit the
# composition table. They are computed here so that each number in the text
# has a script behind it. All go into one long table,
# results/descriptive_extras.csv, with the columns
#   item        which result the row belongs to
#   group       the group of respondents the row describes
#   estimate    a weighted share (NA for rows that only hold counts)
#   ci_lower, ci_upper   its 95% interval (logit scale, as in section 3)
#   n_valid     unweighted number of respondents the share is computed on
#   n_category  unweighted number of them in the category (or the count itself)

#' Weighted share of respondents for whom `condition` is TRUE among those in
#' `rows` (both logical vectors over df), with a 95% interval on the logit
#' scale. A share of exactly 0 or 1 has no interval. Returns a one-row tibble.
share_among <- function(condition, rows) {
  rows <- rows & !is.na(condition)
  n_valid <- sum(rows); n_category <- sum(condition[rows])
  if (n_category == 0 || n_category == n_valid) {
    return(tibble(estimate = n_category / n_valid, ci_lower = NA_real_, ci_upper = NA_real_,
                  n_valid = n_valid, n_category = n_category))
  }
  # the condition is added to the design as a column so that the formula can
  # refer to it; design[rows, ] keeps the full design information
  d <- update(design, .condition = as.numeric(condition))[rows, ]
  est <- svyciprop(~.condition, d, method = "logit", level = 0.95)
  tibble(estimate = as.numeric(est), ci_lower = confint(est)[1], ci_upper = confint(est)[2],
         n_valid = n_valid, n_category = n_category)
}
#' A row that holds a count only.
count_row <- function(item, group, n) {
  tibble(item = item, group = group, estimate = NA_real_, ci_lower = NA_real_,
         ci_upper = NA_real_, n_valid = NA_integer_, n_category = as.integer(n))
}
is_emigrant <- df$group == "Emigrant"

# (a) The joint profile: a university degree AND a professional occupation
# AND residence in Moscow or St Petersburg, all in 2021. why: the paper
# describes emigrants as drawn from this group; the three separate shares of
# Table 1 do not say how many emigrants have all three characteristics at
# once. The share is among respondents for whom all three are recorded.
# ("Not employed" is a recorded occupation status: such a person is known
# not to hold a professional job.)
joint_profile <- df$education_level_wave10_en == "higher education" &
  df$isco_major_wave10 == "2 Professionals" &
  df$moscow_spb_wave10 == "Moscow / St Petersburg"
# missing unless all three are recorded (R's "&" would otherwise return FALSE
# for someone known to lack one characteristic and unknown on another)
joint_profile[is.na(df$education_level_wave10_en) | is.na(df$isco_major_wave10) |
                is.na(df$moscow_spb_wave10)] <- NA
extras_joint <- map_dfr(c("Emigrant", "Stayer"), \(g)
  bind_cols(item = "graduate_professional_capital", group = g,
            share_among(joint_profile, df$group == g)))

# (b) Work in the army, the police or the security services in 2021, in the
# WHOLE panel and not only among those with a known outcome. why: the paper
# says that none of these respondents emigrated. That is a statement about
# those whose residence in 2022-23 is known; the rest could have left unseen.
in_army_all <- df_all$army_police_wave10 %in% "Army, police or security services"
extras_army <- bind_rows(
  count_row("army_police_2021", "Reported this industry", sum(in_army_all)),
  count_row("army_police_2021", "Outcome known",
            sum(in_army_all & !is.na(df_all$emigrant_2022_or_2023))),
  count_row("army_police_2021", "Emigrated",
            sum(in_army_all & df_all$emigrant_2022_or_2023 %in% 1)),
  count_row("army_police_2021", "Outcome unknown",
            sum(in_army_all & is.na(df_all$emigrant_2022_or_2023))))

# (c) The emigration rate of women and of men. why: Table 1 gives the share
# of women among emigrants and among stayers (composition); the rate at which
# each sex emigrated is a different quantity, and the one the text discusses.
extras_sex <- map_dfr(c("female", "male"), \(s)
  bind_cols(item = "emigration_rate_by_sex", group = s,
            share_among(is_emigrant, df$sex_timss == s)))

# (d) "Russia is heading in the wrong direction" (asked at the 2022
# interview), by where the respondent was living at that interview. why: an
# emigrant first recorded abroad in 2023 answered this question while still
# in Russia, BEFORE the recorded departure; one recorded abroad in 2022
# answered it after leaving. The two cannot be read in the same way.
wrong_direction <- df$russia_direction3_wave11 == "Wrong direction"
place_2022 <- case_when(
  !is_emigrant                 ~ "Stayer",
  df$location2022 == "Russia"  ~ "Emigrant, interviewed in Russia in 2022",
  !is.na(df$location2022)      ~ "Emigrant, interviewed abroad in 2022",
  TRUE                         ~ "Emigrant, not interviewed in 2022")
extras_direction <- map_dfr(setdiff(unique(place_2022), "Emigrant, not interviewed in 2022"), \(g)
  bind_cols(item = "wrong_direction_by_place_2022", group = g,
            share_among(wrong_direction, place_2022 == g)))

# (e) Answers treated as missing in the composition table: pupils who did not
# know a parent's education (2011) and respondents who found it hard to say
# whether they were ready to move (2021). Counts by group.
extras_dk <- map_dfr(c("Emigrant", "Stayer"), function(g) {
  in_g <- df$group == g
  bind_rows(
    count_row("dont_know_mother_education", g, sum(df$mother_education_dk_timss[in_g], na.rm = TRUE)),
    count_row("dont_know_father_education", g, sum(df$father_education_dk_timss[in_g], na.rm = TRUE)),
    count_row("hard_to_say_ready_abroad", g,
              sum(df$emigration_readiness_wave10[in_g] %in% "затрудняюсь ответить")))
})

# (f) How many emigrants lived in Moscow or St Petersburg in 2021, and how
# many had gone to school there in 2011. Unweighted counts among ALL 90
# emigrants with a known outcome (df_all), not only the 83 with a wave-12
# weight. why: the Discussion contrasts the two dates to show that most
# emigrants from the two cities had moved there after school.
# The region of the school comes from the wave-1 question (aRegion), which is
# missing for wave-1 non-respondents. Every pupil of a TIMSS school lived in
# the school's region, so a missing value is filled from classmates who
# answered (school ID IDSCHOOL_timss). The check stops if any school has
# classmates who disagree, which would make the filling unsafe. Moscow and
# Leningrad oblasts count as "elsewhere", as in moscow_spb_wave10 (script 5).
capitals <- c("г. Москва", "г. Санкт-Петербург")
school_region <- df_all |>
  filter(!is.na(aRegion)) |>
  distinct(IDSCHOOL_timss, aRegion)
stopifnot(!anyDuplicated(school_region$IDSCHOOL_timss))
capital_school_2011 <- df_all |>
  select(idstud, IDSCHOOL_timss, aRegion) |>
  left_join(rename(school_region, region_school = aRegion), by = "IDSCHOOL_timss") |>
  mutate(region_2011 = coalesce(aRegion, region_school),
         capital_2011 = if_else(is.na(region_2011), NA, region_2011 %in% capitals))
stopifnot(identical(capital_school_2011$idstud, df_all$idstud))
emig_all     <- df_all$emigrant_2022_or_2023 %in% 1
capital_2011 <- capital_school_2011$capital_2011
capital_2021 <- df_all$moscow_spb_wave10 == "Moscow / St Petersburg"
extras_capitals <- bind_rows(
  count_row("moscow_spb_emigrants", "Emigrants", sum(emig_all)),
  count_row("moscow_spb_emigrants", "Moscow or St Petersburg, 2021",
            sum(emig_all & capital_2021, na.rm = TRUE)),
  count_row("moscow_spb_emigrants", "Region unknown, 2021",
            sum(emig_all & is.na(capital_2021))),
  count_row("moscow_spb_emigrants", "School in Moscow or St Petersburg, 2011",
            sum(emig_all & capital_2011, na.rm = TRUE)),
  count_row("moscow_spb_emigrants", "School region unknown, 2011",
            sum(emig_all & is.na(capital_2011))),
  # school elsewhere in 2011 and living in one of the two cities in 2021
  count_row("moscow_spb_emigrants", "Moved to Moscow or St Petersburg after school",
            sum(emig_all & capital_2021 & !capital_2011, na.rm = TRUE)))

descriptive_extras <- bind_rows(extras_joint, extras_army, extras_sex,
                                extras_direction, extras_dk, extras_capitals)
# Check: everyone counted in (b) is either known or unknown, nobody twice.
stopifnot(with(extras_army, n_category[group == "Outcome known"] +
                 n_category[group == "Outcome unknown"] ==
                 n_category[group == "Reported this industry"]))


# ---- 4. composition figures ---------------------------------------------------
# One row per category, two dots: the share of emigrants (red) and the share
# of stayers (blue) in that category, each with its 95% interval. If the two
# dots are far apart, the category distinguishes the groups. Characteristics
# with two categories are shown by one of them (e.g. "male"); the others show
# every category. Within a characteristic the categories are sorted by the
# emigrant share, largest at the top.

#' Draw one composition sheet from the rows of `composition` with the given
#' sheet number.
plot_composition_sheet <- function(sheet_number, base_size) {
  d <- composition |>
    filter(sheet == sheet_number, in_figure) |>
    mutate(group = factor(group, levels = c("Stayer", "Emigrant")))

  # Order of rows: characteristics as in the configuration table; within a
  # characteristic by the emigrant share. ggplot puts the first level at the
  # bottom, hence the ascending sort. The row identifier joins characteristic
  # and category, so that a category name used twice ("Yes") stays distinct.
  row_levels <- d |>
    filter(group == "Emigrant") |>
    arrange(variable_order, share) |>
    mutate(row_id = paste(variable_label, category, sep = " @@ ")) |>
    pull(row_id)

  d <- d |>
    mutate(row_id = factor(paste(variable_label, category, sep = " @@ "), levels = row_levels),
           variable_label = fct_reorder(variable_label, variable_order))

  ggplot(d, aes(x = share, y = row_id, colour = group)) +
    geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper), width = 0.35,
                  linewidth = 0.55, alpha = 0.9, na.rm = TRUE) +
    geom_point(size = 2.0) +
    # facet_grid with free scales and space: one panel per characteristic,
    # its height proportional to its number of categories
    facet_grid(variable_label ~ ., scales = "free_y", space = "free_y",
               switch = "y", labeller = label_wrap_gen(width = 22)) +
    scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
    scale_y_discrete(labels = \(x) sub(".* @@ ", "", x)) +
    scale_colour_manual(values = c("Stayer" = "#4575b4", "Emigrant" = "#d73027")) +
    labs(x = "% of group (weighted)", y = NULL, colour = NULL) +
    theme_minimal(base_size = base_size) +
    theme(strip.placement   = "outside",
          strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold"),
          panel.grid.minor  = element_blank(),
          panel.spacing.y   = unit(2, "pt"),
          legend.position   = "bottom")
}

#' Save a plot as JPEG in graphs/ (300 dpi) and copy it to paper/figures/.
save_figure <- function(plot, graphs_name, paper_name, width, height) {
  ggsave(file.path("graphs", graphs_name), plot, width = width, height = height, dpi = 300)
  invisible(file.copy(file.path("graphs", graphs_name),
                      file.path("paper", "figures", paper_name), overwrite = TRUE))
}

# 8.27 x 11.69 inches = A4 portrait
p_sheet1 <- plot_composition_sheet(1, base_size = 15)
p_sheet2 <- plot_composition_sheet(2, base_size = 14)
save_figure(p_sheet1, "emigration_composition_sheet1.jpg", "composition_sheet1.jpg", 8.27, 11.69)
save_figure(p_sheet2, "emigration_composition_sheet2.jpg", "composition_sheet2.jpg", 8.27, 11.69)


# ---- 5. test-score gaps ------------------------------------------------------
# Plausible values. TIMSS and PISA do not report one score per pupil. Each
# pupil answers only a part of the test, so their proficiency is known with
# error; the studies publish five "plausible values" per pupil and subject,
# five random draws from the distribution of scores that pupil could have
# given their answers and background. The correct way to use them:
#   1. do the analysis five times, once with each plausible value;
#   2. average the five estimates;
#   3. combine the uncertainty by Rubin's rules: total variance = average of
#      the five sampling variances + (1 + 1/5) x variance of the five
#      estimates between plausible values. The second term is the price of
#      not knowing the pupils' scores exactly.
# The shortcut of averaging the five values into one score per pupil and
# analysing that gives almost the same estimate here but ignores the second
# term (and a mean of five draws varies less between pupils than true
# scores do). Both treatments are reported so that they can be compared.
#
# The gap is the weighted mean score of emigrants minus that of stayers,
# estimated as the coefficient of a design-based regression of the score on
# the emigrant indicator (svyglm), which gives the design-based standard error
# of the difference directly.
#
# The gap as a share of a standard deviation, on two definitions:
#   sd_international  100 points: both TIMSS and PISA scales were set to have
#                     an international standard deviation of 100;
#   sd_cohort         the weighted standard deviation of the score in THIS
#                     sample: the respondents of the analytic sample
#                     (emigrants and stayers together) who have the score,
#                     weighted by the wave-12 longitudinal weight
#                     jcompweight_norm12. It is computed for each plausible
#                     value and the five variances are averaged. It describes
#                     the cohort as it remains in the panel in 2023, not the
#                     full 2011 sample.
# The standard error of the gap in SD units is the standard error in points
# divided by the SD; the SD is treated as a fixed number.

#' Rubin's rules for m estimates and their standard errors.
#' @return named vector: estimate, se, share_between (share of the total
#'   variance that comes from differences between plausible values).
rubin <- function(est, se) {
  m <- length(est)
  within  <- mean(se^2)
  between <- var(est)
  total   <- within + (1 + 1 / m) * between
  c(estimate = mean(est), se = sqrt(total),
    share_between = (1 + 1 / m) * between / total)
}

#' Emigrant-stayer comparison for one score column `col`.
#' @return named vector: gap, se, mean_emigrants, mean_stayers, variance
#'   (weighted variance of the score in the whole analytic sample).
gap_one <- function(col) {
  d <- design[!is.na(df[[col]]), ]
  fit <- summary(svyglm(as.formula(paste(col, "~ emigrant_2022_or_2023")), design = d))$coefficients
  means <- svyby(as.formula(paste0("~", col)), ~emigrant_2022_or_2023, d, svymean)
  c(gap = fit["emigrant_2022_or_2023", "Estimate"],
    se  = fit["emigrant_2022_or_2023", "Std. Error"],
    mean_emigrants = means[means$emigrant_2022_or_2023 == 1, col],
    mean_stayers   = means[means$emigrant_2022_or_2023 == 0, col],
    variance = as.numeric(svyvar(as.formula(paste0("~", col)), d)))
}

test_info <- tribble(
  ~test,        ~assessment,   ~subject,
  "timss_math", "TIMSS 2011",  "Mathematics",
  "timss_sci",  "TIMSS 2011",  "Science",
  "pisa_math",  "PISA 2012",   "Mathematics",
  "pisa_read",  "PISA 2012",   "Reading",
  "pisa_sci",   "PISA 2012",   "Science"
)

test_score_gaps <- map_dfr(test_info$test, function(t) {
  has_score <- !is.na(df[[pv_names[[t]][1]]])
  n_emigrants <- sum(has_score & df$group == "Emigrant")
  n_stayers   <- sum(has_score & df$group == "Stayer")

  # (a) each plausible value separately, then Rubin's rules
  by_pv    <- sapply(pv_names[[t]], gap_one)      # 5 columns, one per value
  combined <- rubin(by_pv["gap", ], by_pv["se", ])
  sd_cohort <- sqrt(mean(by_pv["variance", ]))

  # (b) the mean of the five plausible values as a single score
  from_mean <- gap_one(paste0(t, "_pvmean"))

  tibble(
    test = t,
    treatment = c("Five plausible values combined (Rubin's rules)",
                  "Mean of the five plausible values"),
    n_emigrants = n_emigrants, n_stayers = n_stayers,
    mean_emigrants = c(mean(by_pv["mean_emigrants", ]), from_mean[["mean_emigrants"]]),
    mean_stayers   = c(mean(by_pv["mean_stayers", ]),   from_mean[["mean_stayers"]]),
    gap = c(combined[["estimate"]], from_mean[["gap"]]),
    se  = c(combined[["se"]],       from_mean[["se"]]),
    share_variance_between_pv = c(combined[["share_between"]], NA),
    sd_international = 100,
    sd_cohort = sd_cohort
  )
}) |>
  left_join(test_info, by = "test") |>
  mutate(
    # 95% interval from the t distribution with the design's degrees of freedom
    ci_lower = gap - qt(0.975, design_df) * se,
    ci_upper = gap + qt(0.975, design_df) * se,
    t = gap / se,
    gap_in_sd_international = gap / sd_international,
    se_in_sd_international  = se / sd_international,
    gap_in_sd_cohort = gap / sd_cohort,
    se_in_sd_cohort  = se / sd_cohort
  ) |>
  select(test, assessment, subject, treatment, n_emigrants, n_stayers,
         mean_emigrants, mean_stayers, gap, se, ci_lower, ci_upper, t,
         share_variance_between_pv, sd_international, sd_cohort,
         gap_in_sd_international, se_in_sd_international,
         gap_in_sd_cohort, se_in_sd_cohort)


# ---- 6. test-score curves ----------------------------------------------------
# How the probability of emigrating changes along the score distribution.
#   - x-axis: the percentile of the score, not the score itself, so that the
#     five tests share one scale. Percentiles are WEIGHTED: they describe the
#     position in the cohort, not in the raw sample. The score ranked here is
#     the mean of the five plausible values (timss_math etc. from
#     variable_recoding_5.R): a ranking needs one number per person. This is
#     a descriptive simplification; the gaps in section 5 use the plausible
#     values properly.
#   - curve: a weighted loess. Loess fits, around each point of the x-axis, a
#     small weighted regression through the nearby observations, so the curve
#     follows the local share of emigrants without assuming a shape. Each
#     observation's local weight is multiplied by its survey weight.
#     A known weakness, accepted here: loess fits straight local regressions
#     to a 0/1 outcome, so where emigration is rare the fitted line can run
#     slightly below zero. Such values are set to zero (see below), which
#     draws a flat stretch at the lowest scores. That stretch means "very
#     few emigrants", not "exactly none".
#     why not a logistic regression on a spline: it was tried on 18 November
#     2026, after an external code review pointed at the flat stretch, and
#     keeps the curve above zero. With three degrees of freedom, however, it
#     drew a dip in the middle of the PISA reading scores, which there is no
#     reason to expect. The author judged the loess curve the more sensible
#     picture of these data and it was restored the same day.
#   - bands: replicate weights from the rescaled bootstrap (Rao and Wu), as in
#     emigrants_estimate_6.R. Each replicate draws one of the two half-zones
#     in every zone, doubles its weight and sets the other to zero; that gives
#     a full alternative set of weights. The five curves are refitted with
#     each set, and the band at each percentile runs from the 2.5th to the
#     97.5th percentile of the refitted curves (a "percentile interval").
#     why type = "subbootstrap": it is the survey package's name for this
#     scheme. type = "bootstrap" draws two half-zones out of two with
#     replacement, which spreads the replicates too narrowly for a percentile
#     interval; the earlier version of this script made the same mistake by
#     hand, and its bands were too narrow.
#     The percentile of each person is held fixed across replicates, so every
#     refitted curve is on the same x-axis.

curve_tests <- tribble(
  ~var,         ~label,     ~source,
  "timss_math", "Maths",    "TIMSS 2011",
  "timss_sci",  "Science",  "TIMSS 2011",
  "pisa_math",  "Maths",    "PISA 2012",
  "pisa_read",  "Reading",  "PISA 2012",
  "pisa_sci",   "Science",  "PISA 2012"
)

loess_span <- 1.2    # smoothness: above 1 every observation contributes to
                     # every local fit, with weight falling with distance.
                     # A very smooth curve suits an outcome as rare as this.
grid <- 0:100        # percentiles at which the curves are evaluated

#' Weighted percentile rank (0-1) of each value of x with weights w: (weight
#' of people scoring below + half the weight of those with the same score) /
#' total weight.
weighted_percent_rank <- function(x, w) {
  ux    <- sort(unique(x))
  idx   <- match(x, ux)
  w_at  <- as.vector(rowsum(w, idx))   # total weight at each distinct score
  below <- cumsum(w_at) - w_at
  ((below + w_at / 2) / sum(w))[idx]
}

#' Weighted loess of the 0/1 outcome on the percentile; returns the fitted
#' share of emigrants at each grid point (NA where the grid lies outside the
#' percentiles observed: loess does not extrapolate; NA throughout if the fit
#' fails). Observations with zero weight are left out.
fit_curve <- function(percentile, y, w) {
  keep <- w > 0
  d <- data.frame(percentile = percentile[keep], y = y[keep], w = w[keep])
  tryCatch({
    fit <- loess(y ~ percentile, data = d, weights = w, span = loess_span)
    as.numeric(predict(fit, newdata = data.frame(percentile = grid)))
  }, error = function(e) rep(NA_real_, length(grid)))
}

# Replicate weights for the analytic sample: a matrix with one row per
# respondent and one column per replicate.
set.seed(seed)
design_rep <- as.svrepdesign(design, type = "subbootstrap", replicates = n_replicates)
W <- weights(design_rep, type = "analysis")

curves <- map_dfr(curve_tests$var, function(v) {
  rows <- which(!is.na(df[[v]]))
  y    <- df$emigrant_2022_or_2023[rows]
  w    <- df$jcompweight_norm12[rows]
  pct  <- weighted_percent_rank(df[[v]][rows], w) * 100

  fit_point <- fit_curve(pct, y, w)
  # one refitted curve per replicate: a matrix, grid points x replicates
  fit_reps <- sapply(seq_len(n_replicates), \(r) fit_curve(pct, y, W[rows, r]))

  tibble(var = v, percentile = grid, fit = fit_point,
         lo = apply(fit_reps, 1, quantile, probs = 0.025, na.rm = TRUE),
         hi = apply(fit_reps, 1, quantile, probs = 0.975, na.rm = TRUE))
})

# A loess fit to a 0/1 outcome can dip slightly below zero where emigration
# is rare. Probabilities cannot be negative, so values are floored at zero.
# Grid points outside the observed range (fit = NA) are dropped.
curves <- curves |>
  filter(!is.na(fit)) |>
  mutate(across(c(fit, lo, hi), \(x) pmax(x, 0))) |>
  left_join(curve_tests, by = "var") |>
  mutate(source = factor(source, levels = c("TIMSS 2011", "PISA 2012")))

p_scores <- ggplot(curves, aes(x = percentile, colour = label, fill = label)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(aes(y = fit), linewidth = 1) +
  facet_wrap(~ source, ncol = 2) +
  # why explicit breaks: the default ones fall at 2.5% and 7.5%, which whole
  # per cent labels would misprint as "2%" and "8%"
  scale_y_continuous(breaks = seq(0, 0.2, 0.02),
                     labels = scales::label_percent(accuracy = 1),
                     expand = expansion(mult = c(0, 0.04))) +
  scale_x_continuous(breaks = seq(0, 100, 25), labels = paste0(seq(0, 100, 25), "th")) +
  scale_colour_brewer(palette = "Dark2") +
  scale_fill_brewer(palette = "Dark2") +
  # (a plain hyphen in the label: the PDF device cannot draw an en dash)
  labs(x = "Score percentile", y = "Probability of emigrating, 2022–2023",
       colour = NULL, fill = NULL) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom",
        legend.text     = element_text(size = 12),
        strip.text      = element_text(face = "bold", size = 13),
        axis.text       = element_text(size = 12),
        axis.title      = element_text(size = 13),
        panel.grid.minor = element_blank(),
        panel.spacing   = unit(1.5, "lines"),
        plot.margin     = margin(15, 20, 15, 10))

for (ext in c("pdf", "png", "jpg")) {
  ggsave(sprintf("graphs/emigration_test_scores.%s", ext), p_scores,
         width = 10, height = 5, dpi = 300)
}
invisible(file.copy("graphs/emigration_test_scores.jpg",
                    "paper/figures/test_scores.jpg", overwrite = TRUE))


# ---- 7. save results and session information ---------------------------------

write_csv(composition,     "results/composition_shares.csv")
write_csv(descriptive_extras, "results/descriptive_extras.csv")
write_csv(test_score_gaps, "results/test_score_gaps.csv")
write_csv(curves,          "results/emigration_test_score_curves.csv")

writeLines(c(paste("descriptive_results_7.R, run on", format(Sys.time(), "%Y-%m-%d %H:%M")),
             paste("Replicates for the test-score bands:", n_replicates, "; seed:", seed),
             "", capture.output(sessionInfo())),
           "results/session_info_script7.txt")

# ---- console summary ----
cat("\nTest-score gaps, emigrants minus stayers\n")
print(test_score_gaps |>
        transmute(test, treatment = if_else(str_detect(treatment, "Rubin"), "PV combined", "PV mean"),
                  n_emigrants, n_stayers, gap = round(gap, 1), se = round(se, 1), t = round(t, 2),
                  between = round(share_variance_between_pv, 3), sd_cohort = round(sd_cohort, 1),
                  gap_sd_int = round(gap_in_sd_international, 2),
                  gap_sd_cohort = round(gap_in_sd_cohort, 2)),
      n = Inf, width = Inf)
cat("\nValid and missing cases by characteristic\n")
print(composition_checks |>
        select(variable, group, n_valid, n_missing) |>
        pivot_wider(names_from = group, values_from = c(n_valid, n_missing)),
      n = Inf, width = Inf)
