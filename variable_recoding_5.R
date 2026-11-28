###############################################################################
# variable_recoding_5.R
#
# Step 5 in the data pipeline. Reads df_migration_joined.csv (produced by
# data_merging_2.R) and creates recoded / derived variables for analysis.
# Writes df_migration_recoded.csv — the final analysis-ready dataset.
#
# All original variables from df_migration_joined.csv are preserved unchanged.
# New variables are added alongside them. The only overwrite is
# ethnic_russian_wave1 (replaced from numeric 0/1 with character labels).
#
# The script is organised into five sections:
#
#   SECTION 1 — Simple recodings: English labels for TIMSS sex, parental
#     education (binary higher/not), PISA parent ISCO → managerial/professional
#     binary, ethnicity labels, employment status, emigration intentions,
#     Russia direction assessment (waves 11 and 12), family income (wave 1,
#     English labels), total income top/bottom 20% (wave 10), subjective
#     status top/bottom 20% (wave 10), education level (wave 10, 3-category
#     English), has children binary (wave 10), marital status English (wave 10),
#     Moscow/St Petersburg binary (wave 10).
#
#   SECTION 2 — University top-100/top-50 flags: merges the Interfax ranking
#     lookup (from university_matching_3b.py) with university name columns
#     across waves 5–10 to create binary indicators for whether the respondent
#     ever attended a top-100 or top-50 Russian university.
#
#   SECTION 3 — ISCO-08 occupation codes: merges Claude API output from
#     isco_coding_4.py (waves 10, 11, 12) by idstud. Creates
#     managerial/professional binary classification for each wave (ISCO major
#     groups 0, 1, 2 = managerial/professional; all others = other).
#
#   SECTION 4 — Employment grouping: conditionally merges the three
#     employment classifications from employment_grouping_5b.py (if the
#     mapping CSV exists). Adds isco_group_wave10, industry_group_wave10,
#     sector_wave10.
#
#   SECTION 5 — Save output: writes df_migration_recoded.csv and prints a
#     summary of all new/modified variables.
#
# Input:  data_cleaned/df_migration_joined.csv
#         data_cleaned/isco_codes_wave10_hashed.csv, ..._wave11_..., ..._wave12_...
#           (the codes of isco_coding_4.py, with the respondent ID and the
#           typed job description replaced by a hash; see
#           deidentify_llm_outputs_4b.R and text_hash_helpers.R)
#         data_cleaned/university_names_recoded_hashed.csv (the names of
#           university_recoding_3a.py, typed name replaced by a hash)
#         data_cleaned/university_matching_lookup_hashed.csv (from
#           university_matching_3b.py)
# Output: data_cleaned/df_migration_recoded.csv
#
# Pipeline order (see README.md): run this script, then
# employment_grouping_5b.py (which needs this script's output), then run this
# script again so that Section 4 can merge the groupings back in.
###############################################################################
#
# =============================================================================
# GUIDE FOR READERS
# =============================================================================
# Scripts 1-4 collected raw answers (mostly Russian-language survey labels)
# and machine-coded universities and occupations. This script turns them
# into the analysis variables used in every report and model: English
# labels, binary indicators, collapsed categories, mean test scores, top
# university flags, managerial/professional and military flags.
#
# Almost every recode follows the same three-step pattern:
#   1. mutate(new = case_when(...)) creates the new variable;
#   2. table(new, old, useNA = "ifany") prints a cross-tabulation of new vs
#      original values, so you can check in the console that every original
#      answer went to the intended category (and see how many NAs there are);
#   3. move on to the next variable.
# The original columns are never changed (except ethnic_russian_wave1),
# so every recode can be traced back.
#
# Reading case_when() (used throughout):
#   * Lines "condition ~ value" are checked from top to bottom; the first
#     TRUE condition decides the value.
#   * "TRUE ~ value" at the end is a catch-all for everything else.
#   * If there is NO catch-all line, any value not mentioned in the conditions
#     becomes NA. Several recodes below rely on this: e.g. an answer that is
#     not one of the listed labels ends up missing. This is why the
#     cross-tables are printed - to make sure no real answer was lost.
#   * Typical NA rules: "затрудняюсь ответить" ("hard to say") and "другое"
#     ("other") are usually set to NA when they cannot be placed on the scale.
#
# x %in% c("a", "b") is TRUE when x equals any of the listed values.
# 1L / 0L / NA_integer_ are integer constants (the "L" marks an integer);
# NA_character_ / NA_integer_ are typed NAs, needed because every branch of
# a case_when() must return the same type.
# =============================================================================

library(tidyverse)

# text_hash(), isco_key() and read_isco_text(): the functions that turn a
# typed answer into a hash. The university names and occupation codes made by
# the language model are stored under such hashes, not under the typed
# answers or the respondent IDs (the file explains what a hash is and why).
source("text_hash_helpers.R")

# ── Read data ────────────────────────────────────────────────────────────────
# show_col_types = FALSE only suppresses readr's long column-type message.

df <- read_csv("data_cleaned/df_migration_joined.csv", show_col_types = FALSE)

cat("Input dimensions:", nrow(df), "rows x", ncol(df), "columns\n")

###############################################################################
# SECTION 1: Simple recodings
###############################################################################

# ── Task 1: ITSEX → sex_timss ────────────────────────────────────────────────
# Recode TIMSS sex variable from English labels to lowercase

df <- df |>
  mutate(sex_timss = case_when(
    ITSEX == "BOY"  ~ "male",
    ITSEX == "GIRL" ~ "female",
    TRUE ~ NA_character_
  ))

cat("sex_timss vs ITSEX:\n")
print(table(df$sex_timss, df$ITSEX, useNA = "ifany", dnn = c("sex_timss", "ITSEX")))

# ── Task 2: BSBG06A → mother_education_timss ─────────────────────────────────
# Binary: higher education (ISCED 5A first degree or beyond) vs all others.
# "I DONT KNOW" is missing (NA). why (changed 18 November 2026): until then
# it counted as "less than higher education", so the share of parents with a
# degree was a share of ALL pupils who answered, those who did not know
# included. A pupil who does not know a parent's education has not told us
# that the parent has no degree; the share is now among pupils who knew.
# The number who did not know is kept in mother_education_dk_timss (and the
# father's equivalent), so the paper can report it.

df <- df |>
  mutate(
    mother_education_timss = case_when(
      BSBG06A %in% c("<ISCED 5A, FIRST DEGREE>",
                      "BEYOND <ISCED 5A, FIRST DEGREE>") ~ "higher education",
      is.na(BSBG06A) | BSBG06A == "I DONT KNOW" ~ NA_character_,
      TRUE ~ "less than higher education"
    ),
    mother_education_dk_timss = if_else(is.na(BSBG06A), NA, BSBG06A == "I DONT KNOW")
  )
# Check: the label must be spelled as in the data, or nobody would be set to
# missing and the old coding would silently return.
stopifnot(sum(df$mother_education_dk_timss, na.rm = TRUE) > 0)

cat("\nmother_education_timss vs BSBG06A:\n")
print(table(df$mother_education_timss, df$BSBG06A, useNA = "ifany",
            dnn = c("mother_education_timss", "BSBG06A")))

# ── Task 2b: BSBG06B → father_education_timss ────────────────────────────────
# Same binary logic as mother's education: ISCED 5A first degree or beyond
# counts as higher education; "I DONT KNOW" is missing, and counted
# separately in father_education_dk_timss.

df <- df |>
  mutate(
    father_education_timss = case_when(
      BSBG06B %in% c("<ISCED 5A, FIRST DEGREE>",
                      "BEYOND <ISCED 5A, FIRST DEGREE>") ~ "higher education",
      is.na(BSBG06B) | BSBG06B == "I DONT KNOW" ~ NA_character_,
      TRUE ~ "less than higher education"
    ),
    father_education_dk_timss = if_else(is.na(BSBG06B), NA, BSBG06B == "I DONT KNOW")
  )
stopifnot(sum(df$father_education_dk_timss, na.rm = TRUE) > 0)

cat("\nfather_education_timss vs BSBG06B:\n")
print(table(df$father_education_timss, df$BSBG06B, useNA = "ifany",
            dnn = c("father_education_timss", "BSBG06B")))

# ── Task 3–4: ISCO parent occupation → managerial/professional binary ────────
# ISCO codes are stored as character; trim whitespace and convert to numeric.
# First digit 1 (Managers) or 2 (Professionals) → "managerial / professional".
# Code 9999 is PISA's code for "no occupation recorded" (not applicable,
# invalid or missing); it is not an occupation and is set to missing (NA).
# why (changed 18 November 2026): until then 9999 counted as "other", because
# 9999 / 1000 rounds down to 9, the major group of elementary occupations.
# A parent without a recorded occupation was thus counted as holding a job
# that is neither managerial nor professional.
#
# How the first digit is obtained: an ISCO code such as 2341 divided by 1000
# is 2.341; floor() rounds down to 2, the "major group". Major groups 1 and 2
# are managers and professionals.

df <- df |>
  mutate(
    # Parse ISCO codes to numeric; 9999 = no occupation recorded -> NA
    isco_mother_num = na_if(as.numeric(str_trim(isco_mother_pisa)), 9999),
    isco_father_num = na_if(as.numeric(str_trim(isco_father_pisa)), 9999),

    managerial_professional_mother_pisa = case_when(
      is.na(isco_mother_num) ~ NA_character_,
      floor(isco_mother_num / 1000) %in% c(1, 2) ~ "managerial / professional",
      TRUE ~ "other"
    ),
    managerial_professional_father_pisa = case_when(
      is.na(isco_father_num) ~ NA_character_,
      floor(isco_father_num / 1000) %in% c(1, 2) ~ "managerial / professional",
      TRUE ~ "other"
    )
  ) |>
  # Remove temporary numeric columns

  select(-isco_mother_num, -isco_father_num)

cat("\nmanagerial_professional_mother_pisa vs ISCO first digit (mother):\n")
print(table(df$managerial_professional_mother_pisa,
            substr(str_trim(df$isco_mother_pisa), 1, 1),
            useNA = "ifany",
            dnn = c("managerial_professional", "ISCO_1st_digit")))
cat("\nmanagerial_professional_father_pisa vs ISCO first digit (father):\n")
print(table(df$managerial_professional_father_pisa,
            substr(str_trim(df$isco_father_pisa), 1, 1),
            useNA = "ifany",
            dnn = c("managerial_professional", "ISCO_1st_digit")))

# ── Task 5: ethnicity_wave1 → ethnic_russian_wave1 (OVERWRITE) ───────────────
# Overwrite the existing numeric 0/1/NA variable with character labels.
# "Русский" → "ethnic Russian"; all other ethnicities → "not ethnic Russian";
# NA stays NA.

df <- df |>
  mutate(ethnic_russian_wave1 = case_when(
    ethnicity_wave1 == "Русский" ~ "ethnic Russian",
    is.na(ethnicity_wave1)       ~ NA_character_,
    TRUE                         ~ "not ethnic Russian"
  ))

cat("\nethnic_russian_wave1 vs ethnicity_wave1:\n")
print(table(df$ethnic_russian_wave1, df$ethnicity_wave1, useNA = "ifany",
            dnn = c("ethnic_russian_wave1", "ethnicity_wave1")))

# ── Task 9: employment_status_wave11 → employment_status_wave11_en ───────────
# Three categories: employed, not employed, NA.
# "работаю" → employed; all leave/not-working categories → not employed;
# "затрудняюсь ответить" → NA (genuinely ambiguous).

df <- df |>
  mutate(employment_status_wave11_en = case_when(
    employment_status_wave11 == "работаю"              ~ "employed",
    employment_status_wave11 == "затрудняюсь ответить"  ~ NA_character_,
    is.na(employment_status_wave11)                     ~ NA_character_,
    TRUE                                                ~ "not employed"
  ))

cat("\nemployment_status_wave11_en vs employment_status_wave11:\n")
print(table(df$employment_status_wave11_en, df$employment_status_wave11, useNA = "ifany",
            dnn = c("employment_status_en", "employment_status_ru")))

# ── Task 11: emigration_intention_q82_wave11 → emigration_intention_wave11 ──
# Binary for emigration intentions (wanting to move to another country).
# "ready to move anywhere" is coded as emigration intention since it includes
# willingness to leave the country. Internal moves are coded as no emigration.
# "hard to say" is coded as NA (genuine uncertainty).
# Note: one value is truncated at 65 chars in the source data, so we use
# str_starts() for safe matching.
# str_starts(x, "text") is TRUE when x begins with "text", so the truncated
# label is matched by its first words.
# There is no "TRUE ~" catch-all here, so any answer not listed becomes NA.
# NB: this wave-11 intention item was asked AFTER the war began, so it is
# not used as a pre-war predictor in the ML models (see the ML plan).

df <- df |>
  mutate(emigration_intention_wave11 = case_when(
    emigration_intention_q82_wave11 %in% c(
      "готов(-а) переехать куда угодно",
      "в другую страну"
    ) ~ "emigration intention",
    emigration_intention_q82_wave11 %in% c(
      "не готов(-а) никуда переезжать",
      "в другой регион страны"
    ) ~ "no emigration intention",
    # Truncated value for "within same region"
    str_starts(emigration_intention_q82_wave11,
               "в другой населённый пункт") ~ "no emigration intention",
    emigration_intention_q82_wave11 == "затрудняюсь ответить" ~ NA_character_,
    is.na(emigration_intention_q82_wave11) ~ NA_character_
  ))

cat("\nemigration_intention_wave11 vs emigration_intention_q82_wave11:\n")
print(table(df$emigration_intention_wave11, df$emigration_intention_q82_wave11,
            useNA = "ifany",
            dnn = c("emigration_intention", "emigration_intention_q82")))

# ── Task 12: russia_direction_q121_wave11 → russia_direction_wave11_en ───────
# English labels for the "Is Russia going in the right direction?" question.
# This is a straight translation: every Russian label gets its English
# equivalent, and the order of categories is unchanged.

df <- df |>
  mutate(russia_direction_wave11_en = case_when(
    russia_direction_q121_wave11 == "определённо в правильном"   ~ "definitely right direction",
    russia_direction_q121_wave11 == "скорее в правильном"        ~ "rather right direction",
    russia_direction_q121_wave11 == "скорее в неправильном"      ~ "rather wrong direction",
    russia_direction_q121_wave11 == "определённо в неправильном" ~ "definitely wrong direction",
    russia_direction_q121_wave11 == "затрудняюсь ответить"       ~ "hard to say",
    is.na(russia_direction_q121_wave11) ~ NA_character_
  ))

cat("\nrussia_direction_wave11_en vs russia_direction_q121_wave11:\n")
print(table(df$russia_direction_wave11_en, df$russia_direction_q121_wave11,
            useNA = "ifany",
            dnn = c("english", "russian")))

# ── Task 13: russia_direction_q138_wave12 → russia_direction_wave12_en ───────
# Same English labels as wave 11. Note: wave 12 has no "hard to say" category,
# only 4 substantive values + NA.

df <- df |>
  mutate(russia_direction_wave12_en = case_when(
    russia_direction_q138_wave12 == "определённо в правильном"   ~ "definitely right direction",
    russia_direction_q138_wave12 == "скорее в правильном"        ~ "rather right direction",
    russia_direction_q138_wave12 == "скорее в неправильном"      ~ "rather wrong direction",
    russia_direction_q138_wave12 == "определённо в неправильном" ~ "definitely wrong direction",
    russia_direction_q138_wave12 == "затрудняюсь ответить"       ~ "hard to say",
    is.na(russia_direction_q138_wave12) ~ NA_character_
  ))

cat("\nrussia_direction_wave12_en vs russia_direction_q138_wave12:\n")
print(table(df$russia_direction_wave12_en, df$russia_direction_q138_wave12,
            useNA = "ifany",
            dnn = c("english", "russian")))

# ── Task 12b: russia_direction_wave11_en → russia_wrong_direction_wave11 ─────
# Binary: 1 = "wrong direction" (definitely + rather wrong), 0 = all others
# (right direction + hard to say). NA stays NA.

df <- df |>
  mutate(russia_wrong_direction_wave11 = case_when(
    russia_direction_wave11_en %in% c("definitely wrong direction",
                                      "rather wrong direction") ~ 1L,
    is.na(russia_direction_wave11_en) ~ NA_integer_,
    TRUE ~ 0L
  ))

cat("\nrussia_wrong_direction_wave11 vs russia_direction_wave11_en:\n")
print(table(df$russia_wrong_direction_wave11, df$russia_direction_wave11_en,
            useNA = "ifany",
            dnn = c("wrong_direction", "english_label")))

# ── Task 13b: russia_direction_wave12_en → russia_wrong_direction_wave12 ─────
# Same binary logic as wave 11.

df <- df |>
  mutate(russia_wrong_direction_wave12 = case_when(
    russia_direction_wave12_en %in% c("definitely wrong direction",
                                      "rather wrong direction") ~ 1L,
    is.na(russia_direction_wave12_en) ~ NA_integer_,
    TRUE ~ 0L
  ))

cat("\nrussia_wrong_direction_wave12 vs russia_direction_wave12_en:\n")
print(table(df$russia_wrong_direction_wave12, df$russia_direction_wave12_en,
            useNA = "ifany",
            dnn = c("wrong_direction", "english_label")))

# ── Task 14: family_income_wave1 → family_income_wave1_en ──────────────────
# Binary: less than 50k roubles vs 50k or more. The three lowest brackets
# (< 20k, 20–29k, 30–49k) are grouped as "less than 50k rub"; the two
# highest (50–79k, 80k+) are grouped as "50k+ rub".

df <- df |>
  mutate(family_income_wave1_en = case_when(
    family_income_wave1 %in% c("Меньше 20 тыс.рублей",
                                "От 20 до 29 тыс. рублей",
                                "От 30 до 49 тысяч рублей") ~ "less than 50k rub",
    family_income_wave1 %in% c("От50 до 79 тысяч рублей",
                                "Свыше80 тысяч рублей")      ~ "50k+ rub",
    is.na(family_income_wave1)                                ~ NA_character_
  ))

cat("\nfamily_income_wave1_en vs family_income_wave1:\n")
print(table(df$family_income_wave1_en, df$family_income_wave1, useNA = "ifany",
            dnn = c("english", "russian")))

# ── Task 15: income_total_wave10 → income_top20/bottom20 ──────────────────
# Binary indicators for being in the top or bottom quintile of the total
# income distribution in wave 10. Quintile thresholds are computed from
# the non-NA values using weighted quantiles would be ideal, but the income
# variable is continuous and unweighted quantiles are used here for
# classification (the thresholds are data-driven, not arbitrary cutoffs).
#
# quantile(x, 0.20) returns the value below which 20% of the (unweighted,
# non-missing) incomes lie; q80 the value below which 80% lie. People at or
# above q80 are flagged "top", at or below q20 "bottom".
# Caveat: incomes are often reported in round numbers, so many people share
# exactly the threshold value. Because ">=" and "<=" include everyone tied at
# the threshold, the "top 20%" group in practice holds roughly 22% and the
# "bottom 20%" about 26% of respondents, not exactly 20%. The labels
# "Top 20%" / "Bottom 20%" below are therefore approximate.
# The same applies to subjective status (Task 16), a 1-10 scale with many ties.

q20 <- quantile(df$income_total_wave10, probs = 0.20, na.rm = TRUE)
q80 <- quantile(df$income_total_wave10, probs = 0.80, na.rm = TRUE)
# sprintf() fills the %.0f slots with the numbers (0 decimal places);
# "%%" prints a literal percent sign.
cat(sprintf("\nincome_total_wave10 quintile thresholds: bottom 20%% <= %.0f, top 20%% >= %.0f\n", q20, q80))

# Order matters in the three-level variable below: "Top" is tested before
# "Bottom", and everyone left over is "Middle 60%".
df <- df |>
  mutate(
    income_top20_wave10 = case_when(
      is.na(income_total_wave10) ~ NA_integer_,
      income_total_wave10 >= q80 ~ 1L,
      TRUE ~ 0L
    ),
    income_bottom20_wave10 = case_when(
      is.na(income_total_wave10) ~ NA_integer_,
      income_total_wave10 <= q20 ~ 1L,
      TRUE ~ 0L
    ),
    # Three-level income group: top 20%, middle 60%, bottom 20%
    income_group_wave10 = case_when(
      is.na(income_total_wave10) ~ NA_character_,
      income_total_wave10 >= q80 ~ "Top (>= 80th pct)",
      income_total_wave10 <= q20 ~ "Bottom (<= 20th pct)",
      TRUE ~ "Middle"
    )
  )

cat("\nincome_top20_wave10:\n")
print(table(df$income_top20_wave10, useNA = "ifany"))
cat("\nincome_bottom20_wave10:\n")
print(table(df$income_bottom20_wave10, useNA = "ifany"))
cat("\nincome_group_wave10:\n")
print(table(df$income_group_wave10, useNA = "ifany"))

# ── Task 16: subjective_status_wave10 → top20/bottom20 ────────────────────
# Subjective social status (1–10 ladder). Binary indicators for being in the
# top or bottom 20% of the distribution. Thresholds are computed from the
# empirical distribution of non-NA values.

sq20 <- quantile(df$subjective_status_wave10, probs = 0.20, na.rm = TRUE)
sq80 <- quantile(df$subjective_status_wave10, probs = 0.80, na.rm = TRUE)
cat(sprintf("\nsubjective_status_wave10 quintile thresholds: bottom 20%% <= %.0f, top 20%% >= %.0f\n", sq20, sq80))

df <- df |>
  mutate(
    subjective_status_top20_wave10 = case_when(
      is.na(subjective_status_wave10) ~ NA_integer_,
      subjective_status_wave10 >= sq80 ~ 1L,
      TRUE ~ 0L
    ),
    subjective_status_bottom20_wave10 = case_when(
      is.na(subjective_status_wave10) ~ NA_integer_,
      subjective_status_wave10 <= sq20 ~ 1L,
      TRUE ~ 0L
    ),
    # Three-level subjective status group: top 20%, middle 60%, bottom 20%
    subjective_status_group_wave10 = case_when(
      is.na(subjective_status_wave10) ~ NA_character_,
      subjective_status_wave10 >= sq80 ~ "Top (>= 80th pct)",
      subjective_status_wave10 <= sq20 ~ "Bottom (<= 20th pct)",
      TRUE ~ "Middle"
    )
  )

cat("\nsubjective_status_top20_wave10:\n")
print(table(df$subjective_status_top20_wave10, useNA = "ifany"))
cat("\nsubjective_status_bottom20_wave10:\n")
print(table(df$subjective_status_bottom20_wave10, useNA = "ifany"))
cat("\nsubjective_status_group_wave10:\n")
print(table(df$subjective_status_group_wave10, useNA = "ifany"))

# ── Task 17: education_level_wave10 → education_level_wave10_en ────────────
# Three categories: higher education (бакалавриат, магистратура, специалитет,
# аспирантура, интернатура/ординатура), secondary vocational (среднее
# профессиональное), secondary general and below (9 or 11 классов).
# "другое" and "затрудняюсь ответить" → NA (ambiguous / uninterpretable).

df <- df |>
  mutate(education_level_wave10_en = case_when(
    education_level_wave10 %in% c(
      "бакалавриат (высшее образование, 4-5 лет обучения в вузе)",
      "магистратура",
      "специалитет (высшее образование, 5-6 лет обучения в вузе)",
      "аспирантура",
      "интернатура / ординатура (для медицинских специальностей)"
    ) ~ "higher education",
    education_level_wave10 == "среднее профессиональное образование" ~ "secondary vocational",
    education_level_wave10 %in% c("9 классов", "11 классов") ~ "secondary general and below",
    education_level_wave10 %in% c("другое", "затрудняюсь ответить") ~ NA_character_,
    is.na(education_level_wave10) ~ NA_character_
  ))

cat("\neducation_level_wave10_en vs education_level_wave10:\n")
print(table(df$education_level_wave10_en, df$education_level_wave10, useNA = "ifany",
            dnn = c("english", "russian")))

# ── Task 18: n_children_wave10 → has_children_wave10 ──────────────────────
# Binary: has children (один, два, три и более) vs no children (нет детей).
# "затрудняюсь ответить" → NA (genuinely ambiguous).

df <- df |>
  mutate(has_children_wave10 = case_when(
    n_children_wave10 == "нет детей" ~ "no children",
    n_children_wave10 %in% c("один ребёнок", "два ребёнка",
                              "три ребёнка и более") ~ "has children",
    n_children_wave10 == "затрудняюсь ответить" ~ NA_character_,
    is.na(n_children_wave10) ~ NA_character_
  ))

cat("\nhas_children_wave10 vs n_children_wave10:\n")
print(table(df$has_children_wave10, df$n_children_wave10, useNA = "ifany",
            dnn = c("has_children", "n_children_ru")))

# ── Task 19: marital_status_wave10 → marital_status_wave10_en ─────────────
# English labels for marital status. "затрудняюсь ответить" → NA.
# The "не женат" value is truncated at 65 chars in the source data, so we
# use str_starts() for safe matching.
# "Divorced" and "widowed" form a category of their own. why (changed 18
# November 2026): until then they were set to missing, so the share
# "married" was computed among the married and the never married only. It is
# now a share of everyone who answered, as in the regression of
# feature_curation_9.R, where the divorced and widowed count as not married.

df <- df |>
  mutate(marital_status_wave10_en = case_when(
    str_starts(marital_status_wave10,
               "не женат") ~ "never married",
    marital_status_wave10 == "состою в зарегистрированном браке" ~ "married",
    marital_status_wave10 %in% c("разведен(-а) и в браке не состою",
                                 "вдовец (вдова)") ~ "divorced or widowed",
    marital_status_wave10 == "затрудняюсь ответить" ~ NA_character_,
    is.na(marital_status_wave10) ~ NA_character_
  ))

cat("\nmarital_status_wave10_en vs marital_status_wave10:\n")
print(table(df$marital_status_wave10_en, df$marital_status_wave10, useNA = "ifany",
            dnn = c("english", "russian")))

# ── Task 20: region_wave10 → moscow_spb_wave10 ───────────────────────────
# Binary: Moscow or St Petersburg vs all other Russian regions.
# "Другая страна" (another country) → NA since they are not in Russia.
# Moscow Oblast and Leningrad Oblast are coded as "other" (not the cities).

df <- df |>
  mutate(moscow_spb_wave10 = case_when(
    region_wave10 %in% c("г. Москва", "г. Санкт-Петербург") ~ "Moscow / St Petersburg",
    region_wave10 == "Другая страна" ~ NA_character_,
    is.na(region_wave10) ~ NA_character_,
    TRUE ~ "other region"
  ))

cat("\nmoscow_spb_wave10 vs region_wave10 (Moscow/SPb rows only):\n")
print(table(df$moscow_spb_wave10, useNA = "ifany"))

# ── Task 21: Mean test scores from plausible values ──────────────────────
# TIMSS 2011 and PISA 2012 report achievement as five plausible values.
# Compute the mean across the five draws for each respondent to create a
# single point estimate per test domain. EGE scores (wave 4) are already
# single values, so no averaging is needed.
#
# pick(a, b, c, d, e) selects those five columns inside mutate(), and
# rowMeans() averages them row by row - one mean score per person. Because
# na.rm is not set, a person missing any of the five values gets NA (in
# this data the five values are always either all present or all missing).
# Averaging plausible values gives a good individual-level score for use as
# a predictor; for population estimates of score distributions, the PV
# literature recommends analysing each PV separately instead.

df <- df |>
  mutate(
    timss_math = rowMeans(pick(BSMMAT01, BSMMAT02, BSMMAT03, BSMMAT04, BSMMAT05)),
    timss_sci  = rowMeans(pick(BSSSCI01, BSSSCI02, BSSSCI03, BSSSCI04, BSSSCI05)),
    pisa_math  = rowMeans(pick(PV1MATH, PV2MATH, PV3MATH, PV4MATH, PV5MATH)),
    pisa_read  = rowMeans(pick(PV1READ, PV2READ, PV3READ, PV4READ, PV5READ)),
    pisa_sci   = rowMeans(pick(PV1SCIE, PV2SCIE, PV3SCIE, PV4SCIE, PV5SCIE))
  )

cat("\nMean test scores (non-missing counts):\n")
# df[[v]] extracts the column whose name is stored in the text variable v
# (df$v would look for a column literally called "v").
for (v in c("timss_math", "timss_sci", "pisa_math", "pisa_read", "pisa_sci")) {
  cat(sprintf("  %s: n = %d, mean = %.1f\n", v, sum(!is.na(df[[v]])),
              mean(df[[v]], na.rm = TRUE)))
}


###############################################################################
# SECTION 2: University top-100/top-50 flags (Task 6)
# Read the university matching lookup produced by university_matching_3b.py
# and create binary indicators for whether the individual ever studied at a
# top-100 or top-50 university (Interfax 2020 ranking).
###############################################################################

# Load the lookup table produced by university_matching_3b.py.
# The table has one row per distinct name that respondents typed. The typed
# name itself is not in the file: the row is identified by its hash
# (uni_name_squished_hash, the hash of the name after the tidying of spaces
# done below). To find a respondent's answer in the table, the answer is
# hashed in the same way and the hashes are compared.
# why every column is read as text: the place in the ranking can be a shared
# place such as "25-26", which is not a number.
uni_lookup <- read_csv("data_cleaned/university_matching_lookup_hashed.csv",
                       col_types = cols(.default = col_character()))

cat("\nLoaded university lookup:", nrow(uni_lookup), "entries,",
    sum(!is.na(uni_lookup$matched_name)), "matched\n")

# University name columns across waves 5–10
uni_cols <- c("university_name_wave5", "university_graduated_name_wave5",
              "university_name_wave6", "university_graduated_name_wave6",
              "university_name_wave7", "university_name_wave8",
              "university_name_wave9", "university_name_wave10")

# Preprocess: trim and squish whitespace, replace placeholders with NA
# (must match the preprocessing done in university_recoding_3a.py)
# why: the lookup table is keyed by the hash of the exact typed string, so
# the survey columns must be cleaned in the same way as when the lookup was
# built, otherwise "МГУ " (with a trailing space) would not find "МГУ".
# str_squish() removes spaces at both ends and turns internal runs of spaces
# into one. The loop modifies the columns in place (df[[col]] <- ...).
for (col in uni_cols) {
  df[[col]] <- str_squish(df[[col]])
  df[[col]] <- if_else(
    df[[col]] %in% c("", "NA", "Вопрос не задавался", "Другой вуз") |
      is.na(df[[col]]),
    NA_character_,
    df[[col]]
  )
}

# Determine top-100 and top-50 sets from the lookup.
# Parse rank to numeric (ranks like "25-26" → take first number).
uni_lookup <- uni_lookup |>
  mutate(rank_num = as.numeric(str_extract(matched_rank, "^\\d+")))

# Pull the hashes of the typed names matched to a top-100 / top-50 university.
# uni_name_squished_hash is the hash of the typed name after str_squish(),
# the same tidying as was applied to df's university columns above
# (university_recoding_3a.py used strip() only, so internal whitespace may
# differ without squishing).
top100_matched_names <- uni_lookup |>
  filter(!is.na(matched_name)) |>
  pull(uni_name_squished_hash)

top50_matched_names <- uni_lookup |>
  filter(!is.na(rank_num) & rank_num <= 50) |>
  pull(uni_name_squished_hash)

# For each row, check if any university column matched a top-100 / top-50
# university. 1 = yes, 0 = no (but at least one non-NA university), NA = all NA.
# (The values are actually stored as "Yes" / "No" / NA.)
#
# How this works:
#   1. across(all_of(uni_cols), ~ text_hash(.) %in% top100_matched_names,
#             .names = "{.col}_top100")
#      creates, for each of the 8 university columns, a TRUE/FALSE helper
#      column ("is this answer a top-100 university?"), named e.g.
#      university_name_wave7_top100. Same for top-50. text_hash(.) is the
#      hash of the respondent's answer; a missing answer has no hash and so
#      is never found in the list.
#   2. if_any(ends_with("_top100"), ~ . == TRUE) is TRUE if ANY of the helper
#      columns is TRUE for that person - i.e. they named a top-100
#      university in at least one wave ("ever").
#   3. If not, but the person named at least one institution that could be
#      IDENTIFIED, they attended some institution that is not a top one: "No".
#   4. Otherwise we know nothing: NA. This covers people who named nothing
#      (so people who never attended university are NA here, not "No") and,
#      since 18 November 2026, people whose every answer was unidentifiable.
#   5. The temporary helper columns are dropped at the end with select(-...).
#
# why step 3 asks for an identified institution: an answer that the language
# model of script 3a could not identify ("UNIDENTIFIABLE": abbreviations
# nobody can resolve, "my university"), or the questionnaire's own
# placeholder "Другое учебное заведение" ("another educational institution"),
# does not tell us that the place was outside the top 100. Until 18 November
# 2026 such answers counted as "No", for 210 respondents with no other
# answer. A named college or technikum (NOT_UNIVERSITY) is identified and
# still counts as "No".
uni_recoded <- read_csv("data_cleaned/university_names_recoded_hashed.csv",
                        col_types = cols(.default = col_character()))
# Hashes of the answers that could not be identified: those the language
# model marked "UNIDENTIFIABLE", and the questionnaire's placeholder, which
# is a fixed label and is hashed here.
unidentified_names <- c(
  uni_recoded$uni_name_squished_hash[uni_recoded$recoded_name %in% "UNIDENTIFIABLE"],
  text_hash("Другое учебное заведение")
)
stopifnot(length(unidentified_names) > 1)   # the code "UNIDENTIFIABLE" was found

df <- df |>
  mutate(
    across(all_of(uni_cols),
           ~ text_hash(.) %in% top100_matched_names,
           .names = "{.col}_top100"),
    across(all_of(uni_cols),
           ~ text_hash(.) %in% top50_matched_names,
           .names = "{.col}_top50"),
    # TRUE where the answer names an institution that could be identified
    across(all_of(uni_cols),
           ~ !is.na(.) & !(text_hash(.) %in% unidentified_names),
           .names = "{.col}_identified"),
    top_100_university_ever = case_when(
      if_any(ends_with("_top100"), ~ . == TRUE)     ~ "Yes",
      if_any(ends_with("_identified"), ~ . == TRUE) ~ "No",
      TRUE                                           ~ NA_character_
    ),
    top_50_university_ever = case_when(
      if_any(ends_with("_top50"), ~ . == TRUE)      ~ "Yes",
      if_any(ends_with("_identified"), ~ . == TRUE) ~ "No",
      TRUE                                           ~ NA_character_
    )
  ) |>
  select(-ends_with("_top100"), -ends_with("_top50"), -ends_with("_identified"))

cat("\ntop_100_university_ever:\n")
print(table(df$top_100_university_ever, useNA = "ifany"))
cat("\ntop_50_university_ever:\n")
print(table(df$top_50_university_ever, useNA = "ifany"))


###############################################################################
# SECTION 3: ISCO-08 occupation codes (Task 7–8)
#
# Merge pre-coded ISCO-08 occupation codes from isco_coding_4.py output.
# That script uses Claude API to classify Russian-language occupation text
# into 4-digit ISCO-08 codes. Each wave has its own CSV with idstud,
# isco08_code (4-digit string, or "0000" for unclassifiable), and
# isco08_title (English ISCO-08 occupation label).
#
# After merging, create managerial/professional binary classification:
# ISCO major groups 0 (Armed forces), 1 (Managers), 2 (Professionals)
# are coded as "managerial / professional"; all others as "other".
# Rows with no ISCO code or "0000" are set to NA.
#
# New variables created:
#   isco08_code_wave10, isco08_title_wave10, managerial_professional_wave10
#   isco08_code_wave11, isco08_title_wave11, managerial_professional_wave11
#   isco08_code_wave12, isco08_title_wave12, managerial_professional_wave12
#   military_wave11, military_wave12, military_wave11_or_12
###############################################################################

# ── Merge ISCO-08 codes from Claude API output (waves 10, 11, 12) ──────────
# The ISCO codes were produced by isco_coding_4.py using Claude API.
# The published files (isco_codes_waveNN_hashed.csv) hold, for each
# respondent the model coded, the code and its title, but neither the
# respondent ID nor the typed job description. A row is identified by
#   text_hash   the hash of the job description (the wave's typed fields
#               joined together), and
#   occurrence  the respondent's position, by ID, among the respondents who
#               typed exactly the same description (1 for nearly everyone).
# To give each respondent their code, the same two values are computed here
# from the survey data (isco_key() in text_hash_helpers.R) and matched with
# the file. The result, one table per wave with idstud, code and title, is
# what this script used to read directly from the unpublished files, so
# everything below is unchanged.
# Codes are read as text (they include leading zeros such as "0110"), which
# is why the tests below use substr() and "0000" in quotes.

# The typed job fields of all three waves, read as text.
isco_text <- read_isco_text("data_cleaned/df_migration_joined.csv")

#' ISCO-08 codes of one wave, by respondent.
#'
#' @param wave "wave10", "wave11" or "wave12".
#' @return A table with idstud, isco08_code and isco08_title, one row per
#'   respondent who has a code.
read_isco_codes <- function(wave) {
  codes <- read_csv(sprintf("data_cleaned/isco_codes_%s_hashed.csv", wave),
                    col_types = cols(occurrence = col_integer(),
                                     .default = col_character()))
  # inner_join() keeps the respondents whose key is in the file. A
  # respondent without a job description has a key too (the hash of an empty
  # description), but no row in the file, and so gets no code.
  isco_key(isco_text, wave) |>
    inner_join(codes, by = c("text_hash", "occurrence")) |>
    select(idstud, isco08_code, isco08_title)
}

isco_wave10 <- read_isco_codes("wave10") |>
  rename(isco08_code_wave10 = isco08_code, isco08_title_wave10 = isco08_title)

isco_wave11 <- read_isco_codes("wave11") |>
  rename(isco08_code_wave11 = isco08_code, isco08_title_wave11 = isco08_title)

isco_wave12 <- read_isco_codes("wave12") |>
  rename(isco08_code_wave12 = isco08_code, isco08_title_wave12 = isco08_title)

# Checks on the saved codes (added 18 November 2026). The coding script
# writes its output file batch by batch, so a run that was interrupted would
# leave a file that looks complete but lacks the later respondents; the
# left_join below would then quietly give them missing codes.
#   (a) one row per respondent in every file;
#   (b) every respondent who typed an occupation in the wave's main
#       occupation question has a row in that wave's file.
isco_checks <- list(
  list(codes = isco_wave10, text = "occupation_new_q54_wave10"),
  list(codes = isco_wave11, text = "occupation_q41_wave11"),
  list(codes = isco_wave12, text = "occupation_open_q24_wave12")
)
for (chk in isco_checks) {
  stopifnot(!anyDuplicated(chk$codes$idstud))
  typed <- as.character(df[[chk$text]])
  has_text <- !is.na(typed) & str_squish(typed) != ""
  n_absent <- sum(has_text & !(df$idstud %in% chk$codes$idstud))
  if (n_absent > 0) {
    stop(sprintf("%d respondents with an answer in %s have no saved ISCO code",
                 n_absent, chk$text))
  }
}

df <- df |>
  left_join(isco_wave10, by = "idstud") |>
  left_join(isco_wave11, by = "idstud") |>
  left_join(isco_wave12, by = "idstud")

# Report coverage for each wave
for (wave in c("wave10", "wave11", "wave12")) {
  code_col <- paste0("isco08_code_", wave)
  n_coded <- sum(!is.na(df[[code_col]]))
  # Rows marked "0000" by Claude are unclassifiable — treat as NA for analysis
  n_classified <- sum(!is.na(df[[code_col]]) & df[[code_col]] != "0000")
  cat(sprintf("\nISCO-08 %s: %d coded, %d classified (excl. 0000)\n",
              wave, n_coded, n_classified))
}

cat("\nisco08_code_wave10 (first digit distribution):\n")
print(table(substr(df$isco08_code_wave10, 1, 1), useNA = "ifany"))
cat("\nisco08_code_wave11 (first digit distribution):\n")
print(table(substr(df$isco08_code_wave11, 1, 1), useNA = "ifany"))
cat("\nisco08_code_wave12 (first digit distribution):\n")
print(table(substr(df$isco08_code_wave12, 1, 1), useNA = "ifany"))

# ── Managerial/professional binary classification ────────────────────────────
# Binary: ISCO major groups 0 (Armed forces), 1 (Managers), 2 (Professionals)
# vs all others. Applied to all three waves.
# Note: ISCO 0 (Armed forces officers) is included with managerial/professional
# because military officers are analogous to managers in terms of status.
# substr(code, 1, 1) takes the first character of the code = ISCO major group.
# (Major group 0 also includes non-commissioned officers and other ranks,
# codes 02xx and 03xx, so all armed-forces codes go into this category.)

#' TRUE where an ISCO-08 code can be used: present, four characters long and
#' not "0000" (script 4's code for an answer it could not classify).
#' why the length test (added 18 November 2026): the language model was
#' allowed to return shorter codes, and two records carry the one-character
#' code "0". One of them is titled "UNCLASSIFIABLE"; read by its first
#' character it became an armed-forces occupation, and so "military" and
#' "managerial / professional". Scripts 7 and 9 already drop such codes.
isco_usable <- function(code) !is.na(code) & nchar(code) == 4 & code != "0000"

df <- df |>
  mutate(
    managerial_professional_wave10 = case_when(
      !isco_usable(isco08_code_wave10) ~ NA_character_,
      substr(isco08_code_wave10, 1, 1) %in% c("0", "1", "2") ~ "managerial / professional",
      TRUE ~ "other"
    ),
    managerial_professional_wave11 = case_when(
      !isco_usable(isco08_code_wave11) ~ NA_character_,
      substr(isco08_code_wave11, 1, 1) %in% c("0", "1", "2") ~ "managerial / professional",
      TRUE ~ "other"
    ),
    managerial_professional_wave12 = case_when(
      !isco_usable(isco08_code_wave12) ~ NA_character_,
      substr(isco08_code_wave12, 1, 1) %in% c("0", "1", "2") ~ "managerial / professional",
      TRUE ~ "other"
    )
  )

cat("\nmanagerial_professional_wave10:\n")
print(table(df$managerial_professional_wave10, useNA = "ifany"))
cat("\nmanagerial_professional_wave11:\n")
print(table(df$managerial_professional_wave11, useNA = "ifany"))
cat("\nmanagerial_professional_wave12:\n")
print(table(df$managerial_professional_wave12, useNA = "ifany"))

# ── Military occupation binary (ISCO major group 0: Armed forces) ───────────
# Binary: 1 = ISCO major group 0 (Armed forces occupations), 0 = any other
# classified occupation, NA = no ISCO code or unclassifiable ("0000").
#
# Important: in wave 12, the ISCO code can come from three different sources
# depending on employment status (see isco_coding_4.py):
#   - currently employed / on leave → current occupation (q24/q25)
#   - не работаю (not working) → previous occupation (q73)
#   - maternity/childcare leave → pre-maternity occupation (q83)
# For wave 11, the ISCO code always reflects the occupation reported in that
# wave (q41/q42/q44), regardless of employment status.
#
# For the military binary, we only flag people whose ISCO group 0 code
# reflects a current (not past) occupation. For wave 12, we exclude those
# who are "не работаю" (previous job) or on maternity leave (pre-maternity
# job), since they are no longer serving. Those on other paid/unpaid leave
# are kept — they are still in service.
#
# Small difference from isco_coding_4.py: there, maternity leave is detected
# with "декретн" or "уход за ребенком"; here the pattern is "декретн|уход"
# (regex OR). With the labels actually present in wave 12 (checked
# 2026-11-10), "уход" occurs only in the maternity/childcare label
# ("нахожусь в декретном отпуске или в отпуске по уходу за ребёнком",
# 285 people), so both rules pick out the same group.

df <- df |>
  mutate(
    military_wave11 = case_when(
      !isco_usable(isco08_code_wave11) ~ NA_integer_,
      substr(isco08_code_wave11, 1, 1) == "0" ~ 1L,
      TRUE ~ 0L
    ),
    # Wave 12: only count as military if currently employed or on non-maternity
    # leave. People who are "не работаю" or on maternity leave have ISCO codes
    # from past jobs — their military status is historical, not current.
    military_wave12 = case_when(
      !isco_usable(isco08_code_wave12) ~ NA_integer_,
      employment_status_q18_wave12 == "не работаю" ~ 0L,
      str_detect(employment_status_q18_wave12, "декретн|уход") ~ 0L,
      substr(isco08_code_wave12, 1, 1) == "0" ~ 1L,
      TRUE ~ 0L
    ),
    # 1 if military in either wave 11 or 12; 0 if classified in at least one
    # wave but not military in either; NA if both waves are NA.
    # (In case_when an NA condition counts as not TRUE, so "NA | 1" is TRUE
    # here and "NA | 0" falls through to the next line, as intended.)
    military_wave11_or_12 = case_when(
      military_wave11 == 1L | military_wave12 == 1L ~ 1L,
      !is.na(military_wave11) | !is.na(military_wave12) ~ 0L,
      TRUE ~ NA_integer_
    )
  )

cat("\nmilitary_wave11:\n")
print(table(df$military_wave11, useNA = "ifany"))
cat("\nmilitary_wave12:\n")
print(table(df$military_wave12, useNA = "ifany"))
cat("\nmilitary_wave11_or_12:\n")
print(table(df$military_wave11_or_12, useNA = "ifany"))


###############################################################################
# SECTION 4: Employment grouping (from employment_grouping_5b.py)
# Merges the employment classifications produced by the Python script. Three
# variables: isco_group_wave10, industry_group_wave10, sector_wave10. Skipped
# if the mapping file doesn't exist yet (run employment_grouping_5b.py first).
#
# A fourth variable, employment_group_wave10 (groups from a decision tree),
# was merged here until November 2026. It was used nowhere in the paper or
# the reports and was removed together with the tree in script 5b.
###############################################################################

# why conditional: employment_grouping_5b.py needs this script's output as its
# input, so on the very first run the mapping file does not exist yet. The
# if/else lets this script run in both situations (first pass: skip; second
# pass: merge).
mapping_file <- "data_cleaned/employment_group_wave10_mapping.csv"
if (file.exists(mapping_file)) {
  # Staleness check: if the mapping file is older than the upstream joined
  # data, employment_grouping_5b.py was run against an earlier version of the
  # data and should be re-run. Continue, but warn loudly so the user notices.
  joined_file <- "data_cleaned/df_migration_joined.csv"
  if (file.exists(joined_file) &&
      file.info(mapping_file)$mtime < file.info(joined_file)$mtime) {
    warning("Mapping file ", mapping_file,
            " is older than ", joined_file,
            ". The employment groupings may be stale. ",
            "Re-run: python3 employment_grouping_5b.py",
            call. = FALSE, immediate. = TRUE)
  }
  mapping <- read_csv(mapping_file, show_col_types = FALSE) |>
    select(idstud, isco_group_wave10, industry_group_wave10, sector_wave10)
  df <- df |> left_join(mapping, by = "idstud")
  cat("\nMerged employment grouping variables from", mapping_file, "\n")
  cat("  isco_group_wave10:", n_distinct(df$isco_group_wave10, na.rm = TRUE), "groups\n")
  # Recode Media/marketing/PR as Other (too few observations)
  df <- df |>
    mutate(industry_group_wave10 = if_else(
      industry_group_wave10 == "Media/marketing/PR", "Other", industry_group_wave10
    ))
  # Shorten ISCO professional group labels
  df <- df |>
    mutate(isco_group_wave10 = case_when(
      isco_group_wave10 == "ISCO 22,23,26: teaching professionals, legal/social/cultural prof." ~
        "ISCO 22,23,26: teaching, legal/social/cultural prof.",
      isco_group_wave10 == "ISCO 24,25: business/admin prof., ICT professionals" ~
        "ISCO 24,25: business/admin, ICT prof.",
      TRUE ~ isco_group_wave10
    ))
  # Recode "No data" categories as NA
  # (The Python script keeps "no data" as an explicit group so that every
  # respondent has a value; for descriptive analysis it is more natural to
  # treat it as missing.)
  df <- df |>
    mutate(
      isco_group_wave10 = if_else(isco_group_wave10 == "No ISCO data", NA_character_, isco_group_wave10),
      industry_group_wave10 = if_else(industry_group_wave10 == "No industry data", NA_character_, industry_group_wave10),
      sector_wave10 = if_else(sector_wave10 == "No sector data", NA_character_, sector_wave10)
    )
  cat("  industry_group_wave10:", n_distinct(df$industry_group_wave10, na.rm = TRUE), "groups\n")
  cat("  sector_wave10:", n_distinct(df$sector_wave10, na.rm = TRUE), "groups\n")
} else {
  cat("\nSkipping employment grouping merge:", mapping_file, "not found.\n")
  cat("  Run: python3 employment_grouping_5b.py\n")
}


###############################################################################
# SECTION 5: Save output
###############################################################################

# This is the analysis file read by scripts 5b, 7, 8, 11 and 12 and by the
# Quarto reports.
write_csv(df, "data_cleaned/df_migration_recoded.csv")

cat("\nOutput dimensions:", nrow(df), "rows x", ncol(df), "columns\n")
cat("Saved to: data_cleaned/df_migration_recoded.csv\n")

# ── Summary of new variables created ─────────────────────────────────────────
new_vars <- c(
  "sex_timss", "mother_education_timss", "father_education_timss",
  "managerial_professional_mother_pisa", "managerial_professional_father_pisa",
  "ethnic_russian_wave1 (overwritten)",
  "employment_status_wave11_en", "emigration_intention_wave11",
  "russia_direction_wave11_en", "russia_wrong_direction_wave11",
  "russia_direction_wave12_en", "russia_wrong_direction_wave12",
  "family_income_wave1_en",
  "income_top20_wave10", "income_bottom20_wave10",
  "subjective_status_top20_wave10", "subjective_status_bottom20_wave10",
  "education_level_wave10_en",
  "has_children_wave10", "marital_status_wave10_en", "moscow_spb_wave10",
  "timss_math", "timss_sci", "pisa_math", "pisa_read", "pisa_sci",
  "top_100_university_ever", "top_50_university_ever",
  "isco08_code_wave10", "isco08_title_wave10", "managerial_professional_wave10",
  "isco08_code_wave11", "isco08_title_wave11", "managerial_professional_wave11",
  "isco08_code_wave12", "isco08_title_wave12", "managerial_professional_wave12",
  "military_wave11", "military_wave12", "military_wave11_or_12",
  "isco_group_wave10", "industry_group_wave10", "sector_wave10"
)
cat("\nNew/modified variables:\n")
cat(paste(" -", new_vars), sep = "\n")
