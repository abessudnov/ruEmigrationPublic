# feature_curation_9.R
#
# Step 9 in the data pipeline (called feature_curation_11.R until November
# 2026): a priori curation of the predictors for the machine-learning
# prediction of post-2022 emigration. Sits between join_and_classify_8.R
# (which builds data_cleaned/df_all_waves_joined.rds and the lookup of rungs
# and constructs) and ml_prediction_10.R (which fits the models).
#
# Usage:
#   Rscript feature_curation_9.R          (runtime: about five minutes)
#
# Inputs:
#   data_cleaned/df_all_waves_joined.rds      (from join_and_classify_8.R)
#   data_cleaned/variable_groups_joined.csv   (from join_and_classify_8.R)
#   data_cleaned/df_migration_recoded.csv     (from variable_recoding_5.R; only
#                                              certified pre-war columns and
#                                              the survey-design variables)
#   data_cleaned/university_names_recoded_hashed.csv (the names of
#                                              university_recoding_3a.py, with
#                                              the typed name replaced by a
#                                              hash; see text_hash_helpers.R)
#
# Outputs:
#   data_cleaned/df_ml_curated.rds        curated analytic dataset: idstud, the
#                                         outcome, the predictor pool, the
#                                         participation (b0_*) and benchmark
#                                         (bench_*) columns. Attributes:
#                                           "block_map"      column -> block
#                                              (B0..B4, benchmark), construct,
#                                              type and label;
#                                           "benchmark_vars" names of bench_*;
#                                           "bench_pv"       the five TIMSS
#                                              maths plausible values,
#                                              standardised (for the
#                                              regression table);
#                                           "design"         idstud, school,
#                                              JKZONE, JKREP and the wave-12
#                                              weight (never predictors)
#   data_cleaned/ml_curation_ledger.csv   one row per candidate or created
#                                         column: kept/dropped, reason, rule
#   results/ml_curation_block_counts.csv  columns per rung before and after
#   results/ml_curation_rule_counts.csv   columns removed by each rule, per rung
#   results/ml_curation_retyped.csv       items whose type changed under the
#                                         November 2026 typing rule
#   results/ml_missing_share.csv          share of missing cells in the kept
#                                         pool, overall and by rung
#   results/ml_nonresponse_codes.csv      special codes for "no answer" set
#                                         to missing: column, number of
#                                         cells, labels, step
#
# Dependencies: dplyr, tidyr, readr, haven, stringr, Matrix.
#
# IMPORTANT: every decision below is outcome-blind: it uses names, labels,
# types, coverage and the relations among predictors, never the relation of a
# predictor to emigration. The outcome enters only to define the analytic
# sample.
#
# ============================================================================
# GUIDE FOR READERS
# ============================================================================
# What "feature curation" means. In machine-learning vocabulary a "feature" is
# simply a predictor variable (a column of the data). "Curation" means deciding,
# before any model is fitted, which columns are allowed into the model and in
# what form. The joined panel data contain several thousand columns for only 88
# emigrants. If all of them went in unchanged, even a penalised model would
# spend most of its effort fitting noise. This script therefore cuts the pool
# down by fixed rules, much as one would build an analysis file for a
# regression: one measure per concept, sensible coding of categorical
# variables, and removal of variables that are almost always missing or
# almost constant.
#
# Why "outcome-blind" matters. None of the rules looks at whether a variable is
# related to emigration. If we chose variables because they correlate with the
# outcome in this sample, and then measured how well they predict that same
# outcome, we would be grading our own homework: the performance estimate
# would be too optimistic, because part of the "signal" would be chance
# patterns that the selection step itself picked up. Keeping curation blind to
# the outcome is what makes the later cross-validated performance honest.
#
# The "ledger". Every candidate column gets one row in a bookkeeping table
# (the ledger) recording whether it was kept or dropped, and by which rule.
# This is the audit trail: anyone can check why a given survey question is or
# is not in the model. Rules are applied in sequence, and once a column is
# dropped it stays dropped ("first matching rule wins"), so the recorded
# reason is always the first rule that removed it.
#
# "Blocks" (rungs). Predictors are grouped by life stage for the ladder of
# nested models: B1 fixed family background, B2 TIMSS and PISA test scores,
# B3 everything else from the school years (to 2014), B4 the adult trajectory
# (2015-2021). A separate block B0 records only whether the respondent took
# part in each wave (used as a check that panel dropout does not drive the
# results). Within blocks, every predictor also belongs to a "construct"
# (content area, e.g. test scores, housing, migration intentions).
#
# The rules, in the order applied:
#   R1  one representation per concept: raw test items are dropped and the
#       scores kept; the five "plausible values" of each test score are
#       replaced by their mean; a variable derived by an earlier script
#       replaces its raw inputs;
#   R2  identifiers out; region codes coarsened to Moscow / St Petersburg /
#       other; each item typed as categorical or continuous; categorical
#       items with more than 15 categories dropped (six named exceptions);
#   R3  mechanical screens: observed for at least 60% of the sample (two
#       named exceptions); not almost constant; not a near-copy of another
#       kept item (continuous: |r| > 0.98; categorical: the same categories
#       in other words, Cramer's V > 0.98);
#   R4  leakage checks: nothing from 2022 or later, no weights, no variable
#       that was built using the outcome.
#
# What changed in November 2026, and why (each change is also in the ledger):
#   1. Two predictors that had been built WITH the outcome are no longer
#      used: isco_group_wave10 (script 5b orders occupations by emigration
#      rate) and employment_group_wave10 (a decision tree fitted to the
#      outcome, since deleted). industry_group_wave10 is not used either: its
#      industries were hand-picked partly for their emigration rates.
#      In their place enter the two-digit ISCO-08 code of the 2021 occupation
#      and the raw industry-of-employer items of 2018, 2019, 2020 and 2021.
#   2. Typing. A survey item stored as numbers with value labels used to be
#      treated as continuous whenever it had 16 or more distinct values. That
#      turned 29 nominal codes (regions, institutions, industries, subjects,
#      ethnicity) into meaningless numbers. Now an item whose answers almost
#      all carry a value label is categorical, however many categories it
#      has, and the 15-category cap then applies to it.
#   3. Region codes of every wave are coarsened to Moscow / St Petersburg /
#      other, as the 2021 region already was. (The coarsened 2011 region,
#      metro_origin, was silently lost before: the code looked for Russian
#      labels in a file that has English ones, so the variable came out
#      constant and was dropped.)
#   4. The EGE (school-leaving exam) scores in Russian and mathematics are
#      admitted although only 59% of the sample report them, as a named
#      exception to the 60% rule. Before, the models held no actual EGE
#      score.
#   5. A screen for duplicated categorical items (sex, for instance, is
#      recorded nine times across the files).
#   6. Unclassifiable occupations (ISCO code "0000") count as missing; they
#      used to fall into major group 0, the armed forces.
#   7. Ethnicity (35 categories, over the cap) enters as the binary "ethnic
#      Russian" already used elsewhere in the project.
#
# What changed on 18 November 2026, after an external code review:
#   8. Special codes for "no answer" (9997 = N/A, 9998 = invalid, 9999 =
#      missing, and their short forms) are set to missing before any rule is
#      applied (step 1b). They used to pass as answers: as numbers on
#      continuous items, and as answered cells in the 60% coverage rule.
#   9. A code list is also recognised by the share of its distinct values
#      that carry a text label (rule 2b); four lists had entered as numbers.
#      On a continuous item, a value with a text label is set to missing.
#  10. The TIMSS benchmark levels are no longer mistaken for plausible
#      values; the overall TIMSS maths and science scores, which they had
#      displaced, are back in the pool (rule 1b).
#  11. "Did not attend university" is assigned only without evidence of
#      attendance (step 3).
#  12. New columns for script 10: one "answered or not" column per distinct
#      pattern of missing answers (block B0a), and a flag for predictors of
#      the early stages that were collected in 2015-21 (`late_collected` in
#      the block map).
#  13. The counts of candidates and of removals now cover the same columns.
#
# What this script does NOT do. It does not fill in missing values and does
# not fit any model. Missing values are left as NA here; they are handled
# inside each cross-validation fold by ml_prediction_10.R, so that the
# information used to fill them comes only from the training data of that
# fold.
#
# Steps:
#   1. Load the joined data and the lookup; restrict to the analytic sample.
#   2. Block 0: participation in each wave.
#   3. Derived variables: merge the certified pre-war ones; coarsen regions;
#      occupation codes; university attended.
#   4. Apply rules R1-R4.
#   5. Build the variables of the benchmark regression.
#   6. Assemble the curated dataset.
#   7. Write the outputs.
# ============================================================================

# suppressMessages() only silences the start-up messages packages print when
# they load; it has no effect on results.
suppressMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(haven)
  library(stringr)
  library(Matrix)   # sparse matrices, for the categorical duplicate screen
})

# ---- constants (thresholds fixed a priori in the plan) ----
# All thresholds are set once here, in capitals by convention, so that every
# rule below refers to a named constant rather than a "magic number" buried in
# the code. They were fixed in the analysis plan before the models were run.
COVERAGE_MIN   <- 0.60   # R3: predictor must be observed for >= 60% of analytic sample
NZV_DOMINANT   <- 0.99   # R3: drop if one value holds > 99% of observed cases
                         # ("NZV" = near-zero variance: a variable where almost
                         # everyone gives the same answer carries almost no
                         # information and can make model fitting unstable)
DUP_R          <- 0.98   # R3: near-duplicate threshold (|r|, or Cramer's V)
DUP_MIN_PAIRS  <- 200    # R3: minimum complete pairs to trust that figure
                         # (an association computed on a handful of respondents
                         # who answered both questions is too noisy to act on)
FACTOR_MAX_LEV <- 15     # R2: cap on the number of categories
NUMERIC_MIN_DISTINCT <- 16  # items with fewer distinct observed values are
                            # treated as categorical (e.g. a 5-point scale)
LABELLED_SHARE <- 0.95   # R2: an item is categorical if at least this share of
                         # its answers carry a value label (see rule 2b)
PARTICIP_SHARE <- 0.05   # a respondent "participated" in a wave if > 5% of that
                         # wave's columns are non-missing (robust to routing)
                         # (routing = questionnaire skips: a participant may
                         # legitimately leave most columns empty, so we do not
                         # require them to answer everything)

# Named exceptions (all decided from the content of the items, not from any
# result):
# - categorical items exempt from the 15-category cap. Their small categories
#   are merged inside each cross-validation fold by script 10 (categories
#   held by fewer than 20 training respondents become "(rare)").
INDUSTRY_ITEMS <- c(hQ43                  = "Industry of employer, 2018",
                    iQ33_corrected_coded  = "Industry of employer, 2019",
                    jQ37_corrected_coded  = "Industry of employer, 2020",
                    Corrected_kQ60_merged = "Industry of employer, 2021")
CAP_EXEMPT <- c("university_name_ever", "isco2_wave10", names(INDUSTRY_ITEMS))
# - continuous items exempt from the 60% coverage rule: EGE scores in
#   mathematics and Russian (wave 4, 2015; 59% coverage). why: they are the
#   only direct record of the school-leaving exam, and they miss the
#   threshold by a point only because part of the cohort never sat the exam.
COVERAGE_EXEMPT <- c("eQ7_num", "eQ8_num")
# - variables built using the outcome, which must never be predictors
OUTCOME_BUILT <- c("isco_group_wave10", "industry_group_wave10", "employment_group_wave10")

# ---- 1. load data and lookup; restrict to analytic sample ----
# df_full: one row per student, thousands of columns from TIMSS 2011, PISA
# 2012 and TrEC waves 1-10 (built by join_and_classify_8.R).
# lookup: one row per column, saying which file it came from and which
# rung (group) and construct (subgroup) it belongs to, after the reviewed
# corrections applied by script 8.

message("Loading joined data ...")
df_full <- readRDS("data_cleaned/df_all_waves_joined.rds")
lookup  <- read_csv("data_cleaned/variable_groups_joined.csv", show_col_types = FALSE)

# Analytic sample: outcome defined (in Russia at the wave-10 baseline, outcome
# observable in waves 11/12). All curation statistics (coverage, variance,
# correlations) are computed on this sample because that is where the models live.
df <- df_full %>% filter(!is.na(emigrant_2022_or_2023))
# stopifnot() halts the script with an error if the condition is false. It is
# used throughout as a built-in sanity check ("assertion"): if the sample were
# unexpectedly small, something upstream would have gone wrong and we would
# rather stop than produce misleading output.
stopifnot(nrow(df) > 2900, sum(df$emigrant_2022_or_2023 == 1) > 80)
n <- nrow(df)
message(sprintf("Analytic sample: n = %d, events = %d",
                n, sum(df$emigrant_2022_or_2023 == 1)))

# The candidate pool: the four predictor groups from script 8. technical and
# outcome are excluded by construction (R4 asserts nothing slips through).
pool_lk <- lookup %>%
  filter(group %in% c("fixed_background", "timss_pisa_scores",
                      "before_age_18", "after_age_18")) %>%
  # guard against lookup rows for columns that are absent from the data
  filter(column_name %in% names(df))

# ---- 1b. special codes for "no answer" become missing values ----
# (Added 18 November 2026, after an external code review.)
# The problem. The SPSS files mark some answers with a special number and a
# label: in PISA, 9997 = "N/A" (the question was not in the pupil's version
# of the questionnaire), 9998 = "Invalid", 9999 = "Miss"(ing); on short
# scales the same codes are 7, 8, 9 or 97, 98, 99. R reads them as ordinary
# numbers. Unless they are turned into missing values here,
#   - a continuous item treats them as measurements: "9,998 hours of
#     homework", an index of anxiety with a mean of 3,405;
#   - they count as answers in the 60% coverage rule, so items that most of
#     the sample never answered were kept;
#   - the median used to fill missing values can itself be 9,999.
# Until this date none of them was removed: is.na() does not see them.
#
# What is treated as "no answer": the labels listed below, written after
# reading every value label in use on the candidate predictors (the list is
# saved, with frequencies, in results/ml_nonresponse_codes.csv). They are
# labels of item non-response: not asked, invalid, omitted, missing.
# What is NOT: "don't know", "hard to say" and "this answer is not selected"
# are answers the respondent gave, and stay as categories. (On a CONTINUOUS
# item even these cannot stay, because their code would be read as a
# quantity; that is dealt with in rule 2b below, once the types are known.)
# A missing answer on a categorical item is not lost to the models: script 10
# gives it a category of its own, "(missing)".
NONRESPONSE_LABELS <- c(
  "n/a", "miss", "missing", "invalid", "omitted or invalid",
  "no answer", "нет ответа", "no answer, invalid answer",
  "no valid answer", "no valid response",
  # TrEC's composite variables merge "don't know" with omitted and invalid;
  # the three cannot be told apart, so the code is treated as no answer
  "dont know or omitted or invalid"
)

#' Lower-case, trimmed version of a label, for comparisons.
norm_label <- function(x) tolower(str_squish(x))

message("Setting special codes for 'no answer' to missing ...")
nonresponse_log <- list()
for (cn in pool_lk$column_name) {
  labs <- attr(df[[cn]], "labels")
  if (is.null(labs) || !length(labs)) next
  is_nonresponse <- norm_label(names(labs)) %in% NONRESPONSE_LABELS
  if (!any(is_nonresponse)) next
  # zap_labels() gives the bare stored values, so the comparison is with the
  # codes themselves
  stored <- as.vector(zap_labels(df[[cn]]))
  hit <- !is.na(stored) & stored %in% labs[is_nonresponse]
  if (any(hit)) {
    nonresponse_log[[cn]] <- tibble(
      column = cn, n_set_missing = sum(hit),
      labels = paste(sort(unique(norm_label(names(labs)[match(stored[hit], labs)]))),
                     collapse = "; "))
    df[[cn]][hit] <- NA
  }
  # The labels of these codes are removed as well, so that the typing rule
  # below (which looks at the share of answers that carry a label) sees the
  # substantive answers only.
  attr(df[[cn]], "labels") <- labs[!is_nonresponse]
}
nonresponse_log <- bind_rows(nonresponse_log)
message(sprintf("  %d cells in %d columns set to missing",
                sum(nonresponse_log$n_set_missing), nrow(nonresponse_log)))
# Check: the labels were found. (If a new release spelled them differently,
# nothing would be recoded and the old problem would return unnoticed.)
stopifnot(nrow(nonresponse_log) > 100)

# Ledger accumulator: every candidate column gets exactly one row; created
# (derived) columns are appended further down.
# Everything starts as "kept"; the rules below switch columns to "dropped".
ledger <- pool_lk %>%
  transmute(column = column_name, group, group7, subgroup,
            status = "kept", reason = "", rule = "")

# helper: mark a set of columns dropped in the ledger (first matching rule wins,
# i.e. we never overwrite an existing dropped status)
# How it works: `hit` is a TRUE/FALSE vector over ledger rows that are both in
# `cols` and still "kept"; only those rows are updated. The function returns
# the modified ledger, which the caller assigns back (R functions do not
# modify their inputs in place).
mark_drop <- function(led, cols, reason, rule) {
  hit <- led$column %in% cols & led$status == "kept"
  led$status[hit] <- "dropped"
  led$reason[hit] <- reason
  led$rule[hit]   <- rule
  led
}
#' Names of the columns currently marked "kept" in the ledger.
still_in <- function(led) led$column[led$status == "kept"]

# base name without the file-prefix that script 8 added to duplicated columns
# (e.g. "timss_achieve.BSMMAT01" -> "BSMMAT01")
# The regular expression "^[A-Za-z0-9_]+\\." means: from the start of the
# string, one or more letters/digits/underscores followed by a literal dot.
# sub() replaces that prefix with nothing.
base_name <- function(x) sub("^[A-Za-z0-9_]+\\.", "", x)

# ---- 2. Block 0: panel participation features ----
# Built from the data itself (not the lookup): for each TrEC wave, a respondent
# participated if more than PARTICIP_SHARE of that wave's columns are non-missing.
# TIMSS is the sampling frame (everyone), so no TIMSS dummy; PISA gets one.
#
# Why build these at all? In a 12-wave panel, later-wave variables are missing
# for people who dropped out. A block of later-wave predictors could then
# "predict" emigration simply through its pattern of missingness, if dropout
# were related to emigration. The B0 variables capture participation alone,
# so the modelling script can check whether participation by itself predicts
# emigration. They are used for that check only and are not in the ladder.

message("Building Block 0 (participation) ...")
b0 <- tibble(idstud = df$idstud)
wave_files <- paste0("w", 1:10)            # "w1", "w2", ..., "w10"
for (wf in wave_files) {
  # all columns that came from this wave's file and exist in the data
  cols <- intersect(lookup$column_name[lookup$file == wf], names(df))
  # !is.na(...) gives TRUE where a value is present; rowMeans() of that
  # TRUE/FALSE matrix is, for each respondent, the share of this wave's
  # columns they have data on.
  share <- rowMeans(!is.na(df[, cols, drop = FALSE]))
  # 1 = took part in this wave, 0 = did not. b0[[name]] <- ... creates a new
  # column whose name is built from the wave label.
  b0[[paste0("b0_particip_", wf)]] <- as.integer(share > PARTICIP_SHARE)
}
pisa_cols <- intersect(lookup$column_name[lookup$file == "pisa_stu"], names(df))
b0$b0_particip_pisa <- as.integer(rowMeans(!is.na(df[, pisa_cols, drop = FALSE])) > PARTICIP_SHARE)
# number of the ten TrEC waves the respondent missed
b0$b0_n_waves_missed <- 10L - rowSums(b0[, paste0("b0_particip_", wave_files)])

# Console report of participation rates per wave (a quick plausibility check;
# does not affect any output file).
message(sprintf("  wave participation rates: %s",
                paste(sprintf("%s=%.0f%%", 1:10,
                              100 * colMeans(b0[, paste0("b0_particip_", wave_files)])),
                      collapse = " ")))

# ---- 3. certified pre-war derived variables ----
# Merged from df_migration_recoded.csv (variable_recoding_5.R outputs). ONLY
# columns whose inputs are strictly <= wave 10 / TIMSS / PISA are listed here;
# anything *_wave11 / *_wave12 is leakage and is asserted out below (R4).
#
# "Derived" variables are ones earlier scripts constructed from raw survey
# answers: e.g. official university names (recoded with Claude in script 3a)
# and ISCO occupation codes (script 4). Using these cleaned versions, rather
# than the raw text answers, gives the model one well-coded measure per
# concept. "Leakage" here would mean using information from 2022-23, i.e.
# from the period when emigration happened, to predict it; that would make
# prediction trivially and misleadingly good.

message("Merging certified pre-war derived variables ...")
derived_cols <- c(
  # university (Claude-recoded official names, script 3a; Interfax flags, 3b via script 5)
  "university_name_wave5", "university_name_wave6", "university_name_wave7",
  "university_name_wave8", "university_name_wave9", "university_name_wave10",
  "top_100_university_ever", "top_50_university_ever",
  # wave-10 occupation and employment (scripts 4, 5 and the rule-based sector of 5b)
  "isco08_code_wave10", "sector_wave10", "managerial_professional_wave10",
  "employment_status_wave10", "education_level_wave10_en",
  # parental occupation binaries (PISA)
  "managerial_professional_mother_pisa", "managerial_professional_father_pisa",
  # ethnicity (wave 1), as the binary used in the descriptive analysis
  "ethnic_russian_wave1",
  # geography (raw wave-10 region name; coarsened below, raw dropped)
  "region_wave10"
)
# The survey-design variables come from the same file. They are NOT
# predictors: they are stored separately (attribute "design") for the fold
# construction, the intervals and the weighted measures in script 10.
design_cols <- c("IDSCHOOL_timss", "JKZONE", "JKREP", "jcompweight_norm12")
# grepl() returns TRUE for names matching the pattern "wave11" or "wave12";
# the assertions stop the script if such a name, or a variable built with the
# outcome, was accidentally listed.
stopifnot(!any(grepl("wave1[12]", derived_cols)),     # R4 guard on the list itself
          !any(derived_cols %in% OUTCOME_BUILT))

# col_select reads only the listed columns from the large CSV; left_join keeps
# every row of df and attaches the derived columns by student ID.
rec <- read_csv("data_cleaned/df_migration_recoded.csv", show_col_types = FALSE,
                col_select = all_of(c("idstud", derived_cols, design_cols)))
df <- df %>% left_join(rec, by = "idstud")
stopifnot(nrow(df) == n)

# why the check: the school identifier defines the cross-validation folds in
# script 10, so it must be complete and agree with the TIMSS file.
stopifnot(!anyNA(df$IDSCHOOL_timss),
          all(df$IDSCHOOL_timss == as.numeric(df[["timss_student.IDSCHOOL"]])))
design <- df %>%
  transmute(idstud, school = IDSCHOOL_timss, JKZONE, JKREP, jcompweight_norm12)

# The CSV stores binary flags as text — convert to 0/1 integers up front so the
# mechanical screens and the model matrix see proper numerics.
# across(c(...), ~ ...) applies the same recode to several columns at once;
# `.x` stands for each column in turn.
df <- df %>% mutate(
  top_100_university_ever = as.integer(top_100_university_ever == "Yes"),
  top_50_university_ever  = as.integer(top_50_university_ever == "Yes"),
  ethnic_russian_wave1    = as.integer(ethnic_russian_wave1 == "ethnic Russian"),
  across(c(managerial_professional_wave10, managerial_professional_mother_pisa,
           managerial_professional_father_pisa),
         ~ as.integer(.x == "managerial / professional")))
stopifnot(sum(df$ethnic_russian_wave1, na.rm = TRUE) > 1000)   # the recode found its label

# -- derived: regions coarsened to Moscow / St Petersburg / other (R2) --
# The region variables have 40 to 85 categories; capital-city status is what
# the migration literature says matters.
# Why coarsen: an 85-category region variable would give the model 84 dummy
# variables, most with a handful of respondents and zero or one emigrant.
# Such categories cannot be estimated reliably from 88 events and invite
# overfitting (the model "learns" that a particular small region predicts
# emigration because one emigrant happened to live there).

#' Region labels (Russian or English, any of the spellings used across the
#' waves) -> "Moscow", "St Petersburg" or "other"; NA stays NA.
#' why the order of the tests: "Moscow region" and "Leningrad region" are the
#' surrounding provinces, not the cities, so anything called a region is
#' sorted out first. "No answer" labels count as missing. "Other country"
#' (a handful of respondents living abroad before 2021) counts as "other".
metro3 <- function(x) {
  # haven "labelled" vectors store codes (1, 2, ...) with attached text labels;
  # as_factor() swaps codes for labels so we can match on region names.
  x <- str_squish(as.character(haven::as_factor(x)))
  case_when(
    is.na(x)                                                      ~ NA_character_,
    str_detect(x, regex("no answer|invalid", ignore_case = TRUE)) ~ NA_character_,
    str_detect(x, regex("region|resion|област", ignore_case = TRUE)) ~ "other",
    str_detect(x, "Moscow|Москва")                                ~ "Moscow",
    str_detect(x, "Petersburg|Петербург")                         ~ "St Petersburg",
    TRUE                                                          ~ "other"
  )
}
df$metro_wave10  <- factor(metro3(df$region_wave10))
df$metro_origin  <- factor(metro3(df$aRegion))   # region of the school, 2011 (wave 1)
# why the checks: an earlier version matched Russian labels against a file
# with English ones, so metro_origin came out constant and was dropped
# unnoticed. Both variables must contain all three categories.
stopifnot(nlevels(df$metro_wave10) == 3, nlevels(df$metro_origin) == 3)

# The same coarsening for every other region code in the pool (region of
# residence and region of the educational institution, waves 2-10). A region
# code is recognised by its labels: a labelled item with more categories than
# the cap whose labels include both Moscow and St Petersburg, and whose
# question text mentions a region.
is_region_code <- function(cn) {
  labs <- names(attr(df[[cn]], "labels"))
  !is.null(labs) && length(labs) > FACTOR_MAX_LEV &&
    any(str_detect(labs, "Moscow|Москва")) && any(str_detect(labs, "Petersburg|Петербург"))
}
region_lk <- pool_lk %>%
  filter(str_detect(label, regex("region", ignore_case = TRUE)), column_name != "aRegion") %>%
  filter(vapply(column_name, is_region_code, TRUE))
for (cn in region_lk$column_name) df[[paste0("metro_", cn)]] <- factor(metro3(df[[cn]]))

# One region item is stored as a bare number: cQ_kreg, "region of living" in
# wave 3 (2014), a four-digit code whose first two digits are the standard
# Russian region code (77 Moscow, 78 St Petersburg). why the check: the
# coding is not documented in the file, so it is verified against the
# labelled 2011 region, which uses the same two-digit codes.
kreg <- df$cQ_kreg %/% 100
stopifnot(mean(kreg[which(as.numeric(zap_labels(df$aRegion)) == 77)] == 77, na.rm = TRUE) > 0.8,
          mean(kreg[which(as.numeric(zap_labels(df$aRegion)) == 78)] == 78, na.rm = TRUE) > 0.8)
df$metro_cQ_kreg <- factor(case_when(is.na(kreg) ~ NA_character_, kreg == 77 ~ "Moscow",
                                     kreg == 78 ~ "St Petersburg", TRUE ~ "other"))
region_raw <- c(region_lk$column_name, "cQ_kreg")
message(sprintf("  region codes coarsened: %d (+ the 2011 and 2021 regions)", length(region_raw)))

# -- derived: ISCO-08 occupation, wave 10, at one and two digits (R2) --
# Structural-skip logic: respondents who told wave 10 they were not working get
# an explicit "not employed" level (that IS the answer, not missing data);
# genuine unknowns stay NA and become "(missing)" at modelling time.
# The ISCO-08 code has four digits (e.g. 2512 = software developer); its first
# digit is the major group (2 = professionals), its first two the sub-major
# group (25 = information and communications technology professionals).
# Four-digit codes would create hundreds of tiny categories. The two-digit
# code (about 40 categories) is exempt from the 15-category cap; script 10
# merges its small categories inside each fold.
# why "0000" -> NA: script 4 gives that code to answers it could not
# classify. Taken at face value its first digit, 0, is the armed forces.
not_working <- df$employment_status_wave10 %in% c(
  "не работаю",                                                        # not working
  "нахожусь в отпуске – декретном или по уходу за ребёнком до 3-х лет", # parental leave
  "нахожусь в неоплачиваемом отпуске"                                  # unpaid leave
)
isco4 <- df$isco08_code_wave10
stopifnot(is.character(isco4))            # codes must keep their leading zeros
isco4[!is.na(isco4) & (isco4 == "0000" | nchar(isco4) != 4)] <- NA
isco_level <- function(digits) factor(case_when(
  !is.na(isco4) ~ substr(isco4, 1, digits),
  not_working   ~ "not employed",
  TRUE          ~ NA_character_))
df$isco1_wave10 <- isco_level(1)
df$isco2_wave10 <- isco_level(2)

# -- derived: university name ever attended (recoded official names) --
# The university_name_waveN columns in the recoded CSV hold RAW survey strings;
# the plan specifies the script-3a Claude-recoded official names, so each column
# is passed through the map of script 3a first (unmatched raw strings — should
# be ~none — are kept as-is and reported). The published map,
# university_names_recoded_hashed.csv, identifies each typed name by its hash
# (uni_name_hash) and does not hold the name itself, so a raw string is
# hashed with text_hash() and looked up by its hash (see
# text_hash_helpers.R for what a hash is and why it is used).
# Then: latest non-missing across waves 5-10. Structural skip: respondents who
# participated in at least one of waves 5-10 but never named a university are
# "did not attend university"; those who missed all those waves stay NA.
# NOT_UNIVERSITY / UNIDENTIFIABLE codes from script 3a are kept as levels.
source("text_hash_helpers.R")
uni_map <- read_csv("data_cleaned/university_names_recoded_hashed.csv",
                    col_types = cols(.default = col_character()))
# recode_uni(): look up each raw string in the map; match() returns the row
# position of the string's hash in uni_map (NA if absent), which indexes the
# recoded name.
recode_uni <- function(x) {
  m <- uni_map$recoded_name[match(text_hash(x), uni_map$uni_name_hash)]
  ifelse(is.na(m) & !is.na(x), x, m)       # unmatched raw kept as-is
}
uni_cols <- paste0("university_name_wave", 10:5)   # latest first
n_raw <- sum(!is.na(unlist(df[uni_cols])))         # number of non-empty name cells
for (uc in uni_cols) df[[uc]] <- recode_uni(df[[uc]])
n_unmatched <- sum(!unlist(df[uni_cols]) %in% c(uni_map$recoded_name, NA))
message(sprintf("  university recode: %d name cells, %d left unmatched (%.1f%%)",
                n_raw, n_unmatched, 100 * n_unmatched / max(n_raw, 1)))
# coalesce() takes, for each row, the first non-missing value across the
# listed columns. Because uni_cols runs from wave 10 back to wave 5, this
# picks the most recent university the respondent reported. The `!!!` operator
# "splices" the list of columns into separate arguments, i.e. it is
# equivalent to coalesce(df$university_name_wave10, df$..._wave9, ...).
df$university_name_ever <- dplyr::coalesce(!!!df[uni_cols])
# TRUE for respondents who took part in at least one of waves 5-10
saw_uni_waves <- rowSums(b0[, paste0("b0_particip_w", 5:10)]) > 0
# Respondents who never named a university in these six columns are of two
# kinds, told apart by other answers (changed 18 November 2026):
#   - "attended, institution not named": there is evidence that they did
#     attend: a higher-education degree by 2021, or a top-100 flag that is
#     not missing (script 5 sets it from eight name columns, two of which,
#     the university GRADUATED from, are not among the six used here);
#   - "did not attend university": no such evidence.
# why: until then all of them were labelled "did not attend university".
# Of the 749 respondents so labelled, 82 held a degree in 2021.
no_name <- is.na(df$university_name_ever) & saw_uni_waves
attended <- df$education_level_wave10_en %in% "higher education" |
  !is.na(df$top_100_university_ever)
df$university_name_ever[no_name & attended]  <- "attended, institution not named"
df$university_name_ever[no_name & !attended] <- "did not attend university"
message(sprintf("  university never named: %d did not attend, %d attended (institution not named)",
                sum(no_name & !attended), sum(no_name & attended)))
df$university_name_ever <- factor(df$university_name_ever)

# education level (already an English recode; make it a factor)
df$education_level_wave10_en <- factor(df$education_level_wave10_en)
df$sector_wave10             <- factor(df$sector_wave10)

# Register derived predictors in the ledger with rung and construct.
# Life stage governs: PISA-parent binaries, ethnicity and the 2011 region
# -> fixed background; everything wave-10-based -> adult life.
# tribble() is a way of typing a small table row by row in code.
derived_added <- tribble(
  ~column,                                ~group,              ~subgroup,              ~label,
  "top_100_university_ever",              "after_age_18",      "higher_education",     "Ever attended a top-100 university (Interfax 2020)",
  "top_50_university_ever",               "after_age_18",      "higher_education",     "Ever attended a top-50 university (Interfax 2020)",
  "university_name_ever",                 "after_age_18",      "higher_education",     "University attended (latest named, waves 5-10)",
  "isco1_wave10",                         "after_age_18",      "occupation",           "Occupation, ISCO-08 major group, 2021",
  "isco2_wave10",                         "after_age_18",      "occupation",           "Occupation, ISCO-08 two-digit group, 2021",
  "sector_wave10",                        "after_age_18",      "employment",           "Sector of employment (private, state, self-employed), 2021",
  "managerial_professional_wave10",       "after_age_18",      "occupation",           "Managerial or professional occupation, 2021",
  "education_level_wave10_en",            "after_age_18",      "education_status",     "Level of education, 2021",
  "metro_wave10",                         "after_age_18",      "residence",            "Lives in Moscow / St Petersburg / elsewhere, 2021",
  "metro_origin",                         "fixed_background",  "region_origin",        "School in Moscow / St Petersburg / elsewhere, 2011",
  "managerial_professional_mother_pisa",  "fixed_background",  "parental_occupation",  "Mother in a managerial or professional occupation (PISA 2012)",
  "managerial_professional_father_pisa",  "fixed_background",  "parental_occupation",  "Father in a managerial or professional occupation (PISA 2012)",
  "ethnic_russian_wave1",                 "fixed_background",  "ethnicity_language",   "Ethnic Russian (wave 1)"
) %>%
  mutate(group7 = if_else(group == "fixed_background", "fixed_background",
                          "postschool_trajectory"),
         status = "kept", reason = "derived pre-war variable", rule = "derived_added")

# The coarsened region codes take the rung and construct of the item they
# replace.
region_added <- tibble(column = paste0("metro_", region_raw)) %>%
  bind_cols(ledger[match(region_raw, ledger$column), c("group", "group7", "subgroup")]) %>%
  mutate(label = paste0(lookup$label[match(region_raw, lookup$column_name)],
                        " (Moscow / St Petersburg / other)"),
         status = "kept", reason = "region code coarsened", rule = "R2_region_coarsened")
stopifnot(!anyNA(region_added$group))

derived_labels <- bind_rows(derived_added, region_added) %>% select(column, label)
ledger <- bind_rows(ledger, derived_added %>% select(-label), region_added %>% select(-label))

# The raw inputs that the derived columns supersede are dropped (R1: derived
# beats raw). Their information re-enters through the derived versions only.
# CSV-merged raw inputs get new ledger rows; raw items already in the pool
# are marked dropped in place.
# (Keeping both the raw and the derived version would give the model two
# copies of the same information, which wastes the limited data and splits
# the "credit" between them.)
superseded_csv <- c(uni_cols, "isco08_code_wave10", "region_wave10",
                    "employment_status_wave10")
ledger <- bind_rows(
  ledger,
  tibble(column = superseded_csv, group = "after_age_18", group7 = "postschool_trajectory",
         subgroup = "raw_input", status = "dropped",
         reason = "raw input superseded by derived column", rule = "R1_derived_over_raw"))
ledger <- mark_drop(ledger, "aRegion", "raw region superseded by metro_origin",
                    "R1_derived_over_raw")
ledger <- mark_drop(ledger, region_raw, "raw region code superseded by its coarsened version",
                    "R1_derived_over_raw")
# why: aQ3 (ethnicity, 35 categories) is over the cap; the binary carries it
ledger <- mark_drop(ledger, "aQ3", "raw ethnicity superseded by ethnic_russian_wave1",
                    "R1_derived_over_raw")

# ---- 4. Rule 1a: drop raw test items ----
# TIMSS and PISA files include each student's answer to every individual test
# question (~1,100 columns). These are the raw material from which the
# official test scores are estimated. The scores summarise them far better
# than the model could from individual items, and each student answered only
# a subset of items (rotated test booklets), so the item columns are mostly
# missing by design. The items are dropped; the scores are kept.

message("Applying curation rules ...")
items <- pool_lk$column_name[pool_lk$subgroup == "test_items"]
ledger <- mark_drop(ledger, items, "raw test item (derived scores kept instead)",
                    "R1_items_to_scores")

# ---- 4. Rule 1b: collapse plausible-value families to their mean ----
# TIMSS PVs look like BSMMAT01..BSMMAT05 (math overall + content/cognitive
# domains; same for science BSS***); PISA PVs look like PV1MATH..PV5MATH,
# PV1READ, PV1SCIE and the seven math subscales. Each 5-member family becomes
# one pvmean_<stem> column; members are dropped.
# Background: TIMSS and PISA do not give each student one score. Because each
# student sat only part of the test, they report five random draws
# ("plausible values") from the distribution of the student's likely ability.
# For population estimates, analyses are repeated on each draw and combined
# (this is done for the regression table and the test-score gaps; see section
# 5 and script 7). For prediction we need one number per student, and the
# mean of the five is the most precise single summary.

score_cols <- pool_lk$column_name[pool_lk$subgroup == "test_scores"]
sc_base    <- base_name(score_cols)
# Identify plausible-value columns by their naming patterns:
#   TIMSS: "BS" + M or S (maths/science) + three letters + 01..05, e.g. BSMMAT03
#   PISA:  "PV" + 1..5 + domain code, e.g. PV2MATH, PV4SCIE
is_timss_pv <- grepl("^BS[MS][A-Z]{3}0[1-5]$", sc_base)
is_pisa_pv  <- grepl("^PV[1-5][A-Z0-9]+$",      sc_base)

# The TIMSS "international benchmark" columns (BSMIBM01-05 for maths,
# BSSIBM01-05 for science) have names of the same form as the plausible
# values, but they are not scores: each says which of five benchmark levels
# (1 = below 400 points ... 5 = at or above 625) the matching plausible value
# of the overall score falls into. They are a coarsened copy of the overall
# score and are dropped; the score itself is kept.
# why this matters (found 18 November 2026): treated as plausible values,
# they were averaged into "pvmean_BSMIBM" and "pvmean_BSSIBM". These averages
# correlate above 0.98 with the means of the overall scores (pvmean_BSMMAT,
# pvmean_BSSSCI), and the duplicate screen keeps the alphabetically first of
# such a pair. So the models had the coarsened copies and NOT the overall
# TIMSS maths and science scores.
is_benchmark_level <- grepl("^BS[MS]IBM0[1-5]$", sc_base)
stopifnot(sum(is_benchmark_level) >= 10)   # the columns were found
ledger <- mark_drop(ledger, score_cols[is_benchmark_level],
                    "TIMSS benchmark level: a coarsened copy of the overall score",
                    "R1_benchmark_level")
is_timss_pv <- is_timss_pv & !is_benchmark_level
# The "stem" is the name with the draw number removed (BSMMAT03 -> BSMMAT,
# PV2MATH -> MATH); all five draws of one score share the same stem.
pv_stem <- ifelse(is_timss_pv, sub("0[1-5]$", "", sc_base),
           ifelse(is_pisa_pv,  sub("^PV[1-5]", "", sc_base), NA))

pv_tbl <- tibble(column = score_cols, stem = pv_stem) %>% filter(!is.na(stem))
pv_new <- character(0)                     # names of the new mean columns
for (s in unique(pv_tbl$stem)) {
  members <- pv_tbl$column[pv_tbl$stem == s]
  if (length(members) < 2) next            # lone "PV-looking" column: leave as-is
  new_col <- paste0("pvmean_", s)
  # na.rm = FALSE: if a student lacks any of the five values (i.e. did not
  # take that test), the mean is NA rather than an average of a subset.
  df[[new_col]] <- rowMeans(df[, members, drop = FALSE], na.rm = FALSE)
  pv_new <- c(pv_new, new_col)
  ledger <- mark_drop(ledger, members,
                      paste0("plausible value collapsed into ", new_col), "R1_pv_collapse")
}
ledger <- bind_rows(
  ledger,
  tibble(column = pv_new, group = "timss_pisa_scores", group7 = "school_education",
         subgroup = "test_scores", status = "kept",
         reason = "mean of 5 plausible values", rule = "R1_pv_collapse"))
derived_labels <- bind_rows(derived_labels,
                            tibble(column = pv_new,
                                   label = paste0("Mean of the five plausible values: ",
                                                  sub("^pvmean_", "", pv_new))))
message(sprintf("  PV families collapsed: %d (from %d member columns)",
                length(pv_new), sum(pv_tbl$stem %in% sub("^pvmean_", "", pv_new))))

# ---- 4. Rule 2a: identifiers out of the predictor pool ----
# Student, booklet and country identifiers and interview-administration
# stamps that the classification filed among the substantive variables.
# (School, class and teacher identifiers never reach this point: script 8
# keeps them "technical".) An identifier with one training-fold emigrant
# looks predictive and generalises to nothing.

# Regular expression matching ID-type column names: e.g. IDSTUD, IDBOOK
# (optionally after a "file." prefix), the interview date/administration
# stamps ITDATE/ITADMINI, names containing "_ID", and the wave-10 ID columns
# starting "kQ_ID". "|" means "or". ignore.case = TRUE also catches the
# lower-case spellings (idschool, idclass) that slipped through before.
id_pat <- "(^|\\.)ID(SCHOOL|CLASS|TEACH|STUD|BOOK|CNTRY|GRADE|POP|STRAT)|(^|\\.)(ITDATE|ITADMINI)|_ID($|_)|^kQ_ID|(^|\\.)StIDSch$"
ids <- still_in(ledger)[grepl(id_pat, still_in(ledger), ignore.case = TRUE)]
ledger <- mark_drop(ledger, ids, "identifier / administration stamp", "R2_identifier")

# ---- 4. Rule 2b: type resolution + free text + cap on categories ----
# For every still-kept pool column decide its modelling type:
#   text (character)   -> categorical;
#   labelled or plain numbers:
#     fewer than 16 distinct observed values -> categorical;
#     16 or more, and at least 95% of the answers carry a value label, and
#       the labels are not themselves numbers  -> categorical (NEW, Nov 2026);
#     otherwise -> continuous.
# Categorical items with more than 15 observed categories are then dropped
# (free text, long code lists), except the six named in CAP_EXEMPT. The cap
# does not apply to continuous variables (a year or an income is fine).
#
# Why this matters: the model treats a categorical variable ("factor") as a
# set of dummy variables, one per category, and a continuous variable as a
# single column with a linear effect. Survey items are stored as numbers with
# labels (1 = "strongly agree", ...), so we must decide which reading is
# appropriate. Items with few distinct values are treated as categories, which
# lets the model capture non-linear patterns (e.g. both extremes differing
# from the middle). Items with many values (income, age, scores) are treated
# as continuous.
#
# Why the new rule: a code list (region, university, industry, subject of
# study, ethnicity) also has many distinct values, but its numbers mean
# nothing: region 54 is not "more" than region 23. Under the old rule 29
# such items entered the July models as continuous. They are recognised here
# by their value labels: in a code list (nearly) every answer has a label,
# whereas a genuinely numeric item has labels only for special codes, if at
# all. An item whose labels are numbers ("1", "2", ...) is a count written
# out with labels and stays continuous.

#' Share of an item's non-missing answers that carry a value label.
labelled_share <- function(x) {
  labs <- attr(x, "labels"); v <- as.vector(x[!is.na(x)])
  if (is.null(labs) || !length(v)) return(0)
  mean(v %in% as.vector(labs))
}
#' TRUE if at least 80% of an item's value labels are plain numbers.
labels_are_numbers <- function(x) {
  l <- names(attr(x, "labels"))
  length(l) > 0 &&
    mean(!is.na(suppressWarnings(as.numeric(gsub(",", ".", str_squish(l)))))) >= 0.8
}
#' The observed values of an item that carry a TEXT label (a label that is
#' not itself a number): a vector of codes, possibly empty.
text_labelled_values <- function(x) {
  labs <- attr(x, "labels")
  if (is.null(labs) || !length(labs)) return(numeric(0))
  is_text <- is.na(suppressWarnings(as.numeric(gsub(",", ".", str_squish(names(labs))))))
  intersect(as.vector(labs[is_text]), as.vector(zap_labels(x[!is.na(x)])))
}
#' Share of an item's DISTINCT observed values that carry a text label.
text_labelled_share_of_values <- function(x) {
  n_lev <- dplyr::n_distinct(x[!is.na(x)])
  if (n_lev == 0) return(0)
  length(text_labelled_values(x)) / n_lev
}

#' TRUE if an item with 16 or more distinct values is a code list, by either
#' of two signs (and its labels are not numbers written out):
#'   (a) at least 95% of the ANSWERS carry a value label (the rule of
#'       November 2026), or
#'   (b) at least half of the DISTINCT VALUES carry a text label.
#' why (b), added 18 November 2026: sign (a) misses a code list in which most
#' respondents have a code without a label. The code of the university
#' attended in 2021 has a label for each of 66 universities, but most
#' respondents hold a code that has none, so only 3% of the ANSWERS are
#' labelled; the list of subjects of study is similar (45%). Four such
#' lists entered the models as numbers. A genuinely continuous
#' item has text labels on its special codes at most, a small part of its
#' distinct values.
CODE_LIST_VALUE_SHARE <- 0.5
is_code_list <- function(x) {
  !labels_are_numbers(x) &&
    (labelled_share(x) >= LABELLED_SHARE ||
       text_labelled_share_of_values(x) >= CODE_LIST_VALUE_SHARE)
}

created <- c(pv_new, derived_added$column, region_added$column)   # typed by hand below
kept_now <- setdiff(still_in(ledger), created)
type_of  <- character(0)                  # named vector: column -> "factor"/"numeric"
retyped  <- list()                        # items the new rule turned categorical
for (cn in kept_now) {
  x <- df[[cn]]
  n_lev <- dplyr::n_distinct(x[!is.na(x)])   # distinct observed values
  if (cn %in% names(INDUSTRY_ITEMS) || is.character(x)) {
    type_of[cn] <- "factor"
  } else if (n_lev < NUMERIC_MIN_DISTINCT) {
    type_of[cn] <- "factor"
  } else if (is_code_list(x)) {
    type_of[cn] <- "factor"
    retyped[[cn]] <- tibble(column = cn, n_categories = n_lev,
                            labelled_share = labelled_share(x),
                            label = lookup$label[match(cn, lookup$column_name)],
                            subgroup = ledger$subgroup[match(cn, ledger$column)])
  } else {
    type_of[cn] <- "numeric"
  }
}
retyped <- bind_rows(retyped)
message(sprintf("  typing: %d items with 16+ values are categorical under the label rule",
                nrow(retyped)))

# On a continuous item a value with a text label is a special code, not a
# quantity ("25 = difficult to answer" on a count; "9999 = hard to say" on
# an income). It is set to missing. why here and not in step 1b: "hard to
# say" is a legitimate category of a categorical item and is kept there; it
# is only on a continuous item that its code would be read as a number. The
# cells are added to the log of step 1b.
special_log <- list()
for (cn in names(type_of)[type_of == "numeric"]) {
  codes <- text_labelled_values(df[[cn]])
  if (!length(codes)) next
  stored <- as.vector(zap_labels(df[[cn]]))
  hit <- !is.na(stored) & stored %in% codes
  labs <- attr(df[[cn]], "labels")
  special_log[[cn]] <- tibble(
    column = cn, n_set_missing = sum(hit),
    labels = paste(sort(unique(norm_label(names(labs)[match(stored[hit], labs)]))),
                   collapse = "; "))
  df[[cn]][hit] <- NA
}
special_log <- bind_rows(special_log)
if (nrow(special_log)) {
  message(sprintf("  special codes on continuous items set to missing: %d cells in %d items",
                  sum(special_log$n_set_missing), nrow(special_log)))
}
nonresponse_log <- bind_rows(
  nonresponse_log |> mutate(step = "1b: label of non-response"),
  special_log     |> mutate(step = "2b: text-labelled code on a continuous item"))

# types of the created columns
for (cn in pv_new) type_of[cn] <- "numeric"
for (cn in c(derived_added$column, region_added$column)) type_of[cn] <- "factor"
for (cn in c("top_100_university_ever", "top_50_university_ever",   # 0/1 flags stay
             "managerial_professional_mother_pisa",                  # numeric (a 0/1
             "managerial_professional_father_pisa",                  # number and a
             "managerial_professional_wave10",                       # two-category
             "ethnic_russian_wave1"))                                # factor carry the
  type_of[cn] <- "numeric"                                           # same information)

# The cap on categories, now that types are known.
for (cn in names(type_of)[type_of == "factor"]) {
  if (cn %in% CAP_EXEMPT) next                         # documented exceptions
  n_lev <- dplyr::n_distinct(df[[cn]][!is.na(df[[cn]])])
  if (n_lev > FACTOR_MAX_LEV)
    ledger <- mark_drop(ledger, cn,
                        sprintf("%s: %d categories (cap %d)",
                                if (is.character(df[[cn]])) "free text" else "code list",
                                n_lev, FACTOR_MAX_LEV),
                        "R2_high_cardinality")
}
if (nrow(retyped)) retyped$kept_after_cap <- retyped$column %in% still_in(ledger)

# ---- 4. Rule 3a: coverage screen (>= 60% observed in analytic sample) ----
# "Coverage" = share of the analytic sample with a non-missing value. Columns
# answered by fewer than 60% (e.g. questions asked only of a sub-group, or from
# waves with heavy dropout) would mostly consist of imputed values and add
# little real information. Two named exceptions: see COVERAGE_EXEMPT.

for (cn in intersect(still_in(ledger), names(df))) {
  if (cn %in% COVERAGE_EXEMPT) next
  cov <- mean(!is.na(df[[cn]]))
  if (cov < COVERAGE_MIN)
    ledger <- mark_drop(ledger, cn, sprintf("coverage %.0f%% < %.0f%%", 100 * cov, 100 * COVERAGE_MIN),
                        "R3_low_coverage")
}

# ---- 4. Rule 3b: near-zero variance ----
# Drop variables that are constant, or where one value accounts for more than
# 99% of observed answers: with ~3,000 respondents that leaves fewer than ~30
# people (and typically zero or one emigrant) outside the dominant category.

for (cn in intersect(still_in(ledger), names(df))) {
  x <- df[[cn]]; x <- x[!is.na(x)]
  if (dplyr::n_distinct(x) < 2) {
    ledger <- mark_drop(ledger, cn, "constant among observed", "R3_nzv")
  } else if (max(table(x)) / length(x) > NZV_DOMINANT) {
    # table(x) counts each value; max()/length() is the share of the most
    # common value
    ledger <- mark_drop(ledger, cn, sprintf("dominant value > %.0f%%", 100 * NZV_DOMINANT), "R3_nzv")
  }
}

# Order of precedence for the two duplicate screens: variables derived by
# earlier scripts first, then the coarsened and averaged ones created here,
# then better coverage, then alphabetical order as a tie-breaker so the
# result is reproducible.
precedence_of <- function(cols) {
  tibble(column = cols) %>%
    mutate(tier = case_when(column %in% derived_added$column ~ 2L,
                            column %in% c(pv_new, region_added$column) ~ 1L,
                            TRUE ~ 0L),
           # vapply() applies a function to each element and returns a plain
           # vector of the stated type (here a number: 0 is just the template)
           coverage = vapply(column, function(cn) mean(!is.na(df[[cn]])), 0)) %>%
    arrange(desc(tier), desc(coverage), column)
}

# ---- 4. Rule 3c: near-duplicate continuous columns ----
# Greedy pass over the continuous survivors in order of precedence: keep a
# column unless it correlates > DUP_R with an already-kept one (pairwise-
# complete, >= DUP_MIN_PAIRS pairs).
# "Greedy" means: go down the list in priority order and decide each column
# once, comparing it only with columns already kept. A column correlated above
# 0.98 with an earlier, preferred column is a near-copy (e.g. the same score
# stored in two files) and is dropped.

num_cols <- intersect(still_in(ledger), names(type_of)[type_of == "numeric"])
precedence <- precedence_of(num_cols)

# X: a plain numeric matrix of the candidate columns (one column per variable)
X <- as.matrix(as.data.frame(lapply(df[, precedence$column, drop = FALSE], as.numeric)))
message(sprintf("  near-duplicate scan over %d continuous columns ...", ncol(X)))
# All pairwise correlations at once, each using respondents who answered both
# items ("pairwise complete"). suppressWarnings() hides warnings about pairs
# with no overlap or zero variance (those correlations are NA and ignored).
cm  <- suppressWarnings(cor(X, use = "pairwise.complete.obs"))
# crossprod(!is.na(X)) is a matrix trick: entry [i, j] counts respondents who
# have non-missing values on both column i and column j.
npm <- crossprod(!is.na(X))                       # complete-pair counts
kept_num <- character(0)
for (cn in precedence$column) {
  dup_of <- NA_character_
  if (length(kept_num)) {
    r <- abs(cm[cn, kept_num]); np <- npm[cn, kept_num]
    ok <- !is.na(r) & r > DUP_R & np >= DUP_MIN_PAIRS
    if (any(ok)) dup_of <- kept_num[which(ok)[1]]   # first kept column it duplicates
  }
  if (is.na(dup_of)) kept_num <- c(kept_num, cn)
  else ledger <- mark_drop(ledger, cn, paste0("near-duplicate (|r|>0.98) of ", dup_of),
                           "R3_near_duplicate")
}

# ---- 4. Rule 3d: duplicated categorical columns (new, Nov 2026) ----
# The same screen for categorical items. Two categorical items are duplicates
# if, among the respondents who answered both (at least DUP_MIN_PAIRS), they
# show the same number of categories and knowing one tells the other almost
# perfectly: Cramer's V above DUP_R. (Cramer's V is the chi-squared measure
# of association rescaled to run from 0, independence, to 1, a one-to-one
# match between the categories; for two yes/no items it is the absolute
# correlation.) Requiring the same number of categories means that a coarser
# version of an item (say, "has a degree" against the level of education) is
# NOT treated as its duplicate.
# Examples of what this removes: sex, which is recorded nine times across the
# files; "this question was not asked" columns that repeat each other within
# a wave; a region code that is coarsened twice from two versions of a file.
#
# How it is computed. Every category of every item becomes a 0/1 column of
# one large sparse matrix D ("one-hot" coding; "sparse" = only the 1s are
# stored). For an item A, crossprod(D[, columns of A], D) is then the
# cross-tabulation of A with ALL other items at once, from which the
# chi-squared statistic of each pair follows by the usual formula
# n * (sum of cell^2 / (row total * column total) - 1). The pass is greedy,
# in order of precedence, like the continuous one.

fac_now <- precedence_of(intersect(still_in(ledger), names(type_of)[type_of == "factor"]))$column
message(sprintf("  duplicate scan over %d categorical columns ...", length(fac_now)))
# integer category codes 1, 2, ... for each item (NA stays NA)
code_list <- lapply(fac_now, function(cn) {
  x <- df[[cn]]
  x <- if (is.factor(x)) as.character(x) else as.vector(zap_labels(x))
  as.integer(factor(x))
})
n_lev_fac <- vapply(code_list, function(z) max(z, na.rm = TRUE), 0L)
offs <- c(0L, cumsum(n_lev_fac)[-length(n_lev_fac)])    # first column of each item, minus 1
D <- sparseMatrix(
  i = unlist(lapply(code_list, function(z) which(!is.na(z)))),
  j = unlist(Map(function(z, off) off + z[!is.na(z)], code_list, offs)),
  x = 1, dims = c(n, sum(n_lev_fac)))
blk <- rep(seq_along(fac_now), n_lev_fac)               # item of each column of D

dropped_fac <- rep(FALSE, length(fac_now))
for (a in seq_along(fac_now)) {
  if (dropped_fac[a] || a == length(fac_now)) next
  ca <- which(blk == a)
  # N: categories of A (rows) by every category of every item (columns)
  N  <- as.matrix(crossprod(D[, ca, drop = FALSE], D))
  col_tot <- colSums(N)                       # pairs in each category of the other item
  row_tot <- rowsum(t(N), blk)                # items x categories of A: A's margins among
                                              # respondents who also answered that item
  n_pair  <- rowSums(row_tot)                 # complete pairs of A with each item
  E <- N^2 / (t(row_tot)[, blk, drop = FALSE] * rep(col_tot, each = nrow(N)))
  E[!is.finite(E)] <- 0                       # empty cells contribute nothing
  chi2 <- n_pair * (rowsum(colSums(E), blk)[, 1] - 1)
  k_a  <- rowSums(row_tot > 0)                # categories of A seen in the pairs
  k_b  <- rowsum(as.integer(col_tot > 0), blk)[, 1]   # categories of the other item
  v    <- sqrt(pmax(chi2, 0) / (n_pair * (pmin(k_a, k_b) - 1)))
  dup  <- n_pair >= DUP_MIN_PAIRS & k_a == k_b & k_a >= 2 & !is.na(v) & v > DUP_R
  # only items lower in the order of precedence, not yet dropped
  hit <- which(dup & seq_along(fac_now) > a & !dropped_fac)
  if (length(hit)) {
    dropped_fac[hit] <- TRUE
    ledger <- mark_drop(ledger, fac_now[hit],
                        paste0("duplicate (same categories, Cramer's V>0.98) of ", fac_now[a]),
                        "R3_duplicate_categorical")
  }
}
message(sprintf("  categorical duplicates dropped: %d", sum(dropped_fac)))
rm(D, code_list)

# ---- 4. Rule 4: leakage and integrity assertions ----
# These are hard checks: if any condition fails the script stops.
# (a) nothing weight- or design-shaped in the pool. Survey weights are
#     excluded in particular because the wave-12 longitudinal weights
#     (jcompweight_*) encode the probability of responding in 2022-23, which
#     is itself related to having emigrated;
# (b) no wave-11/12-derived columns;
# (c) technical and outcome columns never entered the pool;
# (d) no variable that was built using the outcome;
# (e) no code list typed as a continuous number;
# (f) the named exceptions are in the pool: the two EGE scores, the four
#     industry items and the two-digit occupation.

final_pool <- still_in(ledger)
stopifnot(!any(grepl("weight|jcomp|wgt|JKZONE|JKREP", final_pool, ignore.case = TRUE)))
stopifnot(!any(grepl("wave1[12]|_q8[0-9]_wave1[12]", final_pool)))
stopifnot(!any(final_pool %in% lookup$column_name[lookup$group %in% c("technical", "outcome")]))
stopifnot(!any(final_pool %in% OUTCOME_BUILT),
          !any(final_pool %in% design_cols))
raw_numeric <- setdiff(final_pool[type_of[final_pool] == "numeric"], created)
still_code_list <- vapply(raw_numeric, function(cn)
  is_code_list(df[[cn]]) &&
    dplyr::n_distinct(df[[cn]], na.rm = TRUE) >= NUMERIC_MIN_DISTINCT, TRUE)
# and no continuous item still holds a value with a text label (rule 2b)
has_text_code <- vapply(raw_numeric, function(cn)
  length(text_labelled_values(df[[cn]])) > 0, TRUE)
stopifnot(!any(still_code_list), !any(has_text_code))
# (g) the overall TIMSS scores are in the pool and the benchmark levels are
#     not (see rule 1b)
stopifnot(all(c("pvmean_BSMMAT", "pvmean_BSSSCI") %in% final_pool),
          !any(grepl("IBM", final_pool)))
stopifnot(all(COVERAGE_EXEMPT %in% final_pool),
          all(names(INDUSTRY_ITEMS) %in% final_pool),
          "isco2_wave10" %in% final_pool, "metro_origin" %in% final_pool)
message("  R4 leakage and integrity assertions passed")

# ---- 5. benchmark-model variables (bench_*) ----
# The a priori predictor list of the short regression (plan of July 2026).
# These are recodes of pool content kept OUTSIDE the pool (the elastic net
# sees the originals). DK ("затрудняюсь ответить", don't know / hard to
# answer) -> NA throughout; missing values are handled at modelling.
# The benchmark is a conventional logistic regression of the kind a social
# scientist would specify from the literature. Its variables are built here as
# simple binary/standardised recodes so that its odds ratios are easy to read.

message("Building benchmark variables ...")
# The TIMSS sex variable may carry a file prefix after the join; fall back to
# the plain name if the prefixed one is absent.
itsex <- df[["timss_student.ITSEX"]]
if (is.null(itsex)) itsex <- df[["ITSEX"]]
# TIMSS 2011 G8: ITSEX 1 = girl, 2 = boy (checked against value labels at runtime)
# Rather than hard-coding 2, the code reads the value labels attached to the
# variable and finds the code whose label contains "boy" (default 2 if there
# are no labels).
sex_labs <- attr(itsex, "labels")
boy_code <- if (!is.null(sex_labs)) unname(sex_labs[grepl("boy", names(sex_labs), ignore.case = TRUE)]) else 2
bench <- tibble(
  idstud       = df$idstud,
  bench_male   = as.integer(as.numeric(itsex) == boy_code),
  # TIMSS overall maths: mean of BSMMAT01-05, z-standardised on the analytic sample
  # (scale() subtracts the mean and divides by the SD, so the odds ratio is
  # per standard deviation of maths score)
  bench_maths  = as.numeric(scale(df$pvmean_BSMMAT)),
  # why "!= other" and not "%in%": a respondent whose 2021 region is unknown
  # must stay missing here (%in% would silently count them as living
  # elsewhere, as the earlier version did for 63 respondents)
  bench_moscow_spb = as.integer(df$metro_wave10 != "other"),
  bench_prof_isco2 = case_when(
    df$isco1_wave10 == "2" ~ 1L,
    !is.na(df$isco1_wave10) ~ 0L,          # incl. explicit "not employed"
    TRUE ~ NA_integer_),
  bench_degree = as.integer(df$education_level_wave10_en == "higher education"),
  # kQ129 (wave 10): 3 = to another country, 4 = anywhere -> readiness to move
  # abroad; 1,2 = internal only, 5 = not ready -> 0; 6 = DK -> NA
  bench_move_abroad = case_when(
    as.numeric(df$kQ129) %in% c(3, 4) ~ 1L,
    as.numeric(df$kQ129) %in% c(1, 2, 5) ~ 0L,
    TRUE ~ NA_integer_),
  # hQ16 (wave 7, 2018): 4 = advanced, 5 = fluent -> 1; 1-3 -> 0; 6 = DK -> NA
  bench_english = case_when(
    as.numeric(df$hQ16) %in% c(4, 5) ~ 1L,
    as.numeric(df$hQ16) %in% 1:3 ~ 0L,
    TRUE ~ NA_integer_),
  # kQ107 (wave 10): 2 = registered marriage; 1,3,4 -> 0; 5 = DK -> NA
  bench_married = case_when(
    as.numeric(df$kQ107) == 2 ~ 1L,
    as.numeric(df$kQ107) %in% c(1, 3, 4) ~ 0L,
    TRUE ~ NA_integer_),
  # kQ110 (wave 10): 2-4 = one+ children; 1 = none; 5 = DK -> NA
  bench_children = case_when(
    as.numeric(df$kQ110) %in% 2:4 ~ 1L,
    as.numeric(df$kQ110) == 1 ~ 0L,
    TRUE ~ NA_integer_)
)
# Sanity check: the two key attitude items must be observed for most of the
# sample, otherwise the recode (or the source wave) has gone wrong.
stopifnot(mean(!is.na(bench$bench_move_abroad)) > 0.7,
          mean(!is.na(bench$bench_english)) > 0.7)

# The five plausible values of TIMSS maths, each standardised like
# bench_maths. why: in the regression table the maths coefficient and its
# standard error are obtained properly, by fitting the model once per
# plausible value and combining the five results (script 10); averaging the
# values first, as bench_maths does, understates the standard error.
pv_maths <- paste0("timss_achieve.BSMMAT0", 1:5)
stopifnot(all(pv_maths %in% names(df)))
bench_pv <- tibble(idstud = df$idstud)
for (i in 1:5) bench_pv[[paste0("bench_maths_pv", i)]] <-
  as.numeric(scale(as.numeric(as.character(zap_labels(df[[pv_maths[i]]])))))

# ---- 6. assemble curated dataset ----
# Type conversion for the kept pool: labelled -> factor (via value labels) or
# plain numeric; character -> factor. NAs are left in place — median imputation
# (numeric) and the "(missing)" level (factors) are applied inside CV folds by
# the modelling script, never here.
# Why not impute here? Imputation uses information from the data (e.g. the
# median). If computed on the whole sample, the held-out respondents in each
# cross-validation fold would contribute to the values used to train the
# model, a mild form of leakage. Deferring it to the modelling script keeps
# each fold's training data self-contained.

message("Assembling curated dataset ...")
final_pool <- still_in(ledger)
out <- df %>% select(idstud, emigrant_2022_or_2023)
for (cn in final_pool) {
  x <- df[[cn]]
  if (type_of[[cn]] == "numeric") {
    # zap_labels() strips haven value labels, leaving the plain numbers
    out[[cn]] <- if (inherits(x, "haven_labelled")) as.numeric(zap_labels(x)) else as.numeric(x)
  } else {
    # as_factor() turns labelled codes into a factor with the text labels;
    # droplevels() removes categories that nobody in the sample chose
    out[[cn]] <- if (inherits(x, "haven_labelled")) droplevels(as_factor(x)) else
                 if (is.factor(x)) droplevels(x) else factor(x)
  }
}
# -- "answered or not" columns, for the item-availability model --
# (Added 18 November 2026.) The participation columns (B0) record only
# whether a respondent took part in a wave. Within a wave, however, people
# are routed past questions that do not apply to them (those not studying
# skip the questions on studies), and some skip questions of their own
# accord. If WHICH questions a person answered predicted emigration, the
# models could gain from the pattern of missing answers and not from the
# answers. To see how much such a pattern is worth, script 10 fits a model
# that knows, for every predictor, only whether it was answered.
# One 0/1 column is built per predictor (1 = answered). Many predictors are
# answered by exactly the same people (all items of a wave that everybody
# was asked), so identical columns are kept once, and columns that are 1 for
# everyone are dropped. Each column is named after the first predictor that
# has its pattern.
answered <- as.data.frame(lapply(out[final_pool], function(x) as.integer(!is.na(x))))
answered <- answered[, vapply(answered, function(x) any(x == 0), TRUE), drop = FALSE]
answered <- answered[, !duplicated(as.list(answered)), drop = FALSE]
names(answered) <- paste0("answered_", names(answered))
message(sprintf("  'answered or not' columns: %d distinct patterns among %d predictors",
                ncol(answered), length(final_pool)))

# add the participation (B0), "answered" (B0a) and benchmark columns
# alongside the pool
out <- bind_cols(out, b0 %>% select(-idstud), answered, bench %>% select(-idstud))

# block map: B0 participation, B1 fixed background, B2 test scores, B3 school
# years, B4 adult trajectory. It is a lookup table (column -> block,
# construct, type, label) that the modelling script uses to pick which
# columns enter each rung of the ladder and each construct model.
block_of <- c(fixed_background = "B1", timss_pisa_scores = "B2",
              before_age_18 = "B3", after_age_18 = "B4")
pool_labels <- coalesce(derived_labels$label[match(final_pool, derived_labels$column)],
                        lookup$label[match(final_pool, lookup$column_name)])
# the four industry items get short, uniform labels
pool_labels[match(names(INDUSTRY_ITEMS), final_pool)] <- unname(INDUSTRY_ITEMS)
block_map <- bind_rows(
  ledger %>% filter(status == "kept") %>%
    transmute(column, block = unname(block_of[group]), subgroup,
              type = unname(type_of[column]),
              label = pool_labels[match(column, final_pool)]),
  tibble(column = setdiff(names(b0), "idstud"), block = "B0", subgroup = "participation",
         type = "numeric", label = "Participation in a wave"),
  tibble(column = names(answered), block = "B0a", subgroup = "availability",
         type = "numeric", label = "Item answered (1) or not (0)"),
  tibble(column = setdiff(names(bench), "idstud"), block = "benchmark", subgroup = "benchmark",
         type = "numeric", label = "Benchmark regression predictor")
)

# -- when each predictor was collected --
# (Added 18 November 2026.) The stages of life are defined by what a question
# is ABOUT, so a question about school asked in 2015, or parental education
# reported in 2021, sits in an early stage although the answer was collected
# later. `late_collected` marks the predictors of the first and third stages
# (family background; school years) that come from the files of waves 4-10
# (2015-2021). Script 10 refits the first three models without them, to see
# whether the conclusions about the early stages depend on these answers.
# A coarsened region code takes the source file of the item it replaced.
source_column <- block_map$column
is_coarsened <- source_column %in% region_added$column
source_column[is_coarsened] <- sub("^metro_", "", source_column[is_coarsened])
block_map$source_file <- lookup$file[match(source_column, lookup$column_name)]
block_map$late_collected <- block_map$block %in% c("B1", "B3") &
  block_map$source_file %in% paste0("w", 4:10)
message(sprintf("  collected in 2015-21 but placed in an early stage: %d (family background %d, school years %d)",
                sum(block_map$late_collected),
                sum(block_map$late_collected & block_map$block == "B1"),
                sum(block_map$late_collected & block_map$block == "B3")))
# every column must have a block, and every mapped column must exist in `out`
stopifnot(!anyNA(block_map$block), all(block_map$column %in% names(out)),
          !anyDuplicated(block_map$column))

# Attributes are metadata attached to an R object; saving them with the data
# frame means the modelling script receives the block map, the benchmark
# variable list, the plausible values and the design variables inside the
# same .rds file, so they cannot get out of step.
attr(out, "block_map")      <- as.data.frame(block_map)
attr(out, "benchmark_vars") <- setdiff(names(bench), "idstud")
attr(out, "bench_pv")       <- as.data.frame(bench_pv)
attr(out, "design")         <- as.data.frame(design)

# ---- 7. write outputs + printed summary ----

saveRDS(out, "data_cleaned/df_ml_curated.rds")
ledger$type <- ifelse(ledger$status == "kept", unname(type_of[ledger$column]), NA)
write_csv(ledger %>% arrange(group, subgroup, column), "data_cleaned/ml_curation_ledger.csv")

# Per-rung counts of kept and dropped columns, for the report's curation table.
# Created columns (derived, coarsened, averaged) are counted only if kept, so
# "before" reflects the candidate pool plus what replaced part of it.
created_rules <- c("derived_added", "R2_region_coarsened")
counts <- ledger %>%
  filter(!(rule %in% created_rules) | status == "kept") %>%
  filter(subgroup != "raw_input") %>%
  count(group, status) %>%
  pivot_wider(names_from = status, values_from = n, values_fill = 0) %>%
  mutate(before = kept + dropped) %>%
  select(group, before, kept, dropped)
write_csv(counts, "results/ml_curation_block_counts.csv")

# Columns removed by each rule, per rung. The same rows of the ledger are
# counted as in `counts` above. why (corrected 18 November 2026): the nine
# raw inputs merged from the recoded file (subgroup "raw_input") were left
# out of the candidates but counted among the removals, so in the appendix
# table candidates minus removals did not equal the number kept.
rule_counts <- ledger %>% filter(status == "dropped", subgroup != "raw_input") %>%
  count(rule, group) %>%
  pivot_wider(names_from = group, values_from = n, values_fill = 0) %>%
  mutate(total = rowSums(across(-rule))) %>% arrange(desc(total))
# Check: in every rung, candidates minus removals equals the number kept.
removed_by_group <- colSums(rule_counts[, counts$group])
stopifnot(all(counts$before - removed_by_group[counts$group] == counts$kept),
          all(counts$dropped == removed_by_group[counts$group]))
write_csv(rule_counts, "results/ml_curation_rule_counts.csv")
write_csv(retyped, "results/ml_curation_retyped.csv")
# The special codes set to missing in steps 1b and 2b: one row per column.
write_csv(nonresponse_log %>% arrange(desc(n_set_missing)),
          "results/ml_nonresponse_codes.csv")

# Share of missing cells in the kept pool: overall and by rung. A "cell" is
# one respondent's value on one predictor; the share says how much of the
# model's input is filled in rather than observed.
# The share is also given separately for emigrants and stayers. (This is a
# description of the finished pool, made after all curation decisions; it
# plays no part in them.)
is_emigrant <- out$emigrant_2022_or_2023 == 1
miss_share <- function(cols) {
  na <- is.na(as.matrix(out[, cols, drop = FALSE]))
  tibble(n_predictors = length(cols), n_cells = length(cols) * n,
         share_missing = mean(na),
         share_missing_emigrants = mean(na[is_emigrant, , drop = FALSE]),
         share_missing_stayers   = mean(na[!is_emigrant, , drop = FALSE]))
}
pool_blocks <- c("B1", "B2", "B3", "B4")
miss <- bind_rows(
  lapply(pool_blocks, function(b)
    bind_cols(block = b, miss_share(block_map$column[block_map$block == b]))),
  list(bind_cols(block = "all", miss_share(block_map$column[block_map$block %in% pool_blocks]))))
write_csv(miss, "results/ml_missing_share.csv")

# Console summary (for the person running the script; not saved)
message("\n==== curation summary ====")
print(as.data.frame(counts))
message(sprintf("\nCurated predictors: %d pool (%d categorical, %d continuous) + %d participation (B0) + %d benchmark",
                sum(ledger$status == "kept"), sum(type_of[final_pool] == "factor"),
                sum(type_of[final_pool] == "numeric"), ncol(b0) - 1, ncol(bench) - 1))
message("Drop reasons:")
print(as.data.frame(rule_counts))
message("Share of missing cells:")
print(as.data.frame(miss), digits = 3)
message("\nWritten: data_cleaned/df_ml_curated.rds, data_cleaned/ml_curation_ledger.csv, ",
        "results/ml_curation_block_counts.csv, results/ml_curation_rule_counts.csv, ",
        "results/ml_curation_retyped.csv, results/ml_missing_share.csv")
