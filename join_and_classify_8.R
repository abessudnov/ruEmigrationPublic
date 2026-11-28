# join_and_classify_8.R
#
# Step 8 in the data pipeline (called join_and_classify_9.R until November
# 2026). Joins ALL pre-war source files (TIMSS 2011, PISA 2012, TrEC waves
# 1-10; waves 11-12 deliberately excluded) into one wide student-level data
# frame, attaches a predictor-group flag to every variable, applies the
# reviewed corrections to that classification, and writes a review listing of
# all variables by group.
#
# Join strategy (mirrors data_merging_2.R): the TIMSS 2011 student file is the
# sampling frame, so it enters first and everything else is left-joined onto it.
#   - student-level files ..... key = idstud (the TIMSS student id, present in
#                               every TrEC wave and in the PISA files as IDSTUD)
#   - TIMSS school file ....... key = IDSCHOOL, joined onto the TIMSS student file
#   - PISA school file ........ key = SCHOOLID, joined onto the PISA student file
#     (school files attach at student level, so school variables repeat within
#     schools - intended: the unit of analysis is the student)
#
# The ENGLISH versions of the .sav files are read (not the RU versions used in
# scripts 1-2) because (a) the variable-group lookup in
# data_cleaned/variable_classification.csv was built from the EN files, so the
# variable sets match exactly, and (b) the review file needs English labels.
# EN and RU variable names are identical (verified for wave 1, where the file
# versions differ).
#
# Variable groups (5 + outcome, collapsed from the 7-group classification):
#   fixed_background  - parental characteristics, sex, region, family of origin:
#                       pre-determined before school, wherever measured
#   timss_pisa_scores - cognitive test performance: TIMSS 2011 and PISA 2012
#                       plausible values, benchmark indicators, and raw item
#                       responses (subgroups test_scores / test_items)
#   before_age_18     - the school years, to 2014: everything else from TIMSS /
#                       PISA / waves 1-3 that is not fixed background or
#                       technical, PLUS retrospective school-era questions
#                       asked in waves 4-10 (content > wave). The code name
#                       "before_age_18" is kept for continuity, but the group
#                       is defined by period, not by exact age: waves 2-3
#                       (2013-14) include first steps after school.
#   after_age_18      - everything else in waves 4-10, 2015-2021 (trajectory +
#                       attitudes, including residence/migration variables)
#   technical         - IDs, weights, sampling design, interview administration
#   outcome           - emigrant_2022_or_2023 and emigrant_2023, joined from
#                       data_cleaned/df_migration_history_4_to_12.csv (script 1)
#
# Usage:   Rscript join_and_classify_8.R
# Inputs:  data/ .sav files (EN versions), data_cleaned/variable_classification.csv,
#          data_cleaned/variable_classification_overrides.csv (reviewed
#            corrections: column_name, old/new group and subgroup, reason),
#          data_cleaned/df_migration_history_4_to_12.csv (outcomes, from script 1)
# Outputs: data_cleaned/df_all_waves_joined.rds  - joined data; every column
#            carries a "var_group" attribute, and the full lookup is attached
#            as attr(df, "variable_groups")
#          data_cleaned/variable_groups_joined.csv - lookup aligned to the
#            joined columns (column_name, file, variable, label, group7,
#            subgroup, group, plus group_original and subgroup_original, the
#            values before the corrections)
#          results/variable_groups_review.txt - human-readable list of all
#            variables per group, with labels, for review
# Depends: haven, dplyr, purrr (tidyverse)
#
# =============================================================================
# GUIDE FOR READERS
# =============================================================================
# Why this script exists. Scripts 1-5 select a few hundred hand-picked
# variables. The machine-learning analysis (scripts 9-10) instead starts
# from EVERYTHING measured before the war - over ten thousand columns from
# TIMSS, PISA and TrEC waves 1-10 - and lets fixed rules (script 9) decide
# what to keep. This script builds that "everything" table. Waves 11 and 12
# (2022-23) are left out entirely, so nothing measured after the outcome
# could leak into the predictors.
#
# It also attaches to every column a label saying which life stage ("rung")
# it belongs to (fixed background, test scores, school years, adult life,
# technical) and which content area ("construct", the column `subgroup`).
# Script 9 uses these labels to build the nested predictor blocks of the ML
# models, and script 10 to compare constructs.
#
# Where the classification comes from. data_cleaned/variable_classification.csv
# is a variable-by-variable table (file, variable, 7-group label, subgroup).
# It was made on 14 July 2026 by a language model (Claude, Anthropic) reading
# the codebook label of each of the 6,994 variables; no script in this
# repository creates it. This script reads it and collapses its 7 groups
# into the 5 used here.
#
# The reviewed corrections. On 15 November 2026 the classification was
# reviewed item by item, again by Claude and again from labels and codebooks
# only, and the corrections were written to
# data_cleaned/variable_classification_overrides.csv, one row per corrected
# variable with the reason. This script applies them (step 8b below); the
# original file is left untouched, and the lookup keeps the uncorrected
# values in two extra columns. Readers should know that the review took
# place AFTER the first run of the models (July 2026), although it did not
# consult any result: the reviewer saw labels, not associations with
# emigration. The main corrections are:
#   - a construct `state_exams` (grade-9 exam marks, EGE scores, whether and
#     when the EGE was taken) replaces `ege`; EGE plans and expected scores
#     move to `aspirations_expectations`;
#   - all `parental_involvement` items go to the fixed-background rung;
#   - constructs whose name ended in "?" (the classifier's own doubt) and
#     constructs with a single usable item merge into a parent construct.
#
# A difference from the earlier version of this script. School, class and
# teacher identifiers used to be moved from "technical" into the predictor
# pool here, on the idea that the model could learn school effects from
# them. The analysis plan dropped that idea (with 88 emigrants an
# identifier with one emigrant looks predictive and generalises to
# nothing), and two of the identifiers slipped past the later screen and
# entered the July models as if they were numbers. They now simply stay
# "technical", outside the pool.
#
# Steps:
#   1. List the files to read (student-level and school-level).
#   2. Read them all; record each column's file of origin and label.
#   3. Rename columns whose names occur in several files ("tag.NAME").
#   4. Make a clean numeric student ID in every student file.
#   5. Attach school questionnaires to their student files.
#   6. Left-join everything onto the TIMSS student file (the sampling frame).
#   7. Add the two outcome variables from script 1.
#   8. Look up each column's group; check nothing is unclassified.
#   8b. Apply the reviewed corrections to rung and construct.
#   9. Save the data (.rds), the lookup (.csv) and a readable review list.
#
# R idioms used here (purrr / base R):
#   map2(a, b, f)         call f(a[1], b[1]), f(a[2], b[2]), ...; returns a list
#   imap(list, f)         call f(element, name) for each element of a named list
#   pmap(list(a, b, c), f) like map2 but with three (or more) parallel inputs
#   set_names(x, nms)     give the list elements names
#   \(d, tag) ...         short way to write function(d, tag) ...
#   x %||% y              "x, or y if x is NULL" (used for missing labels)
#   list_rbind(list)      stack a list of data frames (like bind_rows)
#   attr(x, "name")       read or set an "attribute": a piece of metadata
#                         stored on an object (haven keeps SPSS variable
#                         labels in attr(x, "label"))
# =============================================================================

library(haven)  # read_sav(): reads SPSS files, keeping variable and value labels
library(dplyr)
library(purrr)

# ---- file registry ----

# tag = source identifier used in variable_classification.csv; key = id variable
# holding the TIMSS student id in that file (harmonised to idstud below).
# Order matters only for readability of the final column order.
student_files <- tribble(
  ~tag,            ~path,                                              ~key,
  "timss_student", "data/timss2011/T11_G8_SPSSData_pt3/bsgrusm5.sav",  "IDSTUD",
  "timss_achieve", "data/timss2011/T11_G8_SPSSData_pt3/bsarusm5.sav",  "IDSTUD",
  "pisa_stu",      "data/PISA_spss/RUS_STU12_NATOPT_norm.sav",         "IDSTUD",
  "pisa_cog",      "data/PISA_spss/RUS_COG12_NATOPT.sav",              "IDSTUD",
  "pisa_cog_s",    "data/PISA_spss/RUS_COG12_S_NATOPT.sav",            "IDSTUD",
  "w1",            "data/NP_1/panel2011_1_3en.sav",                    "idstud",
  "w2",            "data/NP_2/NP 2wave EN.sav",                        "idstud",
  "w3",            "data/NP_3/NP 3wave EN_UPD_2016.02.16.sav",         "idstud",
  "w4",            "data/NP_4/NP 4_wave_EN_v5.sav",                    "idstud",
  "w5",            "data/NP_5/NP 5_wave_EN.sav",                       "idstud",
  "w6",            "data/NP_6/NP 6_wave_EN_2020.sav",                  "idstud",
  "w7",            "data/NP_7/NP 7_wave_EN.sav",                       "idstud",
  "w8",            "data/NP_8/NP 8_wave_EN.sav",                       "idstud",
  "w9",            "data/NP_9/NP9_EN.sav",                             "idstud",
  "w10",           "data/NP_10/NP10_ENG.sav",                          "idstud"
)

school_files <- tribble(
  ~tag,           ~path,                                             ~key,
  "timss_school", "data/timss2011/T11_G8_SPSSData_pt3/bcgrusm5.sav", "IDSCHOOL",
  "pisa_scq",     "data/PISA_spss/RUS_SCQ12_NATOPT_norm.sav",        "SCHOOLID"
)

# ---- read all files ----

#' Read one SPSS file and print its size; returns the data frame.
read_tagged <- function(path, tag) {
  d <- read_sav(path)
  message(sprintf("  %-13s %5d rows x %4d cols  (%s)", tag, nrow(d), ncol(d), basename(path)))
  d
}

message("Reading source files:")
student_dfs <- map2(student_files$path, student_files$tag, read_tagged) |>
  set_names(student_files$tag)
school_dfs <- map2(school_files$path, school_files$tag, read_tagged) |>
  set_names(school_files$tag)

# ---- extract labels before any renaming ----

# The lookup key in variable_classification.csv is (file tag, original name),
# so record each column's provenance now; renamed columns stay traceable.
# For every file: a small table with one row per column (file tag, column
# name, SPSS label or "" if there is none); then all tables are stacked.
provenance <-imap(c(student_dfs, school_dfs), \(d, tag) {
  tibble(file = tag, variable = names(d),
         label = map_chr(d, \(x) attr(x, "label") %||% ""))
}) |> list_rbind()

# ---- resolve cross-file name collisions ----

# 355 variable names appear in more than one file (TIMSS plausible values sit
# in both the achievement and student files, PISA raw vs scored items share
# names, plus assorted IDs/weights). Every column whose name occurs in 2+
# files is prefixed "tag." so the joined table has unique, traceable names;
# unique names are kept as-is because they are the names the codebooks use.
# why it matters: if two joined tables share a column name, dplyr renames
# them to NAME.x and NAME.y, which loses track of where each came from.
# E.g. BSMMAT01 appears in both TIMSS files and becomes
# "timss_student.BSMMAT01" and "timss_achieve.BSMMAT01".
name_counts <- table(provenance$variable)
dups <- names(name_counts[name_counts > 1])
message(sprintf("Prefixing %d duplicated variable names with their file tag", length(dups)))

rename_dups <- function(d, tag) {
  hit <- names(d) %in% dups
  names(d)[hit] <- paste0(tag, ".", names(d)[hit])
  d
}
student_dfs <- imap(student_dfs, rename_dups)
school_dfs  <- imap(school_dfs,  rename_dups)

# joined column name = prefixed name if the original collided, else original
provenance <- provenance |>
  mutate(column_name = if_else(variable %in% dups, paste0(file, ".", variable), variable))

# ---- harmonise the student key ----

# Each student file gets a plain-numeric join key .idstud (wave 1 stores idstud
# as a labelled string in some versions, PISA as IDSTUD; zap to numeric so the
# joins never fail on type). Rows without a TIMSS id (e.g. PISA students not in
# the TIMSS frame, coded 0/NA) cannot be linked and are dropped from the join.
# Steps inside std_key(): find the ID column (it may have been prefixed in
# the previous step), strip SPSS value labels (zap_labels), convert to
# number via text (so a factor/label gives the real ID, not a level code),
# treat 0 or NA as "no ID", drop those rows, and stop if any ID still occurs
# twice (that would duplicate people in the joins).

#' Add a clean numeric key column .idstud to one student file; returns the
#' file without unlinkable rows.
std_key <- function(d, key, tag) {
  key_col <- if (key %in% names(d)) key else paste0(tag, ".", key)
  k <- as.numeric(as.character(zap_labels(d[[key_col]])))
  d$.idstud <- if_else(!is.na(k) & k > 0, k, NA_real_)
  n_bad <- sum(is.na(d$.idstud))
  if (n_bad > 0) message(sprintf("  %-13s dropping %d rows with missing/zero student id", tag, n_bad))
  d <- d[!is.na(d$.idstud), ]
  stopifnot(!anyDuplicated(d$.idstud))  # one row per student in every file
  d
}
student_dfs <- pmap(list(student_dfs, student_files$key, student_files$tag), std_key) |>
  set_names(student_files$tag)

# ---- attach school files to their student files ----

# TIMSS school questionnaire -> TIMSS student file, via IDSCHOOL.
# PISA school questionnaire  -> PISA student file, via SCHOOLID.
# Both keys were prefixed above (they occur in several files), hence the
# tag-qualified names.
# by = setNames(sch_key, stu_key) creates c(stu_key = sch_key), dplyr's way
# of joining when the key column has different names in the two tables.

#' Left-join a school file onto a student file; every student gets their
#' school's variables.
attach_school <- function(stu, sch, stu_key, sch_key) {
  stopifnot(!anyDuplicated(sch[[sch_key]]))  # school files: one row per school
  left_join(stu, sch, by = setNames(sch_key, stu_key))
}
student_dfs$timss_student <- attach_school(
  student_dfs$timss_student, school_dfs$timss_school,
  "timss_student.IDSCHOOL", "timss_school.IDSCHOOL")
student_dfs$pisa_stu <- attach_school(
  student_dfs$pisa_stu, school_dfs$pisa_scq,
  "pisa_stu.SCHOOLID", "pisa_scq.SCHOOLID")

# ---- join all student-level files ----

# TIMSS student file first (the sampling frame: all TIMSS 2011 Russia
# 8th-graders), then left joins keep exactly that row set.
# The loop adds one file at a time and prints how many of its rows found a
# match in the frame - a quick check that IDs line up across studies.
frame_tag <- "timss_student"
joined <- student_dfs[[frame_tag]]
for (tag in setdiff(names(student_dfs), frame_tag)) {
  before <- ncol(joined)
  joined <- left_join(joined, student_dfs[[tag]], by = ".idstud")
  matched <- sum(student_dfs[[tag]]$.idstud %in% joined$.idstud)
  message(sprintf("  + %-13s %5d of %5d rows matched the frame (+%d cols)",
                  tag, matched, nrow(student_dfs[[tag]]), ncol(joined) - before))
}
# expose the key under its familiar name; .idstud was technical scaffolding
joined <- joined |> rename(idstud = .idstud) |> relocate(idstud)

# ---- attach the emigration outcomes ----

# The two binary outcomes built by migration_data_construction_1.R:
#   emigrant_2022_or_2023 - emigrated at any point in 2022 or 2023
#   emigrant_2023         - observed outside Russia in 2023 (includes 2022
#                           leavers who stayed abroad)
# Both are NA for respondents already abroad before 2022 or with no baseline.
# They join on idstud and sit right after the key so they are easy to spot.
outcomes <- read.csv("data_cleaned/df_migration_history_4_to_12.csv") |>
  select(idstud, emigrant_2022_or_2023, emigrant_2023)
joined <- joined |>
  left_join(outcomes, by = "idstud") |>
  relocate(emigrant_2022_or_2023, emigrant_2023, .after = idstud)
message(sprintf("Outcomes attached: emigrant_2022_or_2023 (%d = 1), emigrant_2023 (%d = 1)",
                sum(joined$emigrant_2022_or_2023 == 1, na.rm = TRUE),
                sum(joined$emigrant_2023 == 1, na.rm = TRUE)))
message(sprintf("Joined data: %d rows x %d columns", nrow(joined), ncol(joined)))

# ---- classify every column into the 4 groups ----

# The 7-group classification (built variable-by-variable from the codebook
# labels) collapses as follows:
#   technical        -> technical;  fixed_background -> fixed_background
#   TIMSS/PISA cognitive measurement (subgroups test_scores and test_items,
#      i.e. plausible values, benchmark flags and raw item responses)
#      -> timss_pisa_scores
#   anything else asked in TIMSS / PISA / waves 1-3 -> before_age_18,
#      INCLUDING the early post-school events (EGE results, university
#      applications, VET enrollment in waves 2-3) and early migration items:
#      the group is defined by wave for the early sources
#   in waves 4-10: school_education / school_attitudes (retrospective
#      school-era questions) -> before_age_18 (content beats wave); everything
#      else, including migration/residence -> after_age_18
# The original 7-group label survives in group7/subgroup, so migration_residence
# variables remain identifiable for leakage filtering.
#
# How the case_when() below assigns the group (first matching line wins):
#   technical / fixed_background keep their labels; test scores and test
#   items -> timss_pisa_scores; anything else from an early file (TIMSS,
#   PISA, waves 1-3) -> before_age_18; school-era questions asked later ->
#   before_age_18; everything else that was classified -> after_age_18.
#   A column missing from the classification file gets NA, which the
#   stopifnot() check further down turns into an error.
cls <- read.csv("data_cleaned/variable_classification.csv", stringsAsFactors = FALSE)
early <- c("timss_student", "timss_school", "timss_achieve",
           "pisa_stu", "pisa_scq", "pisa_cog", "pisa_cog_s", "w1", "w2", "w3")

lookup <- provenance |>
  left_join(cls |> select(file, variable, group7 = group, subgroup),
            by = c("file", "variable")) |>
  mutate(group = case_when(
    group7 == "technical"                                   ~ "technical",
    group7 == "fixed_background"                            ~ "fixed_background",
    subgroup %in% c("test_scores", "test_items")            ~ "timss_pisa_scores",
    file %in% early                                         ~ "before_age_18",
    group7 %in% c("school_education", "school_attitudes")   ~ "before_age_18",
    !is.na(group7)                                          ~ "after_age_18"
  ))

# School, class and teacher identifiers stay "technical" (see the guide at
# the top: an earlier version moved them into the predictor pool here).
# why the check: the classification file must still file them as technical,
# otherwise an identifier could enter the models as if it were a number.
id_vars <- c("IDSCHOOL", "IDCLASS", "SCHOOLID", "StIDSch", "idschool", "idclass", "idteach")
stopifnot(all(lookup$group[lookup$variable %in% id_vars] == "technical"))

# every source column must be classified, and every joined column (except the
# key) must be in the lookup - stop loudly if the two ever drift apart
stopifnot(!anyNA(lookup$group))

# ---- 8b. apply the reviewed corrections ----

# The overrides file has one row per corrected variable: its name in the
# joined data (column_name), the rung (group) and construct (subgroup) it had
# and the ones it gets, and a short reason. The checks make sure the file
# and the classification have not drifted apart: every row must point at an
# existing column, state its current values correctly, and change something.
PREDICTOR_GROUPS <- c("fixed_background", "timss_pisa_scores",
                      "before_age_18", "after_age_18")
ov <- read.csv("data_cleaned/variable_classification_overrides.csv",
               stringsAsFactors = FALSE, encoding = "UTF-8")
pos <- match(ov$column_name, lookup$column_name)   # row of each override in the lookup
stopifnot(!anyDuplicated(ov$column_name),
          !anyNA(pos),
          all(lookup$group[pos] == ov$old_group),
          all(lookup$subgroup[pos] == ov$old_subgroup),
          all(ov$new_group %in% PREDICTOR_GROUPS),
          all(ov$old_group != ov$new_group | ov$old_subgroup != ov$new_subgroup))

# keep the uncorrected values, so the report can show what was changed
lookup$group_original    <- lookup$group
lookup$subgroup_original <- lookup$subgroup
lookup$group[pos]    <- ov$new_group
lookup$subgroup[pos] <- ov$new_subgroup
message(sprintf("Applied %d classification overrides (%d change the rung, %d the construct)",
                nrow(ov), sum(ov$old_group != ov$new_group),
                sum(ov$old_subgroup != ov$new_subgroup)))

# After the corrections no predictor may sit in a construct whose name ends
# in "?" or in the old `ege` construct.
in_pool <- lookup$group %in% PREDICTOR_GROUPS
stopifnot(!any(grepl("\\?$", lookup$subgroup[in_pool])),
          !any(lookup$subgroup[in_pool] == "ege"))
unmatched <- setdiff(names(joined),
                     c("idstud", "emigrant_2022_or_2023", "emigrant_2023", lookup$column_name))
if (length(unmatched) > 0)
  stop("Columns in joined data missing from the classification: ",
       paste(unmatched, collapse = ", "))
# Then: keep only lookup rows for columns that exist in the joined data, add
# rows for the key and the two outcomes (which are not in the classification
# file), and put the rows in the same order as the columns of `joined`
# (arrange(match(...))). That ordering is essential: the next section
# attaches lookup$group[i] to column i.
lookup <- lookup |>
  filter(column_name %in% names(joined)) |>          # drop cols consumed by joins (per-file key copies)
  add_row(file = "join", variable = "idstud", label = "TIMSS student id (join key)",
          column_name = "idstud", group7 = "technical", subgroup = "id", group = "technical",
          group_original = "technical", subgroup_original = "id",
          .before = 1) |>
  add_row(file = "outcome", variable = "emigrant_2022_or_2023",
          label = "Emigrated from Russia in 2022 or 2023 (migration_data_construction_1.R)",
          column_name = "emigrant_2022_or_2023",
          group7 = "outcome", subgroup = "outcome", group = "outcome",
          group_original = "outcome", subgroup_original = "outcome", .after = 1) |>
  add_row(file = "outcome", variable = "emigrant_2023",
          label = "Outside Russia in 2023 (migration_data_construction_1.R)",
          column_name = "emigrant_2023",
          group7 = "outcome", subgroup = "outcome", group = "outcome",
          group_original = "outcome", subgroup_original = "outcome", .after = 2) |>
  arrange(match(column_name, names(joined)))

message("Variables per group in the joined data:")
print(table(lookup$group))

# ---- attach the flags and save ----

# each column carries its group as an attribute (survives RDS), and the full
# lookup rides along on the data frame for programmatic block selection
# (.rds is used rather than .csv because a CSV cannot store attributes or
# the SPSS labels; readRDS() in script 9 gets the object back exactly.)
for (i in seq_len(ncol(joined)))
  attr(joined[[i]], "var_group") <- lookup$group[i]
attr(joined, "variable_groups") <- lookup

saveRDS(joined, "data_cleaned/df_all_waves_joined.rds")
write.csv(lookup, "data_cleaned/variable_groups_joined.csv", row.names = FALSE)

# ---- review file: all variables per group, with labels ----

# A plain-text listing for a human to check the grouping: one section per
# group, sub-headed by source file, one line per variable with its label.
# file(path, "w") opens a connection for writing; writeLines() appends
# lines to it; close() finishes the file. UTF-8 keeps Cyrillic labels intact.
review_path <- "results/variable_groups_review.txt"
con <- file(review_path, "w", encoding = "UTF-8")
writeLines(c("VARIABLE GROUPS - REVIEW LISTING",
             sprintf("Generated by join_and_classify_8.R; %d variables in the joined data.",
                     nrow(lookup)),
             "Groups: outcome / fixed_background / timss_pisa_scores / before_age_18 / after_age_18 / technical.",
             "The finer 7-group label and subgroup are shown in brackets.", ""), con)
for (g in c("outcome", "fixed_background", "timss_pisa_scores", "before_age_18",
            "after_age_18", "technical")) {
  block <- lookup |> filter(group == g)
  writeLines(c(strrep("=", 78),
               sprintf("GROUP: %s  (%d variables)", g, nrow(block)),
               strrep("=", 78)), con)
  for (f in unique(block$file)) {
    fb <- block |> filter(file == f)
    writeLines(c("", sprintf("---- %s (%d) ----", f, nrow(fb))), con)
    writeLines(sprintf("%-40s %s  [%s/%s]", fb$column_name,
                       ifelse(fb$label == "", "(no label)", fb$label),
                       fb$group7, fb$subgroup), con)
  }
  writeLines("", con)
}
close(con)
message("Wrote ", review_path)
