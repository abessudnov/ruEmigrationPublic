# paper_setup.R
#
# Shared set-up of the paper and its appendix (the two parts of
# Bessudnov_Russian_emigration.qmd): reads every results file the two parts
# quote from, and defines the small helpers used to format numbers and to
# look values up. Nothing is estimated here.
#
# Usage:   source("paper_setup.R")   in the first chunk of each document
#          (the documents are rendered from paper/, so results are one level up)
# Inputs:  files in ../results/ written by emigrants_estimate_6.R,
#          descriptive_results_7.R, feature_curation_9.R and
#          ml_prediction_10.R (named beside each file below)
# Depends: dplyr, tidyr, readr, knitr, purrr.
#
# GUIDE FOR READERS
# Why this file exists. Every computed number in the paper is read from a file
# written by one of the analysis scripts, so the paper cannot drift from the
# analysis. The paper and the appendix read the same files; keeping the
# reading in one place guarantees that they also agree with each other.
# Steps: (1) packages; (2) read the results; (3) formatting helpers;
# (4) look-up helpers; (5) a few quantities used in several places.

# ---- 1. packages ----
library(dplyr)
library(tidyr)
library(readr)
library(knitr)
library(purrr)

#' Read one results file (a CSV) quietly.
rd <- function(f, dir = "../results") read_csv(file.path(dir, f), show_col_types = FALSE)

# ---- 2. results ----
# size of the emigration: emigrants_estimate_6.R
res   <- readRDS("../results/emigrants_report_results.rds")
est   <- rd("emigrants_estimate.csv")
sens  <- rd("emigrants_sensitivity.csv")
base  <- rd("prewar_baseline.csv")
yr    <- rd("yearly_emigration_rates.csv")
dest  <- rd("first_destinations.csv")
outrush_age <- rd("outrush_age_counts.csv")
scale_cmp <- rd("emigration_scale_comparisons.csv")
tot   <- est[est$quantity == "total_emigrants", ]
rate  <- est[est$quantity == "cohort_rate", ]
# the total with Crimea and Sevastopol left in the population (the same rates
# by age applied to a larger population; see emigrants_estimate_6.R)
tot_crimea <- est[est$quantity == "total_emigrants_with_crimea", ]

# unknown outcomes, the pre-war two-year windows and the dates of the 2022
# interviews (also emigrants_estimate_6.R)
nonresp  <- rd("emigrants_nonresponse_sensitivity.csv")
flow     <- rd("outcome_flow.csv")
windows  <- rd("prewar_two_year_windows.csv")
iv22     <- res$interview_2022

# descriptive results: descriptive_results_7.R
extras <- rd("descriptive_extras.csv")   # results quoted in the text only
comp  <- rd("composition_shares.csv")
gaps_all <- rd("test_score_gaps.csv")
gaps  <- gaps_all |> filter(grepl("combined", treatment))   # five plausible values combined

# prediction: feature_curation_9.R and ml_prediction_10.R
# why the environment variable: it lets a trial run of the models
# (results/ml_smoke) be looked at in the paper's layout; it is not set for
# the real render.
ML    <- Sys.getenv("ML_RESULTS", "../results")
perf  <- rd("ml_performance.csv", ML)
pdiff <- rd("ml_differences.csv", ML)
cons  <- rd("ml_constructs.csv", ML)
cdiff <- rd("ml_construct_differences.csv", ML)
cex   <- rd("ml_construct_examples.csv", ML)
items <- rd("ml_item_stability.csv", ML)
uni   <- rd("ml_top30_univariate.csv", ML)
regc  <- rd("ml_regression_coefs.csv", ML)
regf  <- rd("ml_regression_fit.csv", ML)

# Readable names of the groups of variables (keys are the codes of the
# classification, as they stand in the results files). They are defined here,
# once, so that the paper (Table 4) and the appendix (the table of all groups
# and the table of items) print the same name for the same group.
cons_label <- c(
  test_scores = "Test scores (TIMSS, PISA)",
  migration_intentions = "Migration intentions",
  leisure_culture = "Leisure and cultural activities",
  employment = "Employment",
  aspirations_expectations = "Educational aspirations and expectations",
  income_adult = "Income and finances",
  occupation = "Occupation",
  higher_education = "Higher education",
  home_possessions = "Home possessions, age 14–15",
  job_characteristics = "Job characteristics",
  state_exams = "State examinations",
  parental_education = "Parental education",
  parental_occupation = "Parental occupation",
  attitudes_values = "Attitudes and values",
  future_expectations = "Expectations of the future",
  housing = "Housing",
  self_education = "Self-education",
  education_status = "Education and English proficiency",
  school_characteristics = "School characteristics",
  residence = "Place of residence",
  self_concept = "Academic self-concept",
  attitudes_learning = "Attitudes to learning",
  family_formation = "Family formation",
  peers_climate = "Peers and school climate",
  teacher_characteristics = "Teachers",
  school_grades = "School grades",
  demographics = "Demographic characteristics",
  time_use = "Time use",
  activities = "Activities at school age",
  health = "Health",
  # The groups below appear in the appendix only (none is among the ten of
  # Table 4). Their names were written on 27 November 2026 from the codebook
  # labels of the predictors that each group holds.
  academic_behaviour = "Cheating and copying at school",
  adult_training = "Courses and training in adult life",
  army = "Military service",
  civic_participation = "Volunteering and social activities",
  education_experience = "Devices and the internet in post-school studies",
  education_reflection = "Assessment of own choice of studies",
  ethnicity_language = "Ethnicity and language",
  family_culture = "Parents' reading in childhood",
  family_income_living = "Family income and living conditions",
  family_relations = "Relations with parents",
  family_structure = "Family structure and family events",
  financial_literacy = "Financial literacy",
  immigrant_background = "Country of birth and immigrant background",
  internet_media = "Internet and media use",
  life_satisfaction = "Happiness and satisfaction",
  locality_assessment = "Assessment of the place of residence",
  moves = "Changes of residence",
  olympiads = "Olympiads, competitions and awards",
  opportunity_to_learn = "Exposure to mathematics content (PISA)",
  parental_involvement = "Parental involvement",
  personality = "Personality",
  region_origin = "Type of settlement",
  social_ties = "Friends and social ties",
  student_activities = "Group work and student events",
  study_performance = "Marks in post-school studies",
  subjective_status = "Subjective social and financial status",
  track_programme = "School track and specialisation",
  truancy = "Truancy",
  tutoring = "Tutoring and examination preparation",
  values = "Values at school age",
  vocational_education = "Vocational education"
)
# Every group in the results must have a name, or a table would print an
# empty cell.
stopifnot(all(cons$subgroup %in% names(cons_label)),
          all(uni$subgroup %in% names(cons_label)))
regm  <- rd("ml_regression_missing.csv", ML)
fits  <- rd("ml_fit_summary.csv", ML)
bic_stab <- rd("ml_bic_stability.csv", ML)   # how often each term survives the BIC
blocks <- rd("ml_curation_block_counts.csv")
rules  <- rd("ml_curation_rule_counts.csv")
miss   <- rd("ml_missing_share.csv")
sess  <- readLines(file.path(ML, "session_info_script10.txt"))
n_overrides <- nrow(read_csv("../data_cleaned/variable_classification_overrides.csv",
                             show_col_types = FALSE))

# Check that the model results belong to the current data. The models take
# hours to fit, so the pipeline can rebuild the data without refitting them;
# the paper would then combine a new sample with old model results and
# nothing would show it. ml_prediction_10.R records a fingerprint (MD5
# checksum) of the curated data file it used; the render stops if the file
# has changed since. (Skipped for a trial run looked at through ML_RESULTS.)
# why the check is also skipped when the curated file does not exist: the
# file holds respondent-level data and is not part of this repository, so a
# reader without the TrEC data has no file to compare. The document is then
# rendered from the results in results/ as they are. A reader who has rebuilt
# the data with run_pipeline.sh has the file, and the check runs.
curated_file <- "../data_cleaned/df_ml_curated.rds"
if (!file.exists(curated_file)) {
  message("paper_setup.R: ", curated_file, " not found; the results in ",
          "results/ are used without checking them against the data.")
} else if (identical(Sys.getenv("ML_RESULTS"), "")) {
  manifest <- rd("ml_run_manifest.csv", ML)
  current_md5 <- unname(tools::md5sum(curated_file))
  if (!identical(manifest$data_md5, current_md5)) {
    stop("The ML results in results/ were fitted to an earlier version of ",
         "data_cleaned/df_ml_curated.rds. Rerun ml_prediction_10.R before rendering.")
  }
}

# ---- 3. formatting helpers ----
n0  <- function(x) format(round(x), big.mark = ",", trim = TRUE)          # 740,169
th  <- function(x) format(round(x, -3), big.mark = ",", trim = TRUE)      # 740,000
p1  <- function(x) sprintf("%.1f", 100 * x)       # share -> per cent, one decimal
p0  <- function(x) sprintf("%.0f", 100 * x)       # share -> per cent, no decimals
f1  <- function(x) sprintf("%.1f", x)
#' Round to d decimals without ever printing "-0.00".
#' why "+ 0": a small negative number rounds to negative zero, which R prints
#' with a minus sign; adding zero turns it into plain zero.
rnd <- function(x, d) round(x, d) + 0
f2  <- function(x) gsub("-", "−", sprintf("%.2f", rnd(x, 2)))    # typographic minus sign
f3  <- function(x) gsub("-", "−", sprintf("%.3f", rnd(x, 3)))
#' "estimate [lower, upper]" with a typographic minus sign and non-breaking
#' spaces, so that an estimate and its interval stay on one line.
est_ci <- function(x, lo, hi, d = 2) {
  out <- sprintf(paste0("%.", d, "f [%.", d, "f, %.", d, "f]"), rnd(x, d), rnd(lo, d), rnd(hi, d))
  gsub(" ", " ", gsub("-", "−", out))
}

# ---- 4. look-up helpers ----
#' One value of the long performance table (main design, unweighted by default).
pv <- function(model_, measure_, col = "estimate", weighting_ = "unweighted", design_ = "main")
  perf[[col]][perf$model == model_ & perf$measure == measure_ &
                perf$weighting == weighting_ & perf$design == design_]
#' One value of the table of paired differences between models.
dv <- function(contrast_, measure_, col = "estimate", weighting_ = "unweighted", design_ = "main")
  pdiff[[col]][pdiff$contrast == contrast_ & pdiff$measure == measure_ &
                 pdiff$weighting == weighting_ & pdiff$design == design_]
#' Formatted cells "estimate [interval]" for a model and for a difference.
pc <- function(m, measure, d = 2, ...) est_ci(pv(m, measure, ...), pv(m, measure, "ci_lower", ...),
                                              pv(m, measure, "ci_upper", ...), d)
dc <- function(k, measure, d = 2, ...) est_ci(dv(k, measure, ...), dv(k, measure, "ci_lower", ...),
                                              dv(k, measure, "ci_upper", ...), d)
#' Weighted share of a category among emigrants or stayers.
cs <- function(variable_, category_, group_, col = "share")
  comp[[col]][comp$variable == variable_ & comp$category == category_ & comp$group == group_]
#' One value of the further descriptive results (descriptive_extras.csv):
#' the estimate by default, or a count with col = "n_category" / "n_valid".
ex <- function(item_, group_, col = "estimate")
  extras[[col]][extras$item == item_ & extras$group == group_]
#' The cohort rate under one alternative definition or assumption.
nr <- function(pattern, col = "rate") nonresp[[col]][grepl(pattern, nonresp$specification)]
#' Number of panel members in one group of the flow from baseline to outcome.
fl <- function(group_) flow$n[flow$group == group_]
#' Test-score gap, emigrants minus stayers (five plausible values combined).
gp <- function(test_, col = "gap") gaps[[col]][gaps$test == test_]
#' Total number of emigrants under one alternative specification.
sn <- function(pattern, col = "total") sens[[col]][grepl(pattern, sens$specification)]
#' Version of an R package, as recorded when the models were run.
pkg_version <- function(pkg) {
  hit <- regmatches(sess, regexpr(paste0("\\b", pkg, "_[0-9][0-9.\\-]*"), sess))
  sub(paste0(pkg, "_"), "", hit[1])
}
r_version <- sub("R version ([0-9.]+).*", "\\1", grep("^R version", sess, value = TRUE)[1])

# ---- 5. quantities used in several places ----
prev   <- pv("M4", "prevalence")                 # share of emigrants in the sample
prev_w <- pv("M4", "prevalence", weighting_ = "weighted")   # the same, weighted
n_pool <- pv("M4", "pr_auc", "n_predictors")     # predictors in the full model
n_m1   <- pv("M1", "pr_auc", "n_predictors")     # predictors in the first rung
m4fit  <- fits[fits$model == "M4", ]
n_fits <- m4fit$n_fits                           # fits of the full model (repetitions x folds)
rm_    <- res$return_migration
