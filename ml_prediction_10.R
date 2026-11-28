# ml_prediction_10.R
#
# Step 10 in the data pipeline: how well can emigration from Russia in 2022-23
# be predicted from what was known about the cohort up to 2021, and which
# stages of life and areas of content carry that information? One script
# fits every model by cross-validation, summarises their performance with
# intervals, and writes every table of machine-learning results used in the
# paper, its appendix and the ML report. It replaces the former scripts 12-18.
#
# Usage (from the project root):
#   Rscript ml_prediction_10.R            full run (about 4.5 hours on 6 workers;
#                                         resumes from the last finished task)
#   Rscript ml_prediction_10.R --smoke    small trial run, about ten minutes,
#                                         written to results/ml_smoke/
#   Rscript ml_prediction_10.R --check    two equivalence checks on two folds
#                                         (see "Speed" below), about 15 minutes
#   Rscript ml_prediction_10.R --status   report on a run in progress
#   optional: --cores 6  --repeats 50
#   Every fit is saved as it finishes, so running the script again skips the
#   fits already made and only redoes the summaries (about half an hour).
#   The full run is best started so that the laptop does not sleep:
#   nohup caffeinate -ims Rscript ml_prediction_10.R > results/ml_console.log 2>&1
#
# Input:   data_cleaned/df_ml_curated.rds   (from feature_curation_9.R; carries
#            the block map, the benchmark variables, the maths plausible
#            values and the survey-design variables as attributes)
#
# Outputs (in results/, or results/ml_smoke/ for a smoke run):
#   ml_performance.csv        long table: design, model, label, n_predictors,
#                             weighting, measure, estimate, ci_lower, ci_upper,
#                             sd_repeats
#   ml_differences.csv        long table of paired differences between models:
#                             design, contrast, label, weighting, measure,
#                             estimate, ci_lower, ci_upper
#   ml_item_stability.csv     how often the full model keeps each item
#   ml_top30_univariate.csv   the 30 most often kept items, each as a model of
#                             its own
#   ml_constructs.csv         every construct: stability, chance share,
#                             performance alone with intervals
#   ml_construct_differences.csv  top construct against each other construct
#   ml_construct_examples.csv most often kept items of each construct with the
#                             group most likely to emigrate
#   ml_enet_full_coefs.csv    non-zero coefficients of the full model fitted to
#                             the whole sample
#   ml_regression_coefs.csv, ml_regression_fit.csv, ml_regression_missing.csv
#                             the benchmark regressions in all versions
#   ml_bic_stability.csv      how often each benchmark term survives selection
#   ml_calibration.csv        calibration of the main models by tenth of risk
#   ml_fit_summary.csv        number of predictors kept per fit, path details
#   ml_fold_check.csv         emigrants and respondents per fold
#   ml_oof_predictions.rds    out-of-fold predictions per repetition
#   ml_checkpoints/           one file per repetition-by-fold task (resumable)
#   ml_progress.log           one line per stage and task (read by --status)
#   session_info_script10.txt R and package versions
#
# Depends: dplyr, tidyr, readr, Matrix, glmnet, ranger, survey, parallel.
#
# ============================================================================
# GUIDE FOR READERS
# ============================================================================
# The question. How well can post-2022 emigration be predicted from what we
# knew about respondents up to 2021, and which life stages carry that
# information? The script answers this by fitting prediction models and
# measuring how well they predict people they were NOT fitted on.
#
# Why not just fit a logistic regression and report its fit? With 90
# emigrants and about 2,700 candidate predictors, a model can always be made
# to fit the sample almost perfectly, simply by memorising chance features of
# these particular 90 people ("overfitting"). Its in-sample fit then says
# nothing about real predictive power. The cure is to judge every model only
# on people it has not seen.
#
# Cross-validation. The sample is split into 10 roughly equal parts
# ("folds"). A model is fitted on 9 folds (the "training" data) and used to
# predict the 10th (the "held-out" fold). This is done 10 times so that each
# respondent is predicted exactly once by a model that did not use them.
# These "out-of-fold" predictions are what all performance figures are
# computed from.
#
# Folds are made of whole schools. The cohort was sampled as school classes:
# 210 schools. Classmates resemble each other, many of the 90 emigrants share
# a school with another emigrant, and several hundred predictors describe
# the school itself. If classmates were split between training and held-out
# folds, a model could "recognise" a school and look better than it would on
# a new school. So each school goes into one fold as a whole. Schools with
# emigrants are dealt out first, so that every fold holds nine of
# the 90 emigrants.
#
# Repetitions. How schools happen to fall into folds affects the results a
# little, so the whole procedure is repeated 50 times with different random
# splits. Every measure is computed within a repetition, on its 3,019
# out-of-fold predictions, and the 50 values are averaged. (Averaging the
# predictions first and computing the measure once gives a different, and for
# some models biased, quantity; that was done in part of the July 2026 run
# and is not done anywhere here.)
#
# Tuning inside the training data. The elastic net has a setting (lambda, the
# strength of the penalty) that must be chosen from data. It is chosen by a
# second, inner 5-fold cross-validation run entirely inside the 9 training
# folds, again with whole schools per fold. Every other data-dependent step
# (filling in missing values, merging rare categories) is likewise learned
# from the training folds only and then applied to the held-out fold.
#
# The models.
#   * Elastic net: a logistic regression with a penalty that shrinks
#     coefficients towards zero and sets many exactly to zero, so it can cope
#     with thousands of predictors. This is the main model.
#   * The ladder: four elastic nets with cumulative sets of predictors,
#       M1 family background; M2 + TIMSS and PISA test scores;
#       M3 + the rest of the school years (to 2014); M4 + adult life, 2015-21.
#     Comparing neighbouring rungs shows what each stage adds, given the
#     earlier ones. An alternative second rung that also holds the state
#     examinations (grade-9 marks and EGE scores) is fitted as a check.
#   * Random forest: an average of many decision trees, which picks up
#     interactions and non-linear effects by itself; a check on whether the
#     linear elastic net misses structure.
#   * Benchmark regressions: an ordinary logistic regression on nine
#     predictors chosen in advance from the literature; the same reduced by
#     backward elimination on the BIC (redone inside every training set); and
#     the nine-predictor model with indicators for missing answers.
#   * One elastic net per construct (content area, e.g. test scores, housing),
#     using that construct's items alone.
#   * A model that knows only which waves a respondent took part in, as a
#     check that panel dropout does not drive the results.
#
# The measures (all on out-of-fold predictions; all computed with and
# without the survey weights):
#   * PR-AUC: the average share of true emigrants among those the model ranks
#     highest, as one moves down the ranking. A model with no information
#     scores the emigration rate (0.029), so it is also shown as a multiple
#     of that rate ("lift").
#   * ROC-AUC: the probability that a random emigrant gets a higher predicted
#     risk than a random stayer (0.5 = no information).
#   * Top tenth: recall (share of all emigrants found among the tenth of
#     respondents with the highest predicted risk), precision (share of that
#     tenth who emigrated), F1 (their harmonic mean) and accuracy. When
#     several respondents have exactly the same predicted risk at the edge of
#     the top tenth, they are counted in proportion, so the "tenth" is always
#     exactly a tenth.
#   * Tjur's R-squared: mean predicted risk of emigrants minus that of stayers.
#
# Intervals. Uncertainty is measured by resampling schools: 2,000 samples of
# 210 schools drawn with replacement, the same 2,000 for every model, so that
# differences between models are compared on identical samples ("paired").
# For the weighted measures the 2,000 samples are replicate weights of the
# survey design (the rescaled bootstrap, as in script 6). In both cases the
# 95% interval runs from the 2.5th to the 97.5th percentile. These intervals
# treat the fitted models as given: they show how much the measures would
# vary with a different sample of people to predict, not how much the models
# themselves would change if refitted to new data, so they are somewhat too
# narrow (Bates, Hastie and Tibshirani 2024).
#
# Robustness designs: (a) the July 2026 design, with folds that ignore
# schools, for the ladder; (b) leaving out one emigrant at a time (90 folds).
#
# Speed. Three devices keep the full run to a night's computing; none of
# them changes what is estimated, and --check verifies the first two.
#   1. The table of predictors is turned into the model's numeric matrix by a
#      purpose-written builder (fast_build) instead of R's formula machinery:
#      under a second instead of over a minute per fold. Each matrix column
#      is tagged with its source variable as it is created. (The July run
#      found the source variable from the START of the column name, which
#      mis-assigned 17 of about 11,400 columns, e.g. a column of variable
#      aS10 to variable aS1.)
#   2. For the constructs and the two small ladder models the penalty path is
#      shortened: glmnet normally tries 30 penalty values from strong to
#      weak; here the first 16 are tried, and all 30 only if the best of the
#      16 is the last one. The weakest penalties are almost never chosen and
#      take nearly all the time.
#   3. All models of a fold share one prepared matrix.
#
# Structure of the script:
#   0. Settings and command line
#   1. Data
#   2. Functions: folds, matrix builder, model fitters, measures
#   3. Stage 1  fitting, in 500 repetition-by-fold tasks (checkpointed)
#   4. Stage 2  robustness designs and single-item models
#   5. Stage 3  measures, intervals, differences, calibration
#   6. Stage 4  stability of items and constructs; example groups
#   7. Stage 5  models fitted to the whole sample
#   8. Session information
# ============================================================================

suppressMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(Matrix)    # sparse matrices (only non-zero cells are stored)
  library(glmnet)    # elastic-net regression
  library(ranger)    # random forests
  library(survey)    # survey design, replicate weights, weighted regressions
})
options(survey.lonely.psu = "adjust")

# ---- 0. settings and command line ----
# commandArgs(trailingOnly = TRUE) returns the words typed after the script
# name, e.g. c("--repeats", "2"). getopt() looks for a flag and returns the
# number that follows it, or a default.
args <- commandArgs(trailingOnly = TRUE)
getopt <- function(flag, default) {
  i <- which(args == flag)
  if (length(i) && i < length(args)) as.integer(args[i + 1]) else default
}
SMOKE  <- "--smoke"  %in% args    # small trial run in its own folder
CHECK  <- "--check"  %in% args    # equivalence checks only
STATUS <- "--status" %in% args    # report on a run in progress, then quit

N_REPEATS  <- getopt("--repeats", if (SMOKE) 2L else 50L)
N_FOLDS    <- if (SMOKE) 3L else 10L   # outer folds
N_CORES    <- getopt("--cores", 6L)    # why 6: the laptop has 4 physical cores
                                       # (8 threads); 6 workers was the fastest
                                       # setting that left it usable
INNER_K    <- 5L           # inner folds for choosing lambda
ALPHA      <- 0.5          # elastic-net mixing, fixed in advance, not tuned
                           # (0 = pure ridge penalty, 1 = pure lasso; 0.5 mixes
                           # the lasso's variable dropping with the ridge's
                           # tendency to keep correlated predictors together)
N_LAMBDA   <- 30L          # penalty values on the full path
N_SHORT    <- 16L          # penalty values on the shortened path
RARE_MIN   <- 20L          # categories with fewer TRAINING respondents merge
                           # into "(rare)"
BASE_SEED  <- 20260717L    # starting value for all random number generation;
                           # every random step derives its seed from this, so
                           # the whole run is exactly reproducible
BOOT_B     <- if (SMOKE) 200L else 2000L   # resamples for the intervals
RANGER_TREES <- if (SMOKE) 500L else 2000L # trees in each random forest
UNGROUPED_REPEATS <- if (SMOKE) 1L else 10L  # repetitions of the July design
TOP_ITEMS  <- if (SMOKE) 5L else 30L       # single-item models
MIN_N_EXAMPLE <- 30L       # smallest group quoted as an example

OUT  <- if (SMOKE) "results/ml_smoke" else "results"
# The checkpoints (one saved file per finished task) go into a folder named
# after a fingerprint of the input data: the first twelve characters of the
# MD5 checksum of the curated file, a code that changes whenever the file
# changes in any way.
# why (added 18 November 2026): a task whose file exists is skipped, and
# until then all runs shared one folder. After a correction to the outcome
# or to the predictors, a new run would have found the old files, skipped
# every task and reported the OLD predictions as new, with nothing to show
# that it had. With the fingerprint in the path, a run can only resume from
# tasks fitted to exactly the same data.
DATA_FILE <- "data_cleaned/df_ml_curated.rds"
DATA_MD5  <- unname(tools::md5sum(DATA_FILE))
CKPT <- file.path(OUT, "ml_checkpoints", substr(DATA_MD5, 1, 12))
PROGRESS <- file.path(OUT, "ml_progress.log")
PIDFILE  <- file.path(OUT, "ml_run.pid")
out_path <- function(f) file.path(OUT, f)

#' Append one time-stamped line to the progress log (and show it).
#' why a file and not only the console: the run takes hours and is detached;
#' --status reads this file to say how far it has got.
progress <- function(...) {
  line <- sprintf("[%s] %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), sprintf(...))
  cat(line, "\n", sep = "", file = PROGRESS, append = TRUE)
  message(line)
}

# ---- --status: report on a run and quit ----
# Reads the progress log and the checkpoint folder of the full run; changes
# nothing.
if (STATUS) {
  if (!file.exists(PROGRESS)) { cat("No run has been started (no", PROGRESS, ").\n"); quit(save = "no") }
  lg <- readLines(PROGRESS)
  # why: the log is appended to, run after run. Without this line the stage
  # markers and task times of earlier runs would be counted too, and a run
  # still fitting would be shown with all five stages "done".
  last_start <- tail(grep("RUN start", lg), 1)
  if (length(last_start)) lg <- lg[last_start:length(lg)]
  pid <- if (file.exists(PIDFILE)) suppressWarnings(as.integer(readLines(PIDFILE)[1])) else NA
  # "ps -p <pid>" exits with status 0 if a process with that number is running
  alive <- !is.na(pid) && suppressWarnings(
    system2("ps", c("-p", pid), stdout = FALSE, stderr = FALSE)) == 0
  cat(sprintf("Run is %s (process %s).\n", if (alive) "ALIVE" else "NOT running", pid))
  for (s in 1:5) {
    st <- any(grepl(sprintf("STAGE %d start", s), lg)); en <- any(grepl(sprintf("STAGE %d end", s), lg))
    cat(sprintf("  Stage %d: %s\n", s, if (en) "done" else if (st) "running" else "not started"))
  }
  # the latest "plan" line says how many tasks the current run set out to do
  plan <- rev(grep("STAGE 1 plan", lg, value = TRUE))[1]
  n_tasks <- if (is.na(plan)) NA else as.integer(sub(".*total=([0-9]+).*", "\\1", plan))
  workers <- if (is.na(plan)) NA else as.integer(sub(".*workers=([0-9]+).*", "\\1", plan))
  done <- length(list.files(CKPT, pattern = "^task_.*\\.rds$"))
  secs <- as.numeric(sub(".*done in ([0-9.]+) s.*", "\\1", grep("TASK .* done in", lg, value = TRUE)))
  cat(sprintf("  Stage 1 tasks finished: %d of %s\n", done, n_tasks))
  if (length(secs)) {
    cat(sprintf("  Time per task: mean %.1f min (last ten: %.1f min)\n",
                mean(secs) / 60, mean(tail(secs, 10)) / 60))
    if (!is.na(n_tasks) && done < n_tasks && alive) {
      left_h <- (n_tasks - done) * mean(tail(secs, 30)) / workers / 3600
      cat(sprintf("  Stage 1 expected to finish in about %.1f hours (around %s);\n",
                  left_h, format(Sys.time() + left_h * 3600, "%H:%M")))
      cat("  stages 2-5 then need about 50 minutes more.\n")
    }
  }
  err <- grep("ERROR", lg, value = TRUE)
  cat(sprintf("  Errors logged: %d\n", length(err)))
  if (length(err)) cat(paste0("    ", tail(err, 5)), sep = "\n")
  cat("  Last lines of the log:\n"); cat(paste0("    ", tail(lg, 4)), sep = "\n")
  quit(save = "no")
}

dir.create(CKPT, showWarnings = FALSE, recursive = TRUE)
if (!CHECK) {
  writeLines(as.character(Sys.getpid()), PIDFILE)
  progress("RUN start: repeats=%d folds=%d cores=%d smoke=%s",
           N_REPEATS, N_FOLDS, N_CORES, SMOKE)
}
t_start <- Sys.time()

# ---- 1. data ----

dat <- readRDS(DATA_FILE)
# The curated file carries its metadata as attributes (set in script 9).
block_map  <- attr(dat, "block_map")      # column -> block, construct, type, label
bench_vars <- attr(dat, "benchmark_vars") # names of the nine benchmark predictors
bench_pv   <- attr(dat, "bench_pv")       # five plausible values of TIMSS maths
design     <- attr(dat, "design")         # school, zone, half-zone, weight
stopifnot(identical(design$idstud, dat$idstud), identical(bench_pv$idstud, dat$idstud))

y <- dat$emigrant_2022_or_2023   # the outcome: 1 = emigrated, 0 = stayed
n <- nrow(dat)
stopifnot(n > 2900, sum(y) > 80, !anyNA(design$school))
PREV <- mean(y)                  # emigration rate in the sample (about 0.029)
school <- design$school          # TIMSS school of each respondent (210 schools)
# Survey weight for the weighted measures. It is used at EVALUATION only and
# is never a predictor. Seven emigrants have no wave-12 weight; they count for
# nothing in the weighted measures (weight 0) and fully in the unweighted ones.
w_design <- ifelse(is.na(design$jcompweight_norm12), 0, design$jcompweight_norm12)

# Sets of predictor columns. cols_of("B1") returns the names of all columns
# in block B1, etc.
cols_of <- function(blocks) block_map$column[block_map$block %in% blocks]
state_exam_cols <- block_map$column[block_map$subgroup == "state_exams"]
RUNGS <- list(
  M1 = cols_of("B1"),
  M2 = cols_of(c("B1", "B2")),
  M3 = cols_of(c("B1", "B2", "B3")),
  M4 = cols_of(c("B1", "B2", "B3", "B4"))
)
# Alternative second rung: test scores together with the state examinations.
# The third and fourth rungs are unchanged by this (they hold the state
# examinations anyway), so only one extra model is needed.
M2_ALT <- union(RUNGS$M2, state_exam_cols)
PART_COLS <- cols_of("B0")   # b0_* columns: the participation-only model

# Two checks added on 18 November 2026 (the columns are built in script 9).
# (1) The item-availability model. Its predictors say, for every item of the
#     pool, only WHETHER the respondent answered it (one 0/1 column per
#     distinct pattern). The participation model above knows which waves a
#     person took part in; this one also knows which questions within a wave
#     they answered or were routed past. If it predicted emigration well,
#     the full model could be drawing on the pattern of missing answers
#     rather than on the answers.
AVAIL_COLS <- cols_of("B0a")
# (2) The first three rungs without the items that were collected in 2015-21
#     although they describe family background or the school years
#     (questions asked in retrospect; parental education reported in 2021).
#     If these rungs perform as M1-M3 do, the conclusions about the early
#     stages of life do not rest on answers given years later.
late_cols <- block_map$column[block_map$late_collected %in% TRUE]
RUNGS_EARLY <- list(
  M1_early = setdiff(RUNGS$M1, late_cols),
  M2_early = setdiff(RUNGS$M2, late_cols),
  M3_early = setdiff(RUNGS$M3, late_cols)
)
stopifnot(length(AVAIL_COLS) > 0, length(late_cols) > 0)

# One model per construct. A construct can span rungs 3 and 4 (e.g. higher
# education asked at school and later); it is taken as a whole.
construct_sets <- block_map %>%
  filter(block %in% c("B1", "B2", "B3", "B4")) %>%
  group_by(subgroup) %>%
  summarise(cols = list(column), n_items = n(),
            blocks = paste(sort(unique(block)), collapse = "+"), .groups = "drop")
if (SMOKE) construct_sets <- construct_sets %>%
  filter(subgroup %in% c("test_scores", "migration_intentions", "demographics",
                         "state_exams", "occupation"))
CONSTRUCTS <- setNames(construct_sets$cols, paste0("c_", construct_sets$subgroup))

# All elastic-net models of the main design: name -> columns.
# `short` marks the models fitted on the shortened penalty path.
ENET_SETS  <- c(list(participation = PART_COLS, availability = AVAIL_COLS), RUNGS,
                list(M2_alt = M2_ALT), RUNGS_EARLY, CONSTRUCTS)
# The large models are fitted on the full penalty path (M3_early is nearly
# as large as M3 and is treated like it).
ENET_SHORT <- setNames(!(names(ENET_SETS) %in% c("M3", "M4", "M3_early")), names(ENET_SETS))
LADDER     <- names(RUNGS)
OTHER_MODELS <- c("forest", "bench_full", "bench_reduced", "bench_missind")
ALL_MODELS <- c(names(ENET_SETS), OTHER_MODELS)

MODEL_LABELS <- c(
  M1 = "M1: Family background", M2 = "M2: + Test scores",
  M3 = "M3: + School years, to 2014", M4 = "M4: + Adult life, 2015-21",
  M2_alt = "M2 alternative: + Test scores and state examinations",
  forest = "Random forest (all predictors)",
  bench_full = "Benchmark regression", bench_reduced = "Benchmark regression, BIC-reduced",
  bench_missind = "Benchmark regression with missing-value indicators",
  participation = "Participation in waves only",
  availability = "Which items were answered, only",
  M1_early = "M1 without items collected in 2015-21",
  M2_early = "M2 without items collected in 2015-21",
  M3_early = "M3 without items collected in 2015-21")

# Predictor columns by type: categorical ("factor") and continuous or 0/1
# ("numeric") are prepared differently.
pool_cols <- c(PART_COLS, AVAIL_COLS, RUNGS$M4)
fac_cols  <- pool_cols[vapply(dat[pool_cols], is.factor, TRUE)]
num_cols  <- setdiff(pool_cols, fac_cols)

# "(missing)" as a category of its own. For a categorical variable, "did not
# answer" can itself be informative (and no respondent has to be dropped), so
# a missing answer becomes an explicit category. This recode uses no
# information from other respondents, so it is done once for the whole
# sample rather than inside each fold.
for (cn in fac_cols) {
  x <- dat[[cn]]
  if (anyNA(x)) {
    levels(x) <- c(levels(x), "(missing)")
    x[is.na(x)] <- "(missing)"
    dat[[cn]] <- x
  }
}
# Category codes as integers and category names, stored once for the matrix
# builder below.
fac_codes  <- lapply(dat[fac_cols], as.integer)
fac_levels <- lapply(dat[fac_cols], levels)
is_fac     <- pool_cols %in% fac_cols
first_fac  <- pool_cols[is_fac][1]

if (!CHECK) progress("DATA n=%d emigrants=%d schools=%d | pool %d columns (%d categorical, %d numeric) | %d constructs",
                     n, sum(y), n_distinct(school), length(pool_cols), length(fac_cols),
                     length(num_cols), length(CONSTRUCTS))

# ---- 2. functions ----

# -- folds --

#' Folds made of whole schools, with the emigrants spread evenly.
#' Returns an integer vector: the fold (1..k) of each respondent.
#' How: schools are taken in order of their number of emigrants, largest
#' first (ties in random order). A school with emigrants goes to the fold
#' that so far has the fewest emigrants; a school without goes to the fold
#' with the fewest respondents. Ties between folds are broken by size and
#' then at random. Setting the seed first means the same seed always gives
#' the same folds, so every model, and every later stage, uses identical
#' splits.
make_grouped_folds <- function(y, school, k, seed) {
  set.seed(seed)
  sch <- unique(school)
  idx <- match(school, sch)                    # school number of each respondent
  ev  <- as.integer(tapply(y, idx, sum))       # emigrants per school
  sz  <- as.integer(tabulate(idx, length(sch)))  # respondents per school
  ord <- order(-ev, runif(length(sch)))
  load_ev <- integer(k); load_n <- integer(k); fold_of <- integer(length(sch))
  for (i in ord) {
    cand <- if (ev[i] > 0) which(load_ev == min(load_ev)) else seq_len(k)
    cand <- cand[load_n[cand] == min(load_n[cand])]
    f <- if (length(cand) > 1) cand[sample.int(length(cand), 1)] else cand
    fold_of[i] <- f
    load_ev[f] <- load_ev[f] + ev[i]; load_n[f] <- load_n[f] + sz[i]
  }
  # why the check: the largest school holds six emigrants, so an even spread
  # (fold counts differing by at most one) is always attainable
  stopifnot(diff(range(load_ev)) <= 1)
  fold_of[idx]
}

#' Folds that ignore schools (the July 2026 design, kept as a robustness
#' check, and the leave-one-emigrant-out design): within emigrants and within
#' stayers separately, respondents are shuffled and dealt into k folds.
make_stratified_folds <- function(y, k, seed) {
  set.seed(seed)
  fold <- integer(length(y))
  for (cl in unique(y)) {
    idx <- which(y == cl)
    fold[idx] <- sample(rep(seq_len(k), length.out = length(idx)))
  }
  fold
}

# -- the model matrix --

#' Build the numeric matrix of all predictors for one fold, learning every
#' data-dependent step from the training respondents `tr` only:
#'   continuous items: missing values filled with the TRAINING median;
#'   categorical items: categories with fewer than RARE_MIN training
#'     respondents merged into "(rare)" (this also takes care of categories
#'     that occur only in the held-out fold), then one 0/1 column per
#'     category ("one-hot" coding, what model.matrix() does in a regression).
#' Returns list(X, parent): X is a sparse matrix with one row per respondent
#' (training and held-out alike); parent[j] is the variable that column j of
#' X belongs to, recorded as the column is created.
#' Why merge rare categories: a category held by a handful of people cannot
#' be estimated reliably and would invite spurious large coefficients.
#' Coding detail, kept from the earlier version of the analysis so that the
#' matrix is the same: the first categorical variable gets a column for every
#' category, every later one a column for every category but its first (R's
#' convention for the formula "~ . - 1").
fast_build <- function(tr) {
  p <- length(pool_cols)
  ii <- vector("list", p); jj <- vector("list", p); xx <- vector("list", p)
  nm <- vector("list", p); off <- 0L          # off = columns created so far
  for (k in seq_len(p)) {
    v <- pool_cols[k]
    if (!is_fac[k]) {
      x <- dat[[v]]
      med <- suppressWarnings(median(x[tr], na.rm = TRUE))
      if (!is.finite(med)) med <- 0            # entirely missing in training
      x[is.na(x)] <- med
      nz <- which(x != 0)                      # a sparse matrix stores non-zeros only
      ii[[k]] <- nz; jj[[k]] <- rep.int(off + 1L, length(nz)); xx[[k]] <- x[nz]
      nm[[k]] <- v; off <- off + 1L
    } else {
      codes <- fac_codes[[v]]; L <- fac_levels[[v]]
      keep <- which(tabulate(codes[tr], nbins = length(L)) >= RARE_MIN)  # in category order
      K <- length(keep)
      map <- rep.int(K + 1L, length(L)); map[keep] <- seq_len(K)         # others -> "(rare)"
      newlev <- c(L[keep], "(rare)")
      col <- map[codes]
      if (v != first_fac) { col <- col - 1L; newlev <- newlev[-1] }      # drop the first category
      ok <- which(col >= 1L)
      ii[[k]] <- ok; jj[[k]] <- off + col[ok]; xx[[k]] <- rep.int(1, length(ok))
      nm[[k]] <- paste0(v, newlev); off <- off + length(newlev)
    }
  }
  X <- sparseMatrix(i = unlist(ii), j = unlist(jj), x = unlist(xx), dims = c(n, off))
  colnames(X) <- unlist(nm)
  # why: two columns with one name would make any later look-up by name
  # ambiguous (the error this builder was written to remove)
  if (anyDuplicated(colnames(X))) stop("fast_build: two matrix columns share a name")
  list(X = X, parent = rep(pool_cols, lengths(nm)))
}

# -- model fitters --
# Each takes training data and held-out data, fits on the former and returns
# predicted probabilities for the latter.

#' Elastic net with lambda chosen by inner cross-validation on the binomial
#' deviance (-2 x log-likelihood: it rewards accurate probabilities, not
#' just a good ranking). cv.glmnet() fits the model for a decreasing sequence
#' of penalty strengths, runs the inner cross-validation for each (on the
#' school-grouped inner folds passed as `foldid`), and records which penalty
#' predicts the inner held-out folds best ("lambda.min"). "lambda.1se" is the
#' strongest penalty whose inner error is within one standard error of the
#' best: a more cautious choice, stored as a check.
#' short = TRUE: the shortened path (see "Speed" in the guide). The first
#' N_SHORT of the N_LAMBDA penalty values are exactly glmnet's own, because
#' the sequence is geometric: asking for N_SHORT values that end at
#' ratio^((N_SHORT-1)/(N_LAMBDA-1)) gives the first N_SHORT steps of the full
#' sequence. If the chosen penalty is the last one fitted, the minimum may
#' lie further on, so the full path is fitted.
#' Returns list(p, p_1se, selected, info): held-out probabilities at
#' lambda.min and lambda.1se, the variables with a non-zero coefficient at
#' lambda.min, and a one-row table describing the fit.
fit_enet <- function(Xtr, ytr, Xte, parent, foldid, short, force_full = FALSE) {
  if (ncol(Xtr) < 2) {
    # glmnet needs at least two columns; a single column gets an ordinary
    # logistic regression (probability = 1 / (1 + exp(-linear predictor)))
    fit <- suppressWarnings(glm.fit(cbind(1, as.matrix(Xtr)), ytr, family = binomial()))
    b <- fit$coefficients; b[is.na(b)] <- 0
    p <- as.numeric(1 / (1 + exp(-(cbind(1, as.matrix(Xte)) %*% b))))
    return(list(p = p, p_1se = p, selected = unique(parent),
                info = tibble(lam_pos = NA_integer_, path_len = NA_integer_, full_path = NA,
                              n_nonzero = ncol(Xtr), lambda_min = NA_real_)))
  }
  ratio <- if (nrow(Xtr) < ncol(Xtr)) 0.01 else 1e-4      # glmnet's own default
  run <- function(nlam, r) suppressWarnings(
    cv.glmnet(Xtr, ytr, family = "binomial", alpha = ALPHA, foldid = foldid,
              nlambda = nlam, lambda.min.ratio = r, thresh = 1e-5, type.measure = "deviance"))
  full_path <- !short || force_full
  if (!full_path) {
    cv <- run(N_SHORT, ratio^((N_SHORT - 1) / (N_LAMBDA - 1)))
    if (which(cv$lambda == cv$lambda.min) == length(cv$lambda)) full_path <- TRUE
  }
  if (full_path) cv <- run(N_LAMBDA, ratio)
  p    <- as.numeric(predict(cv, newx = Xte, s = "lambda.min", type = "response"))
  p1se <- as.numeric(predict(cv, newx = Xte, s = "lambda.1se", type = "response"))
  # coef() includes the intercept as the first entry; [-1] drops it
  nz <- which(as.numeric(coef(cv, s = "lambda.min"))[-1] != 0)
  list(p = p, p_1se = p1se, selected = unique(parent[nz]),
       info = tibble(lam_pos = which(cv$lambda == cv$lambda.min), path_len = length(cv$lambda),
                     full_path = full_path, n_nonzero = length(nz), lambda_min = cv$lambda.min))
}

#' Random forest with all settings fixed in advance (nothing is tuned): each
#' leaf holds at least 15 people; emigrants get a case weight equal to the
#' ratio of stayers to emigrants (about 33), so that the trees do not simply
#' ignore the rare outcome. That weighting is a mechanical device; it
#' distorts the predicted probabilities, so the forest is compared on ranking
#' measures only. Returns the held-out probabilities of emigration.
fit_forest <- function(Xtr, ytr, Xte, seed) {
  cw <- ifelse(ytr == 1, sum(ytr == 0) / sum(ytr == 1), 1)
  rf <- ranger(x = Xtr, y = factor(ytr), probability = TRUE,
               num.trees = RANGER_TREES, min.node.size = 15,
               case.weights = cw, seed = seed, num.threads = 1)
  predict(rf, data = Xte, num.threads = 1)$predictions[, "1"]
}

#' The three benchmark regressions for one fold. Missing answers are filled
#' with the TRAINING median of the predictor (for a 0/1 indicator: the more
#' common answer).
#'   full:    the nine predictors;
#'   reduced: backward elimination from the nine on the BIC. step(..., k =
#'            log(n)) repeatedly drops the term whose removal most improves
#'            the criterion; with k = log(n) the criterion is the BIC. Doing
#'            this inside each training fold means the held-out fold judges
#'            the whole "select, then fit" procedure;
#'   missind: the nine predictors plus, for each one with missing answers in
#'            training, a 0/1 indicator "answer was missing" (two indicators
#'            that coincide are fitted once; R drops the repeated one).
#' Returns the three sets of held-out probabilities and the terms that
#' survived the elimination.
fit_bench <- function(d_tr, d_te, ytr) {
  miss_tr <- as.data.frame(lapply(d_tr[bench_vars], function(x) as.integer(is.na(x))))
  miss_te <- as.data.frame(lapply(d_te[bench_vars], function(x) as.integer(is.na(x))))
  names(miss_tr) <- names(miss_te) <- paste0("miss_", bench_vars)
  has_miss <- names(miss_tr)[colSums(miss_tr) > 0]
  has_miss <- has_miss[!duplicated(as.list(miss_tr[has_miss]))]   # identical indicators once
  meds <- vapply(d_tr[bench_vars], function(x) median(x, na.rm = TRUE), 0)
  for (v in bench_vars) {
    d_tr[[v]][is.na(d_tr[[v]])] <- meds[[v]]
    d_te[[v]][is.na(d_te[[v]])] <- meds[[v]]
  }
  d_tr <- cbind(d_tr, miss_tr); d_te <- cbind(d_te, miss_te)
  d_tr$y <- ytr
  # reformulate() builds the formula y ~ bench_male + bench_maths + ...
  full <- glm(reformulate(bench_vars, "y"), data = d_tr, family = binomial())
  red  <- step(full, direction = "backward", k = log(nrow(d_tr)), trace = 0)
  mis  <- suppressWarnings(glm(reformulate(c(bench_vars, has_miss), "y"), data = d_tr, family = binomial()))
  list(p_full = as.numeric(predict(full, d_te, type = "response")),
       p_red  = as.numeric(predict(red,  d_te, type = "response")),
       p_mis  = as.numeric(suppressWarnings(predict(mis, d_te, type = "response"))),
       kept   = attr(terms(red), "term.labels"))
}

# -- measures --

MEASURES <- c("prevalence", "pr_auc", "lift", "roc_auc", "recall_top10",
              "precision_top10", "f1_top10", "accuracy_top10", "tjur_r2")

#' All performance measures of one vector of predictions p, under many sets
#' of weights at once. W is a matrix with one row per respondent and one
#' column per weight set (column 1 holds the weights of the point estimate,
#' the others one resample each). Returns a matrix: measures in rows, weight
#' sets in columns.
#' How: respondents are sorted from highest to lowest predicted risk and
#' running totals of emigrants ("true positives") and stayers ("false
#' positives") are taken down the list, for every weight set in one step.
#' Respondents with exactly the same predicted risk form one group: the
#' running totals are read at the END of each group, so tied respondents are
#' never ranked against each other by accident. From these totals:
#'   PR-AUC  = sum over groups of (increase in recall) x (precision so far);
#'   ROC-AUC = share of emigrant-stayer pairs in which the emigrant ranks
#'             higher, a tie counting one half;
#'   top tenth: the groups are taken from the top until a tenth of the total
#'             weight is reached; the group that straddles the boundary is
#'             counted in proportion.
measures_w <- function(p, y, W) {
  o  <- order(p, decreasing = TRUE)
  ps <- p[o]; ys <- y[o]
  Wo <- W[o, , drop = FALSE]
  B  <- ncol(W)
  ctp <- apply(Wo * ys, 2, cumsum)            # running weighted emigrants
  cfp <- apply(Wo * (1 - ys), 2, cumsum)      # running weighted stayers
  ends <- which(c(ps[-1] != ps[-length(ps)], TRUE))   # last row of each tie group
  G  <- length(ends)
  tp <- ctp[ends, , drop = FALSE]; fp <- cfp[ends, , drop = FALSE]
  P  <- tp[G, ]; N <- fp[G, ]                 # total weight of emigrants, stayers
  dtp <- tp - rbind(0, tp[-G, , drop = FALSE])   # emigrants within each group
  dfp <- fp - rbind(0, fp[-G, , drop = FALSE])   # stayers within each group
  prec <- tp / (tp + fp); prec[!is.finite(prec)] <- 0   # groups of zero weight add nothing
  pr_auc <- colSums(dtp * prec) / P
  # stayers ranked below a group = all stayers minus those up to its end
  roc <- colSums(dtp * (rep(N, each = G) - fp + 0.5 * dfp)) / (P * N)
  tot <- P + N; target <- 0.1 * tot
  cw  <- tp + fp
  g   <- colSums(cw < rep(target, each = G)) + 1L       # group that reaches the tenth
  at  <- cbind(g, seq_len(B)); before <- cbind(pmax(g - 1L, 1L), seq_len(B))
  cw_prev <- ifelse(g > 1L, cw[before], 0); tp_prev <- ifelse(g > 1L, tp[before], 0)
  frac <- (target - cw_prev) / (cw[at] - cw_prev)       # share of the boundary group taken
  tp_top <- tp_prev + frac * (tp[at] - tp_prev)
  recall <- tp_top / P; precision <- tp_top / target
  f1 <- 2 * recall * precision / (recall + precision); f1[!is.finite(f1)] <- 0
  accuracy <- (tp_top + N - (target - tp_top)) / tot
  wp <- W * p
  tjur <- colSums(wp * y) / P - colSums(wp * (1 - y)) / N
  prev <- P / tot
  rbind(prevalence = prev, pr_auc = pr_auc, lift = pr_auc / prev, roc_auc = roc,
        recall_top10 = recall, precision_top10 = precision, f1_top10 = f1,
        accuracy_top10 = accuracy, tjur_r2 = tjur)
}

#' 95% percentile interval: the 2.5th and 97.5th percentiles of the resampled
#' values.
ci95 <- function(v) quantile(v, c(0.025, 0.975), names = FALSE, na.rm = TRUE)

# The outer folds of every repetition of the main design, made once here so
# that all stages use the same ones. MAIN_FOLDS[[r]][i] is the fold of
# respondent i in repetition r.
MAIN_FOLDS <- lapply(seq_len(N_REPEATS), function(r)
  make_grouped_folds(y, school, N_FOLDS, BASE_SEED + r))

#' Save an R object so that an interrupted run never leaves half a file:
#' write under a temporary name, then rename (renaming is instantaneous).
save_atomic <- function(obj, file) {
  tmp <- paste0(file, ".tmp", Sys.getpid())
  saveRDS(obj, tmp); file.rename(tmp, file)
}

# ---- --check: the two equivalence checks, then quit ----
# (a) fast_build() against the builder used in July 2026 (R's formula
#     machinery), which must give the identical matrix;
# (b) for every model fitted on the shortened penalty path: the shortened
#     path (with its fall-back) against the full path, which should choose
#     the same penalty and give the same held-out predictions.
# Both on two real folds of the main design. Writes results/ml_checks.csv.
if (CHECK) {
  message("Check (a): matrix builders ...")
  # The July builder, copied from the former ml_prediction_12.R: rewrite every
  # categorical column as text with rare categories merged, then let
  # sparse.model.matrix() create the 0/1 columns.
  slow_build <- function(tr) {
    d <- dat
    for (cn in num_cols) {
      med <- suppressWarnings(median(d[[cn]][tr], na.rm = TRUE)); if (!is.finite(med)) med <- 0
      d[[cn]][is.na(d[[cn]])] <- med
    }
    for (cn in fac_cols) {
      keep <- names(which(table(d[[cn]][tr]) >= RARE_MIN))
      x <- as.character(d[[cn]]); x[!(x %in% keep)] <- "(rare)"
      d[[cn]] <- factor(x, levels = c(keep, "(rare)"))
    }
    sparse.model.matrix(~ . - 1, data = d[, pool_cols, drop = FALSE], row.names = FALSE)
  }
  cases <- list(c(r = 1L, k = 1L), c(r = 2L, k = 2L))
  built <- lapply(cases, function(cs) {
    tr <- which(MAIN_FOLDS[[cs[["r"]]]] != cs[["k"]])
    t_fast <- system.time(b <- fast_build(tr))[["elapsed"]]
    t_slow <- system.time(a <- slow_build(tr))[["elapsed"]]
    same <- identical(dim(a), dim(b$X)) && identical(colnames(a), colnames(b$X))
    message(sprintf("  repetition %d fold %d: %d x %d; names and size %s; largest difference %s; %.1f s against %.1f s",
                    cs[["r"]], cs[["k"]], nrow(b$X), ncol(b$X), if (same) "identical" else "DIFFERENT",
                    if (same) format(max(abs(a - b$X))) else "n/a", t_fast, t_slow))
    stopifnot(same, max(abs(a - b$X)) == 0)
    list(bm = b, tr = tr, te = which(MAIN_FOLDS[[cs[["r"]]]] == cs[["k"]]), r = cs[["r"]], k = cs[["k"]])
  })
  message("Check (b): shortened against full penalty path ...")
  jobs <- expand.grid(case = seq_along(built), model = names(ENET_SETS)[ENET_SHORT],
                      stringsAsFactors = FALSE)
  res <- parallel::mclapply(seq_len(nrow(jobs)), function(i) {
    cs <- built[[jobs$case[i]]]; s <- jobs$model[i]
    jj <- which(cs$bm$parent %in% ENET_SETS[[s]])
    inner <- make_grouped_folds(y[cs$tr], school[cs$tr], INNER_K, BASE_SEED + cs$r * 1000L + cs$k)
    Xtr <- cs$bm$X[cs$tr, jj, drop = FALSE]; Xte <- cs$bm$X[cs$te, jj, drop = FALSE]
    t1 <- system.time(a <- fit_enet(Xtr, y[cs$tr], Xte, cs$bm$parent[jj], inner, short = TRUE))[["elapsed"]]
    t2 <- system.time(b <- fit_enet(Xtr, y[cs$tr], Xte, cs$bm$parent[jj], inner, short = TRUE,
                                    force_full = TRUE))[["elapsed"]]
    tibble(repetition = cs$r, fold = cs$k, model = s, n_columns = length(jj),
           pos_short = a$info$lam_pos, fell_back = a$info$full_path, pos_full = b$info$lam_pos,
           same_lambda = isTRUE(all.equal(a$info$lambda_min, b$info$lambda_min, tolerance = 1e-8)),
           max_diff_pred = max(abs(a$p - b$p)), secs_short = t1, secs_full = t2)
  }, mc.cores = N_CORES, mc.preschedule = FALSE)
  chk <- bind_rows(res)
  write_csv(chk, out_path("ml_checks.csv"))
  message(sprintf("  %d fits compared; same penalty chosen in %d; largest difference in predictions %.2e",
                  nrow(chk), sum(chk$same_lambda), max(chk$max_diff_pred)))
  message(sprintf("  time: shortened %.0f s, full %.0f s (summed over fits)",
                  sum(chk$secs_short), sum(chk$secs_full)))
  if (any(!chk$same_lambda)) print(as.data.frame(chk[!chk$same_lambda, ]))
  quit(save = "no")
}

# ============================================================================
# ---- 3. STAGE 1: fitting, one task per repetition and fold ----
# ============================================================================
# For each of N_REPEATS x N_FOLDS tasks: build the matrix from the training
# folds, fit every model on them, predict the held-out fold, and save the
# result to its own file ("checkpoint"). A task whose file exists is skipped,
# so an interrupted run resumes where it stopped.
# Because all models in a task use the same folds, differences between them
# are "paired": the luck of the split affects every model equally.

task_file <- function(r, k) file.path(CKPT, sprintf("task_r%02d_k%02d.rds", r, k))

#' One task of the main design. Saves a list: held-out rows (te), their
#' predicted probabilities for every model (p; lambda.1se versions in p_1se),
#' the variables each elastic net kept, the benchmark terms that survived
#' the BIC, and a table describing each fit.
run_task <- function(r, k) {
  f <- task_file(r, k)
  if (file.exists(f)) return(invisible(TRUE))
  t0 <- Sys.time()
  folds <- MAIN_FOLDS[[r]]
  te <- which(folds == k); tr <- which(folds != k)   # row numbers: held-out / training
  bm <- fast_build(tr)
  # a distinct, reproducible seed for every repetition x fold combination
  seed_k <- BASE_SEED + r * 1000L + k
  # inner folds: whole schools again, within the training data; the same
  # inner folds serve every model of the task
  inner <- make_grouped_folds(y[tr], school[tr], INNER_K, seed_k)

  p    <- matrix(NA_real_, length(te), length(ALL_MODELS), dimnames = list(NULL, ALL_MODELS))
  p1se <- matrix(NA_real_, length(te), length(ENET_SETS), dimnames = list(NULL, names(ENET_SETS)))
  selected <- list(); info <- list()
  for (s in names(ENET_SETS)) {
    t1 <- Sys.time()
    jj  <- which(bm$parent %in% ENET_SETS[[s]])    # matrix columns of this model
    res <- fit_enet(bm$X[tr, jj, drop = FALSE], y[tr], bm$X[te, jj, drop = FALSE],
                    bm$parent[jj], inner, short = ENET_SHORT[[s]])
    p[, s] <- res$p; p1se[, s] <- res$p_1se
    selected[[s]] <- res$selected
    info[[s]] <- res$info %>%
      mutate(model = s, n_columns = length(jj),
             secs = as.numeric(difftime(Sys.time(), t1, units = "secs")))
  }
  jj4 <- which(bm$parent %in% RUNGS$M4)
  p[, "forest"] <- fit_forest(bm$X[tr, jj4, drop = FALSE], y[tr], bm$X[te, jj4, drop = FALSE], seed_k)
  # the benchmark variables live outside the pool matrix
  b <- fit_bench(dat[tr, bench_vars, drop = FALSE], dat[te, bench_vars, drop = FALSE], y[tr])
  p[, "bench_full"] <- b$p_full; p[, "bench_reduced"] <- b$p_red; p[, "bench_missind"] <- b$p_mis
  stopifnot(!anyNA(p))
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  save_atomic(list(r = r, k = k, te = te, p = p, p_1se = p1se, selected = selected,
                   bic_kept = b$kept, info = bind_rows(info), secs = secs), f)
  progress("TASK r=%d k=%d done in %.0f s", r, k, secs)
  invisible(TRUE)
}

#' Run a set of jobs on several processor cores. mclapply() is a parallel
#' lapply(); mc.preschedule = FALSE hands out jobs one at a time as cores
#' become free. A job that fails is logged and reported, not silently lost.
run_parallel <- function(jobs, fun, what) {
  out <- parallel::mclapply(jobs, function(j) tryCatch(fun(j), error = function(e) {
    progress("ERROR in %s %s: %s", what, paste(unlist(j), collapse = "/"), conditionMessage(e)); e
  }), mc.cores = N_CORES, mc.preschedule = FALSE)
  failed <- vapply(out, function(o) inherits(o, "error") || inherits(o, "try-error"), TRUE)
  if (any(failed)) stop(sprintf("%d %s job(s) failed; see %s. Rerun to resume.", sum(failed), what, PROGRESS))
  out
}

tasks <- expand.grid(k = seq_len(N_FOLDS), r = seq_len(N_REPEATS))
tasks <- lapply(seq_len(nrow(tasks)), function(i) c(r = tasks$r[i], k = tasks$k[i]))
todo  <- tasks[!vapply(tasks, function(t) file.exists(task_file(t[["r"]], t[["k"]])), TRUE)]
progress("STAGE 1 start")
progress("STAGE 1 plan total=%d workers=%d todo=%d", length(tasks), N_CORES, length(todo))
if (length(todo)) invisible(run_parallel(todo, function(t) run_task(t[["r"]], t[["k"]]), "stage-1 task"))
progress("STAGE 1 end")

# ---- assemble the saved tasks ----
# oof[i, m, r]: the out-of-fold predicted probability of respondent i from
# model m in repetition r. Each respondent is held out exactly once per
# repetition, so every cell is filled exactly once.
oof <- array(NA_real_, c(n, length(ALL_MODELS), N_REPEATS),
             dimnames = list(NULL, ALL_MODELS, NULL))
oof_1se <- array(NA_real_, c(n, length(ENET_SETS), N_REPEATS),
                 dimnames = list(NULL, names(ENET_SETS), NULL))
fits_m4 <- list(); bic_kept <- list(); fit_info <- list()
for (t in tasks) {
  ck <- readRDS(task_file(t[["r"]], t[["k"]]))
  oof[ck$te, , ck$r] <- ck$p
  oof_1se[ck$te, , ck$r] <- ck$p_1se
  id <- sprintf("r%02d_k%02d", ck$r, ck$k)
  fits_m4[[id]]  <- ck$selected$M4
  bic_kept[[id]] <- ck$bic_kept
  fit_info[[id]] <- ck$info %>% mutate(repetition = ck$r, fold = ck$k)
}
stopifnot(!anyNA(oof))
fit_info <- bind_rows(fit_info)
n_fits <- length(fits_m4)

# Check on the folds: emigrants and respondents per fold, and that no school
# is split between folds.
fold_check <- bind_rows(lapply(seq_len(N_REPEATS), function(r) {
  f <- MAIN_FOLDS[[r]]
  stopifnot(all(tapply(f, school, function(z) length(unique(z))) == 1))   # schools are whole
  tibble(repetition = r, fold = seq_len(N_FOLDS),
         respondents = as.integer(table(f)), emigrants = as.integer(tapply(y, f, sum)),
         schools = as.integer(tapply(school, f, function(z) length(unique(z)))))
}))
if (N_FOLDS == 10L) stopifnot(all(fold_check$emigrants %in% 8:9))
write_csv(fold_check, out_path("ml_fold_check.csv"))

# How often each item was kept by the full model (M4) across all fits.
# With thousands of correlated predictors, which ones the elastic net keeps
# varies from one training sample to the next; an item kept in nearly every
# fit is a stable signal.
item_stability <- tibble(variable = unlist(fits_m4)) %>%
  count(variable, name = "n_selected") %>%
  mutate(selection_freq = n_selected / n_fits) %>%
  left_join(block_map, by = c(variable = "column")) %>%
  arrange(desc(selection_freq), variable)

# ============================================================================
# ---- 4. STAGE 2: robustness designs and single-item models ----
# ============================================================================
progress("STAGE 2 start")

#' One fold of a robustness design: the four ladder models on folds that
#' ignore schools (inner folds likewise). Saves held-out rows and predictions.
run_ladder_fold <- function(file, folds, k, seed) {
  if (file.exists(file)) return(invisible(TRUE))
  te <- which(folds == k); tr <- which(folds != k)
  bm <- fast_build(tr)
  inner <- make_stratified_folds(y[tr], INNER_K, seed)
  p <- sapply(LADDER, function(s) {
    jj <- which(bm$parent %in% RUNGS[[s]])
    fit_enet(bm$X[tr, jj, drop = FALSE], y[tr], bm$X[te, jj, drop = FALSE],
             bm$parent[jj], inner, short = ENET_SHORT[[s]])$p
  })
  save_atomic(list(te = te, p = matrix(p, nrow = length(te), dimnames = list(NULL, LADDER))), file)
  invisible(TRUE)
}

# (a) The July 2026 design: stratified folds that ignore schools, with the
#     same fold seeds as in July; ladder only, UNGROUPED_REPEATS repetitions.
ung_file <- function(r, k) file.path(CKPT, sprintf("ungrouped_r%02d_k%02d.rds", r, k))
ung_jobs <- expand.grid(k = seq_len(N_FOLDS), r = seq_len(UNGROUPED_REPEATS))
ung_jobs <- lapply(seq_len(nrow(ung_jobs)), function(i) c(r = ung_jobs$r[i], k = ung_jobs$k[i]))
invisible(run_parallel(ung_jobs, function(j) {
  run_ladder_fold(ung_file(j[["r"]], j[["k"]]),
                  make_stratified_folds(y, N_FOLDS, BASE_SEED + j[["r"]]), j[["k"]],
                  BASE_SEED + j[["r"]] * 1000L + j[["k"]] + 500000L)
}, "ungrouped fold"))
oof_ung <- array(NA_real_, c(n, length(LADDER), UNGROUPED_REPEATS), dimnames = list(NULL, LADDER, NULL))
for (j in ung_jobs) { ck <- readRDS(ung_file(j[["r"]], j[["k"]])); oof_ung[ck$te, , j[["r"]]] <- ck$p }
stopifnot(!anyNA(oof_ung))
progress("STAGE 2 ungrouped design done")

# (b) Leave one emigrant out: as many folds as emigrants, each holding one
#     emigrant and about 33 stayers, so every model is trained on 89 of the
#     90 emigrants. One pass (there is nothing to repeat: the partition is
#     nearly fixed). By its nature this design cannot keep schools whole.
K_LOEO <- if (SMOKE) 4L else sum(y)
folds_loeo <- make_stratified_folds(y, K_LOEO, BASE_SEED)
loeo_file <- function(k) file.path(CKPT, sprintf("loeo_k%02d.rds", k))
invisible(run_parallel(as.list(seq_len(K_LOEO)), function(k)
  run_ladder_fold(loeo_file(k), folds_loeo, k, BASE_SEED + 77000L + k), "leave-one-out fold"))
oof_loeo <- array(NA_real_, c(n, length(LADDER), 1L), dimnames = list(NULL, LADDER, NULL))
for (k in seq_len(K_LOEO)) { ck <- readRDS(loeo_file(k)); oof_loeo[ck$te, , 1L] <- ck$p }
stopifnot(!anyNA(oof_loeo))
progress("STAGE 2 leave-one-emigrant-out done")

# (c) Single-item models for the items the full model keeps most often: each
#     item alone in an ordinary logistic regression, through the same folds
#     as the main design. Preparation as in the main models: a continuous
#     item has missing values filled with the training median; a categorical
#     item has categories with fewer than RARE_MIN training respondents
#     merged into "(rare)".
top_items <- head(item_stability$variable, TOP_ITEMS)

#' Out-of-fold predictions of a one-item model: an n x N_REPEATS matrix.
single_item_oof <- function(v) {
  x <- dat[[v]]
  P <- matrix(NA_real_, n, N_REPEATS)
  for (r in seq_len(N_REPEATS)) for (k in seq_len(N_FOLDS)) {
    te <- which(MAIN_FOLDS[[r]] == k); tr <- which(MAIN_FOLDS[[r]] != k)
    if (is.factor(x)) {
      keep <- names(which(table(x[tr]) >= RARE_MIN))
      xx <- as.character(x); xx[!(xx %in% keep)] <- "(rare)"
    } else {
      xx <- x; xx[is.na(xx)] <- median(x[tr], na.rm = TRUE)
    }
    d_tr <- data.frame(y = y[tr], x = xx[tr]); d_te <- data.frame(x = xx[te])
    if (length(unique(d_tr$x)) < 2) { P[te, r] <- mean(y[tr]); next }
    fit <- suppressWarnings(glm(y ~ x, data = d_tr, family = binomial()))
    # a held-out respondent in "(rare)" when no training respondent is: the
    # model has no estimate for them, so they get the training emigration rate
    known <- if (is.character(xx)) d_te$x %in% d_tr$x else rep(TRUE, length(te))
    pr <- rep(mean(y[tr]), length(te))
    if (any(known)) pr[known] <- suppressWarnings(predict(fit, d_te[known, , drop = FALSE], type = "response"))
    P[te, r] <- pr
  }
  P
}
single_oof <- run_parallel(as.list(top_items), single_item_oof, "single-item model")
names(single_oof) <- top_items
progress("STAGE 2 end")

# ============================================================================
# ---- 5. STAGE 3: measures, intervals, differences, calibration ----
# ============================================================================
progress("STAGE 3 start")

# -- the two families of weight sets (see "Intervals" in the guide) --
# Unweighted measures: column 1 = every respondent counts once; columns 2..
# = resamples of schools. Drawing 210 schools with replacement is the same as
# giving every respondent a weight equal to the number of times their school
# was drawn (0, 1, 2, ...), which is how a resample is stored here.
sch_idx <- match(school, unique(school)); S <- max(sch_idx)
set.seed(BASE_SEED + 1L)
W_unw <- cbind(1, vapply(seq_len(BOOT_B), function(b)
  tabulate(sample.int(S, S, replace = TRUE), S)[sch_idx], numeric(n)))

# Weighted measures: column 1 = the wave-12 weight; columns 2.. = replicate
# weights of the survey design from the rescaled bootstrap. As in script 6,
# the design is declared with TIMSS's variance-estimation zones as strata and
# their two halves as sampled units, and type = "subbootstrap" is used
# because its replicates have the right spread for a percentile interval
# (type = "bootstrap" does not). Respondents without a weight get 0.
has_w <- !is.na(design$jcompweight_norm12)
des <- svydesign(ids = ~JKREP, strata = ~JKZONE, weights = ~jcompweight_norm12,
                 nest = TRUE, data = design[has_w, ])
set.seed(BASE_SEED + 2L)
rep_des <- as.svrepdesign(des, type = "subbootstrap", replicates = BOOT_B)
W_wt <- matrix(0, n, BOOT_B + 1L)
W_wt[, 1] <- w_design
W_wt[has_w, -1] <- weights(rep_des, type = "analysis")
progress("STAGE 3 weight sets ready")

#' Evaluate one model. P: n x R matrix of out-of-fold predictions, one column
#' per repetition. Every measure is computed within each repetition (for the
#' point estimate and for each of the BOOT_B resamples) and averaged over the
#' repetitions. Returns list(u, w, sd_u, sd_w): measures x (1 + BOOT_B)
#' matrices for the unweighted and weighted versions, and the standard
#' deviation of the point estimate across repetitions (how much the figure
#' moves with the random split).
eval_model <- function(P) {
  R <- ncol(P)
  u <- 0; w <- 0
  pt_u <- matrix(NA_real_, R, length(MEASURES)); pt_w <- pt_u
  for (r in seq_len(R)) {
    mu <- measures_w(P[, r], y, W_unw); mw <- measures_w(P[, r], y, W_wt)
    u <- u + mu / R; w <- w + mw / R
    pt_u[r, ] <- mu[, 1]; pt_w[r, ] <- mw[, 1]
  }
  list(u = u, w = w,
       sd_u = setNames(apply(pt_u, 2, sd), MEASURES), sd_w = setNames(apply(pt_w, 2, sd), MEASURES))
}

# Everything to be evaluated: design -> model -> n x R matrix of predictions.
slice <- function(a, models) setNames(lapply(models, function(m) a[, m, , drop = TRUE] |>
                                               matrix(nrow = n)), models)
to_eval <- list(
  main        = slice(oof, ALL_MODELS),
  main_1se    = slice(oof_1se, c(LADDER, "M2_alt")),   # the more cautious penalty
  ungrouped   = slice(oof_ung, LADDER),
  loeo        = slice(oof_loeo, LADDER),
  single_item = single_oof
)
jobs <- unlist(lapply(names(to_eval), function(d) lapply(names(to_eval[[d]]), function(m) c(d, m))),
               recursive = FALSE)
ev_list <- run_parallel(jobs, function(j) eval_model(to_eval[[j[1]]][[j[2]]]), "evaluation")
EV <- list()
for (i in seq_along(jobs)) EV[[jobs[[i]][1]]][[jobs[[i]][2]]] <- ev_list[[i]]
progress("STAGE 3 measures done for %d models", length(jobs))

#' Long table of one model's measures: estimate, 95% interval and SD across
#' repetitions, unweighted and weighted.
perf_rows <- function(design_name, model) {
  e <- EV[[design_name]][[model]]
  bind_rows(lapply(c(unweighted = "u", weighted = "w"), function(k) {
    m <- e[[k]]
    tibble(measure = rownames(m), estimate = m[, 1],
           ci_lower = apply(m[, -1, drop = FALSE], 1, function(v) ci95(v)[1]),
           ci_upper = apply(m[, -1, drop = FALSE], 1, function(v) ci95(v)[2]),
           sd_repeats = unname(e[[paste0("sd_", k)]]))
  }), .id = "weighting") %>%
    mutate(design = design_name, model = model, .before = 1)
}
#' Long table of the paired difference a - b: estimate and 95% interval from
#' the differences within each resample (both models on the same resampled
#' schools).
diff_rows <- function(design_name, a, b, label = paste(a, "-", b)) {
  ea <- EV[[design_name]][[a]]; eb <- EV[[design_name]][[b]]
  bind_rows(lapply(c(unweighted = "u", weighted = "w"), function(k) {
    d <- ea[[k]] - eb[[k]]
    tibble(measure = rownames(d), estimate = d[, 1],
           ci_lower = apply(d[, -1, drop = FALSE], 1, function(v) ci95(v)[1]),
           ci_upper = apply(d[, -1, drop = FALSE], 1, function(v) ci95(v)[2]))
  }), .id = "weighting") %>%
    filter(measure != "prevalence") %>%
    mutate(design = design_name, contrast = paste(a, "-", b), label = label, .before = 1)
}

# Number of predictors behind each model (for the tables).
n_pred <- c(vapply(ENET_SETS, length, 0L),
            forest = length(RUNGS$M4), bench_full = length(bench_vars),
            bench_reduced = mean(lengths(bic_kept)),      # average kept across fits
            bench_missind = length(bench_vars) + sum(colSums(is.na(dat[bench_vars])) > 0))
label_of <- function(m) ifelse(m %in% names(MODEL_LABELS), MODEL_LABELS[m],
                               ifelse(grepl("^c_", m), paste("Construct:", sub("^c_", "", m)), m))

main_models <- setdiff(ALL_MODELS, names(CONSTRUCTS))
performance <- bind_rows(
  lapply(main_models, function(m) perf_rows("main", m)),
  lapply(names(to_eval$main_1se), function(m) perf_rows("main_1se", m)),
  lapply(LADDER, function(m) perf_rows("ungrouped", m)),
  lapply(LADDER, function(m) perf_rows("loeo", m))
) %>%
  mutate(label = unname(label_of(model)), n_predictors = unname(n_pred[model]), .after = model)
write_csv(performance, out_path("ml_performance.csv"))

contrasts_main <- list(
  c("M2", "M1", "Test scores, given family background"),
  c("M3", "M2", "School years, given the above"),
  c("M4", "M3", "Adult life, given the above"),
  c("M2_alt", "M1", "Test scores and state examinations, given family background"),
  c("M3", "M2_alt", "Rest of the school years, given the above"),
  c("M4", "forest", "Elastic net against random forest"),
  c("M4", "bench_full", "Full elastic net against benchmark regression"),
  c("M4", "bench_reduced", "Full elastic net against BIC-reduced benchmark"),
  c("bench_full", "bench_reduced", "Benchmark against its BIC-reduced version"),
  c("bench_missind", "bench_full", "Missing-value indicators added to the benchmark"),
  c("M4", "participation", "Full elastic net against participation only"),
  c("M4", "availability", "Full elastic net against item availability only"),
  c("availability", "participation", "Item availability against participation in waves"),
  # the early rungs with and without the items collected in 2015-21
  c("M1", "M1_early", "M1: items collected in 2015-21"),
  c("M2", "M2_early", "M2: items collected in 2015-21"),
  c("M3", "M3_early", "M3: items collected in 2015-21"),
  c("M2_early", "M1_early", "Test scores, given family background (early items only)"),
  c("M3_early", "M2_early", "School years, given the above (early items only)"))
ladder_steps <- list(c("M2", "M1", "Test scores, given family background"),
                     c("M3", "M2", "School years, given the above"),
                     c("M4", "M3", "Adult life, given the above"))
differences <- bind_rows(
  lapply(contrasts_main, function(cc) diff_rows("main", cc[1], cc[2], cc[3])),
  lapply(ladder_steps,   function(cc) diff_rows("main_1se", cc[1], cc[2], cc[3])),
  lapply(ladder_steps,   function(cc) diff_rows("ungrouped", cc[1], cc[2], cc[3])),
  lapply(ladder_steps,   function(cc) diff_rows("loeo", cc[1], cc[2], cc[3])))
write_csv(differences, out_path("ml_differences.csv"))

# Single-item models: the same measures, one row per item.
single_perf <- bind_rows(lapply(top_items, function(v) perf_rows("single_item", v))) %>%
  rename(variable = model) %>% select(-design) %>%
  left_join(item_stability %>% select(variable, selection_freq, block, subgroup, type, label),
            by = "variable") %>%
  mutate(rank = match(variable, top_items), .before = 1)
write_csv(single_perf, out_path("ml_top30_univariate.csv"))

# Calibration: do predicted probabilities match observed rates? Within each
# repetition respondents are sorted by predicted risk and cut into ten equal
# groups; for each group the mean predicted risk is set against the share
# who emigrated, and the ten pairs are averaged over repetitions. The
# calibration slope and intercept come from a logistic regression of the
# outcome on the log-odds of the predicted risk (ideal: slope 1, intercept 0;
# a slope below 1 means the predictions are too extreme). The random forest
# is left out: its case weights distort its probabilities by design.
calibration <- bind_rows(lapply(c("M4", "M1", "bench_full", "bench_reduced"), function(m) {
  P <- to_eval$main[[m]]
  per_rep <- lapply(seq_len(ncol(P)), function(r) {
    p <- P[, r]
    grp <- ceiling(10 * rank(p, ties.method = "first") / n)
    lp <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
    cf <- suppressWarnings(coef(glm(y ~ lp, family = binomial())))
    list(tab = cbind(tapply(p, grp, mean), tapply(y, grp, mean)), cf = cf)
  })
  tab <- Reduce(`+`, lapply(per_rep, `[[`, "tab")) / length(per_rep)
  cf  <- Reduce(`+`, lapply(per_rep, `[[`, "cf")) / length(per_rep)
  tibble(model = m, tenth = 1:10, mean_predicted = tab[, 1], observed_rate = tab[, 2],
         calibration_intercept = cf[[1]], calibration_slope = cf[[2]])
}))
write_csv(calibration, out_path("ml_calibration.csv"))

# Out-of-fold predictions of the main models, per repetition, for the report's
# figures (construct models are left in the checkpoint files).
saveRDS(list(idstud = dat$idstud, y = y, w_design = w_design, school = school,
             folds = do.call(cbind, MAIN_FOLDS), oof = oof[, main_models, , drop = FALSE]),
        out_path("ml_oof_predictions.rds"))
progress("STAGE 3 end")

# ============================================================================
# ---- 6. STAGE 4: stability of items and constructs; example groups ----
# ============================================================================
progress("STAGE 4 start")
write_csv(item_stability, out_path("ml_item_stability.csv"))

# -- constructs --
# With thousands of correlated items the elastic net spreads its choices over
# items that measure the same thing (readiness to move abroad was asked in
# four waves; a given fit tends to keep one or two of them). Grouping items
# by construct avoids this. Per construct:
#   stability  share of the fits of the full model in which AT LEAST ONE of
#              its items was kept;
#   chance     the same share if the model had picked the same NUMBER of
#              items at random from the whole pool (a hypergeometric
#              probability, averaged over fits). A construct with many items
#              passes "kept in nearly every fit" by chance alone, so
#              stability means something only where it clearly exceeds this;
#   size       performance of the elastic net fitted on the construct's
#              items alone (from stage 1), with intervals.
construct_of <- setNames(block_map$subgroup, block_map$column)
N_pool <- length(RUNGS$M4)                    # items available to the full model
n_kept <- lengths(fits_m4)                    # items kept in each fit
#' Chance that a random draw of s of N items includes none of a construct's
#' k items (hypergeometric), computed on the log scale.
p_none <- function(k, s) exp(lchoose(N_pool - k, s) - lchoose(N_pool, s))

construct_stab <- construct_sets %>%
  rowwise() %>%
  mutate(share_fits_any    = mean(vapply(fits_m4, function(f) any(construct_of[f] == subgroup), TRUE)),
         share_fits_chance = mean(1 - p_none(n_items, n_kept)),
         mean_items_kept   = mean(vapply(fits_m4, function(f) sum(construct_of[f] == subgroup), 0L)),
         top_items = paste(head(sprintf("%s (%.0f%%)", item_stability$variable[item_stability$subgroup == subgroup],
                                        100 * item_stability$selection_freq[item_stability$subgroup == subgroup]), 3),
                           collapse = "; ")) %>%
  ungroup() %>% select(-cols)

construct_perf <- bind_rows(lapply(names(CONSTRUCTS), function(m) perf_rows("main", m))) %>%
  filter(measure %in% c("pr_auc", "lift", "roc_auc", "recall_top10", "precision_top10")) %>%
  mutate(subgroup = sub("^c_", "", model)) %>% select(-design, -model)
constructs_out <- construct_perf %>%
  left_join(construct_stab, by = "subgroup") %>%
  relocate(subgroup, n_items, blocks)
write_csv(constructs_out, out_path("ml_constructs.csv"))

# The top-ranked construct (largest unweighted PR-AUC) against every other,
# as paired differences: is the leader distinguishable from the rest?
rank_tab <- construct_perf %>% filter(weighting == "unweighted", measure == "pr_auc") %>%
  arrange(desc(estimate))
top_c <- paste0("c_", rank_tab$subgroup[1])
construct_diffs <- bind_rows(lapply(setdiff(names(CONSTRUCTS), top_c), function(m)
  diff_rows("main", top_c, m))) %>%
  filter(measure %in% c("pr_auc", "lift", "roc_auc", "recall_top10")) %>%
  mutate(top_construct = sub("^c_", "", top_c),
         other_construct = sub("^c_ ?", "", sub(".* - c_", "", contrast))) %>%
  select(top_construct, other_construct, weighting, measure, estimate, ci_lower, ci_upper)
write_csv(construct_diffs, out_path("ml_construct_differences.csv"))

# -- example groups --
# An item name does not say WHO was more likely to leave. For the three most
# often kept items of each construct, a fixed rule (so that groups are not
# picked by eye) names the group with the highest emigration rate:
#   categorical items: the category with the highest emigration rate among
#     categories with at least MIN_N_EXAMPLE respondents; non-substantive
#     answers (missing, don't know) are never chosen;
#   continuous items: the top quarter of the distribution.
# These are simple unweighted shares in the analytic sample. They describe
# who left; they are not adjusted for anything and rest on few emigrants.
NON_SUBSTANTIVE <- c("(missing)", "Hard to answer", "difficult to answer", "do not know",
                     "Dont know or omitted or invalid", "Invalid", "Miss", "N/A",
                     "I do not know, did not discuss this question with them",
                     "This answer is not selected", "0")
#' Highest-emigration group of one item -> one-row tibble.
pick_group <- function(v) {
  x <- dat[[v]]
  if (!is.factor(x) && length(unique(na.omit(x))) > 12) {
    in_group <- !is.na(x) & x > quantile(x, 0.75, na.rm = TRUE)
    return(tibble(group = "top quarter", n_group = sum(in_group), emigrants_group = sum(y[in_group])))
  }
  tab <- tibble(group = as.character(x), y = y) %>%
    filter(!is.na(group), !(group %in% NON_SUBSTANTIVE)) %>%
    group_by(group) %>% summarise(n_group = n(), emigrants_group = sum(y), .groups = "drop") %>%
    filter(n_group >= MIN_N_EXAMPLE) %>%
    slice_max(emigrants_group / n_group, n = 1, with_ties = FALSE)
  if (!nrow(tab)) tab <- tibble(group = NA_character_, n_group = NA_integer_, emigrants_group = NA_integer_)
  tab
}
example_items <- item_stability %>% group_by(subgroup) %>%
  slice_max(selection_freq, n = 3, with_ties = FALSE) %>% ungroup()
examples <- bind_cols(
  example_items %>% select(construct = subgroup, variable, label, type, selection_freq),
  bind_rows(lapply(example_items$variable, pick_group))) %>%
  mutate(rate_group = emigrants_group / n_group, rate_overall = PREV)
write_csv(examples, out_path("ml_construct_examples.csv"))

# Summary of the fits: how many items the full model keeps, and how the
# penalty path behaved (position of the chosen penalty; how often the
# shortened path fell back to the full one).
fit_summary <- fit_info %>%
  group_by(model) %>%
  summarise(n_fits = n(), n_columns = mean(n_columns), mean_nonzero = mean(n_nonzero),
            mean_lambda_position = mean(lam_pos, na.rm = TRUE),
            share_full_path = mean(full_path, na.rm = TRUE),
            share_last_of_path = mean(lam_pos == path_len, na.rm = TRUE),
            mean_secs = mean(secs), .groups = "drop") %>%
  mutate(n_items = unname(n_pred[model]), .after = model)
m4_kept <- tibble(model = "M4", items_kept_mean = mean(n_kept), items_kept_min = min(n_kept),
                  items_kept_max = max(n_kept), items_available = N_pool)
write_csv(left_join(fit_summary, m4_kept, by = "model"), out_path("ml_fit_summary.csv"))

# How often each benchmark term survived the BIC elimination across the fits.
bic_stab <- tibble(term = unlist(bic_kept)) %>% count(term, name = "n_kept") %>%
  mutate(share_kept = n_kept / n_fits) %>% arrange(desc(share_kept))
write_csv(bic_stab, out_path("ml_bic_stability.csv"))
progress("STAGE 4 end")

# ============================================================================
# ---- 7. STAGE 5: models fitted to the whole sample ----
# ============================================================================
# Cross-validation evaluates a modelling PROCEDURE. To show an actual set of
# coefficients, each procedure is applied once to the whole sample. These
# fits are for description only; their in-sample fit is not a performance
# claim.
progress("STAGE 5 start")

# -- the full elastic net --
bm_all <- fast_build(seq_len(n))
jj4 <- which(bm_all$parent %in% RUNGS$M4)
inner_all <- make_grouped_folds(y, school, INNER_K, BASE_SEED)
cv_all <- suppressWarnings(
  cv.glmnet(bm_all$X[, jj4], y, family = "binomial", alpha = ALPHA, foldid = inner_all,
            nlambda = N_LAMBDA, thresh = 1e-5, type.measure = "deviance"))
co <- as.matrix(coef(cv_all, s = "lambda.min"))[-1, 1]     # drop the intercept
# keep the non-zero coefficients, attach each column's variable, sort by size
enet_coefs <- tibble(term = colnames(bm_all$X)[jj4], coef = unname(co),
                     variable = bm_all$parent[jj4]) %>%
  filter(coef != 0) %>%
  left_join(block_map %>% select(variable = column, block, subgroup, label), by = "variable") %>%
  left_join(item_stability %>% select(variable, selection_freq), by = "variable") %>%
  arrange(desc(abs(coef)))
write_csv(enet_coefs, out_path("ml_enet_full_coefs.csv"))

# -- the benchmark regressions --
# Three models: the nine a priori predictors; the predictors that backward
# elimination on the BIC keeps (chosen on the unweighted fit, because the BIC
# needs a likelihood, which a survey-weighted fit lacks); and the nine with
# missing-value indicators. Each is fitted
#   unweighted, to all respondents, and
#   with the survey design (wave-12 weight; zones as strata, half-zones as
#   sampled units), which gives estimates for the population the cohort
#   represents and standard errors that allow for the sampling.
# Plausible values. TIMSS reports five random draws of each pupil's maths
# score rather than one score. The proper analysis fits the model once per
# draw and combines the five results by Rubin's rules: the estimate is the
# mean of the five; its variance is the mean of the five squared standard
# errors plus (1 + 1/5) times the variance of the five estimates. Averaging
# the draws first (as the cross-validation does, where no standard error is
# involved) understates the standard error of the maths coefficient. The
# weighted regressions are reported both ways; the combined one is the
# paper's.
BENCH_LABELS <- c(
  "(Intercept)"     = "Constant",
  bench_male        = "Male",
  bench_maths       = "TIMSS mathematics score, 2011 (SD)",
  bench_moscow_spb  = "Lives in Moscow or St Petersburg, 2021",
  bench_prof_isco2  = "Professional occupation, 2021",
  bench_degree      = "University degree, 2021",
  bench_move_abroad = "Ready to move abroad, 2021",
  bench_english     = "Advanced or fluent English, 2018",
  bench_married     = "Married, 2021",
  bench_children    = "Has children, 2021")
term_label <- function(t) ifelse(grepl("^miss_", t),
                                 paste0("Missing: ", BENCH_LABELS[sub("^miss_", "", t)]),
                                 BENCH_LABELS[t])

bd <- dat[, bench_vars]
# Respondents who answered all nine questions ("complete cases"), noted
# before the missing answers are filled in below.
complete_case <- complete.cases(bd)
miss_ind <- as.data.frame(lapply(bd, function(x) as.integer(is.na(x))))
names(miss_ind) <- paste0("miss_", bench_vars)
miss_ind <- miss_ind[, colSums(miss_ind) > 0, drop = FALSE]
# two predictors missing for exactly the same respondents share one indicator
miss_ind <- miss_ind[, !duplicated(as.list(miss_ind)), drop = FALSE]
# missing answers filled with the median over all respondents (for a 0/1
# indicator: the more common answer)
for (v in bench_vars) bd[[v]][is.na(bd[[v]])] <- median(bd[[v]], na.rm = TRUE)
bd <- cbind(bd, miss_ind, bench_pv[, -1], design[, c("JKZONE", "JKREP", "jcompweight_norm12")])
bd$y <- y
bd$complete_case <- complete_case

glm_full <- glm(reformulate(bench_vars, "y"), data = bd, family = binomial())
glm_red  <- step(glm_full, direction = "backward", k = log(n), trace = 0)
red_vars <- attr(terms(glm_red), "term.labels")
term_sets <- list(a_priori = bench_vars, bic_reduced = red_vars,
                  a_priori_missind = c(bench_vars, names(miss_ind)))

wd <- bd[has_w, ]
#' Survey-weighted logistic regression on the listed terms, with `maths`
#' (a column name) standing in for the maths score. Returns the coefficient
#' table and the residual degrees of freedom.
#' why quasibinomial: the same coefficients as binomial, without the spurious
#' warnings about non-integer counts that weights produce.
#' `complete_only = TRUE` fits the model to the complete cases. They are
#' taken as a subset of the full design (subset()), not as a survey of their
#' own, so that the standard errors still reflect how the whole sample was
#' drawn.
svy_fit <- function(terms, maths = "bench_maths", complete_only = FALSE) {
  d <- wd; d$bench_maths <- d[[maths]]
  dsg <- svydesign(ids = ~JKREP, strata = ~JKZONE, weights = ~jcompweight_norm12, nest = TRUE, data = d)
  if (complete_only) dsg <- subset(dsg, complete_case)
  m <- svyglm(reformulate(terms, "y"), design = dsg, family = quasibinomial())
  list(tab = summary(m)$coefficients, df = m$df.residual, design_df = degf(dsg))
}
#' Rows of a coefficient table in the common output format.
coef_rows <- function(est, se, df, model, spec) {
  crit <- if (is.finite(df)) qt(0.975, df) else qnorm(0.975)
  tibble(model = model, spec = spec, term = names(est), label = unname(term_label(names(est))),
         coef = unname(est), se = unname(se), statistic = unname(est / se),
         p_value = unname(if (is.finite(df)) 2 * pt(-abs(est / se), df) else 2 * pnorm(-abs(est / se))),
         odds_ratio = exp(unname(est)), or_lower = exp(unname(est - crit * se)),
         or_upper = exp(unname(est + crit * se)), df = df)
}
# A fourth version (added 18 November 2026): the nine predictors fitted to
# the complete cases only, i.e. to respondents who answered all nine
# questions. why: in the other versions a missing answer is replaced by the
# more common answer and then treated as if it had been given. That is a
# reasonable recipe for prediction, but in a table of coefficients it can
# shift an estimate and it understates the uncertainty. If the complete
# cases tell the same story, the filled-in answers are not what produces it.
# (Complete cases have their own weakness: those who answered everything
# need not resemble those who did not.)
term_sets$a_priori_complete <- bench_vars
reg_rows <- list(); reg_fit <- list()
for (mname in names(term_sets)) {
  tt <- term_sets[[mname]]
  cc <- mname == "a_priori_complete"           # complete cases only?
  bd_m <- if (cc) bd[bd$complete_case, ] else bd
  wd_m <- if (cc) wd[wd$complete_case, ] else wd
  # unweighted (z statistics; df = Inf marks the normal distribution)
  g <- summary(suppressWarnings(glm(reformulate(tt, "y"), data = bd_m, family = binomial())))$coefficients
  reg_rows[[paste(mname, "u")]] <- coef_rows(g[, 1], g[, 2], Inf, mname, "unweighted")
  # weighted, mean of the plausible values
  s0 <- svy_fit(tt, complete_only = cc)
  reg_rows[[paste(mname, "wm")]] <- coef_rows(s0$tab[, 1], s0$tab[, 2], s0$df, mname, "weighted_pv_mean")
  # weighted, five plausible values combined by Rubin's rules
  if ("bench_maths" %in% tt) {
    fits <- lapply(paste0("bench_maths_pv", 1:5), function(pv) svy_fit(tt, pv, complete_only = cc)$tab)
    est5 <- sapply(fits, function(f) f[, 1]); se5 <- sapply(fits, function(f) f[, 2])
    est <- rowMeans(est5)
    se  <- sqrt(rowMeans(se5^2) + (1 + 1 / 5) * apply(est5, 1, var))
  } else { est <- s0$tab[, 1]; se <- s0$tab[, 2] }   # no maths score: nothing to combine
  reg_rows[[paste(mname, "wc")]] <- coef_rows(est, se, s0$df, mname, "weighted_pv_combined")
  reg_fit[[mname]] <- tibble(model = mname, n_unweighted = nrow(bd_m), emigrants_unweighted = sum(bd_m$y),
                             n_weighted = nrow(wd_m), emigrants_weighted = sum(wd_m$y),
                             n_predictors = length(tt), n_zones = n_distinct(wd$JKZONE),
                             n_half_zones = nrow(distinct(wd, JKZONE, JKREP)), design_df = s0$design_df)
}
write_csv(bind_rows(reg_rows), out_path("ml_regression_coefs.csv"))
write_csv(bind_rows(reg_fit), out_path("ml_regression_fit.csv"))
# how much was filled in: missing answers per predictor
write_csv(tibble(term = bench_vars, label = unname(BENCH_LABELS[bench_vars]),
                 n_missing = colSums(is.na(dat[bench_vars])),
                 share_missing = n_missing / n,
                 n_missing_weighted_sample = colSums(is.na(dat[has_w, bench_vars])),
                 share_missing_weighted_sample = n_missing_weighted_sample / sum(has_w)),
          out_path("ml_regression_missing.csv"))
progress("STAGE 5 end")

# ---- 8. session information ----
# R and package versions, written at run time so that the paper's statement
# of the software used is true to this run.
#' Ask the operating system one question (processor name, memory); returns
#' "not available" where the command does not exist (it is macOS-specific).
sys_fact <- function(key) tryCatch(
  system2("sysctl", c("-n", key), stdout = TRUE, stderr = FALSE)[1],
  error = function(e) "not available", warning = function(w) "not available")
ram_gb <- suppressWarnings(as.numeric(sys_fact("hw.memsize")) / 1024^3)
task_secs <- as.numeric(sub(".*done in ([0-9.]+) s.*", "\\1",
                            grep("TASK .* done in", readLines(PROGRESS), value = TRUE)))
writeLines(c("ml_prediction_10.R", format(Sys.time()),
             paste("Processor:", sys_fact("machdep.cpu.brand_string")),
             paste("Physical cores:", sys_fact("hw.physicalcpu"), "| logical:", sys_fact("hw.logicalcpu")),
             sprintf("Memory: %.0f GB", ram_gb),
             sprintf("Workers used: %d", N_CORES),
             sprintf("Stage-1 tasks: %d, mean %.0f s each (as logged; includes any earlier partial runs)",
                     length(task_secs), mean(task_secs)),
             "", capture.output(sessionInfo())),
           out_path("session_info_script10.txt"))
# ---- 9. run manifest ----
# One row that ties the result tables to the data they were computed from:
# the fingerprint (MD5 checksum) of the curated file, the size of the sample
# and the settings of the run. why (added 18 November 2026): the pipeline can
# rebuild the data without refitting the models (the models take hours), and
# the paper would then quietly combine new data with old model results.
# paper/paper_setup.R compares this fingerprint with that of the current
# curated file and stops the render if they differ.
git_commit <- tryCatch(system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE)[1],
                       error = function(e) NA_character_, warning = function(w) NA_character_)
write_csv(tibble(data_file = DATA_FILE, data_md5 = DATA_MD5, n = n, emigrants = sum(y),
                 predictors_full_model = length(RUNGS$M4), repeats = N_REPEATS, folds = N_FOLDS,
                 resamples = BOOT_B, finished = format(Sys.time(), "%Y-%m-%d %H:%M"),
                 git_commit = git_commit),
          out_path("ml_run_manifest.csv"))

progress("RUN end: total %.1f hours", as.numeric(difftime(Sys.time(), t_start, units = "hours")))

# Console summary for the person running the script (not saved)
message("\n==== main design, unweighted (chance PR-AUC = ", round(PREV, 3), ") ====")
print(performance %>%
        filter(design == "main", weighting == "unweighted", measure %in% c("pr_auc", "roc_auc", "recall_top10")) %>%
        mutate(v = sprintf("%.3f [%.3f, %.3f]", estimate, ci_lower, ci_upper)) %>%
        select(model, measure, v) %>% pivot_wider(names_from = measure, values_from = v) %>% as.data.frame())
message("\n==== paired differences in PR-AUC, main design, unweighted ====")
print(differences %>% filter(design == "main", weighting == "unweighted", measure == "pr_auc") %>%
        select(contrast, estimate, ci_lower, ci_upper) %>% as.data.frame(), digits = 3)
