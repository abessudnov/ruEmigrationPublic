#!/bin/bash
# run_pipeline.sh
#
# Runs the whole analysis in order, from the raw survey files to the tables
# and figures the paper reads. Run from the project root:
#
#   bash run_pipeline.sh            # everything except the ML run (about 20 minutes)
#   bash run_pipeline.sh --with-ml  # also the ML run (about 4.5 hours; keep the laptop
#                                   # plugged in with the lid open)
#
# GUIDE FOR READERS
# Why this file exists. The scripts must be run in a fixed order, because
# each reads files the previous ones write. This file records that order and
# the exact commands, so the results can be reproduced without reading the
# documentation of every script.
#
# What it needs. The raw survey files in data/ (see data/README.md: the TrEC
# data are requested from HSE University, TIMSS 2011 is downloaded from its
# website). Without them the script stops at its first line; the paper can
# still be rendered from the saved results (see README.md).
#
# What is NOT rerun. Two steps call a language model (Claude, through
# Anthropic's Python library) to tidy open-text answers: university names
# (3a) and occupation codes (4, once per wave). They were run once, cost
# money, and would not return exactly the same answers twice, so their saved
# outputs in data_cleaned/ are used as they are. The saved outputs are
# published with respondents' typed answers and IDs replaced by hashes; step
# 4b made that replacement and is not rerun either, because it starts from
# the original outputs, which are not published. The commands of the three
# steps are listed below, commented out, for the record.
#
# The ML run and the data. If the data change and the ML run is skipped, the
# result tables in results/ still describe the OLD data. The paper checks
# this (paper/paper_setup.R compares a checksum of the curated data with the
# one recorded by the last ML run) and refuses to render; run this script
# with --with-ml in that case.
#
# Python. Scripts 3b and 5b need pandas, and 5b also numpy. To use an
# interpreter other than the default python3, set PYTHON before calling this
# script, e.g. PYTHON=/path/to/python ./run_pipeline.sh
#
# Each line stops the run if the script fails (set -e), so a later script
# never runs on stale inputs.

set -e

PYTHON="${PYTHON:-python3}"

# ---- 1-2. build the analysis file from the raw waves ----
Rscript migration_data_construction_1.R   # country of residence by year; the outcome
Rscript data_merging_2.R                  # + TIMSS, PISA and wave covariates

# ---- 3a, 4, 4b. language-model coding: NOT rerun, saved outputs used ----
# python3 university_recoding_3a.py       # -> data_cleaned/university_names_recoded.csv
# python3 isco_coding_4.py 10             # -> data_cleaned/isco_codes_wave10.csv
# python3 isco_coding_4.py 11             # -> data_cleaned/isco_codes_wave11.csv
# python3 isco_coding_4.py 12             # -> data_cleaned/isco_codes_wave12.csv
# Rscript deidentify_llm_outputs_4b.R     # -> data_cleaned/*_hashed.csv (typed answers
#                                         #    and IDs replaced by hashes)

# ---- 3b. universities matched to the ranking by fixed rules ----
# why after 4b: it reads the hashed file of university names that 4b writes
"$PYTHON" university_matching_3b.py       # -> data_cleaned/university_matching_lookup_hashed.csv

# ---- 5. recoded variables and employment groupings ----
# why script 5 runs twice: 5b needs its output, and 5 then merges 5b's groupings
Rscript variable_recoding_5.R
"$PYTHON" employment_grouping_5b.py
Rscript variable_recoding_5.R

# ---- 6-9. size of the emigration; descriptive results; data for the models ----
# why script 8 runs before script 7: script 7 takes the plausible values of
# the test scores from data_cleaned/df_all_waves_joined.rds, which script 8
# writes. Script 8 itself needs only the raw files and the output of script 1.
Rscript emigrants_estimate_6.R            # total, interval, robustness, figures
Rscript join_and_classify_8.R             # all pre-war variables, rungs and constructs
Rscript descriptive_results_7.R           # composition table, test-score gaps and curves
Rscript feature_curation_9.R              # the curated predictor pool

# ---- 10. prediction models ----
if [ "$1" = "--with-ml" ]; then
  # caffeinate keeps a Mac awake for as long as the run lasts; on other
  # systems, where the command does not exist, the script is run directly
  if command -v caffeinate > /dev/null; then
    caffeinate -ims Rscript ml_prediction_10.R
  else
    Rscript ml_prediction_10.R
  fi
else
  echo "Skipping ml_prediction_10.R (pass --with-ml to run it; it takes about 4.5 hours)."
fi

# ---- paper ----
# the paper and its online appendix, in one document
quarto render paper/Bessudnov_Russian_emigration.qmd --to preprint-typst
