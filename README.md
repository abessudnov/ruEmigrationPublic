# ruEmigrationPublic

This repository provides materials and replication code for the paper:

Bessudnov, A. (2026). Estimating the size and selectivity of emigration from Russia in 2022–2023. *SocArXiv*. <https://doi.org/10.31235/osf.io/yvjf6_v1>

## Contents

| Folder | Contents |
|---|---|
| root | Analysis scripts, numbered in the order they run; `run_pipeline.sh` runs them |
| `data/` | Public source data; how to obtain the survey data |
| `data_cleaned/` | Classification of the survey variables; language-model outputs |
| `results/` | All numerical results quoted in the paper |
| `graphs/` | Figures |
| `paper/` | The paper with its online appendix (Quarto source and PDF) |
| `literature_notes/` | Bibliography |

The survey data (TrEC, HSE University) are proprietary and are not included; see `data/README.md`.

## Rendering the paper

Works without the survey data: every number is read from `results/`. Requires [Quarto](https://quarto.org) 1.9.36 or later and R with the packages rmarkdown, knitr, dplyr, tidyr, readr and purrr.

```bash
quarto render paper/Bessudnov_Russian_emigration.qmd --to preprint-typst
```

## Running the analysis

Requires the survey data in `data/`.

```bash
bash run_pipeline.sh            # without the prediction models (about 20 minutes)
bash run_pipeline.sh --with-ml  # with the prediction models (several hours)
```

| Step | Script | Purpose |
|---|---|---|
| 1 | `migration_data_construction_1.R` | Country of residence by wave; the outcome |
| 2 | `data_merging_2.R` | Adds TIMSS 2011, PISA 2012 and wave covariates |
| 3a | `university_recoding_3a.py` | University names coded by a language model (not rerun) |
| 4 | `isco_coding_4.py` | ISCO-08 occupation codes assigned by a language model (not rerun) |
| 4b | `deidentify_llm_outputs_4b.R` | Typed text and IDs in the outputs of 3a and 4 replaced by hashes (not rerun) |
| 3b | `university_matching_3b.py` | Universities matched to the Interfax 2020 ranking |
| 5, 5b | `variable_recoding_5.R`, `employment_grouping_5b.py` | Analysis variables; employment groupings |
| 6 | `emigrants_estimate_6.R` | Size of the emigration |
| 8 | `join_and_classify_8.R` | All pre-war variables joined and classified |
| 7 | `descriptive_results_7.R` | Emigrants and stayers compared |
| 9 | `feature_curation_9.R` | Predictor pool |
| 10 | `ml_prediction_10.R` | Prediction models |

## Language-model outputs

Steps 3a and 4 used Claude Sonnet 4.6; the prompts are in the scripts. They are not rerun, because a second run would not return identical codes; their saved outputs are used. The published outputs (`data_cleaned/*_hashed.csv`) identify each row by a SHA-256 hash of the respondent's typed text, not by the text or the respondent ID. Scripts 5 and 9 hash the survey answers in the same way to find the codes (`text_hash_helpers.R`).

## Software

The results were produced with R 4.5.3, Python 3.14 and Quarto 1.9.36 on macOS. Package versions are in `results/session_info_script*.txt`.

Contact: Alexey Bessudnov, <a.bessudnov@exeter.ac.uk>
