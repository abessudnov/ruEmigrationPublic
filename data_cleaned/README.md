# data_cleaned/

Files the scripts write and read between steps. Respondent-level files are not included; the scripts create them from the survey data.

| File | Contents |
|---|---|
| `variable_classification.csv` | Every survey variable with its label, life stage and content area (assigned by a language model) |
| `variable_classification_overrides.csv` | Reviewed corrections to the classification |
| `variable_groups_joined.csv` | The classification after corrections (written by script 8) |
| `ml_curation_ledger.csv` | Every candidate predictor: kept or dropped, and by which rule (script 9) |
| `university_names_recoded_hashed.csv` | Typed university name (hashed) and its official name (scripts 3a, 4b) |
| `university_matching_lookup_hashed.csv` | The same names matched to the Interfax ranking (script 3b) |
| `isco_codes_wave10_hashed.csv`, `…wave11…`, `…wave12…` | Typed job description (hashed) and its ISCO-08 code, 2021–2023 (scripts 4, 4b) |

Hashes are SHA-256 fingerprints of the typed text; see `text_hash_helpers.R`.
