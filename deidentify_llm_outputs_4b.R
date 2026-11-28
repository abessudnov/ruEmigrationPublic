# deidentify_llm_outputs_4b.R
#
# Rewrites the files saved by the two language-model steps (official names of
# universities, script 3a; ISCO-08 occupation codes, script 4) so that they
# can be published: respondents' typed answers and IDs are replaced by
# hashes. The codes themselves are not changed.
#
# Usage (from the project folder, after scripts 2, 3a and 4):
#   Rscript deidentify_llm_outputs_4b.R
#   Rscript deidentify_llm_outputs_4b.R --in /path/to/folder_with_the_inputs
# Inputs (in data_cleaned/, or in the folder given after --in):
#   university_names_recoded.csv   typed name -> official name (script 3a)
#   isco_codes_wave10.csv, isco_codes_wave11.csv, isco_codes_wave12.csv
#                                  ID + typed job description -> code (script 4)
#   df_migration_joined.csv        the merged survey data (script 2)
# Outputs (always in data_cleaned/ of the folder the script is run from):
#   university_names_recoded_hashed.csv
#       uni_name_hash, uni_name_squished_hash, recoded_name
#   isco_codes_wave10_hashed.csv, ..._wave11_..., ..._wave12_...
#       text_hash, occurrence, isco08_code, isco08_title
# Depends: readr, dplyr, stringr, digest; text_hash_helpers.R in the same folder.
#
# GUIDE FOR READERS
# The saved outputs of scripts 3a and 4 are needed to reproduce the results
# exactly (a second run of the model would not return identical codes), but
# they hold typed answers and respondent IDs. This script replaces both by a
# hash of the typed text (see text_hash_helpers.R). Scripts 5 and 9 compute
# the same hashes from the survey data and find each respondent's code.
#
# The hashed files are in the repository, so the script need not be run to
# reproduce the results. Run it only after rerunning scripts 3a and 4, then
# continue with script 3b.
#
# Steps: (1) packages and folders; (2) universities; (3) occupations.

# ---- 1. packages and folders ----
suppressMessages({
  library(readr)
  library(dplyr)
  library(stringr)
})
source("text_hash_helpers.R")

# Folder with the inputs: data_cleaned/ unless another is given after --in.
args <- commandArgs(trailingOnly = TRUE)
in_dir <- if ("--in" %in% args) args[match("--in", args) + 1] else "data_cleaned"
out_dir <- "data_cleaned"
stopifnot(dir.exists(in_dir), dir.exists(out_dir))

# ---- 2. universities ----
# One row per distinct typed name. The published file keeps the official name
# given by the language model and identifies the row by two fingerprints of
# the typed name:
#   uni_name_hash           of the name exactly as it stands in the file;
#   uni_name_squished_hash  of the name after str_squish(), which removes
#                           spaces at both ends and reduces runs of spaces
#                           inside the name to one.
# why two: the two scripts that use the file compare names in two ways.
# variable_recoding_5.R tidies the spaces on both sides before comparing;
# feature_curation_9.R compares the name in the file as it stands. Each needs
# the fingerprint of the form it compares, or its results would change.
uni <- read_csv(file.path(in_dir, "university_names_recoded.csv"), show_col_types = FALSE)
stopifnot(!anyNA(uni$uni_name), !anyDuplicated(uni$uni_name))

uni_hashed <- uni |>
  transmute(uni_name_hash = text_hash(uni_name),
            uni_name_squished_hash = text_hash(str_squish(uni_name)),
            recoded_name) |>
  # why sorted: in the original file the rows follow the order in which the
  # names were met in the survey data; sorted by fingerprint, the order of
  # the rows carries no information.
  arrange(uni_name_hash)
stopifnot(!anyDuplicated(uni_hashed$uni_name_hash))

write_csv(uni_hashed, file.path(out_dir, "university_names_recoded_hashed.csv"))
cat(sprintf("Universities: %d typed names, %d official names or codes\n",
            nrow(uni_hashed), n_distinct(uni_hashed$recoded_name)))

# ---- 3. occupations ----
# The typed job fields of every respondent, read as text (see
# read_isco_text() in the helpers for why).
job_text <- read_isco_text(file.path(in_dir, "df_migration_joined.csv"))

for (wave in names(ISCO_TEXT_FIELDS)) {
  # The codes saved by script 4: one row per respondent with a job
  # description. Read in the same way as variable_recoding_5.R used to read
  # them, so that the codes are stored in the same form (text, which keeps
  # the leading zero of codes such as "0110").
  codes <- read_csv(file.path(in_dir, sprintf("isco_codes_%s.csv", wave)),
                    show_col_types = FALSE) |>
    select(idstud, isco08_code, isco08_title)
  stopifnot(is.character(codes$isco08_code), !anyDuplicated(codes$idstud),
            all(codes$idstud %in% as.numeric(job_text$idstud)))

  # The key of every respondent in the survey data (fingerprint of the job
  # description and occurrence among identical descriptions), then the code
  # of those who have one. inner_join() keeps the respondents present in
  # both tables, that is, those the language model coded. The ID is used
  # here to bring key and code together and is then dropped.
  hashed <- isco_key(job_text, wave) |>
    inner_join(codes, by = "idstud") |>
    select(text_hash, occurrence, isco08_code, isco08_title) |>
    arrange(text_hash, occurrence)
  stopifnot(nrow(hashed) == nrow(codes),
            !anyDuplicated(hashed[c("text_hash", "occurrence")]))

  write_csv(hashed, file.path(out_dir, sprintf("isco_codes_%s_hashed.csv", wave)))
  cat(sprintf("Occupations, %s: %d respondents with a code, %d distinct job descriptions\n",
              wave, nrow(hashed), n_distinct(hashed$text_hash)))
}
