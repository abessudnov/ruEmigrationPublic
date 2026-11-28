# text_hash_helpers.R
#
# Functions that turn respondents' typed answers into hashes, so that the
# language-model outputs (official university names, ISCO-08 codes) can be
# published without the typed answers and without respondent IDs.
#
# Usage:   source("text_hash_helpers.R")   (from the project folder)
#          Sourced by deidentify_llm_outputs_4b.R, variable_recoding_5.R and
#          feature_curation_9.R. Defines functions only; reads no data.
# Depends: the package digest.
#
# GUIDE FOR READERS
# A hash is a fingerprint of fixed length (here SHA-256, 64 characters). The
# same text always gives the same hash, and the text cannot be recovered
# from it. A table "hash -> code" therefore serves anybody who holds the
# survey data: they hash their own copy of the answers and look the codes
# up. Without the data the table shows no answers.
#
# The respondent ID is not part of the hash. The IDs are those of the public
# TIMSS 2011 file; with the ID inside, a short common answer could be found
# by trying every ID with a list of likely answers.
#
# Steps: (1) text_hash(); (2) the typed job fields of each wave;
# (3) isco_key(), the key of a respondent's job description.

# ---- 1. the fingerprint of a text ----

#' SHA-256 fingerprint of each element of a character vector.
#'
#' @param x Character vector (typed answers).
#' @return Character vector of the same length: 64 hexadecimal characters for
#'   each element, NA where x is NA (a missing answer has no fingerprint and
#'   so matches nothing).
text_hash <- function(x) {
  # why enc2utf8: the fingerprint is computed from the bytes of the text, and
  # the same Cyrillic letter is stored as different bytes in different
  # encodings. UTF-8 is fixed here so that every computer gets the same
  # fingerprint.
  x <- enc2utf8(as.character(x))
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  # why unique(): many respondents typed the same answer; each distinct text
  # is hashed once and the result copied to all its occurrences.
  distinct <- unique(x[ok])
  # serialize = FALSE hashes the text itself. (With the default, TRUE, digest
  # would hash R's internal representation of the object, which other
  # programs could not reproduce.)
  fingerprints <- vapply(distinct,
                         function(s) digest::digest(s, algo = "sha256", serialize = FALSE),
                         character(1), USE.NAMES = FALSE)
  out[ok] <- fingerprints[match(x[ok], distinct)]
  out
}

# ---- 2. the typed fields that describe a job, by wave ----

# The columns of data_cleaned/df_migration_joined.csv that isco_coding_4.py
# showed to the language model in each wave (the same columns, in the same
# order, as in the files that script saved).
ISCO_TEXT_FIELDS <- list(
  wave10 = c("occupation_new_q54_wave10", "job_position_new_q57_wave10",
             "industry_q60_wave10", "job_description_wave10",
             "occupation_q_54_62_95_wave10"),
  wave11 = c("occupation_q41_wave11", "job_position_q42_wave11",
             "job_description_q44_wave11"),
  wave12 = c("employment_status_q18_wave12", "occupation_open_q24_wave12",
             "job_position_open_q25_wave12", "industry_q29_wave12",
             "occupation_type_q20_wave12", "prev_occupation_open_q73_wave12",
             "prev_occupation_type_q71_wave12", "premat_occupation_open_q83_wave12",
             "premat_occupation_type_q81_wave12")
)

# ---- 3. the key of a job description ----

#' Key of each respondent's job description in one wave.
#'
#' @param data Data frame with the column idstud and the typed fields of the
#'   wave, all read as text (see read_isco_text() in the scripts that use it).
#' @param wave "wave10", "wave11" or "wave12".
#' @return A data frame with one row per row of `data` and three columns:
#'   idstud (as a number), text_hash and occurrence. The pair (text_hash,
#'   occurrence) is the key under which the ISCO code is published.
isco_key <- function(data, wave) {
  fields <- ISCO_TEXT_FIELDS[[wave]]
  stopifnot(!is.null(fields), all(c("idstud", fields) %in% names(data)),
            !anyDuplicated(data$idstud))
  # One text per respondent: the name of the wave, then the fields in a fixed
  # order. A missing field counts as an empty text.
  # why the separator "\u001f" (the "unit separator", a character nobody
  # types): with a space, the fields "a b" + "c" and "a" + "b c" would give
  # the same text.
  # why the wave is part of the text: the same answer in two waves then has
  # two unrelated fingerprints, so the published files cannot be used to
  # follow an answer from one wave to the next.
  parts <- lapply(fields, function(f) {
    v <- as.character(data[[f]])
    v[is.na(v)] <- ""
    v
  })
  job_text <- do.call(paste, c(list(paste0("isco_", wave)), parts, sep = "\u001f"))
  id <- as.numeric(data$idstud)
  hash <- text_hash(job_text)
  # occurrence: 1 for the respondent with the lowest ID among those who typed
  # exactly this text, 2 for the next, and so on.
  # why it is needed: the language model coded each respondent separately,
  # and in some cases gave different codes to respondents who had typed the
  # same text. The fingerprint alone could not tell these respondents apart;
  # with the occurrence each gets back exactly the code the model gave them.
  # ave(x, g, FUN = f) applies f to x within each group of g and returns the
  # results in the original order of the rows.
  occurrence <- ave(id, hash, FUN = function(v) rank(v, ties.method = "first"))
  data.frame(idstud = id, text_hash = hash, occurrence = as.integer(occurrence),
             stringsAsFactors = FALSE)
}

#' Read the typed job fields of all three waves as text.
#'
#' @param path The merged data file written by data_merging_2.R.
#' @return A data frame with idstud and the fields of ISCO_TEXT_FIELDS, every
#'   column of type character.
read_isco_text <- function(path = "data_cleaned/df_migration_joined.csv") {
  # why every column is read as text: left to guess, read_csv() looks at the
  # first thousand rows only and reads a typed field that is empty there as a
  # logical column, losing the answers further down. The fingerprint needs
  # the text exactly as it stands in the file.
  readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
                  col_select = dplyr::all_of(c("idstud", unlist(ISCO_TEXT_FIELDS, use.names = FALSE))))
}
