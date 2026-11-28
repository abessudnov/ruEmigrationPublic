# International migration data set construction
# Reads waves 4–12 of the TrEC panel, extracts country-of-residence per wave,
# recodes open-text Russian country names to English, and constructs binary
# outcome variables for post-2022 emigration.
# Output: data_cleaned/df_migration_history_4_to_12.csv
# January 2025
# AB
#
# ===========================================================================
# GUIDE FOR READERS
# ===========================================================================
# This is the first script in the pipeline. Its only job is to answer, for
# every respondent and every survey year from 2015 to 2023, the question
# "In which country did this person live at the time of the interview?",
# and from that to build the dependent variable of the whole project:
# did the person leave Russia after the full-scale invasion of Ukraine
# (February 2022)?
#
# Why this needs a script of its own:
#   * Every TrEC wave asks the country-of-residence question, but under a
#     different variable name (eQ85_3 in 2015, fQ72 in 2016, ..., nQ3 in 2023).
#   * The question has two parts: a closed answer ("Russia" or "another
#     country") and an open text box where people abroad typed the country
#     name themselves, in Russian, with typos, cities instead of countries,
#     abbreviations, and so on ("ФРГ" for Germany, "Сша" for USA).
#     These typed answers have to be turned into a single standard English
#     country name before we can tell who is abroad.
#
# Inputs : the Russian-language SPSS files for waves 4-12 in data/NP_*/
#          (read only; this script never writes to data/).
# Outputs: data_cleaned/df_migration_history_4_to_12.csv, one row per
#          respondent (idstud) with columns
#            location2015 ... location2023  English country name or NA
#            interview_date_2022            date of the wave-11 interview
#            emigrant_2022_or_2023          1 / 0 / NA (main outcome)
#            emigrant_2023                  1 / 0 / NA (abroad in 2023)
#          results/location_unresolved.csv, the typed answers of respondents
#            who ticked "another country" but named no recognisable place
#            (counts by wave, no respondent IDs), kept for review.
#
# Structure of the script:
#   0. A small helper function that turns the two answers into a country.
#   1. "Dictionaries" (one per survey year) mapping Russian text patterns
#      to English country names.
#   2. Read each wave and keep only the ID and the country variables.
#   3. Merge the waves side by side (one row per person).
#   4. Apply the helper to produce location2015 ... location2023.
#   5. Build the emigration outcome variables from those locations.
#   6. Save the result.
#
# Two corrections made on 18 November 2026, after an external code review:
#   * 2015 (wave 4). The script used to read eQ2, which is labelled "Country"
#     but belongs to the block on the school the respondent finished (the
#     question next to it is "region where you finished school"). The country
#     of RESIDENCE in that wave is eQ85_3, in the block "where do you live
#     now". In wave 4, 19 respondents lived abroad and 2 had finished school
#     abroad, and nobody is in both groups, so the old version missed all 19.
#   * Ticked "another country", no recognisable country typed. These
#     respondents used to get a missing location. They are now counted as
#     living abroad in an unnamed country ("Other"), unless what they typed
#     names a place in Russia. See the helper function below.
# ===========================================================================

# Start from an empty workspace so that objects left over from an earlier
# R session cannot silently influence the results.
rm(list = ls())

# foreign   : provides read.spss(), used to read the SPSS .sav files.
#             (Later scripts use haven; foreign is kept here because
#             read.spss(to.data.frame = TRUE) turns SPSS value labels into
#             R factors whose levels are the Russian labels, e.g. "Россия",
#             which is exactly what recode_location() compares against.)
# tidyverse : dplyr (mutate, select, case_when, joins), stringr
#             (str_detect), purrr (reduce) and readr (write_csv).
library(foreign)
library(tidyverse)

# Wave timing reference:
# wave 4:  spring–autumn 2015  (respondents ~18–19 y/o, first year of university)
# wave 5:  summer–autumn 2016
# wave 6:  autumn 2017
# wave 7:  autumn 2018
# wave 8:  autumn 2019
# wave 9:  summer 2020
# wave 10: summer–autumn 2021  (last pre-war wave)
# wave 11: 3 August – 31 October 2022 (interview dates are in the file)
# wave 12: 2023 (the file holds no interview dates)

# ---------------------------------------------------------------------------
# Helper function: turn the closed answer and the open text into a country
#
# Args:
#   open_text  : character vector of open-text country responses (in Russian)
#   closed_var : factor/character vector from the closed-form country question
#                ("Россия" = Russia, "другая страна" = another country)
#   mappings   : named character vector; names are regex patterns (Russian),
#                values are English country names. Evaluated in order —
#                first match wins, mimicking case_when() behaviour.
#   companion  : optional character vector with a second typed answer from
#                the same block (the town or city of residence). It is used
#                for one purpose only: to recognise a respondent who ticked
#                "another country" but lives in a Russian town.
#
# Returns a character vector: an English country name, "Russia", "Other"
# (abroad, country not named) or NA (the closed question was not answered).
#
# The rule, in order (the first line that applies decides):
#   1. Ticked "Россия" (Russia)            -> "Russia", whatever was typed.
#   2. Ticked "другая страна" (another country):
#      a. the typed text matches a dictionary entry -> that entry. Some
#         entries are Russian towns and regions (people who ticked "another
#         country" by mistake, or who think of their republic as one), so
#         the result can be "Russia";
#      b. otherwise, the companion field names a Russian town -> "Russia";
#      c. otherwise -> "Other": the respondent says they live abroad, and
#         nothing they typed contradicts it, but the country is not known
#         (answers such as "-", "hard to say", "confidential").
#   3. Closed question not answered         -> NA (location unknown).
#
# why 2c (changed on 18 November 2026): until then such respondents were left
# without a location, which removed people who said they lived abroad from
# the count of emigrants. The outcome needs to know only whether a person is
# in Russia, not which country they are in, and the script already coded the
# 2023 answers "Нет" and "Другая страна" as "Other" on the same reasoning.
# The typed answers that end up in 2c are written to
# results/location_unresolved.csv so that they can be read and checked.
#
# How step 2a works (in plain terms): go through the dictionary one entry at
# a time. For each entry, look at every respondent who (a) does not yet have
# a match and (b) typed something that contains the pattern, and give them
# the English country name of that entry. Because (a) skips people who
# already have a match, the FIRST matching entry decides - later entries
# cannot overwrite it.
#
# About the patterns: str_detect() treats each dictionary name as a regular
# expression ("regex"). For our purposes only two features matter:
#   * a pattern matches if it appears ANYWHERE in the text, so "Германия"
#     also matches "г. Берлин, Германия";
#   * the vertical bar "|" means OR, so "Германия|ФРГ" matches either word.
# Matching is case-sensitive, which is why some entries list both spellings
# (e.g. "США|Сша").
# ---------------------------------------------------------------------------

# Russian towns that appear in the companion (town of residence) field of a
# respondent who ticked "another country" without naming a country. A short
# list, written after reading those answers; it is used in step 2b only.
russian_towns <- "Воронеж|Сургут|Набережные Челны"

recode_location <- function(open_text, closed_var, mappings, companion = NULL) {
  # as.character() converts the SPSS factor to plain text, so comparisons are
  # with the label ("Россия") and not with the underlying numeric code.
  closed <- as.character(closed_var)
  open_text <- as.character(open_text)
  # The dictionary of the wave is followed by the entries common to all
  # waves (defined below), so a wave's own entries are tried first.
  mappings <- c(mappings, mappings_common)

  # Step 2a: a character vector of NAs, one per respondent, filled in by
  # looping over the dictionary entries in the order they are written.
  # names(mappings) are the Russian patterns; mappings[[i]] is the English
  # name that goes with pattern i.
  matched <- rep(NA_character_, length(open_text))
  for (i in seq_along(mappings)) {
    # if_else(condition, value_if_TRUE, value_if_FALSE) works row by row:
    # rows meeting the condition get the English name, all others keep
    # whatever they had before.
    # !is.na(open_text) is needed because str_detect() on a missing text
    # returns NA, and we want such rows simply left alone.
    matched <- if_else(
      is.na(matched) & !is.na(open_text) & str_detect(open_text, names(mappings)[i]),
      mappings[[i]],
      matched
    )
  }

  # Step 2b: does the companion field name a Russian town?
  town_in_russia <- if (is.null(companion)) {
    rep(FALSE, length(open_text))
  } else {
    !is.na(companion) & str_detect(as.character(companion), russian_towns)
  }

  # The rule itself. case_when() uses the first line whose condition is TRUE.
  case_when(
    closed == "Россия"                          ~ "Russia",
    closed == "другая страна" & !is.na(matched) ~ matched,
    closed == "другая страна" & town_in_russia  ~ "Russia",
    closed == "другая страна"                   ~ "Other",
    TRUE                                        ~ NA_character_
  )
}

# ---------------------------------------------------------------------------
# Per-wave country mappings: Russian regex pattern → English country name
# Ordered — first match wins for overlapping patterns.
# Gibberish/ambiguous open-text entries are omitted (they default to NA).
#
# These dictionaries were written by hand after reading every distinct
# open-text answer in each wave, which is why there is one per year: each
# year's respondents produced a different set of spellings. Things to note:
#   * Some entries map Russian place names to "Russia" (e.g. "Кострома",
#     "Республика Дагестан", "Керчь|республика крым"). These are people who
#     ticked "other" but then typed a Russian city or region; they are in
#     fact living in Russia. Places in Crimea and occupied Ukrainian
#     territory ("Керчь", "Бахмут ДНР") are also coded as "Russia", i.e.
#     these respondents are treated as not having emigrated.
#   * Where a respondent typed a place below the level of a country or a
#     Russian region (a village, a city abroad), the entry holds only the
#     part of the answer that names the region, city or country. A pattern
#     matches anywhere in the text, so the shorter entry finds the same
#     answer, and the answer itself is not printed here.
#   * Some answers are too vague to give a country ("Европа", "Ближнее
#     зарубежье" = "near abroad", "Другая страна" = "another country"). They
#     are coded "Europe" or "Other": we cannot say which country, but we do
#     know the person is NOT in Russia, which is all the outcome needs.
#   * The order of entries matters only when two patterns could match the
#     same text: then the entry written first wins.
#   * c("pattern" = "value", ...) creates a NAMED character vector: the
#     names are the patterns and the elements are the English names.
# ---------------------------------------------------------------------------

# Entries common to all waves, tried after a wave's own dictionary. They hold
# the names that the per-wave dictionaries had missed (found on 18 November
# 2026 by listing every typed answer that matched nothing): four countries
# written in a form no wave dictionary had, and three places in Russia typed
# by respondents who had ticked "another country".
# why a common list and not more per-wave entries: the same few names
# (Azerbaijan, China, Estonia) recur in several waves, and a name missed in
# one wave is likely to turn up in another.
mappings_common <- c(
  "Азербайджан"                               = "Azerbaijan",
  "Китай|КНР"                                 = "China",
  "США|Соединенные [Шш]таты Америки"          = "USA",
  "Эстония"                                   = "Estonia",
  "Чехия|чехия|Чешская [Рр]еспублика"         = "Czechia",
  # an answer of 2017 that names Russia and Tajikistan together: the
  # respondent ticked "another country"
  "Таджикистан"                               = "Tajikistan",
  "Воронеж|Сургут|Республика Татарстан"       = "Russia"
)

# 2015 (wave 4): the answers typed in eQ85_3_open, the country of RESIDENCE.
# (Until 18 November 2026 this dictionary held the three answers typed in
# eQ2_3_open, the country where the respondent finished school.)
mappings_2015 <- c(
  "Австралия"        = "Australia",
  "Австрия"          = "Austria",
  "Армения"          = "Armenia",
  "Беларусь"         = "Belarus",
  "Германия"         = "Germany",
  "Польша"           = "Poland",
  "Finland|finland"  = "Finland"
)

mappings_2016 <- c(
  "Абхазия"   = "Abkhazia",
  "Австралия" = "Australia",
  "Англия"    = "UK",
  "Армения"   = "Armenia",
  "Германия|ФРГ" = "Germany",
  "Грузия"    = "Georgia",
  "Израиль"   = "Israel",
  "Польша"    = "Poland",
  "Украина"   = "Ukraine",
  "Франция"   = "France",
  "Чехия"     = "Czechia",
  "ЮОР"       = "South Africa",
  "Finland"   = "Finland"
)

mappings_2017 <- c(
  "Австралия"                    = "Australia",
  "Англия"                       = "UK",
  "Армения|армения"              = "Armenia",
  "Белоруссия|Белорусь"          = "Belarus",
  "Владикавказ"                  = "Russia",
  "Германия|германия"            = "Germany",
  "Грузия"                       = "Georgia",
  "Израиль"                      = "Israel",
  "Испания"                      = "Spain",
  "Польша"                       = "Poland",
  "США"                          = "USA",
  "Турция"                       = "Turkey",
  "Франция"                      = "France",
  "Чехия|Чешская республика"     = "Czechia",
  "Finland"                      = "Finland"
)

mappings_2018 <- c(
  "Австралия"                  = "Australia",
  "Англия"                     = "UK",
  "Германия"                   = "Germany",
  "Израиль"                    = "Israel",
  "Индия"                      = "India",
  "Керчь|республика крым"      = "Russia",
  "Китай"                      = "China",
  "Кострома|Москва|Рязань|Саратов" = "Russia",
  "Нидерланды"                 = "Netherlands",
  "Польша"                     = "Poland",
  "России|Россия"              = "Russia",
  "США|Сша"                    = "USA",
  "Турция"                     = "Turkey",
  "Франция"                    = "France",
  "Чехия"                      = "Czechia",
  "Южная Корея"                = "South Korea"
)

mappings_2019 <- c(
  "Австралия"               = "Australia",
  "Австрия"                 = "Austria",
  "Англия"                  = "UK",
  "Армения"                 = "Armenia",
  "Беларусь|Республика Беларусь" = "Belarus",
  "Германия"                = "Germany",
  "Грузия"                  = "Georgia",
  "Египет"                  = "Egypt",
  "Израиль"                 = "Israel",
  "Кипр"                    = "Cyprus",
  "Корея"                   = "Korea",
  "Нидерланды"              = "Netherlands",
  "Норвегия"                = "Norway",
  "Сербия"                  = "Serbia",
  "Сша"                     = "USA",
  "Таиланд"                 = "Thailand",
  "Турция"                  = "Turkey",
  "Филиппинские острова"    = "Philippines",
  "Франция"                 = "France",
  "Чехия"                   = "Czechia"
)

mappings_2020 <- c(
  "Австрия"        = "Austria",
  "Армения"        = "Armenia",
  "Белоруссия"     = "Belarus",
  "Бельгия"        = "Belgium",
  "Великобритания" = "UK",
  "Волгоград|Сарманово" = "Russia",
  "Германия"       = "Germany",
  "Греция"         = "Greece",
  "Грузия"         = "Georgia",
  "Египет"         = "Egypt",
  "Израиль"        = "Israel",
  "Италия"         = "Italy",
  "Катар"          = "Qatar",
  "Мексика"        = "Mexico",
  "Нидерланды"     = "Netherlands",
  "США"            = "USA",
  "Сербия"         = "Serbia",
  "Турция"         = "Turkey",
  "Украина"        = "Ukraine",
  "Франция"        = "France",
  "Чехия"          = "Czechia"
)

mappings_2021 <- c(
  "Абхазия"        = "Abkhazia",
  "Армения"        = "Armenia",
  "Белоруссия"     = "Belarus",
  "Бельгия"        = "Belgium",
  "Великобритания" = "UK",
  "Волгоград|Сарманово" = "Russia",
  "Германия"       = "Germany",
  "Греция"         = "Greece",
  "Грузия"         = "Georgia",
  "Египет"         = "Egypt",
  "Израиль"        = "Israel",
  "Иордания"       = "Jordan",
  "Катар"          = "Qatar",
  "Нидерланды"     = "Netherlands",
  "Польша"         = "Poland",
  "США"            = "USA",
  "Сербия"         = "Serbia",
  "Таиланд"        = "Thailand",
  "Тунис"          = "Tunisia",
  "Турция"         = "Turkey",
  "Украина"        = "Ukraine",
  "Франция"        = "France",
  "Чехия"          = "Czechia",
  "Шотландия"      = "UK"
)

mappings_2022 <- c(
  "United kingdom|Великобритания" = "UK",
  "Абхазия"        = "Abkhazia",
  "Армения"        = "Armenia",
  "Беларусь"       = "Belarus",
  "Буйнакск|Дагестан" = "Russia",
  "Германия"       = "Germany",
  "Греция"         = "Greece",
  "Грузия"         = "Georgia",
  "Европа"         = "Europe",
  "Израиль"        = "Israel",
  "Индонезия"      = "Indonesia",
  "Казахстан"      = "Kazakhstan",
  "Катар"          = "Qatar",
  "Кипр"           = "Cyprus",
  "Китай"          = "China",
  "Кыргызстан"     = "Kyrgyzstan",
  "Нидерланды"     = "Netherlands",
  "ОАЭ"            = "UAE",
  "Россия|Татарстан" = "Russia",
  "США|Сша"        = "USA",
  "Сербия"         = "Serbia",
  "Таджикистан"    = "Tajikistan",
  "Таиланд"        = "Thailand",
  "Турция"         = "Turkey",
  "Финляндия"      = "Finland",
  "Франция"        = "France",
  "Швеция"         = "Sweden",
  "Эстония"        = "Estonia",
  "Южная Корея"    = "South Korea"
)

mappings_2023 <- c(
  "Europe|Европейский союз"   = "Europe",
  "Арабские эмираты|ОАЭ|Объединенные Арабские Эмираты" = "UAE",
  "Аргентина"      = "Argentina",
  "Армения"        = "Armenia",
  "Бангладеш"      = "Bangladesh",
  "Бахмут ДНР"     = "Russia",
  "Ближнее зарубежье" = "Other",
  "Великобритания" = "UK",
  "Вьетнам"        = "Vietnam",
  "Германия"       = "Germany",
  "Грузия"         = "Georgia",
  "Другая страна"  = "Other",
  "Израиль"        = "Israel",
  "Индонезия"      = "Indonesia",
  "Казахстан"      = "Kazakhstan",
  "Катар"          = "Qatar",
  "Китай"          = "China",
  "Кыргызстан"     = "Kyrgyzstan",
  "Малайзия"       = "Malaysia",
  "Нет"            = "Other",
  "Нидерланды"     = "Netherlands",
  "Франция"        = "France",
  "Республика Дагестан" = "Russia",
  "Республика Татарстан" = "Russia",
  "США|Лос анджелес" = "USA",
  "Саудовская Аравия" = "Saudi Arabia",
  "Северная Осетия" = "Russia",
  "Сербия"         = "Serbia",
  "Сингапур"       = "Singapore",
  "Таджикистан"    = "Tajikistan",
  "Тайланд"        = "Thailand",
  "Турция"         = "Turkey",
  "Украина"        = "Ukraine",
  "Филиппины"      = "Philippines",
  "Черногория"     = "Montenegro",
  "Швеция"         = "Sweden",
  "Эстония"        = "Estonia"
)

# ---------------------------------------------------------------------------
# 1. Load raw data and select country-of-residence variables per wave
#
# For each wave we read the full SPSS file (hundreds of variables) and then
# keep just three columns: the respondent ID (idstud, the same in every
# wave, which is what lets us link people over time), the closed
# country question and its open-text "other country" box.
# to.data.frame = TRUE returns an ordinary data frame (the default is a list);
# value labels become factor levels.
# The full files (df4, df5, ...) are left in memory but not used again.
# ---------------------------------------------------------------------------

# Wave 4 (2015): eQ85_3 = closed country of residence; eQ85_3_open = open text.
# why not eQ2: eQ2 carries the same label, "Country", but is the country
# where the respondent finished school (see the guide at the top).
df4 <- read.spss("data/NP_4/NP 4_wave_RU_v5.sav", to.data.frame = TRUE)
df4ed <- df4 |> select(idstud, eQ85_3, eQ85_3_open)
# Check: the two "Country" questions must differ in the way described in the
# guide. If they ever agreed, the wrong one might have been read again.
stopifnot(sum(df4$eQ85_3 == "другая страна") == 19,
          sum(df4$eQ2 == "другая страна") == 2,
          !any(df4$eQ85_3 == "другая страна" & df4$eQ2 == "другая страна"))

# Wave 5 (2016): fQ72 = closed country list; fQ72_open = open-text "other"
df5 <- read.spss("data/NP_5/NP 5_wave_RU.sav", to.data.frame = TRUE)
df5ed <- df5 |> select(idstud, fQ72, fQ72_open)

# Wave 6 (2017): GQ62_coded = closed country; GQ62_open = open-text "other"
df6 <- read.spss("data/NP_6/NP 6_wave_RU_2020.sav", to.data.frame = TRUE)
df6ed <- df6 |> select(idstud, GQ62_coded, GQ62_open)

# Wave 7 (2018): hQ54 = closed country; hQ54_open_other = open-text "other"
df7 <- read.spss("data/NP_7/NP 7_wave_RU.sav", to.data.frame = TRUE)
df7ed <- df7 |> select(idstud, hQ54, hQ54_open_other)

# Wave 8 (2019): iQ38 = closed country; Corrected_iQ38_open_other = open-text "other"
df8 <- read.spss("data/NP_8/NP 8_wave_RU.sav", to.data.frame = TRUE)
df8ed <- df8 |> select(idstud, iQ38, Corrected_iQ38_open_other)

# Wave 9 (2020): Corrected_jQ47 = closed country; Corrected_jQ47_open_other = open-text "other"
df9 <- read.spss("data/NP_9/NP9_RU.sav", to.data.frame = TRUE)
df9ed <- df9 |> select(idstud, Corrected_jQ47, Corrected_jQ47_open_other)

# Wave 10 (2021, last pre-war wave): Corrected_kQ102_merged = closed country;
# Corrected_kQ102_open_other_merged = open-text "other"
df10 <- read.spss("data/NP_10/NP10_RU.sav", to.data.frame = TRUE)
df10ed <- df10 |> select(idstud, Corrected_kQ102_merged, Corrected_kQ102_open_other_merged)

# Wave 11 (2022): mQ77 = closed country; mQ77_open_other = open-text "other";
# mQ79_open = town or city of residence (the companion field of the helper);
# Q_start_data = the date on which the interview was started.
df11 <- read.spss("data/NP_11/wave_11_final_11.sav", to.data.frame = TRUE)
df11ed <- df11 |>
  # why the conversion: SPSS stores a date as the number of seconds since
  # 14 October 1582, and read.spss() returns that number unchanged.
  mutate(interview_date_2022 = as.Date(as.POSIXct(Q_start_data,
                                                  origin = "1582-10-14", tz = "UTC"))) |>
  select(idstud, mQ77, mQ77_open_other, mQ79_open, interview_date_2022)
# Check: the conversion must give dates in 2022 (a wrong origin would not).
stopifnot(!anyNA(df11ed$interview_date_2022),
          all(format(df11ed$interview_date_2022, "%Y") == "2022"))
# Wave 12 (2023) has no interview date in the file.

# Wave 12 (2023): nQ3 = closed country; nQ3_open_other = open-text "other"
# Note: nQ29_coded records military service (59 respondents in wave 12)
df12 <- read.spss("data/NP_12/wave_12_final_12.sav", to.data.frame = TRUE)
df12ed <- df12 |> select(idstud, nQ3, nQ3_open_other)

# ---------------------------------------------------------------------------
# 2. Join all waves into a single wide data frame (full join to keep all IDs)
#
# reduce(list, full_join, by = "idstud") is shorthand for
#   full_join(full_join(full_join(df4ed, df5ed), df6ed), ...)
# i.e. it merges the nine small data frames one after another on idstud.
# A FULL join keeps everybody who appears in at least one wave; people
# missing from a wave simply get NA in that wave's columns. (An inner join
# would drop anyone who skipped even one wave, which we do not want here;
# who counts as observed is decided later, in the outcome definition.)
# The result is "wide": one row per person, columns for every wave.
# ---------------------------------------------------------------------------

df_migration_history_4_to_12 <- reduce(
  list(df4ed, df5ed, df6ed, df7ed, df8ed, df9ed, df10ed, df11ed, df12ed),
  full_join, by = "idstud"
)

# ---------------------------------------------------------------------------
# 3. Recode country-of-residence to English for each wave
#
# Each line calls the helper for one year: (open-text box, closed question,
# that year's dictionary). The column names locationYYYY use the calendar
# year of the wave (wave 4 = 2015, ..., wave 12 = 2023), which is easier to
# read than wave numbers.
# ---------------------------------------------------------------------------

df_migration_history_4_to_12 <- df_migration_history_4_to_12 |>
  mutate(
    location2015 = recode_location(eQ85_3_open,                   eQ85_3,                   mappings_2015),
    location2016 = recode_location(fQ72_open,                     fQ72,                     mappings_2016),
    location2017 = recode_location(GQ62_open,                     GQ62_coded,               mappings_2017),
    location2018 = recode_location(hQ54_open_other,               hQ54,                     mappings_2018),
    location2019 = recode_location(Corrected_iQ38_open_other,     iQ38,                     mappings_2019),
    location2020 = recode_location(Corrected_jQ47_open_other,     Corrected_jQ47,           mappings_2020),
    location2021 = recode_location(Corrected_kQ102_open_other_merged, Corrected_kQ102_merged, mappings_2021),
    # wave 11 is the only wave where the town of residence is used: it is the
    # only one in which that field contradicts a ticked "another country"
    location2022 = recode_location(mQ77_open_other,               mQ77,                     mappings_2022,
                                   companion = mQ79_open),
    location2023 = recode_location(nQ3_open_other,                nQ3,                      mappings_2023)
  )

# --- the typed answers that named no recognisable place ---
# For every wave: the answers of respondents who ticked "another country" and
# ended up as "Other". Some are meant that way by the dictionaries ("Другая
# страна" = "another country"); the rest matched nothing. The table holds the
# typed text and a count, no respondent IDs. why keep it: a new release of
# the data may bring new spellings, and a country missing from the
# dictionaries would otherwise pass unnoticed as "Other".
open_text_vars <- c(
  "2015" = "eQ85_3_open", "2016" = "fQ72_open", "2017" = "GQ62_open",
  "2018" = "hQ54_open_other", "2019" = "Corrected_iQ38_open_other",
  "2020" = "Corrected_jQ47_open_other", "2021" = "Corrected_kQ102_open_other_merged",
  "2022" = "mQ77_open_other", "2023" = "nQ3_open_other"
)
# map_dfr() runs the function once per year and stacks the resulting tables.
location_unresolved <- map_dfr(names(open_text_vars), function(yr) {
  is_other <- df_migration_history_4_to_12[[paste0("location", yr)]] %in% "Other"
  typed <- str_squish(as.character(df_migration_history_4_to_12[[open_text_vars[[yr]]]][is_other]))
  tibble(year = as.integer(yr), typed_answer = replace_na(typed, "")) |>
    count(year, typed_answer, name = "n_respondents")
})
write_csv(location_unresolved, "results/location_unresolved.csv")

# Drop raw country variables; keep the recoded locationYYYY columns and the
# date of the wave-11 interview
df_migration_history_4_to_12 <-
  df_migration_history_4_to_12 |>
  select(idstud, location2015, location2016, location2017, location2018,
         location2019, location2020, location2021, location2022, location2023,
         interview_date_2022)

# ---------------------------------------------------------------------------
# 4. Construct binary emigration outcome variables
#
# Baseline: location in 2021 (wave 10, last pre-war wave).
# If location2021 is missing, fall back to location2020 as baseline.
#
# Outcome values:
#   1   = emigrated (was in Russia at baseline; outside Russia in 2022 or 2023)
#   0   = did not emigrate (in Russia throughout)
#   NA  = excluded: was already abroad before 2022, or baseline is unknown,
#         or 2023 location is missing
#
# Why these rules: we want to study people who were living in Russia just
# before the war and ask which of them left. So
#   * people already abroad in 2021 are not "at risk" of post-war emigration
#     and are excluded (NA), not counted as stayers;
#   * we need a pre-war baseline; if wave 10 (2021) is missing we accept
#     wave 9 (2020) instead, losing fewer respondents to non-response;
#   * to call someone a STAYER (0) we must actually see them in Russia in
#     2023; if 2023 is missing we cannot rule out that they left, so NA.
#     But a person seen ABROAD in 2022 counts as an emigrant (1) even if
#     2023 is missing - we already know they left.
#
# How case_when() works (important for reading the rules below):
#   * Each line is "condition ~ value". R checks the conditions from top to
#     bottom for each row and uses the value of the FIRST condition that is
#     TRUE. So the order of lines is part of the definition.
#   * If a condition evaluates to NA (e.g. comparing a missing location with
#     "Russia"), it is treated as "not TRUE" and R moves to the next line.
#   * TRUE ~ 0 at the end is the catch-all: every row that matched nothing
#     above gets 0.
# Some worked examples (2021 / 2022 / 2023):
#   Russia / Germany / NA      -> 1 (left in 2022)
#   Russia / Germany / Russia  -> 1 (left and came back: still counts as having
#                                    emigrated in 2022-23; but emigrant_2023 = 0)
#   Russia / NA      / Russia  -> 0
#   Russia / Russia  / NA      -> NA (cannot confirm they stayed)
#   Germany / ...    / ...     -> NA (already abroad before the war)
# ---------------------------------------------------------------------------

# emigrant_2022_or_2023: emigrated at any point in 2022 or 2023
df_migration_history_4_to_12 <- df_migration_history_4_to_12 |>
  mutate(
    emigrant_2022_or_2023 = case_when(
      # Exclude: already abroad before the post-war period (location2021 known and not Russia)
      !is.na(location2021) & location2021 != "Russia" ~ NA_real_,

      # Emigrated: in Russia in 2021, observed abroad in 2022
      location2021 == "Russia" & !is.na(location2022) & location2022 != "Russia" ~ 1,

      # Emigrated: in Russia in 2021, observed abroad in 2023
      location2021 == "Russia" & !is.na(location2023) & location2023 != "Russia" ~ 1,

      # Fallback baseline (2021 missing): in Russia in 2020, observed abroad in 2022
      is.na(location2021) & location2020 == "Russia" & !is.na(location2022) & location2022 != "Russia" ~ 1,

      # Fallback baseline (2021 missing): in Russia in 2020, observed abroad in 2023
      is.na(location2021) & location2020 == "Russia" & !is.na(location2023) & location2023 != "Russia" ~ 1,

      # Exclude: 2021 missing and 2020 baseline unavailable or also abroad
      is.na(location2021) & (is.na(location2020) | location2020 != "Russia") ~ NA_real_,

      # Exclude: 2023 location unknown (cannot confirm remained in Russia)
      is.na(location2023) ~ NA_real_,

      # Did not emigrate: in Russia throughout
      TRUE ~ 0
    )
  )

# emigrant_2023: observed outside Russia in 2023 (includes those who left in 2022 and remained abroad)
# This is a stricter "still abroad at the last wave" version. It only looks at
# 2023, so 2023 missing -> NA comes early, and someone who left in 2022 but was
# back in Russia by 2023 counts as 0 here.
df_migration_history_4_to_12 <- df_migration_history_4_to_12 |>
  mutate(
    emigrant_2023 = case_when(
      # Exclude: already abroad before the post-war period
      !is.na(location2021) & location2021 != "Russia" ~ NA_real_,

      # Exclude: 2023 location unknown
      is.na(location2023) ~ NA_real_,

      # Emigrated: in Russia in 2021, outside Russia in 2023
      location2021 == "Russia" & location2023 != "Russia" ~ 1,

      # Fallback baseline (2021 missing): in Russia in 2020, outside Russia in 2023
      is.na(location2021) & location2020 == "Russia" & location2023 != "Russia" ~ 1,

      # Exclude: 2021 missing and 2020 baseline unavailable or also abroad
      is.na(location2021) & (is.na(location2020) | location2020 != "Russia") ~ NA_real_,

      # Did not emigrate
      TRUE ~ 0
    )
  )

# ---------------------------------------------------------------------------
# 5. Write output
#
# The file goes to data_cleaned/ (never to data/, which holds raw files only).
# It is read next by data_merging_2.R.
# ---------------------------------------------------------------------------

write_csv(df_migration_history_4_to_12, "data_cleaned/df_migration_history_4_to_12.csv")
