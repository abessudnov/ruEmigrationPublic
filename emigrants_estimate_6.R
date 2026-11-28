# ==============================================================================
# emigrants_estimate_6.R
#
# Step 6 of the pipeline. Estimates how many people aged 18-70 emigrated from
# Russia in 2022-23, with a 95% interval and a set of robustness checks, and
# produces the descriptive results on the scale of emigration that the paper
# and the estimation report use (yearly rates, pre-war baseline, destinations,
# return migration, panel attrition, comparisons with other emigration waves).
#
# Usage:   Rscript emigrants_estimate_6.R     (from the project root; three to
#          four minutes on a laptop, most of it building replicate weights)
#
# Inputs:  data_cleaned/df_migration_joined.csv   TrEC panel, one row per
#            member of the original TIMSS 2011 sample (written by
#            data_merging_2.R)
#          data/df_summary_outrush.csv            OutRush survey, wave 3:
#            counts of respondents by single year of age and sex, with the
#            OutRush team's raked weights
#          data/Chisl_polvozr_01-01-2022_VPN-2020.xlsx   Rosstat: population
#            by single year of age and region on 1 January 2022
#
# Outputs (all in results/ unless stated; columns are listed in section 14):
#          emigrants_estimate.csv            cohort rate and total, SE, interval
#                                            (and the total with Crimea and
#                                            Sevastopol in the population)
#          emigrants_sensitivity.csv         total under alternative choices
#          emigrants_by_age.csv              estimated rate and number by age
#          yearly_emigration_rates.csv       yearly rates 2016-2023 with 95% CIs
#          prewar_baseline.csv               pre-war level and the excess over it
#          outrush_age_counts.csv            the OutRush input by age
#          first_destinations.csv            destination countries
#          emigration_scale_comparisons.csv  comparison with other waves
#          emigrants_report_results.rds      everything above in one R list
#                                            (no individual-level data)
#          session_info_script6.txt          R and package versions
#          graphs/panel_attrition.jpg, graphs/yearly_rates.jpg,
#          graphs/emigration_age_specific.jpg (+ .pdf), each copied to
#          paper/figures/ (panel_attrition.jpg, yearly_rates.jpg,
#          age_specific.jpg)
#
# Depends: tidyverse, survey, slider, readxl, scales.
#
# Provenance of the OutRush data. The age distribution used here (wave 3 of
# the OutRush survey: counts by single year of age and sex, with the team's
# raked weights) was supplied by the OutRush project team. Individual-level
# OutRush data were not available to us.
#
# AB, April 2025; rewritten November 2026 (interval corrected, Crimea and
# Sevastopol removed from the population, robustness checks added, content of
# the former emigration_context_19.R folded in). Since 17 November 2026 the
# main estimate uses the OutRush team's weights; the unweighted counts, which
# gave the main estimate until then, are a robustness check.
# ==============================================================================
#
# ==============================================================================
# GUIDE FOR READERS
# ==============================================================================
# Why this script exists. The TrEC panel follows one school cohort (born
# around 1996) and records the country in which each member lives. It
# therefore gives a proper survey estimate of the share of that one cohort
# that left Russia in 2022-23, but says nothing about other ages. To get from
# one cohort to all adults we borrow two things from elsewhere:
#
#   - from the OutRush survey of Russian emigrants: how emigrants are spread
#     over ages (many more 30-year-olds than 60-year-olds). OutRush is a
#     convenience sample, so its size means nothing; only the SHAPE of its
#     age distribution is used. Respondents are counted with the weights that
#     the OutRush team supply (section 4 says what these weights are);
#   - from Rosstat: how many people of each age lived in Russia.
#
# The three sources refer to three different dates: Rosstat counts people by
# their age on 1 January 2022; OutRush records age at the interview, in
# May-July 2023; and the TrEC cohort, born mostly in 1996, was 25 on the
# first date and 26 or 27 on the second. Since 18 November 2026 everything is
# brought to ONE date, 1 January 2022, the eve of the war (section 2 explains
# how). "Age" below means age on that date.
#
# The calculation, in words:
#   0. the OutRush respondents are moved from their age at the interview to
#      their age on 1 January 2022 (one or two years younger);
#   1. q(age)    = weighted number of OutRush respondents of that age /
#                  Rosstat population of that age: a relative propensity to
#                  emigrate, on an arbitrary scale;
#   2. qbar(age) = q smoothed over neighbouring ages (5-year moving average);
#   3. rate(age) = TrEC cohort rate x qbar(age) / qbar(cohort), where
#                  qbar(cohort) is the average of qbar over the ages the
#                  cohort members actually had on 1 January 2022 (most were
#                  25, some 24 or 26). The curve is divided by its own level
#                  at the cohort's ages, so averaged over the cohort the
#                  rates equal the TrEC rate exactly, and at other ages they
#                  are higher or lower in the proportion OutRush shows;
#   4. emigrants(age) = rate(age) x Rosstat population(age);
#   5. total     = sum of emigrants(age) over ages 18-70.
# All of this is done by ONE function, total_from(), which is used for the
# point estimate, for every bootstrap replicate and for every robustness
# check, so the calculation cannot differ between them.
#
# Uncertainty. The total depends on two samples. For TrEC we use replicate
# weights from the rescaled bootstrap, which respects the way the sample was
# drawn; for OutRush we resample the respondents, who keep their weights.
# Each of 2,000
# replicates redoes the whole calculation; the 2.5th and 97.5th percentiles
# of the 2,000 totals form the 95% interval. (Section 6 explains each term.)
# The interval reflects sampling error only. It does not cover the possibility
# that the OutRush age distribution is biased; the robustness checks in
# section 7 look at that from several sides.
#
# What changed from the earlier version of this script, and why:
#   - The earlier interval for the total was too narrow. It resampled, within
#     each sampling zone, two units out of two with replacement. With only two
#     units per zone that naive bootstrap understates the variance by half
#     (cohort-rate SE 0.00182 against 0.00258 by the standard methods). The
#     rescaled bootstrap used now does not have this flaw. The row-level
#     bootstrap and the boot-package versions, which ignored the sampling
#     design altogether, are gone as well.
#   - The Rosstat counts included Crimea and Sevastopol, which were not part
#     of the 2011 sampling frame. They are now subtracted at every age. The
#     total with the two regions left in is still reported next to the main
#     estimate, with its own interval (section 6), for readers who want a
#     figure for the whole territory that Rosstat counts. It applies the
#     same rates by age to a larger population; the cohort rate itself says
#     nothing about the two regions.
#   - Destination countries for 2022-23 are now counted for exactly the
#     emigrants of the paper's outcome variable.
#   - 17 November 2026, at the author's decision: the main estimate counts
#     OutRush respondents with the OutRush team's weights (839,268 emigrants).
#     Until then it used the unweighted counts (740,169), and the weighted
#     total was one of the robustness checks; the two have changed places.
#     The other robustness checks (older ages, smoothing window, Crimea and
#     Sevastopol) now start from the weighted distribution, and the bootstrap
#     resamples respondents together with their weights.
#   - 18 November 2026, after an external code review:
#       * ages are aligned on 1 January 2022 (see above). Until then OutRush
#         ages of mid-2023 were divided by Rosstat counts of January 2022, a
#         year and a half apart, and the curve was tied to the single age of
#         27, although on the OutRush date most of the cohort was 26. The
#         former calculation is kept as a robustness check;
#       * an age at which OutRush has no respondents, inside the range of
#         ages it covers, counts as zero respondents (it used to be skipped
#         by the moving average, as if nothing were known about it);
#       * the total with Crimea and Sevastopol applies the main rates by age
#         to the larger population, as its description always said (the
#         code used to re-estimate the rates with the larger population);
#       * new sections: what the total would be under different assumptions
#         about panel members whose outcome is unknown (7b), the same
#         two-year measure applied to the pre-war years (9), and the dates
#         of the 2022 interviews (11);
#       * checks that compared results with the exact numbers of earlier
#         runs are replaced by checks that hold whatever the data: a
#         correction to the data must not be stopped as if it were an error.
#
# Steps, in order (the section numbers match the dividers below):
#    1. Set-up
#    2. The function total_from()
#    3. Population by age (Rosstat, without Crimea and Sevastopol)
#    4. OutRush age distribution (with the team's weights, raw, reweighted by sex)
#    5. TrEC cohort emigration rate (design-based)
#    6. Point estimate of the total and its bootstrap interval
#    7. Robustness of the total
#    8. Yearly emigration rates 2016-2023
#    9. Pre-war baseline and the excess over it
#   10. Destination countries
#   11. Return migration and panel attrition
#   12. Comparisons of scale with other emigration waves
#   13. Figures
#   14. Save results and session information
# ==============================================================================


# ---- 1. set-up ---------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)  # data manipulation and plotting
  library(survey)     # design-based estimation, replicate weights
  library(slider)     # slide_dbl(): moving averages
  library(readxl)     # read the Rosstat Excel file
  library(scales)     # number formatting in the figures
})

# why: the random-number seed is fixed so that the bootstrap gives exactly the
# same interval every time the script is run.
seed <- 20261115
n_replicates <- 2000

# why: in the yearly designs (section 8) a zone can be left with one of its
# two halves in a given subsample. "adjust" lets the survey package still
# compute a (conservative) variance instead of stopping with an error.
options(survey.lonely.psu = "adjust")

path_trec    <- "data_cleaned/df_migration_joined.csv"
path_outrush <- "data/df_summary_outrush.csv"
path_rosstat <- "data/Chisl_polvozr_01-01-2022_VPN-2020.xlsx"

ages_total <- 18:70   # the age range over which emigrants are summed

# The two dates between which ages have to be moved.
#   reference_date  the date of the Rosstat counts, on which all ages are
#                   aligned;
#   survey_date     the middle of the OutRush fieldwork (wave 3, May-July
#                   2023). OutRush age is taken to be age at the interview,
#                   which its documentation does not state.
reference_date <- as.Date("2022-01-01")
survey_date    <- as.Date("2023-06-15")

# How much younger was an OutRush respondent on the reference date? Someone
# aged a on 15 June 2023 had their last birthday between 16 June 2022 and 15
# June 2023.
#   - Birthday between 16 June and 31 December: they turned a in the second
#     half of 2022, so on 1 January 2022 they were a - 1.
#   - Birthday between 1 January and 15 June: they turned a in 2023 and
#     a - 1 during 2022, so on 1 January 2022 they were a - 2.
# With birthdays spread evenly over the year, the first group is 199 days out
# of 365 (54.5%). We do not have the respondents' birth dates, so each count
# is split between the two ages in these proportions.
share_one_year_younger <-
  as.numeric(as.Date("2022-12-31") - as.Date("2022-06-15")) / 365


# ---- 2. the function total_from() --------------------------------------------

#' Total number of emigrants aged 18-70 implied by a cohort rate, an age
#' distribution of emigrants and a population by age.
#'
#' @param rate        Emigration rate of the TrEC cohort (a proportion).
#' @param age_counts  Tibble with columns `age` and `n`: number of emigrant
#'   respondents (or a weighted equivalent) at each age AT THE INTERVIEW. An
#'   age between the youngest and the oldest in the table that is absent, or
#'   present with n = 0, counts as zero respondents. Ages outside that range
#'   are "no information" and are left out of the moving average.
#' @param population  Tibble with columns `age` and `n_rosstat`: the
#'   population from which the propensities by age are computed.
#' @param cohort_ages Tibble with columns `age` and `share` (summing to one):
#'   the ages of the TrEC cohort. The curve is scaled so that its average
#'   over these ages, weighted by `share`, equals `rate`. A single row
#'   (age = 27, share = 1) ties the curve to one age, as the script did
#'   until 18 November 2026.
#' @param to_reference If TRUE (the default), the ages in `age_counts` are
#'   moved from the interview to the reference date (see section 1), so that
#'   they match the population counts. `cohort_ages` must then hold ages on
#'   the reference date as well. If FALSE the ages are used as recorded.
#' @param shift       Years added to the ages in `age_counts` first of all
#'   (1 = emigrants were in fact a year older than the respondents).
#' @param window      Width of the centred moving average, in years (odd).
#' @param by_age      If TRUE, return the table by age instead of the total.
#' @param apply_to    Population to which the rates by age are applied
#'   (same columns as `population`). By default the population they were
#'   computed from; the total with Crimea and Sevastopol passes the larger
#'   population here and so uses exactly the main rates.
#' @return A single number (the total), or, with `by_age = TRUE`, a tibble
#'   with age, n_rosstat, n, q, qbar, emigration_rate, n_applied and
#'   n_emigrants for ages 18-70.
total_from <- function(rate, age_counts, population, cohort_ages,
                       to_reference = TRUE, shift = 0, window = 5,
                       by_age = FALSE, apply_to = population) {
  half <- (window - 1) / 2

  # Step 0a: one row for every age from the youngest to the oldest observed;
  # an age with nobody in it gets zero. why: the table is a count of
  # respondents, so an age that is missing from it had no respondents. Left
  # out, it would be skipped by the moving average, which would then average
  # its neighbours only and overstate the propensity around it.
  counts <- tibble(age = seq(min(age_counts$age), max(age_counts$age))) |>
    left_join(age_counts, by = "age") |>
    mutate(n = replace_na(n, 0), age = age + shift)

  # Step 0b: from age at the interview to age on the reference date. Each
  # count is split between "one year younger" and "two years younger" (see
  # section 1) and the pieces that land on the same age are added up.
  # why the youngest age is then dropped: it receives only the "two years
  # younger" part of the youngest respondents. The rest of the people of
  # that age were too young to be in the survey at all, so its count is
  # incomplete and is treated as "no information".
  if (to_reference) {
    counts <- bind_rows(
      counts |> transmute(age = age - 1, n = n * share_one_year_younger),
      counts |> transmute(age = age - 2, n = n * (1 - share_one_year_younger))
    ) |>
      summarise(n = sum(n), .by = age) |>
      filter(age > min(age))
  }

  d <- population |>
    left_join(counts, by = "age") |>
    arrange(age) |>
    mutate(
      # relative propensity to emigrate at each age (arbitrary scale)
      q = n / n_rosstat,
      # Moving average: each value is replaced by the mean of itself and its
      # `half` neighbours on either side. why: single-year counts are noisy
      # and people round their ages; averaging gives a steadier curve.
      # na.rm = TRUE skips ages without information; at the two ends of the
      # age range the window is simply shorter.
      qbar = slide_dbl(q, mean, na.rm = TRUE, .before = half, .after = half)
    )

  # The level of the curve at the ages of the cohort: the average of qbar
  # over those ages, weighted by the share of the cohort at each.
  qbar_cohort <- sum(cohort_ages$share * d$qbar[match(cohort_ages$age, d$age)])
  # Check: without a positive, finite level here every rate would be
  # undefined (or zero), and the sum below would hide it.
  stopifnot(abs(sum(cohort_ages$share) - 1) < 1e-8,
            is.finite(qbar_cohort), qbar_cohort > 0)

  d <- d |>
    mutate(emigration_rate = qbar / qbar_cohort * rate) |>
    left_join(apply_to |> rename(n_applied = n_rosstat), by = "age") |>
    mutate(n_emigrants = n_applied * emigration_rate) |>
    filter(age %in% ages_total)
  # Check: every age from 18 to 70 must have a rate. (The sum used to be
  # taken with na.rm = TRUE, which would have passed over a missing age.)
  stopifnot(all(is.finite(d$n_emigrants)))
  if (by_age) return(d)
  sum(d$n_emigrants)
}


# ---- 3. population by age (Rosstat) ------------------------------------------
# The first sheet of the Rosstat workbook holds both sexes, urban and rural
# together (the other eight sheets split by sex and by urban/rural). Each
# region is one row: its name in column 1, totals in columns 2-5 and the
# population aged 0, 1, ..., 100 in columns 6-106 (the last is "100 and over").
#
# why Crimea and Sevastopol are removed: the TrEC panel descends from the
# TIMSS 2011 sample of Russian schools, drawn before 2014. The two regions
# were outside that sampling frame, so the cohort rate does not describe
# them, and Rosstat's national row includes them.

rosstat_raw <- read_excel(path_rosstat, sheet = 1, col_names = FALSE,
                          .name_repair = "unique_quiet")
stopifnot(ncol(rosstat_raw) == 106)
region_labels <- str_squish(rosstat_raw[[1]])  # trims stray spaces around names

#' Population by single year of age (0-100) for the region whose label in
#' column 1 is exactly `label`. Stops unless exactly one row matches, so a
#' renamed or missing region cannot pass unnoticed.
region_by_age <- function(label) {
  row <- which(region_labels == label)
  if (length(row) != 1) {
    stop("Rosstat sheet: expected exactly one row labelled '", label,
         "', found ", length(row))
  }
  by_age <- as.numeric(unlist(rosstat_raw[row, 6:106]))
  # check that columns 6-106 really are all the ages: they must add up to the
  # region's total population in column 2
  stopifnot(sum(by_age) == as.numeric(rosstat_raw[[2]][row]))
  by_age
}

population_df <- tibble(
  age          = 0:100,
  n_national   = region_by_age("Российская Федерация"),
  n_crimea     = region_by_age("Республика Крым"),
  n_sevastopol = region_by_age("г. Севастополь")
) |>
  mutate(n_rosstat = n_national - n_crimea - n_sevastopol)

# The population with Crimea and Sevastopol left in (all of Rosstat's
# national row), as the earlier version of the script used it. It serves the
# alternative total that includes the two regions (sections 6 and 7).
population_old_df <- population_df |> transmute(age, n_rosstat = n_national)
population_df_slim <- population_df |> select(age, n_rosstat)

total_pop_18_70     <- sum(population_df$n_rosstat[population_df$age %in% ages_total])
total_pop_18_70_old <- sum(population_df$n_national[population_df$age %in% ages_total])
total_pop_all       <- sum(population_df$n_rosstat)
total_pop_all_old   <- sum(population_df$n_national)

stopifnot(total_pop_18_70 == 101794349, total_pop_all == 144501518)


# ---- 4. OutRush age distribution ---------------------------------------------
# The file has one row per combination of age and sex ("Женщина" = woman,
# "Мужчина" = man, NA = sex not recorded), with
#   N              number of respondents in the cell, and
#   weights_raked  the OutRush team's raked weight.
# What weights_raked is: a weight PER RESPONDENT in the cell, not a cell
# total. Its values are all close to 1/5,308 whatever the size of the cell
# (the correlation with N is about -0.07), and sum(weights_raked * N) over the
# file is 0.98, i.e. the weights are scaled to sum to about one over all
# respondents. The weighted number of respondents in a cell is therefore
# weights_raked * N. ("Raked" means the team adjusted the weights step by
# step until the weighted sample matched known margins.)

outrush_cells <- read_csv(path_outrush, show_col_types = FALSE)
stopifnot(all(c("age", "sex_bin", "N", "weights_raked") %in% names(outrush_cells)))
n_outrush <- sum(outrush_cells$N)

# What the weights adjust for (Kamalov et al. 2025): no list of all emigrants
# exists against which the sample could be weighted. The team instead treat
# one part of their own sample as the reference: the respondents recruited
# through social-media advertising in wave 4, whom they consider the most
# diverse. The weights make the rest of the sample resemble that group on
# age, sex, place of residence in Russia, education, experience of repression
# and time of emigration.

# (i) raw counts by age: a robustness check (they were the main input until
# 17 November 2026)
outrush_age <- outrush_cells |>
  summarise(n = sum(N), .by = age) |>
  arrange(age)

# (ii) weighted ("raked") counts by age: the main input. They are rescaled to
# add up to the number of respondents so that they can be read next to the
# raw counts; the rescaling has no effect on the total, which uses only the
# shape of the distribution.
outrush_age_raked <- outrush_cells |>
  summarise(n = sum(weights_raked * N), .by = age) |>
  mutate(n = n * n_outrush / sum(n)) |>
  arrange(age)

# Mean age of the OutRush respondents, without and with the team's weights.
# why: the paper compares it with the average ages reported by other surveys
# of emigrants (Krawatzek and Sasse 2024), as a rough check on whether the
# OutRush age distribution is out of line.
outrush_mean_age       <- weighted.mean(outrush_age$age, outrush_age$n)
outrush_mean_age_raked <- weighted.mean(outrush_age_raked$age, outrush_age_raked$n)

# (iii) counts reweighted by sex: built in section 5, once the sex split of
# the TrEC emigrants is known.


# ---- 5. TrEC cohort emigration rate ------------------------------------------
# Outcome: emigrant_2022_or_2023 = 1 if the respondent lived in Russia in 2021
# (wave 10) and was recorded abroad in 2022 or 2023; 0 if they stayed in
# Russia; NA if they were already abroad or their residence is unknown.
#
# Two samples are in play, and the counts differ (the numbers are those of
# the run of 18 November 2026; section 7b recomputes them):
#   - 90 panel members have outcome = 1 (out of 3,019 with a valid outcome);
#   - 83 of them answered wave 12 and so have the wave-12 weight; the other
#     seven were recorded abroad in 2022 and did not answer in 2023. The
#     weighted rate is estimated on wave-12 respondents (3,012 with a valid
#     outcome, 83 emigrants), because the weight that corrects for dropout is
#     defined for them only.
#
# The sampling design. The panel started as the Russian TIMSS 2011 sample:
# 210 schools in 42 regions. The data do not carry the true strata and school
# identifiers in a form suited to variance estimation; like every TIMSS file
# they carry the variables TIMSS constructs for that purpose:
#   JKZONE  "jackknife zone": schools paired in the order of the sampling
#           list, so the two schools (or groups of schools) in a zone are
#           similar; 63 zones;
#   JKREP   which half of the zone a student belongs to (0 or 1); 126
#           half-zones in all.
# Treating zones as strata and half-zones as the sampled units reproduces the
# variance of the real design; it is the standard TIMSS approach. They are not
# literal strata and schools.
#   jcompweight_norm12  composite longitudinal weight for wave 12 (selection
#           probability in 2011 times the adjustments for dropout up to 2023).

df_trec <- suppressWarnings(read_csv(path_trec, show_col_types = FALSE))
# why suppressWarnings: read_csv guesses a few open-text occupation columns
# to be logical and warns about 30 cells in them. Those columns are not used
# in this script; the columns that are used are read correctly.

df_trec_w12 <- df_trec |> filter(!is.na(jcompweight_norm12))

# svydesign() records how the sample was drawn so that standard errors allow
# for it. nest = TRUE: the half-zone codes 0/1 repeat in every zone.
design_w12 <- svydesign(
  id      = ~JKREP,
  strata  = ~JKZONE,
  weights = ~jcompweight_norm12,
  data    = df_trec_w12,
  nest    = TRUE
)

# The weighted proportion of emigrants. Its standard error is obtained by
# "linearisation" (Taylor series), the survey package's standard analytic
# method. na.rm = TRUE drops respondents whose outcome is NA.
rate_est <- svymean(~emigrant_2022_or_2023, design_w12, na.rm = TRUE)
trec_rate    <- as.numeric(coef(rate_est))
trec_rate_se <- as.numeric(SE(rate_est))

# 95% interval, computed on the logit scale. The rate p is transformed to
# log(p / (1 - p)), a symmetric interval is formed there from the linearised
# standard error and the t distribution, and its ends are transformed back to
# proportions. Degrees of freedom of the design = number of half-zones minus
# number of zones (126 - 63 = 63).
# why the logit scale: it is the method used for every other share in the
# project (the yearly rates in section 8 below and the shares of emigrants
# and stayers in descriptive_results_7.R), because an interval formed
# directly around a small share is symmetric when it should not be and can
# run below zero. Until 17 November 2026 this one interval was formed
# directly around the rate ("estimate +/- t x SE"), which gave 1.75 to 2.78
# per cent; the logit interval is about 0.05 percentage points higher at
# both ends. The estimate and its standard error are unchanged.
design_df <- degf(design_w12)
trec_rate_ci <- as.numeric(confint(
  svyciprop(~emigrant_2022_or_2023, design_w12, method = "logit",
            level = 0.95, df = design_df, na.rm = TRUE)))
# Check: the interval must contain the estimate it belongs to.
stopifnot(trec_rate_ci[1] < trec_rate, trec_rate < trec_rate_ci[2])

df_analytic_w12 <- df_trec_w12 |> filter(!is.na(emigrant_2022_or_2023))
n_zones      <- n_distinct(df_trec_w12$JKZONE)
n_half_zones <- nrow(distinct(df_trec_w12, JKZONE, JKREP))
unweighted_rate <- mean(df_analytic_w12$emigrant_2022_or_2023)

# --- the ages of the cohort ---
# The cohort is one school year, not one year of birth: most members were
# born in 1996, some in 1995 or 1997. Their exact dates of birth were
# recorded by TIMSS in 2011 (ITBIRTHD, ITBIRTHM, ITBIRTHY: day, month, year),
# so the age of each on any date is known.

#' Age in completed years on the date `on`, from day, month and year of
#' birth: the difference between the years, less one if the birthday has not
#' yet come round in the year of `on`.
age_on <- function(day, month, year, on) {
  on_month <- as.integer(format(on, "%m")); on_day <- as.integer(format(on, "%d"))
  before_birthday <- on_month < month | (on_month == month & on_day < day)
  as.integer(format(on, "%Y")) - year - as.integer(before_birthday)
}
df_analytic_w12 <- df_analytic_w12 |>
  mutate(age_reference = age_on(ITBIRTHD, ITBIRTHM, ITBIRTHY, reference_date),
         age_survey    = age_on(ITBIRTHD, ITBIRTHM, ITBIRTHY, survey_date))
# Check: every member of the analytic sample has a date of birth.
stopifnot(!anyNA(df_analytic_w12$age_reference), !anyNA(df_analytic_w12$age_survey))

#' Weighted distribution of ages: a tibble with `age` and `share`.
age_shares <- function(age, weight) {
  tibble(age = age, weight = weight) |>
    summarise(share = sum(weight), .by = age) |>
    mutate(share = share / sum(share)) |>
    arrange(age)
}
# The cohort's ages on 1 January 2022 (used by the main estimate) and at the
# time of the OutRush survey (used by one robustness check).
cohort_ages_reference <- age_shares(df_analytic_w12$age_reference,
                                    df_analytic_w12$jcompweight_norm12)
cohort_ages_survey    <- age_shares(df_analytic_w12$age_survey,
                                    df_analytic_w12$jcompweight_norm12)
cohort_mean_age_reference <- weighted.mean(df_analytic_w12$age_reference,
                                           df_analytic_w12$jcompweight_norm12)
cohort_mean_age_survey    <- weighted.mean(df_analytic_w12$age_survey,
                                           df_analytic_w12$jcompweight_norm12)
# The cohort tied to a single age, as in the former calculation.
single_age <- function(a) tibble(age = a, share = 1)

# Sex split of the TrEC emigrants (weighted), for the robustness check that
# reweights OutRush by sex. ITSEX is sex as recorded by TIMSS in 2011
# ("GIRL"/"BOY"), with no missing values.
trec_emigrants_w12 <- df_analytic_w12 |> filter(emigrant_2022_or_2023 == 1)
trec_share_women <- weighted.mean(trec_emigrants_w12$ITSEX == "GIRL",
                                  trec_emigrants_w12$jcompweight_norm12)

# (iii) OutRush reweighted by sex. Exactly what is done:
#   - take OutRush respondents aged 26-28 with a recorded sex and compute the
#     share of women among them (raw counts);
#   - compute one factor per sex = TrEC weighted share of that sex among the
#     2022-23 emigrants / OutRush share of that sex at ages 26-28;
#   - multiply the count in every OutRush cell of that sex, at ALL ages, by
#     its factor. Cells without a recorded sex keep a factor of 1.
# The idea: at the only ages where the two sources overlap, TrEC (a
# probability sample) tells us whether OutRush has too many women or men. If
# it over-represents one sex there, we assume it does so by the same
# proportion at every age, and correct the age distribution accordingly.
outrush_share_women_26_28 <- outrush_cells |>
  filter(age %in% 26:28, !is.na(sex_bin)) |>
  summarise(share = sum(N[sex_bin == "Женщина"]) / sum(N)) |>
  pull(share)

sex_factor_women <- trec_share_women / outrush_share_women_26_28
sex_factor_men   <- (1 - trec_share_women) / (1 - outrush_share_women_26_28)

outrush_age_sex <- outrush_cells |>
  mutate(factor = case_when(sex_bin == "Женщина" ~ sex_factor_women,
                            sex_bin == "Мужчина" ~ sex_factor_men,
                            TRUE                 ~ 1)) |>
  summarise(n = sum(N * factor), .by = age) |>
  arrange(age)


# ---- 6. point estimate and interval for the total ----------------------------

# The main estimate: OutRush respondents counted with the team's weights.
# (In the table by age, n_outrush is therefore the WEIGHTED number of
# respondents at each age, not a whole number.)
# Ages are those on 1 January 2022: the OutRush ages are moved to that date
# inside total_from(), and the curve is tied to the cohort's ages on it.
total_emigrants <- total_from(trec_rate, outrush_age_raked, population_df_slim,
                              cohort_ages_reference)
age_specific    <- total_from(trec_rate, outrush_age_raked, population_df_slim,
                              cohort_ages_reference, by_age = TRUE) |>
  select(age, n_rosstat, n_outrush = n, emigration_rate, n_emigrants)

# The same calculation with the unweighted counts: the main estimate until
# 17 November 2026, now a robustness check (section 7).
total_emigrants_unweighted <- total_from(trec_rate, outrush_age, population_df_slim,
                                         cohort_ages_reference)

# The total with Crimea and Sevastopol left in the population.
# What this number is: the same rates by age, estimated without the two
# regions, applied to a population that also holds them (`apply_to`). (The
# wording avoids "the rest of the country": in 2011, when the sample was
# drawn, Crimea and Sevastopol were part of Ukraine.) It is NOT an
# estimate of emigration from the two regions themselves: no member of the
# cohort was sampled there, so the data say nothing about how many of their
# residents left.
# (Until 18 November 2026 the larger population was also used to compute the
# propensities, which changed the rates slightly, by 85 people in the total;
# the description above was not what the code did.)
total_emigrants_old_pop <- total_from(trec_rate, outrush_age_raked, population_df_slim,
                                      cohort_ages_reference, apply_to = population_old_df)

# Checks that hold whatever the data: the totals are positive and finite, and
# the rates by age reproduce the cohort rate when averaged over the cohort's
# ages (that is what tying the curve to the cohort means).
rate_at_cohort_ages <- with(
  total_from(trec_rate, outrush_age_raked, population_df_slim,
             cohort_ages_reference, by_age = TRUE),
  sum(cohort_ages_reference$share *
        emigration_rate[match(cohort_ages_reference$age, age)]))
stopifnot(is.finite(total_emigrants), total_emigrants > 0,
          is.finite(total_emigrants_unweighted), total_emigrants_unweighted > 0,
          abs(rate_at_cohort_ages - trec_rate) < 1e-10)

# --- the interval ---
# The bootstrap in general: draw a new sample from the data with replacement,
# recompute the estimate, repeat many times; the spread of the recomputed
# estimates shows how much the estimate would vary from sample to sample.
#
# TrEC part: replicate weights from the rescaled bootstrap. A survey sample
# cannot be resampled row by row, because respondents were not drawn one by
# one: whole half-zones were. And with two half-zones per zone, drawing "two
# out of two with replacement" gives too little variation (this was the error
# in the earlier version). The rescaled bootstrap of Rao and Wu instead draws
# ONE of the two half-zones in each zone and doubles its weight; the other
# half-zone gets weight zero. Doing this independently in all 63 zones gives
# one "replicate": a full set of weights for the whole sample. Estimating the
# rate with each of 2,000 such sets of weights gives 2,000 replicate rates
# whose spread is a correct estimate of the sampling variance.
#
# why type = "subbootstrap" and not type = "bootstrap": in the survey package
# "subbootstrap" is the Rao-Wu version just described (n - 1 = 1 unit drawn
# per zone). type = "bootstrap" draws two units out of two with replacement
# and repairs the resulting shortfall only inside the package's own variance
# formula, by multiplying the variance by two. Its standard error is right,
# but its replicates themselves are spread too narrowly (their standard
# deviation is 0.0018, not 0.0026), so percentiles taken from them would
# repeat the error this rewrite removes. With "subbootstrap" the standard
# deviation of the replicates is itself the standard error, which is what a
# percentile interval needs. (This step takes two to three minutes.)
set.seed(seed)
design_rep <- as.svrepdesign(design_w12, type = "subbootstrap",
                             replicates = n_replicates)

# The replicate rates, computed for all replicates at once. W is a matrix
# with one row per respondent and one column per replicate; each column is a
# full set of weights. colSums(W * y) / colSums(W) is the weighted mean of
# the outcome under each set of weights.
has_outcome <- !is.na(df_trec_w12$emigrant_2022_or_2023)
W <- weights(design_rep, type = "analysis")[has_outcome, ]
y <- df_trec_w12$emigrant_2022_or_2023[has_outcome]
rate_replicates <- colSums(W * y) / colSums(W)

# Standard error of the cohort rate from the replicates, as the survey
# package computes it, to compare with linearisation.
trec_rate_se_replicate <- as.numeric(
  SE(svymean(~emigrant_2022_or_2023, design_rep, na.rm = TRUE)))

# Check: the methods must agree (within about 5%; the remaining difference
# is random noise from using a finite number of replicates). The plain
# standard deviation of the replicate rates is checked as well, because the
# percentile interval below relies on the replicates having the right spread.
stopifnot(abs(trec_rate_se_replicate / trec_rate_se - 1) < 0.05,
          abs(sd(rate_replicates) / trec_rate_se - 1) < 0.05)

# The cohort's ages on 1 January 2022 under each set of replicate weights:
# one tibble (age, share) per replicate. why: the ages to which the curve is
# tied are themselves estimated from the sample, so they are re-estimated in
# every replicate along with the rate. (They hardly vary: the cohort is one
# school year.)
ages_with_outcome <- age_on(df_trec_w12$ITBIRTHD, df_trec_w12$ITBIRTHM,
                            df_trec_w12$ITBIRTHY, reference_date)[has_outcome]
cohort_ages_replicates <- map(seq_len(n_replicates),
                              \(r) age_shares(ages_with_outcome, W[, r]))

# OutRush part: resample the respondents, who keep their weights. The file
# has one row per cell (a combination of age and sex) with the number of
# respondents in it and their weight. Drawing 5,308 respondents with
# replacement and counting how many fall in each cell is the same as one draw
# from a multinomial distribution with the observed shares of the cells as
# probabilities; rmultinom() makes all 2,000 draws at once (one row per cell,
# one column per replicate). The weighted number of respondents at an age in
# a resample is then the sum, over the cells of that age, of the resampled
# count times the cell's weight: rowsum() adds up the rows that share an age.
# Only ages that have respondents in the original data are in the table. An
# age with respondents originally but none in a resample has n = 0, and the
# ages with no respondents originally (68, 69, 72-76) are filled with zeros
# inside total_from(), exactly as in the point estimate.
# What this leaves out: the weights are taken as fixed. The OutRush team's
# raking is not repeated in each resample (we have neither the individual
# data nor the margins it used), and the file gives one weight per cell, so
# any variation of the weights within a cell is not reflected. The interval
# therefore covers the sampling of respondents, not the estimation of the
# weights.
# why independent of the TrEC draw: the two surveys are separate samples.
cell_resamples <- rmultinom(n_replicates, size = n_outrush,
                            prob = outrush_cells$N / n_outrush)
outrush_resamples <- rowsum(cell_resamples * outrush_cells$weights_raked,
                            group = outrush_cells$age)
# Check: rowsum() returns the ages in increasing order, the order of the
# table of weighted counts by age used for the point estimate.
stopifnot(identical(as.numeric(rownames(outrush_resamples)),
                    as.numeric(outrush_age_raked$age)))

# One total per replicate: replicate rate r and the cohort's ages under
# replicate weights r, paired with OutRush resample r.
total_replicates <- map_dbl(seq_len(n_replicates), function(r) {
  total_from(rate_replicates[r],
             tibble(age = outrush_age_raked$age, n = outrush_resamples[, r]),
             population_df_slim, cohort_ages_replicates[[r]])
})
stopifnot(all(is.finite(total_replicates)))

# Standard error = standard deviation of the replicate totals. Percentile
# interval = the range that holds the middle 95% of them. The point estimate
# itself is NOT the mean of the replicates; it is the calculation on the
# original data above.
total_se <- sd(total_replicates)
total_ci <- as.numeric(quantile(total_replicates, c(0.025, 0.975)))

# The interval of the total that includes Crimea and Sevastopol. Exactly the
# same 2,000 replicates are used (the same replicate rates paired with the
# same resampled OutRush ages); only the population changes. why the same
# replicates: the two totals then differ by the population alone, not by the
# luck of a second set of random draws.
total_replicates_old_pop <- map_dbl(seq_len(n_replicates), function(r) {
  total_from(rate_replicates[r],
             tibble(age = outrush_age_raked$age, n = outrush_resamples[, r]),
             population_df_slim, cohort_ages_replicates[[r]],
             apply_to = population_old_df)
})
total_se_old_pop <- sd(total_replicates_old_pop)
total_ci_old_pop <- as.numeric(quantile(total_replicates_old_pop, c(0.025, 0.975)))

# Check: adding the two regions can only raise the total, in the point
# estimate and in every replicate.
stopifnot(total_emigrants_old_pop > total_emigrants,
          all(total_replicates_old_pop > total_replicates))

# How much of the uncertainty comes from each source: the SE of the total if
# only the TrEC rate varied (the total is proportional to the rate, so no
# recalculation is needed) and if only the OutRush ages varied.
total_se_trec_only <- sd(total_emigrants * rate_replicates / trec_rate)
total_se_outrush_only <- sd(total_replicates / rate_replicates * trec_rate)

# Check: the total cannot be relatively more precise than the cohort rate it
# is proportional to (OutRush adds uncertainty, it cannot remove any).
stopifnot(total_se / total_emigrants >= sd(rate_replicates) / trec_rate,
          total_se / total_emigrants >= 0.95 * trec_rate_se / trec_rate)

# One row per quantity. The third row is the total with Crimea and Sevastopol
# left in the population (see the note above on what it does and does not
# mean).
method_total <- paste0("percentile interval, ", n_replicates,
                       " replicates: rescaled bootstrap (TrEC) x multinomial resample of respondents, counted with the OutRush team's weights (OutRush)")
emigrants_estimate <- tibble(
  quantity = c("cohort_rate", "total_emigrants", "total_emigrants_with_crimea"),
  estimate = c(trec_rate, total_emigrants, total_emigrants_old_pop),
  se       = c(trec_rate_se, total_se, total_se_old_pop),
  ci_lower = c(trec_rate_ci[1], total_ci[1], total_ci_old_pop[1]),
  ci_upper = c(trec_rate_ci[2], total_ci[2], total_ci_old_pop[2]),
  method   = c(
    "design-based (linearisation); interval on the logit scale, t distribution with the design's degrees of freedom",
    method_total,
    paste0(method_total, "; population with Crimea and Sevastopol")
  )
)


# ---- 7. robustness of the total ----------------------------------------------
# Point estimates of the total when one choice at a time is changed. They
# show how far the result depends on things the interval does not cover.
#   Population   Crimea and Sevastopol left in (its interval is in section 6).
#   Sex          Raw OutRush counts reweighted by sex alone, to match TrEC
#                (section 5): a second alternative to the team's weights.
#   Unweighted   Raw OutRush counts in place of the team's weights (the
#                main estimate until 17 November 2026).
#   Older        Every OutRush respondent made one, two or three years older
#                (the whole age distribution moved up; the ages of the TrEC
#                cohort stay as they are). why: OutRush recruits online,
#                through Telegram channels and social-media advertising, and
#                such samples usually have too few older people. If real
#                emigrants were older than OutRush respondents, these rows
#                show what the total would be. How it works: the curve of
#                propensities by age moves to the right, so the cohort now
#                sits lower on its rising side; because the curve is tied to
#                the TrEC rate at the cohort's ages, every older age gets a
#                higher rate and the total goes up.
#                A side effect at the youngest ages: OutRush starts at 18, so
#                after a shift of k years there are no respondents at the
#                youngest ages. The moving average fills these ages from
#                their older neighbours; total_from() stops if an age from
#                18 to 70 is left without a rate. Few people of these ages
#                emigrate, so the effect on the total is small.
#   Window       3-, 5- or 7-year moving average.
#   Alignment    How the ages of the three sources are matched (added 18
#                November 2026, when the main estimate moved to ages on
#                1 January 2022):
#                - "as recorded, cohort at 27": the former calculation.
#                  OutRush ages of mid-2023 are set against Rosstat ages of
#                  January 2022 unchanged, and the curve is tied to age 27;
#                - the same with the curve tied to 26 or to 28;
#                - "as recorded, cohort's ages in mid-2023": OutRush ages
#                  unchanged, the curve tied to the ages the cohort members
#                  actually had on the OutRush date (most were 26). This
#                  matches the cohort to OutRush but leaves both a year and
#                  a half away from the Rosstat counts.
#   Age share    The share of all emigrants who were 25 to 29 years old at
#                the interview, the ages around the cohort, made a fifth
#                larger or a fifth smaller than in OutRush. why: the total
#                is, in effect, the number of emigrants of about the
#                cohort's age divided by the share of all emigrants who are
#                of that age. That share comes from a convenience sample; if
#                it is too high the total is too low, and the reverse.

#' One row of the table of robustness checks.
sens_row <- function(check, specification, total, shift = 0, window = 5) {
  tibble(check = check, specification = specification, shift = shift,
         window = window, total = total)
}
#' The main calculation with some arguments changed (ages aligned on
#' 1 January 2022 unless `...` says otherwise).
alt_total <- function(counts = outrush_age_raked, ages = cohort_ages_reference, ...) {
  total_from(trec_rate, counts, population_df_slim, ages, ...)
}

older_grid <- map_dfr(1:3, \(s) sens_row(
  "OutRush ages",
  sprintf("OutRush respondents %d year%s older", s, if_else(s == 1, "", "s")),
  alt_total(shift = s), shift = s))

window_grid <- map_dfr(c(3, 7), \(w) sens_row(
  "Smoothing window", sprintf("%d-year moving average", w),
  alt_total(window = w), window = w))

alignment_grid <- bind_rows(
  sens_row("Alignment of ages", "Ages as recorded, cohort at age 27 (the former calculation)",
           alt_total(ages = single_age(27), to_reference = FALSE)),
  sens_row("Alignment of ages", "Ages as recorded, cohort at age 26",
           alt_total(ages = single_age(26), to_reference = FALSE)),
  sens_row("Alignment of ages", "Ages as recorded, cohort at age 28",
           alt_total(ages = single_age(28), to_reference = FALSE)),
  sens_row("Alignment of ages", "Ages as recorded, cohort at its ages in mid-2023",
           alt_total(ages = cohort_ages_survey, to_reference = FALSE)))

# The share of emigrants aged 25-29 at the interview, and counts in which it
# is a fifth larger or smaller. To change the share f of a band to k * f,
# its counts are multiplied by k * (1 - f) / (1 - k * f) and the others left
# as they are.
band <- 25:29
outrush_share_band <- with(outrush_age_raked, sum(n[age %in% band]) / sum(n))
rescale_band <- function(k) {
  factor <- k * (1 - outrush_share_band) / (1 - k * outrush_share_band)
  outrush_age_raked |> mutate(n = if_else(age %in% band, n * factor, n))
}
band_grid <- bind_rows(
  sens_row("Share of emigrants aged 25-29",
           "A fifth larger than among OutRush respondents",
           alt_total(counts = rescale_band(1.2))),
  sens_row("Share of emigrants aged 25-29",
           "A fifth smaller than among OutRush respondents",
           alt_total(counts = rescale_band(0.8))))

sensitivity <- bind_rows(
  sens_row("Main estimate",
           "OutRush counts with the team's weights, ages on 1 January 2022, 5-year moving average",
           total_emigrants),
  sens_row("Population", "Crimea and Sevastopol included", total_emigrants_old_pop),
  sens_row("OutRush weighting", "Unweighted OutRush counts", total_emigrants_unweighted),
  sens_row("OutRush weighting",
           "Unweighted counts, reweighted by sex to match TrEC emigrants at ages 26-28",
           alt_total(counts = outrush_age_sex)),
  older_grid,
  band_grid,
  alignment_grid,
  window_grid
) |>
  mutate(diff_from_main     = total - total_emigrants,
         pct_diff_from_main = 100 * (total / total_emigrants - 1)) |>
  select(check, specification, shift, window,
         total, diff_from_main, pct_diff_from_main)
stopifnot(all(is.finite(sensitivity$total)))

# The OutRush input in one table, for the report and the appendix.
outrush_by_age <- outrush_cells |>
  summarise(
    n_raw         = sum(N),
    n_women       = sum(N[sex_bin == "Женщина"], na.rm = TRUE),
    n_men         = sum(N[sex_bin == "Мужчина"], na.rm = TRUE),
    n_sex_missing = sum(N[is.na(sex_bin)]),
    .by = age
  ) |>
  left_join(outrush_age_raked |> rename(n_raked = n), by = "age") |>
  left_join(outrush_age_sex |> rename(n_sex_reweighted = n), by = "age") |>
  arrange(age)


# ---- 7b. panel members whose outcome is unknown ------------------------------
# The cohort rate is estimated on respondents whose residence in 2022-23 is
# known. A fifth of those who lived in Russia before the war dropped out
# before their outcome could be recorded. The wave-12 weight makes up for
# them only as far as dropout depends on what the TrEC team could put into
# the weight; if people who left the country were harder to keep in the
# panel, the rate is too low. Nothing in the data can settle this, so this
# section shows how much the answer would move under stated assumptions.
#
# Baseline: in Russia in 2021, or in 2020 if 2021 is missing (the rule of the
# outcome variable; see migration_data_construction_1.R).

baseline_loc <- coalesce(df_trec$location2021, df_trec$location2020)
in_russia_baseline <- baseline_loc %in% "Russia"
outcome_known <- !is.na(df_trec$emigrant_2022_or_2023)
# Check: the outcome is defined for baseline residents only.
stopifnot(all(in_russia_baseline[outcome_known]))

# Who the unknown are. By the definition of the outcome, none was recorded
# abroad in 2022 and none was interviewed in 2023; they differ in whether
# they were seen (in Russia) in 2022.
outcome_flow <- tibble(
  group = c("In Russia at baseline",
            "Outcome known",
            "Outcome known: emigrant",
            "Outcome known: emigrant without a wave-12 weight",
            "Outcome unknown",
            "Outcome unknown: in Russia in 2022, not interviewed in 2023",
            "Outcome unknown: interviewed in neither year"),
  n = c(sum(in_russia_baseline),
        sum(outcome_known),
        sum(df_trec$emigrant_2022_or_2023 %in% 1),
        sum(df_trec$emigrant_2022_or_2023 %in% 1 & is.na(df_trec$jcompweight_norm12)),
        sum(in_russia_baseline & !outcome_known),
        sum(in_russia_baseline & !outcome_known & df_trec$location2022 %in% "Russia"),
        sum(in_russia_baseline & !outcome_known & is.na(df_trec$location2022)))
)
stopifnot(outcome_flow$n[2] + outcome_flow$n[5] == outcome_flow$n[1],
          outcome_flow$n[6] + outcome_flow$n[7] == outcome_flow$n[5])

#' Weighted mean of a 0/1 vector over the rows in `rows`.
wmean <- function(x, w, rows) weighted.mean(x[rows], w[rows])

# (a) What if those with an unknown outcome emigrated at a different rate?
# For this the weight must not depend on having answered in 2022-23, so the
# calculation uses the WAVE-10 weight (kcompweight_norm), fixed in 2021,
# before anyone left, and respondents interviewed in Russia in wave 10 (no
# fallback to 2020, because the wave-10 weight exists only for them).
#   m      share of these respondents (by weight) whose outcome is unknown;
#   r      emigration rate among those whose outcome is known;
#   k      assumed ratio of the rate among the unknown to r;
#   rate   = r x (1 - m) + (k x r) x m.
# k = 1 says dropout was unrelated to emigration; k = 2, that people who
# dropped out were twice as likely to have left.
w10 <- df_trec$kcompweight_norm
at_risk_w10 <- df_trec$location2021 %in% "Russia" & !is.na(w10)
known_w10   <- at_risk_w10 & outcome_known
share_unknown_w10 <- 1 - sum(w10[known_w10]) / sum(w10[at_risk_w10])
rate_known_w10 <- wmean(df_trec$emigrant_2022_or_2023, w10, known_w10)

unknown_grid <- tibble(relative_rate = c(0.5, 1, 2, 3)) |>
  mutate(check = "Unknown outcomes (wave-10 weights)",
         specification = paste("Those with unknown outcomes emigrated at",
                               c("half the rate of the others", "the same rate as the others",
                                 "twice the rate of the others", "three times the rate of the others")),
         n = sum(known_w10),
         n_emigrants = sum(df_trec$emigrant_2022_or_2023[known_w10]),
         rate = rate_known_w10 * (1 - share_unknown_w10) +
           relative_rate * rate_known_w10 * share_unknown_w10) |>
  select(-relative_rate)

# (b) Other definitions of the cohort rate, all with the wave-12 weight.
w12 <- df_trec$jcompweight_norm12
analytic <- outcome_known & !is.na(w12)
abroad <- function(loc) !is.na(loc) & loc != "Russia"
#   strict baseline: in Russia in 2021 itself, without the fallback to 2020
strict <- analytic & df_trec$location2021 %in% "Russia"
#   abroad in 2023: those who had left in 2022 and returned do not count
abroad_2023 <- as.numeric(abroad(df_trec$location2023))

# (c) A rate built from the two years separately, which keeps the emigrants
# of 2022 who were not interviewed in 2023 (they have no wave-12 weight and
# are left out of the main rate):
#   h1 = share recorded abroad in 2022 among baseline residents interviewed
#        in 2022, with the wave-11 weight;
#   h2 = share recorded abroad in 2023 among those still in Russia in 2022
#        and interviewed in 2023, with the wave-12 weight;
#   rate = 1 - (1 - h1) x (1 - h2): the chance of being recorded abroad in
#   at least one of the two years.
w11 <- df_trec$jcompweight_norm11
year1 <- in_russia_baseline & !is.na(df_trec$location2022) & !is.na(w11)
year2 <- in_russia_baseline & df_trec$location2022 %in% "Russia" &
  !is.na(df_trec$location2023) & !is.na(w12)
h1 <- wmean(as.numeric(abroad(df_trec$location2022)), w11, year1)
h2 <- wmean(abroad_2023, w12, year2)

nonresponse_sensitivity <- bind_rows(
  tibble(check = "Main estimate",
         specification = "Known outcomes, wave-12 weight, baseline 2021 or 2020",
         n = sum(analytic), n_emigrants = sum(df_trec$emigrant_2022_or_2023[analytic]),
         rate = trec_rate),
  tibble(check = "Definition of the rate",
         specification = "Baseline 2021 only (no fallback to 2020)",
         n = sum(strict), n_emigrants = sum(df_trec$emigrant_2022_or_2023[strict]),
         rate = wmean(df_trec$emigrant_2022_or_2023, w12, strict)),
  tibble(check = "Definition of the rate",
         specification = "Abroad in 2023 (those who returned by 2023 not counted)",
         n = sum(analytic), n_emigrants = sum(abroad_2023[analytic]),
         rate = wmean(abroad_2023, w12, analytic)),
  tibble(check = "Definition of the rate",
         specification = "Two years separately (keeps emigrants of 2022 not interviewed in 2023)",
         n = sum(year1), n_emigrants = sum(abroad(df_trec$location2022)[year1]) +
           sum(abroad_2023[year2]),
         rate = 1 - (1 - h1) * (1 - h2)),
  unknown_grid
) |>
  # The total is proportional to the cohort rate, so each alternative rate
  # gives its total by simple proportion; the OutRush ages are unchanged.
  mutate(total = total_emigrants * rate / trec_rate,
         pct_diff_from_main = 100 * (rate / trec_rate - 1))
stopifnot(all(is.finite(nonresponse_sensitivity$rate)))

unknown_outcomes <- list(
  flow              = outcome_flow,
  share_unknown_w10 = share_unknown_w10,   # by wave-10 weight
  rate_known_w10    = rate_known_w10,
  n_at_risk_w10     = sum(at_risk_w10),
  n_known_w10       = sum(known_w10)
)


# ---- 8. yearly emigration rates, 2016-2023 -----------------------------------
# For each year Y an emigrant is someone recorded in Russia in year Y-1 and
# abroad in year Y. The denominator is everyone recorded in Russia in Y-1 and
# observed in Y, with the weight of the wave fielded in year Y.
# Intervals:
#   - unweighted: exact binomial (Clopper-Pearson) interval;
#   - weighted: design-based interval computed on the logit scale. The rate is
#     transformed to log(p / (1 - p)), a symmetric interval is formed there and
#     transformed back. why: these rates are close to zero, where an ordinary
#     "estimate +/- 2 SE" interval can run below zero; the logit interval
#     cannot, and is asymmetric as it should be.
# The yearly rates count events year by year; the main outcome compares 2021
# with 2022-23 as a whole. The two are close but not identical by definition.

year_config <- tribble(
  ~year, ~loc_prev,       ~loc_curr,       ~weight_var,
  2016,  "location2015",  "location2016",  "fcompweight",
  2017,  "location2016",  "location2017",  "Gcompweight",
  2018,  "location2017",  "location2018",  "hcompweight_norm",
  2019,  "location2018",  "location2019",  "icompweight_norm",
  2020,  "location2019",  "location2020",  "jcompweight_norm",
  2021,  "location2020",  "location2021",  "kcompweight_norm",
  2022,  "location2021",  "location2022",  "jcompweight_norm11",
  2023,  "location2022",  "location2023",  "jcompweight_norm12"
)

# pmap_dfr() takes each row of year_config, passes its four columns to the
# function and stacks the one-row results. Inside, .data[[loc_prev]] means
# "the column whose name is stored in loc_prev".
yearly_rates <- pmap_dfr(year_config, function(year, loc_prev, loc_curr, weight_var) {

  df_year <- df_trec |>
    filter(!is.na(.data[[loc_prev]]), !is.na(.data[[loc_curr]]),
           .data[[loc_prev]] == "Russia", !is.na(.data[[weight_var]])) |>
    mutate(emigrated = as.integer(.data[[loc_curr]] != "Russia"))

  n_total     <- nrow(df_year)
  n_emigrants <- sum(df_year$emigrated)
  unweighted_rate_y <- n_emigrants / n_total
  unweighted_ci <- binom.test(n_emigrants, n_total)$conf.int

  design_year <- svydesign(id = ~JKREP, strata = ~JKZONE,
                           weights = as.formula(paste0("~", weight_var)),
                           data = df_year, nest = TRUE)
  weighted_est <- svymean(~emigrated, design_year)
  weighted_ci  <- confint(svyciprop(~emigrated, design_year, method = "logit"))

  tibble(
    year                = year,
    n                   = n_total,
    n_emigrants         = n_emigrants,
    unweighted_rate     = unweighted_rate_y,
    unweighted_se       = sqrt(unweighted_rate_y * (1 - unweighted_rate_y) / n_total),
    unweighted_ci_lower = unweighted_ci[1],
    unweighted_ci_upper = unweighted_ci[2],
    weighted_rate       = as.numeric(coef(weighted_est)),
    weighted_se         = as.numeric(SE(weighted_est)),
    weighted_ci_lower   = weighted_ci[1],
    weighted_ci_upper   = weighted_ci[2]
  )
})


# ---- 9. pre-war baseline -----------------------------------------------------
# Some of the cohort would have left in 2022-23 without the war. The yearly
# rates of 2016-21 give the pre-war level: their average, doubled, is what
# two "ordinary" years would have produced. The excess of the 2022-23 cohort
# rate over that level is the part attributable to the period after February
# 2022. why doubled and not compounded: at rates of half a per cent the two
# differ only in the sixth decimal place.
# A caveat that belongs with these numbers: the cohort was 20-25 years old in
# 2016-21 and 26-27 in 2022-23, so the comparison is not at constant age.

prewar <- yearly_rates |> filter(year %in% 2016:2021)

# --- the same two-year measure before the war (added 18 November 2026) ---
# Doubling a yearly rate is not the same measure as the outcome of 2022-23.
# The outcome asks whether a person in Russia at a baseline wave (or the
# wave before, if the baseline is missing) was recorded abroad at EITHER of
# the next two waves, among those whose outcome is known, with the weight of
# the last wave. Here exactly that rule is applied to earlier years: for the
# window ending in year E the baseline is E-2 (fallback E-3) and the two
# waves are E-1 and E. Four windows fit before the war: 2017-18 to 2020-21.
# Two cautions belong with these numbers. The windows overlap (2018 is in
# two of them), so they are not four independent observations. And they are
# a comparison with earlier years, not an estimate of what would have
# happened in 2022-23 without the war: the cohort was younger then, and the
# pandemic closed borders in 2020-21.
loc_of <- function(y) df_trec[[paste0("location", y)]]
prewar_windows <- map_dfr(2018:2023, function(end) {
  base_loc <- coalesce(loc_of(end - 2), loc_of(end - 3))
  event    <- abroad(loc_of(end - 1)) | abroad(loc_of(end))
  wt       <- df_trec[[year_config$weight_var[year_config$year == end]]]
  # outcome known: recorded abroad in either year, or interviewed in the last
  rows <- base_loc %in% "Russia" & (event | !is.na(loc_of(end))) & !is.na(wt)
  tibble(window = sprintf("%d-%d", end - 1, end), last_year = end,
         n = sum(rows), n_emigrants = sum(event[rows]),
         weighted_rate = wmean(as.numeric(event), wt, rows))
})
# Check: the last window is the outcome of the paper and must give its rate.
stopifnot(abs(prewar_windows$weighted_rate[prewar_windows$last_year == 2023] - trec_rate) < 1e-12)
prewar_windows_before <- prewar_windows |> filter(last_year <= 2021)

baseline <- tibble(
  prewar_years                    = "2016-2021",
  prewar_yearly_rate_weighted     = mean(prewar$weighted_rate),
  prewar_yearly_rate_unweighted   = mean(prewar$unweighted_rate),
  prewar_two_year_rate_weighted   = 2 * mean(prewar$weighted_rate),
  cohort_rate_2022_23             = trec_rate,
  excess_rate                     = trec_rate - 2 * mean(prewar$weighted_rate),
  prewar_share_of_cohort_rate     = 2 * mean(prewar$weighted_rate) / trec_rate,
  ratio_cohort_to_prewar_two_year = trec_rate / (2 * mean(prewar$weighted_rate)),
  # the same two-year measure in the four pre-war windows
  prewar_window_rate_min          = min(prewar_windows_before$weighted_rate),
  prewar_window_rate_max          = max(prewar_windows_before$weighted_rate),
  prewar_window_rate_mean         = mean(prewar_windows_before$weighted_rate),
  prewar_window_share_of_cohort_rate = mean(prewar_windows_before$weighted_rate) / trec_rate
)


# ---- 10. destination countries -----------------------------------------------
# 2022-23: the first country in which each emigrant OF THE OUTCOME VARIABLE
# was recorded abroad: the 2022 country if they were abroad in 2022,
# otherwise the 2023 country. All panel members with outcome = 1 are
# counted (unweighted), including the six who did not answer wave 12, so the
# column sums to their number by construction, and this is checked.
#
# 2016-21: counted year by year, as in the yearly rates: in Russia in one
# year, abroad in the next; the country in the later year. These are EVENTS,
# not persons (someone who left, returned and left again is counted twice),
# and the definition differs from that of the 2022-23 column. Two versions:
#   n_2016_21_year_by_year           all panel members (86 events);
#   n_2016_21_year_by_year_w12resp   wave-12 respondents only (48 events), the
#                                    version produced by the former
#                                    emigration_context_19.R, which read only
#                                    the wave-12 respondents.
# Moves between foreign countries after the first are not tracked.

emigrants_outcome <- df_trec |>
  filter(emigrant_2022_or_2023 == 1) |>
  mutate(country = if_else(!is.na(location2022) & location2022 != "Russia",
                           location2022, location2023))
# Checks: every emigrant of the outcome has a first country abroad. (The
# number of emigrants itself is not checked against a fixed value: it
# changes when the coding of residence is corrected.)
stopifnot(nrow(emigrants_outcome) == sum(df_trec$emigrant_2022_or_2023 %in% 1),
          !anyNA(emigrants_outcome$country),
          !any(emigrants_outcome$country %in% "Russia"))

dest_2022_23 <- emigrants_outcome |> count(country, name = "n_2022_23_outcome")

#' Year-by-year first destinations 2016-21 in data frame `df`: one row per
#' country with the number of moves from Russia to that country.
count_prewar_destinations <- function(df, name) {
  map_dfr(2016:2021, function(y) {
    prev <- df[[paste0("location", y - 1)]]
    curr <- df[[paste0("location", y)]]
    tibble(country = curr[!is.na(prev) & prev == "Russia" &
                            !is.na(curr) & curr != "Russia"])
  }) |>
    count(country, name = name)
}

destinations <- dest_2022_23 |>
  full_join(count_prewar_destinations(df_trec, "n_2016_21_year_by_year"),
            by = "country") |>
  full_join(count_prewar_destinations(df_trec_w12, "n_2016_21_year_by_year_w12resp"),
            by = "country") |>
  mutate(across(-country, \(x) replace_na(x, 0L))) |>
  # why: ties are broken by the pre-war count and then alphabetically, so the
  # order of rows is the same on every run
  arrange(desc(n_2022_23_outcome), desc(n_2016_21_year_by_year), country) |>
  select(country, n_2016_21_year_by_year, n_2016_21_year_by_year_w12resp,
         n_2022_23_outcome)

# Emigrants without a named country: recorded as "Other", as a region
# ("Europe") or not at all.
n_dest_other   <- sum(emigrants_outcome$country %in% "Other")
n_dest_region  <- sum(emigrants_outcome$country %in% "Europe")
n_dest_missing <- sum(is.na(emigrants_outcome$country))
n_dest_unnamed <- n_dest_other + n_dest_region + n_dest_missing

stopifnot(sum(destinations$n_2022_23_outcome) == nrow(emigrants_outcome))

destinations_summary <- tibble(
  n_emigrants_2022_23        = nrow(emigrants_outcome),
  n_first_abroad_in_2022     = sum(!is.na(emigrants_outcome$location2022) &
                                     emigrants_outcome$location2022 != "Russia"),
  n_first_abroad_in_2023     = nrow(emigrants_outcome) - n_first_abroad_in_2022,
  n_without_named_country    = n_dest_unnamed,
  n_recorded_as_other        = n_dest_other,
  n_recorded_as_region       = n_dest_region,
  n_country_missing          = n_dest_missing,
  n_named_countries_2022_23  = n_distinct(setdiff(emigrants_outcome$country,
                                                  c("Other", "Europe", NA))),
  n_events_2016_21           = sum(destinations$n_2016_21_year_by_year),
  n_events_2016_21_w12resp   = sum(destinations$n_2016_21_year_by_year_w12resp)
)


# ---- 11. return migration and panel attrition --------------------------------
# Return migration (unweighted counts): of those who left in 2022 (in Russia
# in 2021, or in 2020 if 2021 is missing; abroad in 2022), how many were back
# in Russia in 2023, among those observed in 2023.
df_left_2022 <- df_trec |>
  filter(!is.na(location2022), location2022 != "Russia") |>
  filter((!is.na(location2021) & location2021 == "Russia") |
           (is.na(location2021) & !is.na(location2020) & location2020 == "Russia"))
df_left_2022_with_2023 <- df_left_2022 |> filter(!is.na(location2023))

return_migration <- tibble(
  n_left_2022           = nrow(df_left_2022),
  n_left_2022_with_2023 = nrow(df_left_2022_with_2023),
  n_returned            = sum(df_left_2022_with_2023$location2023 == "Russia"),
  return_rate           = n_returned / n_left_2022_with_2023
)

# --- dates of the 2022 interviews (added 18 November 2026) ---
# Wave 11 records the day each interview began; wave 12 holds no dates. The
# dates matter for reading the outcome. The mobilisation was announced on
# 21 September 2022. A respondent interviewed in Russia before that day who
# left afterwards is first recorded abroad a year later, at the 2023
# interview; and anyone recorded abroad at an interview before that day had
# left before the mobilisation.
mobilisation_date <- as.Date("2022-09-21")
interviewed_2022 <- !is.na(df_trec$interview_date_2022)
interview_2022 <- tibble(
  first_date            = min(df_trec$interview_date_2022, na.rm = TRUE),
  last_date             = max(df_trec$interview_date_2022, na.rm = TRUE),
  n_interviews          = sum(interviewed_2022),
  n_august              = sum(format(df_trec$interview_date_2022, "%m") == "08", na.rm = TRUE),
  n_before_mobilisation = sum(df_trec$interview_date_2022 < mobilisation_date, na.rm = TRUE),
  share_before_mobilisation = n_before_mobilisation / n_interviews,
  # emigrants of the outcome recorded abroad in 2022, and how many of them
  # were interviewed (already abroad) before the mobilisation
  n_abroad_2022         = nrow(df_left_2022),
  n_abroad_2022_before_mobilisation =
    sum(df_left_2022$interview_date_2022 < mobilisation_date)
)
# Check: everyone recorded abroad in 2022 has an interview date.
stopifnot(!anyNA(df_left_2022$interview_date_2022))

# Attrition: for each wave, the number of members of the original TIMSS 2011
# sample who took part, i.e. who have that wave's weight.
attrition <- tribble(
  ~wave, ~year,      ~weight_var,
  1,     "2011/12",  "acompweight",
  2,     "2013/14",  "bcompweight",
  3,     "2014",     "ccompweight",
  4,     "2015",     "ecompweight",
  5,     "2016",     "fcompweight",
  6,     "2017",     "Gcompweight",
  7,     "2018",     "hcompweight_norm",
  8,     "2019",     "icompweight_norm",
  9,     "2020",     "jcompweight_norm",
  10,    "2021",     "kcompweight_norm",
  11,    "2022",     "jcompweight_norm11",
  12,    "2023",     "jcompweight_norm12"
) |>
  mutate(n_responded   = map_int(weight_var, \(v) sum(!is.na(df_trec[[v]]))),
         n_total       = nrow(df_trec),
         response_rate = n_responded / n_total)


# ---- 12. comparisons of scale ------------------------------------------------
# The estimated number of emigrants set against the population and against
# other emigration waves. Inputs are of three kinds:
#   (a) computed here: the estimate and the Rosstat population (now without
#       Crimea and Sevastopol);
#   (b) numbers of emigrants from the literature cited in the paper (the
#       citation key is recorded in the output);
#   (c) two population denominators: the Russian Empire in 1913, from
#       Markevich and Harrison (2011), and Cuba in 1960, which the cited
#       source does not give (flagged in `note`).
# For Venezuela and Iran the shares are quoted from the sources and nothing
# is computed. All of these are rough orders of magnitude.

# why 1913 and not the Soviet census of 1926 (used until November 2026): the
# emigrants of 1918-22 left the population that existed BEFORE the revolution
# and the Civil War. The 1926 census counts the people who remained, after
# the emigration and after some 13 million excess deaths, and on a smaller
# territory. The only census of the Empire was taken in 1897, too early to
# serve. The figure used is the official estimate for the start of 1913
# (about 159 million without Poland and Finland), corrected by Markevich and
# Harrison (2011, following Sifman) for people counted twice after moving
# within the country: 150 million. About 133 million of them lived on the
# territory of the later Soviet Union; with that denominator the shares would
# be about an eighth higher.
pop_empire_1913 <- 150.0e6  # Russian Empire without Poland and Finland, start of 1913
pop_cuba_1960 <- 7.1e6      # UN World Population Prospects 2024, Cuba, 1960

scale_comparisons <- tribble(
  ~case, ~period, ~emigrants_low, ~emigrants_high, ~population,
  ~source_emigrants, ~source_population, ~note,

  "Russia, adults aged 18-70", "2022-23", total_emigrants, total_emigrants,
  total_pop_18_70, "this study (emigrants_estimate_6.R)",
  "Rosstat, 1 January 2022, ages 18-70, excluding Crimea and Sevastopol",
  "Estimated emigrants as a share of the population at risk",

  "Russia, whole population", "2022-23", total_emigrants, total_emigrants,
  total_pop_all, "this study (emigrants_estimate_6.R)",
  "Rosstat, 1 January 2022, all ages, excluding Crimea and Sevastopol",
  "Numerator counts adults only, so the share is a lower bound",

  "Russia, post-revolutionary emigration", "1918-22", 1.5e6, 3.0e6,
  pop_empire_1913, "polyan2005",
  "Markevich and Harrison (2011): Russian Empire without Poland and Finland, start of 1913, corrected official estimate",
  "Emigrants came from the whole former Empire; about 133 million lived on the later Soviet territory",

  # why: Pedraza-Bailey gives over 750,000 refugees admitted to the United
  # States in 1960-76 and 125,000 more in 1980, 'close to a million' in all
  "Cuba, emigration to the United States", "1960-80", 750000 + 125000, 1.0e6,
  pop_cuba_1960, "pedraza-baileyCubasExilesPortrait1985",
  "UN World Population Prospects 2024 (Cuba, 1960)",
  "Denominator is not from a source in the paper's bibliography"
) |>
  mutate(share_low  = emigrants_low  / population,
         share_high = emigrants_high / population) |>
  select(case, period, emigrants_low, emigrants_high, population,
         share_low, share_high, source_emigrants, source_population, note) |>
  bind_rows(tribble(
    ~case, ~period, ~emigrants_low, ~emigrants_high, ~population,
    ~share_low, ~share_high, ~source_emigrants, ~source_population, ~note,

    # García Arias (2024): 6.1 million had left according to the R4V platform,
    # 'more than 20 percent of the estimated national population'
    "Venezuela", "2014-24", 6.1e6, 6.1e6, NA, 0.20, 0.20,
    "garciaariasDemographyCrisisDrivenOutflows2024",
    "garciaariasDemographyCrisisDrivenOutflows2024",
    "Share quoted from the source ('more than 20 percent'), not computed",

    # Azadi et al. (2020): the stock of Iranian-born emigrants rose from about
    # 0.5 million before 1979 to 3.1 million in 2019, 3.8 per cent of the population
    "Iran, emigrant stock", "2019", 3.1e6, 3.1e6, NA, 0.038, 0.038,
    "azadiMigrationBrainDrain2020", "azadiMigrationBrainDrain2020",
    "A stock of emigrants, not a flow; share quoted from the source"
  ))


# ---- 13. figures -------------------------------------------------------------
# Each figure is saved to graphs/ at 300 dpi and copied to paper/figures/
# under the name the paper uses. The report shows the same files.

blue <- "#2c5f8a"
red  <- "#b5403a"

#' Save a plot as JPEG in graphs/ and copy it to paper/figures/.
save_figure <- function(plot, graphs_name, paper_name, width, height) {
  ggsave(file.path("graphs", graphs_name), plot,
         width = width, height = height, dpi = 300)
  # invisible(): file.copy() returns TRUE, which need not be printed
  invisible(file.copy(file.path("graphs", graphs_name),
                      file.path("paper", "figures", paper_name), overwrite = TRUE))
}

# --- Figure: panel attrition ---
# The original TIMSS sample is added as "wave 0" (100% by definition).
attrition_plot_df <- attrition |>
  bind_rows(tibble(wave = 0, year = "2011", n_total = nrow(df_trec),
                   n_responded = nrow(df_trec), response_rate = 1)) |>
  arrange(wave) |>
  mutate(
    wave_label = if_else(wave == 0, "TIMSS\n2011", paste0("W", wave, "\n", year)),
    # why: waves 1 and 4 are low points reached by a steep fall, so a label
    # above the point would sit on the line; there it goes below the point.
    label_vjust = if_else(wave %in% c(1, 4), 2.0, -1.1)
  )

p_attrition <- ggplot(attrition_plot_df, aes(x = wave, y = response_rate)) +
  geom_line(colour = blue, linewidth = 0.8) +
  geom_point(colour = blue, size = 2) +
  geom_text(aes(label = comma(n_responded), vjust = label_vjust),
            size = 2.9, colour = "grey25") +
  scale_y_continuous(labels = label_percent(), breaks = seq(0, 1, 0.25),
                     limits = c(0, 1.08), expand = expansion(mult = c(0, 0.02))) +
  scale_x_continuous(breaks = attrition_plot_df$wave,
                     labels = attrition_plot_df$wave_label,
                     expand = expansion(add = 0.5)) +
  labs(x = "Wave and year of fieldwork", y = "Response rate") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 8.5, lineheight = 0.95))

save_figure(p_attrition, "panel_attrition.jpg", "panel_attrition.jpg", 8, 4.5)

# --- Figure: yearly emigration rates with 95% intervals ---
yearly_plot_df <- bind_rows(
  yearly_rates |> transmute(year, type = "Unweighted", rate = unweighted_rate,
                            lower = unweighted_ci_lower, upper = unweighted_ci_upper),
  yearly_rates |> transmute(year, type = "Weighted", rate = weighted_rate,
                            lower = weighted_ci_lower, upper = weighted_ci_upper)
)

# why position_dodge: the two series are shifted slightly apart so that their
# interval bars can both be seen.
dodge <- position_dodge(width = 0.3)
p_yearly <- ggplot(yearly_plot_df,
                   aes(x = year, y = rate, colour = type, shape = type)) +
  geom_line(linewidth = 0.7, position = dodge) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.18, linewidth = 0.45,
                position = dodge) +
  geom_point(size = 2.2, position = dodge) +
  scale_colour_manual(values = c("Unweighted" = blue, "Weighted" = red)) +
  scale_shape_manual(values = c("Unweighted" = 16, "Weighted" = 17)) +
  scale_x_continuous(breaks = 2016:2023) +
  scale_y_continuous(labels = label_percent(accuracy = 0.1),
                     limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Year", y = "Emigration rate", colour = NULL, shape = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), legend.position = "top")

save_figure(p_yearly, "yearly_rates.jpg", "yearly_rates.jpg", 8, 4.5)

# --- Figure: estimated rate and number of emigrants by age ---
# Two quantities share one panel: the rate (line, left axis, per cent) and the
# number of emigrants (bars, right axis). ggplot draws everything on the left
# axis, so the counts are multiplied by scale_factor to bring the tallest bar
# to the height of the highest rate; the right axis undoes the multiplication.
max_rate_pct <- max(age_specific$emigration_rate * 100)
scale_factor <- max_rate_pct / max(age_specific$n_emigrants)
cohort_modal_age <- cohort_ages_reference$age[which.max(cohort_ages_reference$share)]

p_age <- ggplot(age_specific, aes(x = age)) +
  geom_col(aes(y = n_emigrants * scale_factor),
           fill = blue, alpha = 0.3, width = 0.7) +
  geom_line(aes(y = emigration_rate * 100), linewidth = 0.8, colour = blue) +
  geom_point(aes(y = emigration_rate * 100), size = 1.2, colour = blue) +
  # why the label sits above the plotted data: anywhere lower it would cover
  # bars or the line. The dashed line stops at the label.
  # The dashed line marks the age most cohort members had on 1 January 2022.
  # (The curve is tied to all the cohort's ages, not to this one alone, so
  # the rate at the line is close to the cohort rate but not exactly it.)
  annotate("segment", x = cohort_modal_age, xend = cohort_modal_age,
           y = 0, yend = max_rate_pct * 1.025,
           linetype = "dashed", colour = "grey45", linewidth = 0.4) +
  annotate("text", x = cohort_modal_age, y = max_rate_pct * 1.055,
           label = sprintf("TrEC cohort (mostly aged %d)", cohort_modal_age),
           size = 3.1, colour = "grey30") +
  scale_x_continuous(breaks = seq(20, 70, by = 5)) +
  scale_y_continuous(
    name = "Estimated emigration rate",
    labels = label_number(suffix = "%", accuracy = 0.1),
    limits = c(0, max_rate_pct * 1.16), expand = expansion(mult = c(0, 0)),
    sec.axis = sec_axis(~ . / scale_factor,
                        name = "Estimated number of emigrants", labels = comma)
  ) +
  labs(x = "Age on 1 January 2022") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        axis.title.y.left = element_text(colour = blue),
        axis.title.y.right = element_text(colour = "#7a9cba"))

save_figure(p_age, "emigration_age_specific.jpg", "age_specific.jpg", 9, 5)
ggsave("graphs/emigration_age_specific.pdf", p_age, width = 9, height = 5)


# ---- 14. save results and session information --------------------------------
# CSV files for the tables of the paper and the report. Columns:
#   emigrants_estimate.csv        quantity, estimate, se, ci_lower, ci_upper, method
#   emigrants_sensitivity.csv     check, specification, shift, window,
#                                 total, diff_from_main, pct_diff_from_main
#   emigrants_by_age.csv          age, n_rosstat, n_outrush (weighted number
#                                 of respondents), emigration_rate,
#                                 n_emigrants
#   yearly_emigration_rates.csv   year, n, n_emigrants, unweighted_rate,
#                                 unweighted_se, unweighted_ci_lower,
#                                 unweighted_ci_upper, weighted_rate,
#                                 weighted_se, weighted_ci_lower, weighted_ci_upper
#   prewar_baseline.csv           one row: prewar_years,
#                                 prewar_yearly_rate_weighted,
#                                 prewar_yearly_rate_unweighted,
#                                 prewar_two_year_rate_weighted,
#                                 cohort_rate_2022_23, excess_rate,
#                                 prewar_share_of_cohort_rate,
#                                 ratio_cohort_to_prewar_two_year
#   outrush_age_counts.csv        age, n_raw, n_women, n_men, n_sex_missing,
#                                 n_raked, n_sex_reweighted
#   first_destinations.csv        country, n_2016_21_year_by_year,
#                                 n_2016_21_year_by_year_w12resp, n_2022_23_outcome
#   emigration_scale_comparisons.csv   case, period, emigrants_low,
#                                 emigrants_high, population, share_low,
#                                 share_high, source_emigrants,
#                                 source_population, note

write_csv(emigrants_estimate, "results/emigrants_estimate.csv")
write_csv(sensitivity,        "results/emigrants_sensitivity.csv")
write_csv(age_specific,       "results/emigrants_by_age.csv")
write_csv(yearly_rates,       "results/yearly_emigration_rates.csv")
write_csv(baseline,           "results/prewar_baseline.csv")
#   prewar_two_year_windows.csv   window, last_year, n, n_emigrants, weighted_rate
#   emigrants_nonresponse_sensitivity.csv   check, specification, n,
#                                 n_emigrants, rate, total, pct_diff_from_main
#   outcome_flow.csv              group, n
#   interview_dates_2022.csv      one row: first and last date, number of
#                                 interviews, how many before the mobilisation
write_csv(prewar_windows,          "results/prewar_two_year_windows.csv")
write_csv(nonresponse_sensitivity, "results/emigrants_nonresponse_sensitivity.csv")
write_csv(outcome_flow,            "results/outcome_flow.csv")
write_csv(interview_2022,          "results/interview_dates_2022.csv")
write_csv(outrush_by_age,     "results/outrush_age_counts.csv")
write_csv(destinations,       "results/first_destinations.csv")
write_csv(scale_comparisons,  "results/emigration_scale_comparisons.csv")

# One R list with everything, for the report. It holds aggregate results
# only: no TrEC rows and no OutRush respondents.
report_results <- list(
  # sample sizes and design
  n_trec_w12            = nrow(df_trec_w12),        # wave-12 respondents
  n_analytic            = nrow(df_analytic_w12),    # of whom with a valid outcome
  n_emigrants_w12       = nrow(trec_emigrants_w12), # emigrants among them
  n_outcome_valid_all   = sum(!is.na(df_trec$emigrant_2022_or_2023)),  # all with an outcome
  n_emigrants_outcome   = nrow(emigrants_outcome),                      # emigrants among them
  n_zones               = n_zones,
  n_half_zones          = n_half_zones,
  design_df             = design_df,
  n_outrush             = n_outrush,
  outrush_mean_age       = outrush_mean_age,        # unweighted
  outrush_mean_age_raked = outrush_mean_age_raked,  # with the team's raked weights

  # population (Rosstat, 1 January 2022)
  total_pop_18_70       = total_pop_18_70,       # without Crimea and Sevastopol
  total_pop_all         = total_pop_all,
  total_pop_18_70_old   = total_pop_18_70_old,   # with them (earlier version)
  total_pop_all_old     = total_pop_all_old,
  population            = population_df,

  # cohort rate
  unweighted_rate       = unweighted_rate,
  weighted_rate         = trec_rate,
  weighted_se           = trec_rate_se,            # linearisation
  weighted_se_replicate = trec_rate_se_replicate,  # rescaled bootstrap
  weighted_ci_lower     = trec_rate_ci[1],
  weighted_ci_upper     = trec_rate_ci[2],

  # total
  total_emigrants         = total_emigrants,
  total_se                = total_se,
  total_ci_lower          = total_ci[1],
  total_ci_upper          = total_ci[2],
  total_se_trec_only      = total_se_trec_only,
  total_se_outrush_only   = total_se_outrush_only,
  # the total with Crimea and Sevastopol left in the population
  total_emigrants_old_pop = total_emigrants_old_pop,
  total_se_old_pop        = total_se_old_pop,
  total_ci_lower_old_pop  = total_ci_old_pop[1],
  total_ci_upper_old_pop  = total_ci_old_pop[2],
  n_replicates            = n_replicates,
  seed                    = seed,
  replicate_totals        = total_replicates,
  replicate_rates         = unname(rate_replicates),
  estimate_table          = emigrants_estimate,
  age_specific            = age_specific,

  # alignment of ages on 1 January 2022
  reference_date            = reference_date,
  survey_date               = survey_date,
  share_one_year_younger    = share_one_year_younger,
  cohort_ages_reference     = cohort_ages_reference,   # the cohort's ages on 1 January 2022
  cohort_ages_survey        = cohort_ages_survey,      # and in mid-June 2023
  cohort_mean_age_reference = cohort_mean_age_reference,
  cohort_mean_age_survey    = cohort_mean_age_survey,
  outrush_share_25_29       = outrush_share_band,      # weighted, ages at the interview

  # unknown outcomes, pre-war windows, interview dates
  unknown_outcomes        = unknown_outcomes,
  nonresponse_sensitivity = nonresponse_sensitivity,
  prewar_windows          = prewar_windows,
  interview_2022          = interview_2022,

  # robustness and inputs
  sensitivity           = sensitivity,
  outrush_by_age        = outrush_by_age,
  sex_reweighting       = tibble(
    trec_share_women_emigrants = trec_share_women,
    outrush_share_women_26_28  = outrush_share_women_26_28,
    factor_women               = sex_factor_women,
    factor_men                 = sex_factor_men
  ),

  # descriptive results
  yearly_rates          = yearly_rates,
  baseline              = baseline,
  destinations          = destinations,
  destinations_summary  = destinations_summary,
  return_migration      = return_migration,
  attrition             = attrition,
  scale_comparisons     = scale_comparisons
)
saveRDS(report_results, "results/emigrants_report_results.rds")

# R and package versions, so the run can be reproduced.
writeLines(c(paste("emigrants_estimate_6.R, run on", format(Sys.time(), "%Y-%m-%d %H:%M")),
             "", capture.output(sessionInfo())),
           "results/session_info_script6.txt")

# ---- console summary ----
cat(sprintf("\nCohort rate: %.4f (SE %.5f linearisation, %.5f replicate weights); 95%% CI [%.4f, %.4f]\n",
            trec_rate, trec_rate_se, trec_rate_se_replicate,
            trec_rate_ci[1], trec_rate_ci[2]))
cat(sprintf("Total emigrants 18-70: %s (SE %s; 95%% interval %s to %s)\n",
            comma(round(total_emigrants)), comma(round(total_se)),
            comma(round(total_ci[1])), comma(round(total_ci[2]))))
cat(sprintf("  SE if only TrEC varied: %s; if only OutRush varied: %s\n",
            comma(round(total_se_trec_only)), comma(round(total_se_outrush_only))))
cat(sprintf("  With Crimea and Sevastopol in the population: %s (95%% interval %s to %s)\n\n",
            comma(round(total_emigrants_old_pop)),
            comma(round(total_ci_old_pop[1])), comma(round(total_ci_old_pop[2]))))
print(sensitivity |> mutate(total = round(total), diff_from_main = round(diff_from_main),
                            pct_diff_from_main = round(pct_diff_from_main, 1)),
      n = Inf, width = Inf)
print(baseline, width = Inf)
print(yearly_rates, width = Inf)
print(destinations, n = Inf)
print(destinations_summary, width = Inf)
print(return_migration)
