# Merging migration trajectories data with the socio-demographic data
# 24 Jan 2025
# AB
#
# Reads the migration history file produced by migration_data_construction_1.R
# and joins it with:
#   - TIMSS 2011 (achievement scores, survey weights, student background)
#   - PISA 2012 (achievement scores, parental occupation/education)
#   - TrEC panel waves 1–12 (demographics, education, employment, attitudes)
#
# The join strategy follows the sampling frame:
#   - full_join with TIMSS keeps all TIMSS students (the original sample)
#   - left_join for everything else preserves that full set of rows
#
# Output: data_cleaned/df_migration_joined.csv
#
# ===========================================================================
# GUIDE FOR READERS
# ===========================================================================
# Script 1 produced a small file: who lived where, and who emigrated. This
# script attaches everything else we know about each respondent, so that
# later scripts can ask "what kind of people left?". The information comes
# from three different studies that share the same student ID (idstud):
#
#   TIMSS 2011 : the international maths/science test taken in 8th grade.
#                The TrEC panel was drawn from this sample, so TIMSS also
#                supplies the sampling-design variables (strata JKZONE,
#                schools JKREP) needed for correct standard errors.
#   PISA 2012  : a second international test, taken a year later by most of
#                the same students; adds reading scores and parents'
#                occupations.
#   TrEC waves 1-12 : the follow-up panel surveys (2011-2023): family
#                background, school-leaving exams, university, army service,
#                jobs, income, attitudes, emigration intentions.
#
# The script has the same pattern for every source:
#   (a) read the SPSS file;
#   (b) select() the handful of variables we need;
#   (c) rename() cryptic question codes (e.g. kQ129) into readable names
#       (emigration_readiness_wave10). The suffix _waveN records which
#       wave a variable comes from, which matters because the same question
#       is often asked in several waves;
#   (d) occasionally recode a variable (e.g. Russian labels -> English).
# Then all the pieces are merged into one wide table (one row per person)
# and saved. Most substantive recoding is left to variable_recoding_5.R;
# this script mainly collects variables.
#
# Every wave also contributes its longitudinal weight (acompweight,
# bcompweight, ..., jcompweight_norm12). These are carried along so any
# wave's weight is available later; the main analyses use
# jcompweight_norm12 (the wave-12 weight).
# ===========================================================================

# foreign::read.spss() reads SPSS files, turning value labels into factors.
# tidyverse supplies the data-manipulation verbs used throughout.
library(foreign)
library(tidyverse)

# Years of waves
# TIMSS: 2011
# PISA: 2012
# wave 1: late 2011 / early 2012
# wave 2: later 2013 / early 2014
# wave 3: spring 2014
# wave 4: spring to autumn 2015
# wave 5: summer / autumn 2016
# wave 6: autumn 2017
# wave 7: autumn 2018
# wave 8: autumn 2019
# wave 9: summer 2020
# wave 10: summer / autumn 2021
# wave 11: 2022
# wave 12: 2023

# Clear the workspace so that only objects created below are used.
rm(list = ls())

# The output of script 1: locations 2015-2023 and the emigration outcomes.
df_migration_history_4_to_12 <- read_csv("data_cleaned/df_migration_history_4_to_12.csv")

#############################################################################

# Merge with TIMSS data first: this is a complete sample

# TIMSS data

# bcgrusm5.sav: school background file
# bsarusm5.sav: student achievement file
# bsgrusm5.sav: student background file

timss.df.school <- read.spss("data/timss2011/T11_G8_SPSSData_pt3/bcgrusm5.sav", to.data.frame = TRUE)

timss.df.student.achievement <- read.spss("data/timss2011/T11_G8_SPSSData_pt3/bsarusm5.sav", to.data.frame = TRUE)

# What are "plausible values"? TIMSS does not give each student one test
# score. Each student answered only part of the test, so their true ability
# is uncertain. TIMSS therefore draws five possible scores from the
# distribution of likely abilities for each student ("plausible values",
# PV). Analysts are meant to use all five (or at least their average)
# rather than pick one. Later scripts average them.
#
# IDSTUD
# IDSCHOOL
# BSMMAT01: maths score plausible values
# BSMMAT02
# BSMMAT03
# BSMMAT04
# BSMMAT05
# BSSSCI01: science score plausible values
# BSSSCI02
# BSSSCI03
# BSSSCI04
# BSSSCI05

# Weight coefficients and design variables:
# TOTWGT Total student weight—sums to the national population
# HOUWGT Student house weight—sums to the national student sample size
# JKZONE The sampling zone, or stratum, to which the student's school is
# assigned
# JKREP The sampling replicate, or primary sampling unit, to which the
# student's school is assigned
# IDSTRATE
# IDSTARTI

# Keep achievement plausible values (5 each for maths and science), survey weights,
# and sampling design variables (JKZONE/JKREP) needed for the jackknife variance
# estimation. IDSTUD is lowercased to idstud to match the TrEC panel key.
# (Joins need the key column to have exactly the same name in both tables.)
# IDSCHOOL is renamed IDSCHOOL_timss so it cannot be confused with the PISA
# school ID added later.
timss.df.student.achievement_clean <- timss.df.student.achievement |>
  select(IDSTUD, IDSCHOOL, BSMMAT01,BSMMAT02, BSMMAT03, BSMMAT04, BSMMAT05,
         BSSSCI01, BSSSCI02, BSSSCI03, BSSSCI04, BSSSCI05,
         TOTWGT, HOUWGT, JKZONE, JKREP, IDSTRATE, IDSTRATI) |>
  rename(idstud = IDSTUD) |>
  rename(IDSCHOOL_timss = IDSCHOOL)

# student background file

timss.df.student.background <- read.spss("data/timss2011/T11_G8_SPSSData_pt3/bsgrusm5.sav", to.data.frame = TRUE)

# ITBIRTHD: birth day
# ITBIRTHM: birth month
# ITBIRTHY: birth year
# ITSEX: sex
# BSBG06A: mother's highest level of education
# BSBG06B: father's highest level of education
# BSBG09A: country of birth

timss.df.student.background_clean <- timss.df.student.background |>
  select(IDSTUD, ITBIRTHD, ITBIRTHM, ITBIRTHY, ITSEX, BSBG06A, BSBG06B, BSBG09A) |>
  rename(idstud = IDSTUD)

#############################################################################

df1 <- read.spss("data/NP_1/panel2011_1_4ru.sav", to.data.frame = TRUE)

# sex: aQ1
# region: aRegion
# date of birth: aQ2den, aQ2mec, aQ2god
# ethnicity: aQ3
# family composition — lives with mother: aQ5_1; lives with father: aQ5_2
# emigration plans (link between success in life and leaving Russia): aQ23
# mother's education: aS3_a
# father's education: aS3_b
# family income at wave 1: aS7

# Select the variables and recode
#
# Note on missing answers in the recodes below. Several of them end with
# "TRUE ~ <some category>", the catch-all of case_when(). Anyone who did not
# match an earlier line - including people with a MISSING answer - goes into
# that category. Concretely:
#   family_composition_wave1  : missing -> "Other"
#   parents_education_wave1   : missing -> "mother and father less than higher"
#   success_emigration_wave1 : missing -> 0
# This is what the code does; keep it in mind when interpreting these
# variables (missing is not kept separate).

df1_clean <- df1 |>
  select(idstud, aQ1, aRegion, aQ2den, aQ2mec, aQ2god, aQ3, aQ5_1, aQ5_2,
         aQ23, aS3_a, aS3_b, aS7, acompweight)


df1_clean <- df1_clean |>
  # recode Russian-language response to English binary
  mutate(sex_wave1 = ifelse(aQ1 == "Женский", "female", "male")) |>
  # concatenate separate day/month/year fields into a single string
  mutate(dob_wave1 = paste(aQ2den, aQ2mec, aQ2god, sep = " ")) |>
  rename(ethnicity_wave1 = aQ3) |>
  # binary indicator: 1 = ethnically Russian, 0 = other, NA = missing
  mutate(ethnic_russian_wave1 = case_when(
    ethnicity_wave1 == "Русский" ~ 1,
    is.na(ethnicity_wave1) ~ NA_real_,
    TRUE ~ 0
    )) |>
  # three-category household composition variable based on co-residence questions
  mutate(family_composition_wave1 = case_when(
    aQ5_1 == "Да" & aQ5_2 == "Да" ~ "lives with mother and father",
    aQ5_1 == "Да" & aQ5_2 == "Нет" ~ "lives with mother, not father",
    TRUE ~ "Other"
  )) |>
  # collapse parental education to three levels: both higher / one higher / neither
  # "higher" = university degree or postgraduate (Высшее образование / Ученая степень)
  mutate(parents_education_wave1 = case_when(
    (aS3_a == "Высшее образование" | aS3_a == "Ученая степень / 2 высших образования") &
      (aS3_b == "Высшее образование" | aS3_b == "Ученая степень / 2 высших образования") ~ "mother and father higher",
    (aS3_a == "Высшее образование" | aS3_a == "Ученая степень / 2 высших образования") &
      (aS3_b != "Высшее образование" & aS3_b != "Ученая степень / 2 высших образования") ~ "mother or father higher",
    (aS3_a != "Высшее образование" & aS3_a != "Ученая степень / 2 высших образования") &
      (aS3_b == "Высшее образование" | aS3_b == "Ученая степень / 2 высших образования") ~ "mother or father higher",
    TRUE ~ "mother and father less than higher"
  )) |>
  mutate(family_income_wave1 = aS7) |>
  # codes 1 for both permanent emigration plans and temporary exit plans
  mutate(success_emigration_wave1 = case_when(
    aQ23 == "Да, с выездом из страны на ПМЖ за рубеж" ~ 1,
    aQ23 == "Да, с временным выездом из страны" ~ 1,
    TRUE ~ 0
  )) |>
  # wave 1 idstud is stored as an SPSS factor; convert to numeric to match other waves
  # why as.character() first: as.numeric() applied directly to a factor
  # returns the internal level number (1, 2, 3, ...) rather than the ID
  # printed on the label. Going via character keeps the real ID.
  # The same idiom, as.numeric(as.character(x)), is used below for the
  # GIA exam scores.
  mutate(idstud = as.numeric(as.character(idstud)))

# ~1,000 cases unmatched with wave 1 data: these are pupils who were not part of the
# original TIMSS sample. Wave 2 and subsequent used the original TIMSS sample.

#############################################################################

# wave 2

df2 <- read.spss("data/NP_2/NP 2wave RU.sav", to.data.frame = TRUE)

# birthy: birth year
# sex: sex
# bQ20: GIA Russian
# bQ21: GIA maths
# bQ83: family income
# bQ_reg: region
# country: country of residence
# (GIA = the national exam at the end of 9th grade; EGE, used in wave 4, is
#  the national school-leaving / university-entrance exam after 11th grade.)

df2_clean <- df2 |>
  select(idstud, birthy, sex, bQ20, bQ21, bQ83, bQ_reg, country, bcompweight) |>
  rename(sex_wave2 = sex) |>
  rename(birthy_wave2 = birthy) |>
  mutate(gia_rus_wave2 = as.numeric(as.character(bQ20))) |>
  mutate(gia_maths_wave2 = as.numeric(as.character(bQ21))) |>
  # recode 6-level Russian-language subjective income ladder to ordered integer (1 = lowest)
  mutate(family_income_wave2 = case_when(
    bQ83 == "денег не хватает даже на питание" ~ 1,
    bQ83 == "на питание денег хватает, но не хватает на покупку одежды и обуви" ~ 2,
    bQ83 == "на покупку одежды и обуви денег хватает, но не хватает на покупку крупной бытовой техники." ~ 3,
    bQ83 == "денег вполне хватает на покупку крупной бытовой техники, но мы не можем купить новую машину" ~ 4,
    bQ83 == "денег хватает на все, кроме таких дорогих приобретений, как квартира, дом" ~ 5,
    bQ83 == "материальных затруднений не испытываем, при необходимости могли бы приобрести квартиру, дом" ~ 6,
    TRUE ~ NA_real_
    )) |>
  rename(bCountry_wave2 = country)

#############################################################################

# wave 3
# Only the composite weight is extracted from wave 3; no substantive variables
# from this wave are used in the analysis.

df3 <- read.spss("data/NP_3/NP 3wave RU_UPD_2016.02.16.sav", to.data.frame = TRUE)

df3_clean <- df3 |>
  select(idstud, ccompweight)


#############################################################################

df4 <- read.spss("data/NP_4/NP 4_wave_RU_v5.sav", to.data.frame = TRUE)

# eQ2_2_coded: region where finished school
# eQ3: type of school
# eQ7_num: EGE maths
# eQ8_num: EGE Russian


df4_clean <- df4 |>
  select(idstud, eQ2_2_coded, eQ3, eQ7_num, eQ8_num, ecompweight) |>
  rename(EGE_maths_wave4 = eQ7_num) |>
  rename(EGE_rus_wave4 = eQ8_num) |>
  # collapse school type to advanced (gymnasium/lycée/specialised) / standard / other
  mutate(school_type_wave4 = case_when(
    eQ3 == "гимназия, школа с гимназическими классами / колледж / лицей" ~ "advanced",
    eQ3 == "общеобразовательная  школа с углублённым или профильным преподаванием предметов" ~ "advanced",
    eQ3 == "обычная средняя школа" ~ "standard",
    TRUE ~ "other"
  )) |>
  rename(region_school_finished_wave4 = eQ2_2_coded)

#############################################################################

df5 <- read.spss("data/NP_5/NP 5_wave_RU.sav", to.data.frame = TRUE)

# fQ4_open: university name
# fQ21: army service
# fQ24_open: which university graduated from

df5_clean <- df5 |>
  select(idstud, fQ4_open, fQ21, fQ24_open, fcompweight) |>
  rename(university_name_wave5 = fQ4_open) |>
  rename(army_service_wave5 = fQ21) |>
  rename(university_graduated_name_wave5 = fQ24_open)

#############################################################################

df6 <- read.spss("data/NP_6/NP 6_wave_RU_2020.sav", to.data.frame = TRUE)

# GQ6_coded, GQ6_open: university name
# GQ7_open: department name
# GQ8_open: programme name
# GQ40_coded: university graduated from
# GQ65: army service

# Note: wave 6 weight variable uses uppercase G (Gcompweight) in the source data,
# unlike other waves which use lowercase prefixes (e.g. fcompweight, hcompweight_norm).
df6_clean <- df6 |>
  select(idstud, itsex, GQ6_open, GQ40_open, GQ65, Gcompweight) |>
  rename(sex_wave6 = itsex) |>
  rename(university_name_wave6 = GQ6_open) |>
  rename(army_service_wave6 = GQ65) |>
  rename(university_graduated_name_wave6 = GQ40_open)


#############################################################################

df7 <- read.spss("data/NP_7/NP 7_wave_RU.sav", to.data.frame = TRUE)

# hQ7_coded: university name
# hQ7_open
# hQ16: knowledge of English
# hQ69: emigration readiness (readiness to move abroad)
# hQ59: army service

df7_clean <- df7 |>
  select(idstud, hQ7_open, hQ59, hcompweight_norm) |>
  rename(university_name_wave7 = hQ7_open) |>
  rename(army_service_wave7 = hQ59)

#############################################################################

df8 <- read.spss("data/NP_8/NP 8_wave_RU.sav", to.data.frame = TRUE)

# iQ7_corrected_coded: university name
# Corrected_iQ13: education level
# iQ_gender: sex
# iQ43: army service

df8_clean <- df8 |>
  select(idstud, iQ_gender, iQ7_corrected_coded, iQ43, icompweight_norm) |>
  rename(sex_wave8 = iQ_gender) |>
  mutate(iQ7_corrected_coded = as.character(iQ7_corrected_coded)) |>
  rename(university_name_wave8 = iQ7_corrected_coded) |>
  rename(army_service_wave8 = iQ43)


#############################################################################

df9 <- read.spss("data/NP_9/NP9_RU.sav", to.data.frame = TRUE)

# Corrected_jQ7: university name
# jQ_gender: sex

df9_clean <- df9 |>
  select(idstud, jQ_gender, Corrected_jQ7, jcompweight_norm) |>
  mutate(Corrected_jQ7 = as.character(Corrected_jQ7)) |>
  rename(university_name_wave9 = Corrected_jQ7) |>
  rename(sex_wave9 = jQ_gender)

#############################################################################

df10 <- read.spss("data/NP_10/NP10_RU.sav", to.data.frame = TRUE)


# Corrected_kQ6_merged: university name (combines waves 10 and 9)
# Corrected_kQ27: education level
# kQ49: employment status
# kQ50: employment
# Corrected_kQ54_open_merged: occupation
# Corrected_kQ57_open_merged: position at work
# Corrected_kQ60_merged: industry
# kQ54_62_95: occupation (in this wave)
# kQ76: type of organisation
# Corrected_kQ103_merged: region in wave 10
# kQ107: marital status
# kQ110: children
# kQ_123_127: income
# kQ128: family subjective financial situation
# kQ129: emigration readiness (readiness to move abroad)
# kQ130: subjective social status
# kQ138: mother's education
# kQ139: father's education

df10_clean <- df10 |>
  select(idstud, kQ_gender, Corrected_kQ6_merged, Corrected_kQ27, kQ49, kQ50, Corrected_kQ54_open_merged,
         Corrected_kQ57_open_merged, Corrected_kQ60_merged, kQ68_open, kQ54_62_95, kQ76,
         Corrected_kQ103_merged, kQ110, kQ107, kQ123_numbers,
         kQ124_numbers, kQ125_numbers, kQ126_numbers, kQ127_numbers, kQ128, kQ129,
         kQ130, kQ138, kQ139, kcompweight_norm) |>
  rename(sex_wave10 = kQ_gender) |>
  rename(university_name_wave10 = Corrected_kQ6_merged) |>
  rename(education_level_wave10 = Corrected_kQ27) |>
  rename(employment_status_wave10 = kQ49) |>
  rename(employment_status2_wave10 = kQ50) |>
  rename(occupation_new_q54_wave10 = Corrected_kQ54_open_merged) |>
  rename(job_position_new_q57_wave10 = Corrected_kQ57_open_merged) |>
  rename(industry_q60_wave10 = Corrected_kQ60_merged) |>
  rename(job_description_wave10 = kQ68_open) |>
  rename(occupation_q_54_62_95_wave10 = kQ54_62_95) |>
  rename(company_type_q76_wave10 = kQ76) |>
  rename(region_wave10 = Corrected_kQ103_merged) |>
  rename(n_children_wave10 = kQ110) |>
  rename(marital_status_wave10 = kQ107) |>
  rename(income_main_job_wave10 = kQ123_numbers) |>
  rename(income_secondary_job_wave10 = kQ124_numbers) |>
  rename(income_support_wave10 = kQ125_numbers) |>
  rename(income_welfare_wave10 = kQ126_numbers) |>
  rename(income_other_wave10 = kQ127_numbers) |>
  rename(financial_subjective_wave10 = kQ128) |>
  rename(emigration_readiness_wave10 = kQ129) |>
  rename(subjective_status_wave10 = kQ130) |>
  rename(mother_education_wave10 = kQ138) |>
  rename(father_education_wave10 = kQ139) |>
  # sum all income_* columns (main job, secondary job, support, welfare, other) into a total;
  # if all five are NA the total is NA rather than 0
  #
  # How this works:
  #   rowwise() tells dplyr to compute the next mutate() separately for each
  #   row (normally mutate works down whole columns at once).
  #   c_across(starts_with("income")) collects, for the current row, the
  #   values of every column whose name starts with "income" - here the five
  #   income sources renamed just above - into one vector.
  #   sum(..., na.rm = TRUE) adds them, treating a missing source as 0, so a
  #   person who reports a salary but leaves "welfare" blank still gets a total.
  #   The if (all(is.na(...))) guard avoids the opposite problem: without it
  #   someone who answered none of the five questions would get 0 (a real
  #   income of zero) instead of NA (unknown).
  #   ungroup() switches the row-by-row mode off again.
  rowwise() |>
  mutate(income_total_wave10 = if (all(is.na(c_across(starts_with("income"))))) NA_real_ else sum(c_across(starts_with("income")),
                                                                               na.rm = TRUE)) |>
  ungroup()

#############################################################################

df11 <- read.spss("data/NP_11/wave_11_final_11.sav", to.data.frame = TRUE)

# mQ37: employment status
# Corrected_mQ38: employment status (2)
# mQ41_open: occupation
# mQ42_open: job position
# mQ44_open: job description
# Corrected_mQ45: industry
# mQ50: company type
# mQ82, mQ83, mQ84: emigration intentions
# mQ85_1–10: reasons for potential emigration (economy, children, politics, medicine,
#             career, security, culture, education, business, climate)
# mQ121: perceived direction of Russia

df11_clean <- df11 |>
  select(idstud, mQ37, Corrected_mQ38, mQ41_open, mQ42_open,
         mQ44_open, Corrected_mQ45, mQ50, mQ82, mQ83, mQ84,
         Corrected_mQ85_1, mQ85_2, Corrected_mQ85_3, mQ85_4, mQ85_5,
         mQ85_6, Corrected_mQ85_7, mQ85_8, mQ85_9, mQ85_10_coded, mQ121,
         jcompweight_norm11) |>
  rename(employment_status_wave11 = mQ37) |>
  rename(employment_status2_wave11 = Corrected_mQ38) |>
  rename(occupation_q41_wave11 = mQ41_open) |>
  rename(job_position_q42_wave11 = mQ42_open) |>
  rename(job_description_q44_wave11 = mQ44_open) |>
  rename(industry_q45_wave11 = Corrected_mQ45) |>
  rename(company_type_q50_wave11 = mQ50) |>
  rename(emigration_intention_q82_wave11 = mQ82) |>
  rename(emigration_intention_q83_wave11 = mQ83) |>
  rename(emigration_intention_q84_wave11 = mQ84) |>
  rename(emigration_economy_q85_wave11 = Corrected_mQ85_1) |>
  rename(emigration_children_q85_wave11 = mQ85_2) |>
  rename(emigration_politics_q85_wave11 = Corrected_mQ85_3) |>
  rename(emigration_medicine_q85_wave11 = mQ85_4) |>
  rename(emigration_career_q85_wave11 = mQ85_5) |>
  rename(emigration_protected_q85_wave11 = mQ85_6) |>
  rename(emigration_culture_q85_wave11 = Corrected_mQ85_7) |>
  rename(emigration_education_q85_wave11 = mQ85_8) |>
  rename(emigration_business_q85_wave11 = mQ85_9) |>
  rename(emigration_climate_q85_wave11 = mQ85_10_coded) |>
  rename(russia_direction_q121_wave11 = mQ121)

#############################################################################

df12 <- read.spss("data/NP_12/wave_12_final_12.sav", to.data.frame = TRUE)

# nQ2: year self-assessment
# nQ138: perceived direction of Russia

# nQ18: employment status (Q18: "Do you currently work or not?")
# nQ19_coded / nQ19_open_other: employment position (Q19: employee, self-employed, owner, other)
# nQ20_coded / nQ20_open_other: type of occupation (Q20: manager, specialist, clerk, skilled/unskilled worker, other)
# nQ21_1_coded–nQ21_7, nQ21_6_open_other: employment contract basis (Q21: permanent, fixed-term, remote, civil-law, informal, other, not applicable; multiple response)
# nQ24_open, NQ24_0–4: occupation/profession open text (Q24) with coded fields
# nQ25_open, NQ25_0: job position/title open text (Q25) with coded field
# nQ29_coded / nQ29_open_other, NQ29_0: industry (Q29: agriculture, manufacturing, construction, education, IT, services, media, design, finance, government, military, other)
# nQ71_coded / nQ71_open_other: type of occupation at previous job (Q71, same categories as Q20)
# nQ73_open, NQ73_0–6: occupation at previous job open text (Q73) with coded fields
# nQ81_coded / nQ81_open_other: type of occupation at pre-maternity job (Q81, same categories as Q20)
# nQ83_open, NQ83_0–3: occupation at pre-maternity job open text (Q83) with coded fields

df12_clean <- df12 |>
  select(idstud, nQ2, nQ138, jcompweight_norm12,
         nQ18,
         nQ19_coded, nQ19_open_other,
         nQ20_coded, nQ20_open_other,
         nQ21_1_coded, nQ21_2, nQ21_3, nQ21_4, nQ21_5_coded,
         nQ21_6, nQ21_7, nQ21_6_open_other,
         nQ24_open, NQ24_0, NQ24_1, NQ24_2, NQ24_3, NQ24_4,
         nQ25_open, NQ25_0,
         nQ29_coded, nQ29_open_other, NQ29_0,
         nQ71_coded, nQ71_open_other,
         nQ73_open, NQ73_0, NQ73_1, NQ73_2, NQ73_3, NQ73_4, NQ73_5, NQ73_6,
         nQ81_coded, nQ81_open_other,
         nQ83_open, NQ83_0, NQ83_1, NQ83_2, NQ83_3) |>
  rename(year_self_assessment_q2_wave12 = nQ2) |>
  rename(russia_direction_q138_wave12 = nQ138) |>
  rename(employment_status_q18_wave12 = nQ18) |>
  rename(employment_position_q19_wave12 = nQ19_coded) |>
  rename(employment_position_other_q19_wave12 = nQ19_open_other) |>
  rename(occupation_type_q20_wave12 = nQ20_coded) |>
  rename(occupation_type_other_q20_wave12 = nQ20_open_other) |>
  rename(contract_permanent_q21_wave12 = nQ21_1_coded) |>
  rename(contract_fixedterm_q21_wave12 = nQ21_2) |>
  rename(contract_remote_q21_wave12 = nQ21_3) |>
  rename(contract_civillaw_q21_wave12 = nQ21_4) |>
  rename(contract_informal_q21_wave12 = nQ21_5_coded) |>
  rename(contract_other_q21_wave12 = nQ21_6) |>
  rename(contract_na_q21_wave12 = nQ21_7) |>
  rename(contract_other_text_q21_wave12 = nQ21_6_open_other) |>
  rename(occupation_open_q24_wave12 = nQ24_open) |>
  rename(occupation_coded0_q24_wave12 = NQ24_0) |>
  rename(occupation_coded1_q24_wave12 = NQ24_1) |>
  rename(occupation_coded2_q24_wave12 = NQ24_2) |>
  rename(occupation_coded3_q24_wave12 = NQ24_3) |>
  rename(occupation_coded4_q24_wave12 = NQ24_4) |>
  rename(job_position_open_q25_wave12 = nQ25_open) |>
  rename(job_position_coded0_q25_wave12 = NQ25_0) |>
  rename(industry_q29_wave12 = nQ29_coded) |>
  rename(industry_other_q29_wave12 = nQ29_open_other) |>
  rename(industry_coded0_q29_wave12 = NQ29_0) |>
  rename(prev_occupation_type_q71_wave12 = nQ71_coded) |>
  rename(prev_occupation_type_other_q71_wave12 = nQ71_open_other) |>
  rename(prev_occupation_open_q73_wave12 = nQ73_open) |>
  rename(prev_occupation_coded0_q73_wave12 = NQ73_0) |>
  rename(prev_occupation_coded1_q73_wave12 = NQ73_1) |>
  rename(prev_occupation_coded2_q73_wave12 = NQ73_2) |>
  rename(prev_occupation_coded3_q73_wave12 = NQ73_3) |>
  rename(prev_occupation_coded4_q73_wave12 = NQ73_4) |>
  rename(prev_occupation_coded5_q73_wave12 = NQ73_5) |>
  rename(prev_occupation_coded6_q73_wave12 = NQ73_6) |>
  rename(premat_occupation_type_q81_wave12 = nQ81_coded) |>
  rename(premat_occupation_type_other_q81_wave12 = nQ81_open_other) |>
  rename(premat_occupation_open_q83_wave12 = nQ83_open) |>
  rename(premat_occupation_coded0_q83_wave12 = NQ83_0) |>
  rename(premat_occupation_coded1_q83_wave12 = NQ83_1) |>
  rename(premat_occupation_coded2_q83_wave12 = NQ83_2) |>
  rename(premat_occupation_coded3_q83_wave12 = NQ83_3)

#############################################################################

# PISA

pisa.stu12_natopt <- read.spss("data/PISA_spss/RUS_STU12_NATOPT_norm.sav", to.data.frame = TRUE)


# Codebook:
# https://www.oecd.org/content/dam/oecd/en/data/datasets/pisa/pisa-2012-datasets/main-survey/codebooks/Codebook%20for%20student%20questionnaire%20data%20file.pdf
# ST03Q01 birth month
# ST03Q02 birth year
# ST04Q01 gender
# ST20Q01 country of birth
# ST20Q02 country of birth mother
# ST20Q03 country of birth father
# fisced: fathers education
# misced: Educational level of mother (ISCED)
# OCOD1: ISCO-08 Occupation code - Mother
# OCOD2: ISCO-08 Occupation code - Father

pisa.stu12_natopt_clean <- pisa.stu12_natopt |>
  select(IDSTUD, SCHOOLID, ST03Q01, ST03Q02, ST04Q01, ST20Q01, ST20Q02, ST20Q03,
         fisced, misced, OCOD1, OCOD2,
         PV1MATH, PV2MATH, PV3MATH, PV4MATH, PV5MATH,
         PV1READ, PV2READ, PV3READ, PV4READ, PV5READ,
         PV1SCIE, PV2SCIE, PV3SCIE, PV4SCIE, PV5SCIE) |>
  rename(idstud = IDSTUD) |>
  rename(SCHOOLID_pisa = SCHOOLID) |>
  rename(birth_month_pisa = ST03Q01) |>
  rename(birth_year_pisa = ST03Q02) |>
  rename(sex_pisa = ST04Q01) |>
  rename(country_birth_pisa = ST20Q01) |>
  rename(country_birth_mother_pisa = ST20Q02) |>
  rename(country_birth_father_pisa = ST20Q03) |>
  rename(education_mother_pisa = misced) |>
  rename(education_father_pisa = fisced) |>
  rename(isco_mother_pisa = OCOD1) |>
  rename(isco_father_pisa = OCOD2) |>
  # PISA plausible values and DOB are stored as labelled SPSS factors; convert to numeric
  # across(PV1MATH:PV5SCIE, f) applies the function f to every column from
  # PV1MATH to PV5SCIE (all 15 plausible values) in one go. "~ ... (.)" is
  # tidyverse shorthand for a small anonymous function, with "." standing
  # for the column being processed.
  mutate(across(PV1MATH:PV5SCIE, ~ as.numeric(as.character(.)))) |>
  mutate(birth_month_pisa = as.numeric(birth_month_pisa)) |>
  mutate(birth_year_pisa = as.numeric(birth_year_pisa))

#############################################################################

# ---------------------------------------------------------------------------
# Merge all sources into a single wide data frame.
#
# TIMSS is the sampling frame, so full_join is used for both TIMSS files:
# this retains students present in TIMSS but not in the migration history
# (e.g. those who dropped out of TrEC entirely). All subsequent sources use
# left_join, preserving the TIMSS-expanded row set.
#
# Join types in brief (x = the table on the left of the pipe, y = the new one):
#   full_join(x, y) keeps every ID that appears in x OR y;
#   left_join(x, y) keeps every row of x and adds y's columns where the ID
#                   matches; IDs found only in y are dropped, and x-rows
#                   with no match get NA in y's columns.
# So the rows of the final file are: everyone in the migration history or
# in TIMSS. Being absent from, say, wave 7 just means NA in the wave-7
# columns - nobody is dropped for skipping a wave.
# ---------------------------------------------------------------------------

# Verify idstud is unique in each source to prevent silent Cartesian products
# why: if an ID appeared twice in one source, a join would match it with
# every copy and silently duplicate that person's row (a "Cartesian
# product"), inflating the sample. This loop only warns; it does not stop.
# source_dfs is a named list of all the tables, so the loop can report
# which one has the problem.
source_dfs <- list(
  migration_history = df_migration_history_4_to_12,
  timss_achievement = timss.df.student.achievement_clean,
  timss_background  = timss.df.student.background_clean,
  pisa              = pisa.stu12_natopt_clean,
  wave1 = df1_clean, wave2 = df2_clean, wave3 = df3_clean,
  wave4 = df4_clean, wave5 = df5_clean, wave6 = df6_clean,
  wave7 = df7_clean, wave8 = df8_clean, wave9 = df9_clean,
  wave10 = df10_clean, wave11 = df11_clean, wave12 = df12_clean
)

for (name in names(source_dfs)) {
  n_dup <- sum(duplicated(source_dfs[[name]]$idstud))
  if (n_dup > 0) {
    warning(paste0(name, " has ", n_dup, " duplicate idstud values — ",
                   "merge will produce a Cartesian product for those rows"))
  }
}

df_migration_joined <- df_migration_history_4_to_12 |>
  full_join(timss.df.student.achievement_clean, by = "idstud") |>
  full_join(timss.df.student.background_clean, by = "idstud") |>
  left_join(pisa.stu12_natopt_clean, by = "idstud") |>
  left_join(df1_clean, by = "idstud") |>
  left_join(df2_clean, by = "idstud") |>
  left_join(df3_clean, by = "idstud") |>
  left_join(df4_clean, by = "idstud") |>
  left_join(df5_clean, by = "idstud") |>
  left_join(df6_clean, by = "idstud") |>
  left_join(df7_clean, by = "idstud") |>
  left_join(df8_clean, by = "idstud") |>
  left_join(df9_clean, by = "idstud") |>
  left_join(df10_clean, by = "idstud") |>
  left_join(df11_clean, by = "idstud") |>
  left_join(df12_clean, by = "idstud")

# Construct a single army service indicator using the most recent non-missing
# response across waves 5–8. as.character() is applied before coalesce() because
# the variables are SPSS factors from different files with potentially different
# factor levels; coalescing raw factors can silently coerce to integer codes.
#
# coalesce(a, b, c, d) goes along a row and returns the first value that is
# not missing: wave 8's answer if there is one, otherwise wave 7's, and so on.
# Army service only accumulates over time, so the latest answer is the most
# complete. The second mutate() then collapses the various Russian answer
# wordings (conscript, contract, serving now, military department at
# university) into "Yes" and the "did not serve" wordings into "No".
# The suffix _2019 refers to wave 8 (2019), the latest wave used.

df_migration_joined <- df_migration_joined |>
  mutate(army_service_2019 = coalesce(as.character(army_service_wave8),
                                   as.character(army_service_wave7),
                                   as.character(army_service_wave6),
                                   as.character(army_service_wave5))) |>
  mutate(army_service_2019 = case_when(
    army_service_2019 == "служил(-а) по призыву" ~ "Yes",
    army_service_2019 == "служил(-а) по контракту" ~ "Yes",
    # "Serving now", as a conscript or on contract. why a pattern: until 18
    # November 2026 the two lines here spelled the word "служю", while the
    # data spell it correctly, "служу". Nothing matched, and the 152
    # respondents who were serving at the time became missing (the warning
    # below reported them). str_starts() accepts both spellings.
    str_starts(army_service_2019, "слу(жу|жю) сейчас") ~ "Yes",
    army_service_2019 == "служил по призыву" ~ "Yes",
    army_service_2019 == "учился на военной кафедре" ~ "Yes",
    army_service_2019 == "не проходил(-а) военную службу / военную подготовку" ~ "No",
    army_service_2019 == "не служил(-а)" ~ "No",
    # Unmapped values (including NA) default to NA
    TRUE ~ NA_character_
  ))

# Warn if any non-NA army_service values were left unmapped
# why: if a wave used a wording not listed above (e.g. a new spelling), that
# person would quietly become NA. This check counts rows that had SOME answer
# in waves 5-8 but ended up NA, so a missing rule would be noticed.
unmapped_army <- df_migration_joined |>
  filter(!is.na(coalesce(as.character(army_service_wave8),
                          as.character(army_service_wave7),
                          as.character(army_service_wave6),
                          as.character(army_service_wave5))),
         is.na(army_service_2019)) |>
  nrow()
# why stop and not warn (changed 18 November 2026): a warning in a script run
# by the pipeline scrolls past unread, which is how 152 answers stayed
# unmapped (see above). An unmapped answer now halts the script.
if (unmapped_army > 0) {
  stop(paste(unmapped_army, "rows had non-NA army_service source values",
             "but no matching case_when rule"))
}

# save the joined data frame as csv
# Read next by variable_recoding_5.R (and by the Python scripts 3a and 4,
# which pull out the university names and job descriptions).

write_csv(df_migration_joined, "data_cleaned/df_migration_joined.csv")
