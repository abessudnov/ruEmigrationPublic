# data/

Raw source data. Scripts read from this folder and never write to it.

## Included

| File | Contents |
|---|---|
| `Chisl_polvozr_01-01-2022_VPN-2020.xlsx` | Rosstat: population by single year of age and region, 1 January 2022 |
| `df_summary_outrush.csv` | OutRush survey, wave 3 (2023): respondents by age and sex, with weights; provided by the OutRush team |
| `interfax_top100_2020.csv` | Interfax National University Ranking 2020, first 100 universities (<https://www.interfax-russia.ru/academia/ratings?rating=1&year=2020>) |

## Not included

**TrEC panel and PISA 2012.** Available from the TrEC team by application: <https://trec.hse.ru/en/data>. The data may not be passed on. The PISA 2012 records of the panel members (an additional sample in Russia) are not in the public PISA database and come with the TrEC data.

**TIMSS 2011.** Public: <https://timssandpirls.bc.edu/timss2011/international-database.html> (grade 8, SPSS data).

The scripts expect these files:

| Folder | Files |
|---|---|
| `NP_1/` | `panel2011_1_4ru.sav`, `panel2011_1_3en.sav` |
| `NP_2/` | `NP 2wave RU.sav`, `NP 2wave EN.sav` |
| `NP_3/` | `NP 3wave RU_UPD_2016.02.16.sav`, `NP 3wave EN_UPD_2016.02.16.sav` |
| `NP_4/` | `NP 4_wave_RU_v5.sav`, `NP 4_wave_EN_v5.sav` |
| `NP_5/` | `NP 5_wave_RU.sav`, `NP 5_wave_EN.sav` |
| `NP_6/` | `NP 6_wave_RU_2020.sav`, `NP 6_wave_EN_2020.sav` |
| `NP_7/` | `NP 7_wave_RU.sav`, `NP 7_wave_EN.sav` |
| `NP_8/` | `NP 8_wave_RU.sav`, `NP 8_wave_EN.sav` |
| `NP_9/` | `NP9_RU.sav`, `NP9_EN.sav` |
| `NP_10/` | `NP10_RU.sav`, `NP10_ENG.sav` |
| `NP_11/` | `wave_11_final_11.sav` |
| `NP_12/` | `wave_12_final_12.sav` |
| `PISA_spss/` | `RUS_STU12_NATOPT_norm.sav`, `RUS_COG12_NATOPT.sav`, `RUS_COG12_S_NATOPT.sav`, `RUS_SCQ12_NATOPT_norm.sav` |
| `timss2011/T11_G8_SPSSData_pt3/` | `bcgrusm5.sav`, `bsarusm5.sav`, `bsgrusm5.sav` |
