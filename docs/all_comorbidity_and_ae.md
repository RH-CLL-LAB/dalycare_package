# all_comorbidity_and_ae

Comorbidities and adverse events (AE) as events in one table, built from several parts. Column definitions and caveats are in `table_info/all_comorbidity_and_ae.yaml`. This page describes the parts that are built so far.

## Output

One row per event, with the same columns for every part.

| Column | Content |
|---|---|
| `patientid` | Patient id |
| `event_id` | Counts the events of one patient within one `event_type`, in date order |
| `start_date` | Start of the event |
| `end_date` | End of the event (empty when not defined) |
| `duration_days` | Duration (empty when not defined) |
| `event_value` | Value of the event: 1 for events without grade, otherwise the grade or stage |
| `max_value` | Highest value during the event (empty when not defined) |
| `event_type` | Which part and definition the event comes from |

## Parts built

### Infections (`functions/AE_infections.R`)

`AE_infections()` loads the data for all patients in `all_patients` and returns the events of the 5 infection definitions:

| event_type | Definition |
|---|---|
| `BC+IV_AB` | Definition 1: IV antibiotics (at least 24 hours) within 48 hours of a blood culture |
| `IVAB` | Definition 2: IV antibiotics for at least 24 hours, independent of blood culture |
| `BC_drawn` | Definition 3: blood culture drawn, independent of antibiotics |
| `any_AB_pre_or_adm` | Definition 4: any antibiotics prescribed or administered for at least 24 hours, excluding the prophylactic antimicrobials Aciclovir, Sulfotrim and Valaciclovir |
| `BC_OR_any_AB` | Definition 5: blood culture or any antibiotics (definition 3 or 4) |

Infections of one definition are separated by more than 7 days. The date of an infection is the first administration (or the date of the blood culture). Prescribed medicine is not known to be taken, and the durations of prescriptions are not necessarily correct.

All 5 definitions are based on SP and are not nation-wide, so they are biased in time and region, and infections cannot be defined for the whole cohort. `any_AB_pre_or_adm` could be almost nation-wide if prescriptions from the prescription registry were included, but administered medicine only exists in SP. Planned: include any antibiotic from the prescription registry in `any_AB_pre_or_adm` and `BC_OR_any_AB` (in-hospital antibiotics before 2018 would still be missed), and compare the intravenous antibiotics definition with `any_AB_pre_or_adm` within the SP area (from 2016/17) and nationwide (from 2018/19).

Sources: `SP_AlleProvesvar` (blood cultures, via `load_blood_culture_SP()`), `SP_AdministreretMedicin` and `SP_OrdineretMedicin`. The coverage period differs between these sources, so the period is not the same for all definitions.

### CTCAE adverse events (`functions/AE_CTCAE.R`)

`AE_CTCAE()` grades the laboratory measurements (`all_laboratory_measurements`) with the CTCAE v5.0 functions in `functions/CTCAE/` and summarises the grades to events with `summarize_AE_events()`. The 22 types are: `ae_ALAT_increased`, `ae_ASAT_increased`, `ae_BASP_increased`, `ae_INR_increased`, `ae_anemia`, `ae_bilirubin_increased`, `ae_creatinine_increased`, `ae_eosinophilia`, `ae_haptoglobin_decreased`, `ae_hypercalcemia`, `ae_hyperkalemia`, `ae_hypermagnesemia`, `ae_hypernatremia`, `ae_hypertriglyceridemia`, `ae_hypoalbuminemia`, `ae_hypocalcemia`, `ae_hypoglycemia`, `ae_lymphocyte_count_decreased`, `ae_lymphocyte_count_increased`, `ae_neutrophil_count_decreased`, `ae_platelets_decreased` and `ae_wbc_decreased`. `AE_leukocytosis()` and `AE_hemoglobin_increased()` are not included.

An event is a run of the same positive grade. It ends at the first measurement with grade 0 or at a measurement with another positive grade, which starts a new event. An event that is never followed by a lower grade ends at the last measurement of the patient. `event_value` is the grade the event started with, `max_value` the highest grade during the event, and `duration_days` is `end_date - start_date + 1`. Measurements without a grade are left out. `AE_anemia()` and `AE_hypoalbuminemia()` return the grade `'3-4'` for the most severe values, which is counted as grade 3. Grade 3 and grade 4 cannot be told apart in the data, so for these two types grade 3 means grade 3-4.

### AKI (`functions/AE_AKI.R`)

`AE_AKI_all()` uses the creatinine measurements (NPU.KREA) and the KDIGO-based definition by Tereza Fait Kadlec. A measurement is AKI if creatinine is at least 26.5 umol/L above the minimum of the past 48 hours, or at least 1.5 times the minimum of the past 7 days, the mean of the past year (the 7 most recent days excluded) or the most recent value. The last criterion is not part of the official definition: it was added because the data may not have enough measurements to use the 48 hour and 7 day windows. State this in publications. The criterion is kept (confirmed): AKI in this table therefore deviates from the official KDIGO definition, and the `ae_AKI` events include measurements flagged only by this fourth criterion.

One event (`ae_AKI`) per AKI episode, an episode being the first AKI measurement after a measurement without AKI. `start_date` is the date of that measurement, `event_value` is the stage at that measurement and `max_value` the highest stage within the episode (the AKI measurements until the first measurement without AKI). The stage of a measurement is the highest of the rules that fit: creatinine of at least 353.6 umol/L gives stage 3, at least 3, 2 or 1.5 times the 7-day minimum, the year mean or the most recent value gives stage 3, 2 or 1, and an increase of 26.5 umol/L within 48 hours gives stage 1. `end_date` and `duration_days` are empty (an end date was not defined; confirmed fine by the author of the script). The function `build_AE_AKI_measurements()` returns every creatinine measurement with baselines, criteria, stage, episode and AKD (creatinine still elevated 7-90 days after the onset). `AE_AKI_all()` builds this once and returns both the events (`$events`, for this table) and the per-measurement table (`$all_AKI`), which the core pipeline releases as its own table `all_AKI`. The event per episode is a choice made here. This is a different definition from `functions/AE_AKI.R`.

The one-year baseline `base_mean_7d365` is the mean of the measurements from 365 days to 7 days before the measurement (`datetime >= t - 365 days` and `datetime < t - 7 days`). `all_laboratory_measurements$samplingdate` is a date-time, so the date is taken with `as.Date()` before the sampling time is added.

### Type 2 diabetes (`functions/AE_T2D.R`)

`AE_T2D()`: one event (`T2D onset`) per patient in `all_patients`. Candidates have a diagnosis starting with DE11 or a prescription of an anti-diabetic drug (ATC A10B), from `SDS_epikur` and `SDS_ekokur`. A diagnosis or a prescription is enough. SGLT2 inhibitors (A10BK), GLP-1 analogues (A10BJ) and tirzepatide (A10BX16) do not count as a prescription, because they are now also used for other indications (changed after the original publication). Fixed-dose combinations in A10BD (e.g. metformin with an SGLT2 inhibitor) still count as a prescription, because they are given for T2D. Excluded are women aged 20-39 with only metformin (A10BA02) prescriptions and no DE11 diagnosis, patients with insulin (A10A) or a DE10 diagnosis before the age of 30, and patients with a DE10 diagnosis before the T2D onset who never had a non-insulin anti-diabetic drug. `start_date` is the earlier of the first diagnosis and the first prescription.

### Hypertension (`functions/AE_hypertension.R`)

`AE_hypertension()` by Noomi: one event (`hypertension event`) per patient, found before the first malignant diagnosis (`view_definition_first_diagnosis_malignant()`), so only for patients with such a diagnosis. One of three conditions is enough: diagnosis codes DI10-DI13 or DI15 on at least 2 dates at least 7 days apart; at least 2 prescriptions of first-choice antihypertensives with at least one within 365 days before the diagnosis; or prescriptions of at least 2 different ATC groups (3 characters) of antihypertensives within 365 days before the diagnosis. `start_date` is the earliest date of any condition.

The prescription window is 365 days before the first malignant diagnosis. This differs from the hypertension paper this definition comes from, which used 180 days. A later study found 365 days to be better than 180, so 365 days is used going forward (confirmed by Noomi).

## Population

Infections, AKI and T2D: all patients in `all_patients`. CTCAE adverse events and hypertension: patients with a first malignant DALYCARE diagnosis. All CTCAE types use the malignant group. The whole cohort has a malignant diagnosis, so the result is the same.

## Not built yet

The IPI is a separate table, `all_IPI`.
