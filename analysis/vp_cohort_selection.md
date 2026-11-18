# Vasopressor cohort: selection criteria

This document describes how the cohort for the study of vasopressor use in burn patients is selected from the University of Texas Medical Branch (UTMB) extract, and why each criterion is applied. The rules are implemented in `R/utmb/vp_cohort.R` and run with `scripts/utmb/vp_cohort.R`. This document gives no patient counts or results, because the repository is public. The script writes the counts to its run folder in `output/utmb/`, which stays out of version control. The patient-level files of a run must not be shared.

## Aim of the selection

The study needs patients whose vasopressor use, from hospital arrival onward, is fully visible in the UTMB record and is attributable to an acute major burn. Every criterion below either defines that population or removes patients for whom vasopressor use could be missed, could have started elsewhere, or could have a cause other than the burn.

## Data

The source is the UTMB Epic Caboodle extract for patients selected by the UTMB data team (the crosswalk). Analysis runs only on the de-identified copy. De-identification shifts every date of a patient by the same random number of days (1 to 30, earlier or later), so intervals within a patient are exact but calendar dates are not. Tables used: diagnoses, encounters, hospital_admissions, ed_visits, demographics and medication_administrations.

Burn size is taken from the diagnosis codes: ICD-10-CM T31.\* and ICD-9-CM 948.\*. The first digit after the dot is the percentage of total body surface area (TBSA) burned, in tenths (T31.2x means 20 to 29%).

## Patient flow

| Step | Criterion |
|---|---|
| 1 | Burn record in the study window |
| 2 | Index event: first burn code at 20% TBSA or more |
| 3 | Age 18 or over at the index date |
| 4 | Acute inpatient admission for the burn |
| 5 | Not transferred from another facility |
| 6 | No vasopressor in the 30 days before hospital arrival |
| 7 | Medication administration record present for the stay |

The patients entering, excluded and remaining at each step are in `cohort_flow.csv` in the run folder, and the flow diagram is `figures/cohort_flow.png`.

## Criteria

### Step 1. Burn record in the study window

**Rule.** The patient has at least one burn diagnosis record (T31.\* coded as ICD-10-CM, or 948.\* coded as ICD-9-CM, any record type) dated from 2015-01-01 to 2023-12-31, widened by 30 days on both sides.

**Reason.** The study period is 2015 to 2023. The 30-day widening compensates for the date shift of the de-identification, so a patient whose real burn falls inside the period is not lost because the shifted date falls just outside it. The cost is that a few events up to 30 days outside the real period can enter.

### Step 2. Index event at 20% TBSA or more

**Rule.** The index event is the first burn record with a TBSA group of 2 or higher (20% or more) inside the window. When several burn codes share that date, the highest group is used. Patients never coded at 20% or more in the window are excluded. The date of the first burn record of any size is kept for reference.

**Reason.** The cohort is meant to contain major burns (20% TBSA or more), which is where burn shock and vasopressor need are expected. An earlier version of the index event took the first burn record of any size. That version gave some patients an index burn under 20%, and its index date often disagreed with the crosswalk. Review of those patients showed that each of them later had a record at 20% or more, usually within days and most often in billing or claim diagnoses rather than the encounter diagnosis, and that the crosswalk date equals the date of that first record at 20% or more. Defining the index as the first record at 20% or more reproduces the crosswalk group and date for nearly all patients. The remaining date differences are not yet explained.

### Step 3. Adults

**Rule.** Age at the index date, from the birth date, is 18 years or more. Patients with a missing birth date, or a birth date after the index date, are excluded as age missing.

**Reason.** Burn resuscitation and vasopressor practice in children differ from adults, and children with major burns are usually treated at a specialised paediatric burn centre, so any children in this extract would not represent paediatric care.

### Step 4. Acute inpatient admission for the burn

**Rule.** The patient must have a UTMB inpatient admission that belongs to the index burn. The admission is chosen in this order:

1. **Starts near the index.** The earliest inpatient admission (`hospital_admissions` with patient class "Inpt") whose admission date is from 1 day before to 2 days after the index date.
2. **Contains the index.** If there is none, an inpatient admission that started earlier and was still under way on the index date (discharge on or after the index date, or not yet recorded). If several, the latest-starting one.
3. **Died in the ED.** If there is neither, a patient whose emergency department (ED) visit in the same window ended in death is kept, with the ED visit in the role of the admission.

Encounters marked "Invalid" and billing-derived copies of encounters (`IsDerivedFromBilling` = 1) are never used.

Patients without such an admission are excluded, with the first matching reason recorded:

| Reason | Meaning |
|---|---|
| Observation stay only | An observation stay ("Observ" or "RDU Observation") in the window, but no inpatient admission |
| ED visit without admission | An ED visit in the window not followed by an inpatient admission |
| Admission outside the window | An inpatient admission exists, but none starts in the window or contains the index date |
| No inpatient admission near the burn | None of the above: no inpatient admission at any time and no ED or observation encounter in the window |

**Reasons for each part.**

- *Why an inpatient admission.* Vasopressors for burn shock are given as continuous infusions in an inpatient (mostly intensive care) setting. Patients seen only in the ED, kept only for observation, or seen only in clinic are not at risk of this exposure, and keeping them would lower the measured rate without adding information.
- *Why the encounter type alone is not used.* The encounter `Type` "Hospital Encounter" also covers ED visits, outpatient visits and clinic series, and the flag `IsHospitalAdmission` is also set for observation stays and for billing copies. Only an "Inpt" row in `hospital_admissions` identified real inpatient stays consistently.
- *Why billing copies are excluded.* Billing-derived encounters ("Inpatient", "Emergency") duplicate Epic encounters: every billing inpatient row that was an index encounter has an Epic inpatient admission on the same day. Using them would count stays twice and would lose the admission source fields, which are blank ("*Unspecified") on the copies.
- *Why 1 day before to 2 days after.* The burn code date and the admission date are recorded separately and can differ by a day or two around arrival. A wider window was examined: widening would add only patients without a vasopressor infusion and risks taking in planned surgical admissions.
- *Why admissions containing the index date are accepted.* In some long stays the 20% burn code is entered part way through the stay, typically as a billing diagnosis. These admissions are the acute burn admission even though they started more than a day before the code date. Because vasopressors given in such a stay before the burn code are not attributable to the burn, exposure for these admissions is counted only from midnight of the index date (see step 6 and the exposure definition).
- *Why ED deaths are kept.* A patient who dies in the ED before admission is among the most severe and may have received vasopressors; dropping such patients would bias the cohort toward survivors.

**Check of the excluded patients.** Before the admission rule was finalised, vasopressor use in the 48 hours after the nearest suitable encounter was measured in the patients excluded at this step under the first version of the rule. The result supports the view that the step removes patients outside the acute burn episode rather than exposed burn patients. Most patients without an inpatient admission near the burn have their index code on a clinic or other outpatient encounter. They are probably treated as outpatients, or seen in UTMB clinic after an admission elsewhere.

### Step 5. Not transferred from another facility

**Rule.** The patient is excluded if any of three fields on the cohort admission marks a transfer:

1. `encounters.AdmissionSource` of the admission encounter contains "Transfer" (for example "Transfer from a Hospital (Different Facility)"). This appears to be the standard billing point of origin.
2. `hospital_admissions.AdmissionSource` contains "Transfer" (UTMB's own list: "Transfer - Admit Consult or Appt or Other", "Transfer - ER or Trauma Evaluation", "TDC Transfers from Another Hospital").
3. `hospital_admissions.AdmissionOrigin` is "Transfer Center Admission".

A patient can be flagged by more than one field. ED deaths cannot be checked and are kept as "transfer status unknown".

**Reason.** A patient transferred from another hospital may have received fluids and vasopressors there, before the UTMB record begins. Their UTMB record would show a vasopressor start that is not the true start, or miss the exposure entirely. No single field captures all transfers: fields 1 and 2 agree on most patients, while field 3 records the internal route through the transfer centre and often co-occurs with a clinic source. The union is used because a missed transfer is exactly the contamination this step is meant to remove.

**Limitations.**
- The meaning of "Transfer Center Admission" has not been confirmed with the UTMB data team. Some patients are excluded by this field alone.
- Some patients in the final cohort arrived by air ambulance. Some of them are probably transfers that no field records; others are scene responses. Air arrival is kept as a flag (`air_ems_arrival`) for a sensitivity analysis.
- The data do not identify the sending facility.

**Sensitivity analysis.** Because transferred patients are on average more severe, excluding them lowers the severity and the vasopressor rate of the cohort. A sensitivity analysis should keep transferred patients and count only vasopressors given after arrival at UTMB.

### Step 6. No vasopressor before hospital arrival

**Rule.** The patient is excluded if any vasopressor (infusion, bolus other than ephedrine, any other route of a vasopressor drug, or oral midodrine) was given in the 30 days before the start of the episode. The episode starts at hospital arrival:

- For an admission starting near the index: the earliest ED arrival in the window that precedes the admission, otherwise the admission start.
- For a stay containing the index date: the later of the admission start and midnight of the index date.
- For an ED death: the ED arrival.

Only administration actions that mean the drug was given count (Given, New Bag, Rate Change, Rate Verify, Dose/Rate Verify, Restarted, Bolus, Given by Provider).

**Reason.** A patient already receiving vasopressors, for example chronic midodrine or a recent admission with vasopressor support, cannot show burn-related use. The window ends at hospital arrival rather than at the inpatient admission time, because burn patients often start vasopressors in the ED before they are formally admitted; ending the window at admission would wrongly exclude them and hide their exposure. For stays containing the index date, vasopressors earlier in the same stay precede the burn and count as prior exposure.

### Step 7. Medication administration record present

**Rule.** The patient must have at least one medication administration row of any drug from the episode start to discharge. Rows are matched by time, or by the admission or ED encounter key (key matching is not used for stays containing the index date, so rows before the burn are not pulled in).

**Reason.** If a stay has no medication administration record at all, the absence of a vasopressor cannot be distinguished from missing data. This step guards against gaps in the extract.

## Exposure definition

The study exposure is a **vasopressor infusion** from hospital arrival (episode start) to discharge: norepinephrine, epinephrine, vasopressin, phenylephrine, dopamine or angiotensin II, given as an infusion (route "IV Infusion" or a dose unit per minute or per hour), with an action that means the drug was given.

Drugs are recognised from the generic name and the medication name together, because the simple generic name is blank ("*Unspecified") on many infusion rows (for example "NOREPINEPHRINE STD 4/250").

The following are reported separately and are not exposure:

- **Boluses** of phenylephrine, epinephrine or ephedrine (slow IV push or intravenous doses in mcg or mg). These are mostly given by the anaesthetist during surgery, and burn patients have many operations, so counting them would inflate exposure. Ephedrine is never counted as exposure.
- **Inotropes** (dobutamine, milrinone), which support cardiac output rather than vascular tone.
- **Oral or enteral midodrine**, used for chronic hypotension. It counts only for step 6.
- **Non-systemic epinephrine**: local anaesthetic combinations (for example lidocaine with epinephrine), racepinephrine, and topical, irrigation, intradermal, subcutaneous, inhaled, buccal, intramuscular, ophthalmic, nasal and otic routes.

## Open points

- The patients whose index date differs from the crosswalk date have not been reviewed.
- The meaning of "Transfer Center Admission" should be confirmed with the UTMB data team.
- The timing of vasopressor starts in the ED relative to the inpatient admission has not been checked against individual records.
- The study window is widened by 30 days to allow for the date shift, so a few events up to 30 days outside 2015 to 2023 may be included.
