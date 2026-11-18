# nolint start: object_usage_linter. Functions from the other files are not visible here.
# Cohort of adult burn patients for a study of vasopressor use in the UTMB extract. Every
# selection function takes and returns plain data frames so it can be tested on small in-memory
# tables. Each step function returns list(kept, excluded, ...): `kept` is the input without the
# excluded patients and `excluded` has StudyID and reason. cohort.csv and excluded_patients.csv
# written by run_utmb_vp_cohort() are patient-level; every other output is an aggregate.

# Drug patterns match the upper-cased text of SimpleGenericName, GenericName and MedicationName
# together, because SimpleGenericName is "*Unspecified" for many infusion rows. Word boundaries
# keep norepinephrine and racepinephrine out of the epinephrine pattern.
vp_drug_patterns <- c(
  norepinephrine = "NOREPINEPHRINE|LEVOPHED|NORADRENALINE",
  epinephrine = "\\bEPINEPHRINE\\b|\\bADRENALINE\\b",
  vasopressin = "VASOPRESSIN|VASOSTRICT",
  phenylephrine = "PHENYLEPHRINE|NEO-SYNEPHRINE",
  dopamine = "\\bDOPAMINE\\b",
  "angiotensin II" = "ANGIOTENSIN II|GIAPREZA"
)
vp_ephedrine_pattern <- "\\bEPHEDRINE\\b"
vp_inotrope_patterns <- c(dobutamine = "DOBUTAMINE", milrinone = "MILRINONE")
vp_midodrine_pattern <- "MIDODRINE"
vp_local_anaesthetic_pattern <- paste0("LIDOCAINE|BUPIVACAINE|ROPIVACAINE|MEPIVACAINE|ARTICAINE|",
                                       "PRILOCAINE|PROCAINE|ANESTHETIC|ANAESTHETIC")
vp_excluded_routes <- c("IRRIGATION", "TOPICAL", "INTRADERMAL", "INHALATION", "SUBCUTANEOUS",
                        "BUCCAL", "INTRAMUSCULAR", "OPHTHALMIC", "NASAL", "OTIC")
vp_infusion_route <- "IV INFUSION"
vp_infusion_unit_pattern <- "/(MIN|HR|H)$"
vp_bolus_routes <- c("SLOW IV PUSH", "INTRAVENOUS", "IV PUSH")
vp_bolus_units <- c("MCG", "MG")
vp_bolus_drugs <- c("phenylephrine", "epinephrine", "ephedrine")
vp_given_actions <- c("GIVEN", "NEW BAG", "RATE CHANGE", "RATE VERIFY", "DOSE/RATE VERIFY",
                      "RESTARTED", "BOLUS", "GIVEN BY PROVIDER")
vp_min_group <- 2L
vp_min_age <- 18
vp_medication_columns <- c("StudyID", "EncounterKey", "MedicationName", "GenericName",
                           "SimpleGenericName", "AdministrationRoute", "MedRoute",
                           "AdministrationAction", "AdministrationInstant", "DoseUnit")
vp_encounter_columns <- c("StudyID", "EncounterKey", "DerivedEncounterStatus",
                          "IsDerivedFromBilling", "AdmissionSource", "ArrivalMeans",
                          "AdmissionInstant", "DischargeInstant")
vp_admission_columns <- c("StudyID", "EncounterKey", "AdmissionDateKey", "DischargeDateKey",
                          "PatientClass", "AdmissionSource", "AdmissionOrigin",
                          "DischargeDisposition")
vp_ed_columns <- c("StudyID", "EncounterKey", "ArrivalInstant", "ArrivalMethod", "EdDisposition",
                   "DischargeDisposition")
vp_group_levels <- c(as.character(2:9), "unknown")
vp_match_levels <- c("starts near index", "contains index", "ED death")

vp_col <- function(df, name) {
  if (name %in% names(df)) as.character(df[[name]]) else rep(NA_character_, nrow(df))
}

vp_has <- function(x, pattern) {
  !is.na(x) & grepl(pattern, x, ignore.case = TRUE, perl = TRUE)
}

vp_clean <- function(x) toupper(trimws(as.character(x)))

# Timestamps (ISO with a space or T, or a date) and YYYYMMDD keys as UTC date-times; else NA.
vp_parse_times <- function(x) {
  x <- trimws(as.character(x))
  out <- as.POSIXct(rep(NA_real_, length(x)), origin = "1970-01-01", tz = "UTC")
  key <- !is.na(x) & grepl("^[0-9]{8}$", x)
  out[key] <- as.POSIXct(as.Date(x[key], format = "%Y%m%d"))
  iso <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)
  txt <- substr(sub("T", " ", x[iso], fixed = TRUE), 1, 19)
  txt <- ifelse(nchar(txt) == 10, paste(txt, "00:00:00"),
                ifelse(nchar(txt) == 16, paste0(txt, ":00"), txt))
  out[iso] <- as.POSIXct(txt, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  out
}

vp_result <- function(df, reason, extra = NULL) {
  drop <- !is.na(reason)
  kept <- df[!drop, , drop = FALSE]
  rownames(kept) <- NULL
  excluded <- data.frame(StudyID = as.character(df$StudyID[drop]), reason = reason[drop],
                         stringsAsFactors = FALSE)
  c(list(kept = kept, excluded = excluded), extra)
}

vp_reason_counts <- function(excluded) {
  if (nrow(excluded) == 0) return(data.frame(reason = character(), n = integer()))
  tab <- table(excluded$reason)
  data.frame(reason = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)
}

# Step 1: one row per patient with a burn record dated inside `window`. `burn` comes from
# extract_burn_records(). index_* is NA for patients without a record of group `min_group` or
# higher in the window. first_burn_date is the earliest record of any group in the window.
select_vp_index <- function(burn, window = burn_index_window, min_group = vp_min_group) {
  burn <- as.data.frame(burn)
  in_window <- !is.na(burn$date) & burn$date >= window[1] & burn$date <= window[2]
  win <- burn[in_window, , drop = FALSE]
  win <- win[order(win$StudyID, win$date, method = "radix"), , drop = FALSE]
  first <- win[!duplicated(win$StudyID), , drop = FALSE]
  severe <- win[!is.na(win$group) & win$group >= min_group, , drop = FALSE]
  idx <- select_burn_index(severe, window)
  at <- match(first$StudyID, idx$StudyID)
  data.frame(StudyID = first$StudyID, first_burn_date = first$date,
             index_date = idx$index_date[at], index_code = idx$index_code[at],
             index_group = idx$index_group[at], stringsAsFactors = FALSE)
}

# Step 1 result: patients with any burn record against those with one dated inside the window.
exclude_vp_outside_window <- function(burn, index) {
  ids <- data.frame(StudyID = sort(unique(as.character(burn$StudyID))), stringsAsFactors = FALSE)
  reason <- ifelse(ids$StudyID %in% index$StudyID, NA_character_,
                   "no burn record dated inside the index window")
  res <- vp_result(ids, reason)
  res$kept <- index[match(res$kept$StudyID, index$StudyID), , drop = FALSE]
  rownames(res$kept) <- NULL
  res
}

# Step 2 result: patients never coded at 20% or more in the window have no index date.
exclude_vp_low_burn_group <- function(index) {
  vp_result(index, ifelse(is.na(index$index_date),
                          "never coded at 20% body surface area or more in the window",
                          NA_character_))
}

# Step 3 result: adds age_at_index. A birth date after the index date counts as missing.
exclude_vp_minors <- function(cohort, demographics, min_age = vp_min_age) {
  demo <- as.data.frame(demographics)
  at <- match(cohort$StudyID, demo$StudyID)
  age <- utmb_age_years(vp_col(demo, "BirthDate")[at], cohort$index_date)
  age[!is.na(age) & age < 0] <- NA_real_
  cohort$age_at_index <- round(age, 2)
  reason <- ifelse(is.na(age), "age missing", ifelse(age < min_age, "age under 18", NA))
  vp_result(cohort, reason)
}

# Rows of `df` (StudyID, EncounterKey) whose encounter is neither Invalid nor billing-derived.
vp_usable_rows <- function(df, encounters) {
  enc <- as.data.frame(encounters)
  status <- vp_clean(vp_col(enc, "DerivedEncounterStatus"))
  bad <- (!is.na(status) & status == "INVALID") | utmb_flag(vp_col(enc, "IsDerivedFromBilling"))
  !paste(df$StudyID, df$EncounterKey) %in% paste(enc$StudyID, enc$EncounterKey)[bad]
}

# Step 4. The cohort admission is, in this order of preference: (a) the earliest usable "Inpt"
# row of hospital_admissions dated from `days_before` days before to `days_after` days after the
# index date ("starts near index"); (b) a usable "Inpt" stay that began earlier and contains the
# index date (discharge on or after it, or missing), the latest-starting one ("contains index");
# (c) for a patient with neither, an ED visit in the window that ended in death ("ED death").
# The episode starts at hospital arrival: for "starts near index" the admission start or an
# earlier ED arrival in the same window (episode_start, ed_arrival_before_admission,
# episode_ed_key); for "contains index" the later of the admission start and midnight of the
# index date, because the burn code was entered part way through the stay.
# Adds the admission columns used by later steps; `expired` and the *_source columns are
# internal inputs for the transfer step and the died_in_hospital flag.
select_vp_admission <- function(cohort, hospital_admissions, encounters, ed_visits,
                                days_before = 1, days_after = 2) {
  adm <- as.data.frame(hospital_admissions)
  enc <- as.data.frame(encounters)
  ed <- as.data.frame(ed_visits)
  enc_rows <- paste(enc$StudyID, enc$EncounterKey)
  enc_ok <- enc[vp_usable_rows(enc, enc), , drop = FALSE]
  enc_at <- function(df) {
    match(paste(df$StudyID, df$EncounterKey), paste(enc_ok$StudyID, enc_ok$EncounterKey))
  }
  pick <- function(column, at) vp_col(enc_ok, column)[at]

  a <- data.frame(
    StudyID = as.character(adm$StudyID), EncounterKey = vp_col(adm, "EncounterKey"),
    class = vp_clean(vp_col(adm, "PatientClass")),
    adm_date = parse_utmb_dates(vp_col(adm, "AdmissionDateKey")),
    dis_date = parse_utmb_dates(vp_col(adm, "DischargeDateKey")),
    ha_source = vp_col(adm, "AdmissionSource"), ha_origin = vp_col(adm, "AdmissionOrigin"),
    ha_disposition = vp_col(adm, "DischargeDisposition"), stringsAsFactors = FALSE
  )
  a <- a[vp_usable_rows(a, enc), , drop = FALSE]
  a$offset <- as.numeric(a$adm_date - cohort$index_date[match(a$StudyID, cohort$StudyID)])
  a$in_window <- !is.na(a$offset) & a$offset >= -days_before & a$offset <= days_after
  a_index <- cohort$index_date[match(a$StudyID, cohort$StudyID)]
  a$contains <- !a$in_window & !is.na(a$adm_date) & !is.na(a_index) & a$adm_date <= a_index &
    (is.na(a$dis_date) | a$dis_date >= a_index)

  e <- data.frame(
    StudyID = as.character(ed$StudyID), EncounterKey = vp_col(ed, "EncounterKey"),
    arrival = vp_parse_times(vp_col(ed, "ArrivalInstant")),
    method = vp_col(ed, "ArrivalMethod"),
    expired = vp_has(vp_col(ed, "DischargeDisposition"), "expired") |
      vp_has(vp_col(ed, "EdDisposition"), "expired"),
    stringsAsFactors = FALSE
  )
  e <- e[vp_usable_rows(e, enc), , drop = FALSE]
  e$offset <- as.numeric(as.Date(format(e$arrival, "%Y-%m-%d")) -
                           cohort$index_date[match(e$StudyID, cohort$StudyID)])
  e$in_window <- !is.na(e$offset) & e$offset >= -days_before & e$offset <= days_after

  near <- a[a$class == "INPT" & a$in_window, , drop = FALSE]
  near <- near[order(near$StudyID, near$adm_date, near$EncounterKey, method = "radix"), ]
  near <- near[!duplicated(near$StudyID), , drop = FALSE]
  near$match <- rep("starts near index", nrow(near))
  held <- a[a$class == "INPT" & a$contains & !a$StudyID %in% near$StudyID, , drop = FALSE]
  held <- held[order(held$StudyID, -as.numeric(held$adm_date), held$EncounterKey,
                     method = "radix"), , drop = FALSE]
  held <- held[!duplicated(held$StudyID), , drop = FALSE]
  held$match <- rep("contains index", nrow(held))
  inpt <- rbind(near, held)
  died <- e[e$expired & e$in_window, , drop = FALSE]
  died <- died[order(died$StudyID, died$arrival, method = "radix"), , drop = FALSE]
  died <- died[!duplicated(died$StudyID), , drop = FALSE]

  ids <- cohort$StudyID
  has_inpt <- ids %in% inpt$StudyID
  ed_death <- !has_inpt & ids %in% died$StudyID
  reason <- rep(NA_character_, length(ids))
  rest <- !has_inpt & !ed_death
  observation <- ids %in% a$StudyID[a$class %in% c("OBSERV", "RDU OBSERVATION") & a$in_window]
  ed_only <- ids %in% e$StudyID[e$in_window]
  outside <- ids %in% a$StudyID[a$class == "INPT"]
  reason[rest] <- ifelse(observation, "observation stay only",
                         ifelse(ed_only, "ED visit without admission",
                                ifelse(outside, "admission outside the window",
                                       "no inpatient admission near the burn")))[rest]

  keep <- is.na(reason)
  out <- cohort[keep, , drop = FALSE]
  m_in <- match(out$StudyID, inpt$StudyID)
  m_ed <- match(out$StudyID, died$StudyID)
  is_ed <- is.na(m_in)
  adm_at <- enc_at(inpt)[m_in]
  ed_enc_at <- enc_at(died)[m_ed]
  start <- vp_parse_times(pick("AdmissionInstant", adm_at))
  start[is.na(start)] <- as.POSIXct(inpt$adm_date[m_in], tz = "UTC")[is.na(start)]
  end <- vp_parse_times(pick("DischargeInstant", adm_at))
  end_day <- as.POSIXct(inpt$dis_date[m_in], tz = "UTC") + 86399
  end[is.na(end)] <- end_day[is.na(end)]
  ed_start <- died$arrival[m_ed]
  ed_end <- vp_parse_times(pick("DischargeInstant", ed_enc_at))
  ed_day <- as.POSIXct(as.Date(format(ed_start, "%Y-%m-%d")), tz = "UTC") + 86399
  ed_end[is.na(ed_end)] <- ed_day[is.na(ed_end)]
  start[is_ed] <- ed_start[is_ed]
  end[is_ed] <- ed_end[is_ed]

  kind <- ifelse(is_ed, "ED death", inpt$match[m_in])
  ed_at <- match(e$StudyID, out$StudyID)
  before <- !is.na(ed_at) & e$in_window & !is.na(e$arrival) & e$arrival <= start[ed_at] &
    kind[ed_at] == "starts near index"
  pre <- e[before, , drop = FALSE]
  pre <- pre[order(pre$StudyID, pre$arrival, method = "radix"), , drop = FALSE]
  pre <- pre[!duplicated(pre$StudyID), , drop = FALSE]
  m_pre <- match(out$StudyID, pre$StudyID)
  episode <- start
  episode[!is.na(m_pre)] <- pre$arrival[m_pre[!is.na(m_pre)]]
  index_midnight <- as.POSIXct(out$index_date, tz = "UTC")
  held_start <- kind == "contains index"
  episode[held_start] <- pmax(start, index_midnight)[held_start]

  window_ed <- e[e$in_window, , drop = FALSE]
  air_ed <- out$StudyID %in% window_ed$StudyID[vp_has(window_ed$method, "^Air EMS")]
  air_enc <- vp_has(pick("ArrivalMeans", adm_at), "^Air EMS")
  air_enc[is.na(air_enc)] <- FALSE
  out$entry_route <- ifelse(is_ed, "ED death", "admission")
  out$admission_match <- kind
  out$days_admission_to_index <- as.numeric(out$index_date -
                                              as.Date(format(start, "%Y-%m-%d")))
  out$admission_key <- ifelse(is_ed, died$EncounterKey[m_ed], inpt$EncounterKey[m_in])
  out$admission_start <- start
  out$admission_end <- end
  out$episode_start <- episode
  out$ed_arrival_before_admission <- !is.na(m_pre)
  out$episode_ed_key <- pre$EncounterKey[m_pre]
  out$air_ems_arrival <- (!is_ed & air_enc) | air_ed
  out$expired <- is_ed | vp_has(inpt$ha_disposition[m_in], "expired")
  out$enc_source <- ifelse(is_ed, NA_character_, pick("AdmissionSource", adm_at))
  out$ha_source <- ifelse(is_ed, NA_character_, inpt$ha_source[m_in])
  out$ha_origin <- ifelse(is_ed, NA_character_, inpt$ha_origin[m_in])
  rownames(out) <- NULL
  res <- vp_result(cohort, reason)
  res$kept <- out
  res
}

vp_transfer_labels <- c(enc = "encounters.AdmissionSource",
                        adm = "hospital_admissions.AdmissionSource",
                        origin = "hospital_admissions.AdmissionOrigin")

# Step 5. Excludes admissions flagged as transfers by any of three fields. ED death patients
# cannot be checked and are kept as "transfer status unknown". `breakdown` has the count per
# flag, the patients per combination of flags and the unknown count.
exclude_vp_transfers <- function(cohort) {
  flags <- cbind(
    enc = vp_has(cohort$enc_source, "transfer"),
    adm = vp_has(cohort$ha_source, "transfer"),
    origin = !is.na(cohort$ha_origin) & vp_clean(cohort$ha_origin) == "TRANSFER CENTER ADMISSION"
  )
  flags[cohort$entry_route == "ED death", ] <- FALSE
  any_flag <- rowSums(flags) > 0
  combo <- apply(flags, 1, function(f) paste(unname(vp_transfer_labels)[f], collapse = " + "))
  reason <- ifelse(any_flag, paste0("transfer: ", combo), NA_character_)
  per_flag <- data.frame(reason = paste0("flag: ", vp_transfer_labels),
                         n = as.integer(colSums(flags)), stringsAsFactors = FALSE)
  combos <- vp_reason_counts(data.frame(reason = paste0("combination: ", combo[any_flag])))
  unknown <- data.frame(reason = "transfer status unknown (ED death, kept)",
                        n = sum(cohort$entry_route == "ED death"), stringsAsFactors = FALSE)
  breakdown <- rbind(per_flag, combos, unknown)
  vp_result(cohort, reason, list(breakdown = breakdown))
}

# Classifies medication_administrations rows. Returns StudyID, EncounterKey, time, given, drug
# and category: "infusion" (the study exposure), "bolus", "other_vp" (a vasopressor drug in a
# route that is neither an infusion nor a bolus), "inotrope", "midodrine" or "none".
classify_vp_medications <- function(meds) {
  meds <- as.data.frame(meds)
  text <- toupper(paste(vp_col(meds, "SimpleGenericName"), vp_col(meds, "GenericName"),
                        vp_col(meds, "MedicationName")))
  drug <- rep(NA_character_, length(text))
  patterns <- c(vp_drug_patterns, ephedrine = vp_ephedrine_pattern, vp_inotrope_patterns,
                midodrine = vp_midodrine_pattern)
  for (name in rev(names(patterns))) drug[vp_has(text, patterns[[name]])] <- name

  route <- vp_clean(vp_col(meds, "AdministrationRoute"))
  med_route <- vp_clean(vp_col(meds, "MedRoute"))
  unit <- vp_clean(vp_col(meds, "DoseUnit"))
  blocked <- (!is.na(route) & route %in% vp_excluded_routes) |
    (!is.na(med_route) & med_route %in% vp_excluded_routes) |
    vp_has(text, vp_local_anaesthetic_pattern)
  infusion <- (!is.na(route) & route == vp_infusion_route) |
    (!is.na(unit) & grepl(vp_infusion_unit_pattern, unit, perl = TRUE))
  push <- !is.na(route) & route %in% vp_bolus_routes & !is.na(unit) & unit %in% vp_bolus_units

  category <- rep("none", length(text))
  is_vp <- !is.na(drug) & drug %in% names(vp_drug_patterns) & !blocked
  category[is_vp] <- "other_vp"
  category[is_vp & push & drug %in% vp_bolus_drugs] <- "bolus"
  category[is_vp & infusion] <- "infusion"
  category[!is.na(drug) & drug == "ephedrine" & !blocked & push] <- "bolus"
  category[!is.na(drug) & drug %in% names(vp_inotrope_patterns) & !blocked] <- "inotrope"
  category[!is.na(drug) & drug == "midodrine"] <- "midodrine"
  action <- vp_clean(vp_col(meds, "AdministrationAction"))
  data.frame(StudyID = as.character(meds$StudyID), EncounterKey = vp_col(meds, "EncounterKey"),
             time = vp_parse_times(vp_col(meds, "AdministrationInstant")),
             given = !is.na(action) & action %in% vp_given_actions,
             drug = ifelse(category == "none", NA_character_, drug), category = category,
             stringsAsFactors = FALSE)
}

# Given administrations that count as vasopressor exposure before hospital arrival (step 6):
# infusions, boluses other than ephedrine, other-route vasopressor rows and midodrine.
vp_prior_exposure_rows <- function(meds) {
  meds$given & (meds$category %in% c("infusion", "other_vp", "midodrine") |
                  (meds$category == "bolus" & meds$drug != "ephedrine"))
}

# Step 6. `meds` comes from classify_vp_medications().
exclude_vp_prior_exposure <- function(cohort, meds, days_before = 30) {
  rows <- meds[vp_prior_exposure_rows(meds) & !is.na(meds$time), , drop = FALSE]
  at <- match(rows$StudyID, cohort$StudyID)
  start <- cohort$episode_start[at]
  prior <- !is.na(at) & !is.na(start) & rows$time < start &
    rows$time >= start - days_before * 86400
  rows <- rows[prior, , drop = FALSE]
  hit <- cohort$StudyID %in% rows$StudyID
  reason <- ifelse(hit, paste0("vasopressor given in the ", days_before,
                               " days before hospital arrival"), NA_character_)
  by_category <- function(label, keep) {
    data.frame(reason = paste0("prior exposure includes: ", label),
               n = length(unique(rows$StudyID[keep])), stringsAsFactors = FALSE)
  }
  breakdown <- rbind(
    by_category("infusion", rows$category == "infusion"),
    by_category("bolus", rows$category == "bolus"),
    by_category("midodrine", rows$category == "midodrine"),
    by_category("other route", rows$category == "other_vp")
  )
  vp_result(cohort, reason, list(breakdown = breakdown))
}

# Medication rows (any drug, any action) that belong to each cohort episode: the admission or
# ED visit EncounterKey, or an administration time from episode start to admission end. For a
# stay that contains the index date only the time rule applies, so rows entered under the
# admission key before the episode start are not pulled in.
vp_admission_rows <- function(cohort, meds) {
  at <- match(meds$StudyID, cohort$StudyID)
  start <- cohort$episode_start[at]
  end <- cohort$admission_end[at]
  in_time <- !is.na(meds$time) & !is.na(start) & meds$time >= start &
    (is.na(end) | meds$time <= end)
  key <- meds$EncounterKey
  by_time_only <- !is.na(at) & cohort$admission_match[at] == "contains index"
  same_key <- !is.na(key) & !is.na(at) & !by_time_only &
    ((!is.na(cohort$admission_key[at]) & key == cohort$admission_key[at]) |
       (!is.na(cohort$episode_ed_key[at]) & key == cohort$episode_ed_key[at]))
  !is.na(at) & (in_time | same_key)
}

# Step 7. Without any medication row the absence of a vasopressor cannot be trusted.
exclude_vp_no_med_record <- function(cohort, meds) {
  has_rows <- cohort$StudyID %in% meds$StudyID[vp_admission_rows(cohort, meds)]
  vp_result(cohort, ifelse(has_rows, NA_character_, "no medication record during the stay"))
}

# Patient-level exposure from hospital arrival to discharge. `cohort` holds the step 7
# survivors. Only given administrations count. Vasopressor exposure (vp_any) is an infusion only.
build_vp_cohort <- function(cohort, demographics, meds) {
  rows <- meds[vp_admission_rows(cohort, meds) & meds$given, , drop = FALSE]
  infusion <- rows[rows$category == "infusion", , drop = FALSE]
  infusion <- infusion[order(infusion$StudyID, infusion$time, method = "radix"), , drop = FALSE]
  first <- infusion[!duplicated(infusion$StudyID) & !is.na(infusion$time), , drop = FALSE]
  has <- function(category) cohort$StudyID %in% rows$StudyID[rows$category == category]
  drugs <- vapply(split(infusion$drug, infusion$StudyID),
                  function(d) paste(sort(unique(d)), collapse = ";"), character(1))
  drug_list <- unname(drugs[cohort$StudyID])
  drug_list[is.na(drug_list)] <- ""

  demo <- as.data.frame(demographics)
  death <- parse_utmb_dates(vp_col(demo, "DeathDate")[match(cohort$StudyID, demo$StudyID)])
  start_day <- as.Date(format(cohort$admission_start, "%Y-%m-%d"))
  end_day <- as.Date(format(cohort$admission_end, "%Y-%m-%d"))
  death_in_stay <- !is.na(death) & !is.na(start_day) & death >= start_day &
    (is.na(end_day) | death <= end_day)
  first_time <- first$time[match(cohort$StudyID, first$StudyID)]
  fmt <- function(x) format(x, "%Y-%m-%d %H:%M:%S")
  data.frame(
    StudyID = cohort$StudyID, first_burn_date = format(cohort$first_burn_date),
    index_date = format(cohort$index_date), index_code = cohort$index_code,
    index_group = cohort$index_group, age_at_index = cohort$age_at_index,
    entry_route = cohort$entry_route, admission_match = cohort$admission_match,
    days_admission_to_index = cohort$days_admission_to_index,
    admission_key = cohort$admission_key,
    admission_start = fmt(cohort$admission_start), admission_end = fmt(cohort$admission_end),
    length_of_stay_days = round(as.numeric(difftime(cohort$admission_end, cohort$admission_start,
                                                    units = "days")), 2),
    episode_start = fmt(cohort$episode_start),
    hours_admission_to_episode_start = round(as.numeric(difftime(cohort$episode_start,
                                                                 cohort$admission_start,
                                                                 units = "hours")), 2),
    ed_arrival_before_admission = cohort$ed_arrival_before_admission,
    air_ems_arrival = cohort$air_ems_arrival, died_in_hospital = cohort$expired | death_in_stay,
    vp_any = !is.na(first_time), vp_first_time = fmt(first_time),
    hours_arrival_to_first_vp = round(as.numeric(difftime(first_time, cohort$episode_start,
                                                          units = "hours")), 2),
    vp_started_before_admission = !is.na(first_time) & first_time < cohort$admission_start,
    vp_drugs = drug_list, n_vp_drugs = lengths(strsplit(drug_list, ";", fixed = TRUE)),
    inotrope_any = has("inotrope"), vp_bolus_any = has("bolus"), midodrine_any = has("midodrine"),
    stringsAsFactors = FALSE
  )
}

vp_pct <- function(n, total) if (total > 0) round(100 * n / total, 1) else rep(0, length(n))

# Aggregate description of vasopressor use in the final cohort (one row per statistic).
summarise_vp_use <- function(patients) {
  n <- nrow(patients)
  row <- function(section, variable, level, n_pat, base = n, hours = NULL) {
    q <- rep(NA_real_, 3)
    if (length(hours) > 0) q <- stats::quantile(hours, c(0.5, 0.25, 0.75), names = FALSE)
    data.frame(section = section, variable = variable, level = level, n = n_pat,
               pct = vp_pct(n_pat, base), median = round(q[1], 2), q1 = round(q[2], 2),
               q3 = round(q[3], 2), stringsAsFactors = FALSE)
  }
  users <- patients[patients$vp_any, , drop = FALSE]
  parts <- list(row("overall", "patients", "all", n),
                row("overall", "vasopressor_infusion", "any", nrow(users)),
                row("time_to_first_vasopressor_hours", "vasopressor_infusion", "all users",
                    nrow(users), nrow(users), users$hours_arrival_to_first_vp))
  drug_names <- names(vp_drug_patterns)
  for (d in drug_names) {
    has_d <- vapply(strsplit(patients$vp_drugs, ";", fixed = TRUE), function(x) d %in% x,
                    logical(1))
    parts[[length(parts) + 1]] <- row("per_drug", d, "patients", sum(has_d))
  }
  n_drugs <- pmin(patients$n_vp_drugs, 3L)
  for (k in 0:3) {
    parts[[length(parts) + 1]] <- row("number_of_drugs", "n_vp_drugs",
                                      if (k == 3) "3 or more" else as.character(k),
                                      sum(n_drugs == k))
  }
  group <- ifelse(is.na(patients$index_group), "unknown", as.character(patients$index_group))
  for (g in vp_group_levels) {
    in_g <- group == g
    if (!any(in_g)) next
    sub <- patients[in_g, , drop = FALSE]
    parts[[length(parts) + 1]] <- row("by_index_group", "vasopressor_infusion",
                                      paste0("group ", g), sum(sub$vp_any), nrow(sub),
                                      sub$hours_arrival_to_first_vp[sub$vp_any])
  }
  for (m in vp_match_levels) {
    sub <- patients[patients$admission_match == m, , drop = FALSE]
    if (nrow(sub) == 0) next
    parts[[length(parts) + 1]] <- row("by_admission_match", "vasopressor_infusion", m,
                                      sum(sub$vp_any), nrow(sub),
                                      sub$hours_arrival_to_first_vp[sub$vp_any])
  }
  for (v in c("vp_started_before_admission", "inotrope_any", "vp_bolus_any", "midodrine_any",
              "air_ems_arrival", "died_in_hospital")) {
    parts[[length(parts) + 1]] <- row("other", v, "yes", sum(patients[[v]]))
  }
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

vp_flow_row <- function(step, name, rule, result) {
  n_kept <- nrow(result$kept)
  n_out <- nrow(result$excluded)
  data.frame(step = step, step_name = name, rule = rule, n_in = n_kept + n_out,
             n_excluded = n_out, n_remaining = n_kept, stringsAsFactors = FALSE)
}

# Stops when a step does not start from the patients the previous step left.
check_vp_flow <- function(flow) {
  ok <- all(flow$n_in - flow$n_excluded == flow$n_remaining) &&
    all(flow$n_in[-1] == flow$n_remaining[-nrow(flow)])
  if (!ok) stop("The patient flow does not add up.", call. = FALSE)
  invisible(flow)
}

# Reasons shown in the side box of a step: the exclusion reasons with counts, except that the
# transfer step shows one count per flagged field instead of every combination.
vp_side_reasons <- function(result) {
  flags <- result$breakdown[grepl("^flag: ", result$breakdown$reason), , drop = FALSE]
  if (!is.null(result$breakdown) && nrow(flags) > 0) {
    flags$reason <- sub("^flag: ", "transfer flag: ", flags$reason)
    return(flags[flags$n > 0, c("reason", "n"), drop = FALSE])
  }
  vp_reason_counts(result$excluded)
}

# Vertical flow diagram: one box per step with the step name and the patients remaining, and a
# side box with the number excluded and the reasons (`reasons` has step, reason and n). Box
# heights follow the number of text lines; y units are text lines. Uses theme_burn() colours and
# save_figure() from R/profile_figures.R.
write_vp_flow_figure <- function(run_dir, flow, reasons = NULL) {
  fig_dir <- file.path(run_dir, "figures")
  dir.create(fig_dir, showWarnings = FALSE)
  k <- nrow(flow)
  wrap <- function(x, width) {
    vapply(x, function(s) paste(strwrap(s, width), collapse = "\n"), character(1),
           USE.NAMES = FALSE)
  }
  fmt <- function(x) format(x, big.mark = ",", trim = TRUE)
  n_lines <- function(x) lengths(strsplit(x, "\n", fixed = TRUE))
  side_label <- function(i) {
    head <- paste0("Excluded n = ", fmt(flow$n_excluded[i]))
    if (is.null(reasons) || flow$n_excluded[i] == 0) return(head)
    r <- reasons[reasons$step == flow$step[i] & reasons$n > 0, , drop = FALSE]
    if (nrow(r) == 0) return(head)
    r <- r[order(-r$n, r$reason), , drop = FALSE]
    paste(c(head, wrap(paste0(r$reason, ": ", fmt(r$n)), 58)), collapse = "\n")
  }
  main <- data.frame(
    label = c(paste0("Patients with a burn record\nn = ", fmt(flow$n_in[1])),
              paste0(wrap(flow$step_name, 30), "\nn = ", fmt(flow$n_remaining))),
    stringsAsFactors = FALSE
  )
  side <- data.frame(label = vapply(seq_len(k), side_label, character(1)),
                     stringsAsFactors = FALSE)
  pad <- 1.4
  main$h <- n_lines(main$label) + pad
  side$h <- n_lines(side$label) + pad
  step_dist <- pmax((main$h[-(k + 1)] + main$h[-1]) / 2 + 2.5, side$h + 0.6)
  main$y <- -c(0, cumsum(step_dist))
  side$y <- (main$y[-(k + 1)] + main$y[-1]) / 2
  arrows <- data.frame(y = main$y[-(k + 1)] - main$h[-(k + 1)] / 2,
                       yend = main$y[-1] + main$h[-1] / 2)
  top <- main$y[1] + main$h[1] / 2
  bottom <- main$y[k + 1] - main$h[k + 1] / 2
  p <- ggplot2::ggplot() +
    ggplot2::geom_segment(data = arrows, ggplot2::aes(x = 0, xend = 0, y = y, yend = yend),
                          colour = fig_colours$muted,
                          arrow = ggplot2::arrow(length = ggplot2::unit(2, "mm"))) +
    ggplot2::geom_segment(data = side, ggplot2::aes(x = 0, xend = 2.4, y = y, yend = y),
                          colour = fig_colours$muted) +
    ggplot2::geom_rect(data = main, ggplot2::aes(xmin = -2.2, xmax = 2.2, ymin = y - h / 2,
                                                 ymax = y + h / 2),
                       fill = fig_sequential[1], colour = fig_sequential[3]) +
    ggplot2::geom_text(data = main, ggplot2::aes(x = 0, y = y, label = label), size = 3,
                       colour = fig_colours$ink, lineheight = 0.95) +
    ggplot2::geom_rect(data = side, ggplot2::aes(xmin = 2.4, xmax = 7.4, ymin = y - h / 2,
                                                 ymax = y + h / 2),
                       fill = fig_diverging[["mid"]], colour = fig_colours$axis) +
    ggplot2::geom_text(data = side, ggplot2::aes(x = 2.6, y = y, label = label), size = 2.7,
                       colour = fig_colours$ink_secondary, lineheight = 0.95, hjust = 0) +
    ggplot2::scale_x_continuous(limits = c(-2.4, 7.6)) +
    ggplot2::scale_y_continuous(limits = c(bottom, top)) +
    ggplot2::labs(title = "Vasopressor cohort: patient flow") +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = fig_colours$surface,
                                                           colour = NA),
                   plot.title = ggplot2::element_text(colour = fig_colours$ink, hjust = 0,
                                                      margin = ggplot2::margin(b = 6)),
                   plot.margin = ggplot2::margin(10, 10, 10, 10))
  save_figure(p, file.path(fig_dir, "cohort_flow.png"), width = 8,
              height = 0.17 * (top - bottom) + 1)
  invisible(fig_dir)
}

# Reads only `columns` of a UTMB table (those present) as character columns.
read_utmb_columns <- function(path, columns) {
  header <- names(read_utmb_table(path, header_only = TRUE))
  keep <- intersect(columns, header)
  dt <- data.table::fread(path, select = keep, colClasses = "character",
                          na.strings = utmb_missing_strings, showProgress = FALSE,
                          data.table = TRUE)
  dt
}

# Runs the cohort selection and writes
# <root>/output/utmb/vp_cohort_<YYYYmmdd_HHMMSS>[_<label>]/. Nothing is written unless `root` is
# confirmed by PROJECT_VERSION. Returns the run folder.
run_utmb_vp_cohort <- function(data_dir, root, label = NULL, window_pad_days = 30,
                               admission_days_before = 1, admission_days_after = 2,
                               prior_days = 30,
                               progress = function(...) cat(..., "\n", sep = "")) {
  files <- utmb_table_files(data_dir)
  needed <- c("demographics", "diagnoses", "encounters", "hospital_admissions", "ed_visits",
              "medication_administrations")
  absent <- setdiff(needed, names(files))
  if (length(absent) > 0) {
    stop("Required table(s) not found in ", data_dir, ": ", paste(absent, collapse = ", "),
         call. = FALSE)
  }
  run_dir <- utmb_run_dir(root, "vp_cohort", label)
  started <- Sys.time()
  step <- function(text) {
    elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    progress(sprintf("[%.0f s] %s", elapsed, text))
  }

  dx <- read_utmb_columns(files[["diagnoses"]], c("StudyID", "CodeType", "Code", "StartDate",
                                                  "Type", "EncounterKey"))
  require_utmb_columns(dx, "diagnoses", c("StudyID", "CodeType", "Code", "StartDate"))
  burn <- extract_burn_records(dx)
  rm(dx)
  demographics <- read_utmb_columns(files[["demographics"]], c("StudyID", "BirthDate", "DeathDate"))
  encounters <- read_utmb_columns(files[["encounters"]], vp_encounter_columns)
  admissions <- read_utmb_columns(files[["hospital_admissions"]], vp_admission_columns)
  ed_visits <- read_utmb_columns(files[["ed_visits"]], vp_ed_columns)
  require_utmb_columns(encounters, "encounters", c("StudyID", "EncounterKey"))
  require_utmb_columns(admissions, "hospital_admissions", c("StudyID", "EncounterKey"))
  require_utmb_columns(ed_visits, "ed_visits", c("StudyID", "EncounterKey"))
  step(sprintf("tables read: %s burn records", format(nrow(burn), big.mark = ",")))

  window <- burn_effective_window(window_pad_days)
  acc <- new.env()
  acc$flow <- list()
  acc$excluded <- list()
  acc$breakdown <- list()
  acc$reasons <- list()
  record <- function(n, name, rule, result) {
    acc$flow[[n]] <- vp_flow_row(n, name, rule, result)
    if (nrow(result$excluded) > 0) acc$excluded[[n]] <- cbind(step = n, result$excluded)
    parts <- list(vp_reason_counts(result$excluded), result$breakdown)
    b <- do.call(rbind, parts[!vapply(parts, is.null, logical(1))])
    if (nrow(b) > 0) acc$breakdown[[n]] <- cbind(step = n, b)
    side <- vp_side_reasons(result)
    if (nrow(side) > 0) acc$reasons[[n]] <- cbind(step = n, side)
    step(sprintf("step %d %s: %d remaining", n, name, nrow(result$kept)))
    result$kept
  }

  index <- select_vp_index(burn, window)
  cohort <- record(1, "Burn record in window",
                   paste0("Burn record (T31.* or 948.*) dated ", window[1], " to ", window[2]),
                   exclude_vp_outside_window(burn, index))
  cohort <- record(2, "Index event at 20% or more",
                   "First burn record with group 2 or higher in the window",
                   exclude_vp_low_burn_group(cohort))
  cohort <- record(3, "Adults", sprintf("Age at index date of %d years or more", vp_min_age),
                   exclude_vp_minors(cohort, demographics))
  cohort <- record(4, "Acute inpatient admission",
                   sprintf(paste0("Inpatient admission starting from %d day before to %d days ",
                                  "after the index date, or a stay containing it; else ED death"),
                           admission_days_before, admission_days_after),
                   select_vp_admission(cohort, admissions, encounters, ed_visits,
                                       admission_days_before, admission_days_after))
  cohort <- record(5, "Not a transfer",
                   "No transfer in encounters.AdmissionSource, AdmissionSource or AdmissionOrigin",
                   exclude_vp_transfers(cohort))
  rm(admissions, ed_visits)

  meds <- read_utmb_columns(files[["medication_administrations"]], vp_medication_columns)
  require_utmb_columns(meds, "medication_administrations",
                       c("StudyID", "EncounterKey", "AdministrationInstant"))
  meds <- meds[meds[["StudyID"]] %in% cohort$StudyID, ]
  meds <- classify_vp_medications(meds)
  invisible(gc())
  step(sprintf("medication rows of cohort patients: %s", format(nrow(meds), big.mark = ",")))
  cohort <- record(6, "No prior vasopressor",
                   sprintf("No vasopressor given in the %d days before hospital arrival",
                           prior_days),
                   exclude_vp_prior_exposure(cohort, meds, prior_days))
  cohort <- record(7, "Medication record present",
                   "At least one medication administration row from hospital arrival to discharge",
                   exclude_vp_no_med_record(cohort, meds))

  patients <- build_vp_cohort(cohort, demographics, meds)
  vp_table <- summarise_vp_use(patients)
  flow <- check_vp_flow(do.call(rbind, acc$flow))
  breakdown <- do.call(rbind, acc$breakdown)
  excluded <- if (length(acc$excluded) == 0) {
    data.frame(StudyID = character(), step = integer(), reason = character())
  } else {
    do.call(rbind, acc$excluded)
  }
  names(excluded)[names(excluded) == "step"] <- "step_excluded"
  excluded <- excluded[, c("StudyID", "step_excluded", "reason")]

  write_csv <- function(x, name) data.table::fwrite(x, file.path(run_dir, name), na = "")
  write_csv(flow, "cohort_flow.csv")
  write_csv(breakdown, "exclusion_breakdown.csv")
  write_csv(patients, "cohort.csv")
  write_csv(excluded, "excluded_patients.csv")
  write_csv(vp_table, "vasopressor_summary.csv")
  write_vp_flow_figure(run_dir, flow, do.call(rbind, acc$reasons))
  writeLines(vp_cohort_summary_lines(flow, breakdown, vp_table, window, window_pad_days,
                                     admission_days_before, admission_days_after, prior_days,
                                     as.numeric(difftime(Sys.time(), started, units = "secs"))),
             file.path(run_dir, "summary.txt"))
  progress("Output folder: ", run_dir)
  invisible(run_dir)
}

vp_cohort_summary_lines <- function(flow, breakdown, vp_table, window, pad, days_before,
                                    days_after, prior_days, total_seconds) {
  fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  widened <- if (pad > 0) sprintf(" (widened by %d days)", as.integer(pad)) else ""
  stat_line <- function(r) {
    sprintf("  %s %s: %s (%s%%)", r$variable, r$level, fmt(r$n), r$pct)
  }
  section <- function(name) vp_table[vp_table$section == name, , drop = FALSE]
  time_row <- section("time_to_first_vasopressor_hours")
  c(
    "UTMB vasopressor cohort summary", "",
    "WARNING: cohort.csv and excluded_patients.csv in this folder are PATIENT-LEVEL (one row",
    "per StudyID). They must not be shared or committed. All other files hold aggregate counts.",
    "", sprintf("Run time: %.0f s.", total_seconds), "",
    "Definitions",
    "  Burn record: diagnoses row with ICD-10-CM T31.* or ICD-9-CM 948.*. Group: first digit after",
    "  the dot (tenths of body surface area); group 2 or higher means 20% or more.",
    sprintf("  Index window: %s to %s%s.", window[1], window[2], widened),
    sprintf("  Admission: earliest usable Inpt row starting from %d day before to %d days after",
            days_before, days_after),
    "  the index date (admission_match starts near index). If there is none, the latest-starting",
    "  usable Inpt stay that began earlier and contains the index date (contains index). Invalid",
    "  and billing-derived encounters are never used. A patient with neither who died in the ED",
    "  in the same window is kept with entry_route ED death.",
    "  Episode start: hospital arrival (the admission start or an earlier ED arrival in the",
    "  window) for starts near index and ED death; for contains index the later of the admission",
    "  start and midnight of the index date, so vasopressors given earlier in the stay count as",
    "  prior exposure, not as exposure.",
    "  Transfer: encounters.AdmissionSource or hospital_admissions.AdmissionSource containing",
    "  Transfer, or AdmissionOrigin equal to Transfer Center Admission.",
    sprintf("  Prior exposure: any vasopressor, bolus or midodrine given in the %d days before",
            prior_days),
    "  hospital arrival (the earlier of an ED arrival in the window and the admission start).",
    "  Only actions that mean the drug was given count.",
    "  Vasopressor exposure: norepinephrine, epinephrine, vasopressin, phenylephrine, dopamine or",
    "  angiotensin II as an infusion from hospital arrival to discharge. Boluses, midodrine and",
    "  the inotropes dobutamine and milrinone are reported separately. Ephedrine is never an",
    "  exposure.",
    "", "Patient flow (step, name, in, excluded, remaining)",
    sprintf("  %d. %s: %s, %s, %s", flow$step, flow$step_name, fmt(flow$n_in),
            fmt(flow$n_excluded), fmt(flow$n_remaining)),
    "", "Exclusion breakdown",
    sprintf("  step %d: %s: %s", breakdown$step, breakdown$reason, fmt(breakdown$n)),
    "", "Vasopressor use in the final cohort",
    stat_line(vp_table[vp_table$section == "overall", ][1, ]),
    stat_line(vp_table[vp_table$section == "overall", ][2, ]),
    sprintf("  Hours from admission to first vasopressor: median %s (%s to %s)",
            time_row$median, time_row$q1, time_row$q3),
    "  Per drug:", if (nrow(section("per_drug")) > 0) paste0("  ", stat_line(section("per_drug"))),
    "  Number of drugs:", paste0("  ", stat_line(section("number_of_drugs"))),
    "  By index group:", paste0("  ", stat_line(section("by_index_group"))),
    "  By admission match:", paste0("  ", stat_line(section("by_admission_match"))),
    "  Other:", paste0("  ", stat_line(section("other")))
  )
}
# nolint end
