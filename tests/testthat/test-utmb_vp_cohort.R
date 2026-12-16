for (f in list.files(testthat::test_path("..", "..", "R", "utmb"), pattern = "\\.R$",
                     full.names = TRUE)) {
  source(f)
}

has_dash <- function(x) {
  any(grepl("\\u2013", x, fixed = TRUE) | grepl("\\u2014", x, fixed = TRUE))
}

burn_df <- function(...) {
  d <- data.frame(..., stringsAsFactors = FALSE)
  for (col in c("Type", "EncounterKey")) {
    if (!col %in% names(d)) d[[col]] <- NA_character_
  }
  d
}

at_time <- function(x) as.POSIXct(x, tz = "UTC")

test_that("the index is the first record at 20% or more, not an earlier lower group", {
  burn <- burn_df(
    StudyID = c("a", "a", "a", "b", "c", "d"), code_system = "ICD-10",
    Code = c("T31.1", "T31.2", "T31.5", "T31.1", "T31.3", "T31.4"),
    group = c(1L, 2L, 5L, 1L, 3L, 4L),
    date = as.Date(c("2020-01-01", "2020-02-01", "2020-02-01", "2020-01-01", "2014-01-01",
                     "2020-03-01"))
  )
  idx <- select_vp_index(burn, burn_effective_window(0))
  expect_equal(idx$StudyID, c("a", "b", "d"))
  expect_equal(idx$first_burn_date, as.Date(c("2020-01-01", "2020-01-01", "2020-03-01")))
  expect_equal(idx$index_date[idx$StudyID == "a"], as.Date("2020-02-01"))
  expect_equal(idx$index_group[idx$StudyID == "a"], 5L)
  expect_true(is.na(idx$index_date[idx$StudyID == "b"]))
  expect_equal(idx$index_code[idx$StudyID == "d"], "T31.4")
})

test_that("steps 1 and 2 report patients outside the window and below 20%", {
  burn <- burn_df(StudyID = c("a", "b", "c"), code_system = "ICD-10", Code = "T31.2",
                  group = c(2L, 1L, 2L),
                  date = as.Date(c("2020-01-01", "2020-01-01", "2010-01-01")))
  idx <- select_vp_index(burn)
  s1 <- exclude_vp_outside_window(burn, idx)
  expect_equal(s1$excluded$StudyID, "c")
  expect_equal(nrow(s1$kept), 2)
  s2 <- exclude_vp_low_burn_group(s1$kept)
  expect_equal(s2$excluded$StudyID, "b")
  expect_equal(s2$kept$StudyID, "a")
})

test_that("exclude_vp_minors keeps adults and reports missing age separately", {
  cohort <- data.frame(StudyID = c("a", "b", "c", "d", "e", "f"),
                       index_date = as.Date("2020-01-01"), stringsAsFactors = FALSE)
  demo <- data.frame(StudyID = c("a", "b", "c", "d", "f"),
                     BirthDate = c("1980-05-05", "2005-01-01", "2001-06-01", NA, "2021-01-01"),
                     stringsAsFactors = FALSE)
  res <- exclude_vp_minors(cohort, demo)
  expect_equal(res$kept$StudyID, c("a", "c"))
  expect_equal(res$kept$age_at_index[1], 39.66, tolerance = 0.01)
  expect_equal(setNames(res$excluded$reason, res$excluded$StudyID),
               c(b = "age under 18", d = "age missing", e = "age missing", f = "age missing"))
})

adm_cohort <- function(ids) {
  data.frame(StudyID = ids, index_date = as.Date("2020-03-10"), stringsAsFactors = FALSE)
}

adm_enc <- data.frame(
  StudyID = c("A1", "A2", "A2", "A3", "A4", "A5", "A6", "A6b", "A7", "A10", "A11", "A11"),
  EncounterKey = c("1", "2", "20", "3", "4", "5", "6", "66", "7", "10", "11", "111"),
  DerivedEncounterStatus = c("Complete", "Complete", "Complete", "Complete", "Complete",
                             "Complete", "Invalid", "Complete", "Complete", "Complete",
                             "Complete", "Complete"),
  IsDerivedFromBilling = c(0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0),
  AdmissionSource = c("Non-Health Care Facility", rep(NA, 11)),
  ArrivalMeans = c("Air EMS (Helicopter)", rep(NA, 11)),
  AdmissionInstant = c("2020-03-10 06:00:00", rep(NA, 11)),
  DischargeInstant = c("2020-03-20 12:00:00", rep(NA, 11)), stringsAsFactors = FALSE
)
adm_rows <- data.frame(
  StudyID = c("A1", "A2", "A2", "A3", "A4", "A5", "A6", "A7", "A10", "A11", "A11"),
  EncounterKey = c("1", "2", "20", "3", "4", "5", "6", "7", "10", "11", "111"),
  AdmissionDateKey = c("20200310", "20200309", "20200305", "20200313", "20200310", "20200310",
                       "20200310", "20200310", "20200310", "20200311", "20200310"),
  DischargeDateKey = "20200315",
  PatientClass = c("Inpt", "Inpt", "Inpt", "Inpt", "Observ", "RDU Observation", "Inpt", "Inpt",
                   "Inpt", "Inpt", "Observ"),
  AdmissionSource = NA, AdmissionOrigin = NA, DischargeDisposition = "Home",
  stringsAsFactors = FALSE
)
adm_ed <- data.frame(
  StudyID = c("A6", "A9", "A10", "A12", "A13"), EncounterKey = c("61", "90", "100", "120", "130"),
  ArrivalInstant = c("2020-03-10 02:00:00", "2020-03-11 01:00:00", "2020-03-10 03:00:00",
                     "2020-03-10 04:00:00", "2020-03-15 04:00:00"),
  ArrivalMethod = c("Walk-in", "Air EMS", "Walk-in", "Walk-in", "Walk-in"),
  EdDisposition = c("Admit", "Expired", "Expired", "Discharge", "Expired"),
  DischargeDisposition = c(NA, "7Z- Expired", NA, NA, "7Z- Expired"), stringsAsFactors = FALSE
)

test_that("select_vp_admission picks the admission in the window and reports each sub-reason", {
  ids <- c("A1", "A2", "A3", "A4", "A5", "A6", "A7", "A8", "A9", "A10", "A11", "A12", "A13")
  res <- select_vp_admission(adm_cohort(ids), adm_rows, adm_enc, adm_ed)
  expect_equal(res$kept$StudyID, c("A1", "A2", "A9", "A10", "A11"))
  expect_equal(res$kept$entry_route, c("admission", "admission", "ED death", "admission",
                                       "admission"))
  expect_equal(res$kept$admission_key, c("1", "2", "90", "10", "11"))
  reasons <- setNames(res$excluded$reason, res$excluded$StudyID)
  expect_equal(reasons[["A3"]], "admission outside the window")
  expect_equal(reasons[["A4"]], "observation stay only")
  expect_equal(reasons[["A5"]], "observation stay only")
  expect_equal(reasons[["A6"]], "ED visit without admission")
  expect_equal(reasons[["A12"]], "ED visit without admission")
  expect_equal(reasons[["A7"]], "no inpatient admission near the burn")
  expect_equal(reasons[["A8"]], "no inpatient admission near the burn")
  expect_equal(reasons[["A13"]], "no inpatient admission near the burn")
})

test_that("admission times, air EMS arrival and ED death details are filled", {
  res <- select_vp_admission(adm_cohort(c("A1", "A2", "A9")), adm_rows, adm_enc, adm_ed)
  k <- res$kept
  expect_equal(k$admission_start[1], at_time("2020-03-10 06:00:00"))
  expect_equal(k$admission_end[1], at_time("2020-03-20 12:00:00"))
  expect_equal(k$admission_start[2], at_time("2020-03-09 00:00:00"))
  expect_equal(k$admission_end[2], at_time("2020-03-15 23:59:59"))
  expect_equal(k$air_ems_arrival, c(TRUE, FALSE, TRUE))
  expect_equal(k$expired, c(FALSE, FALSE, TRUE))
  expect_equal(k$admission_start[3], at_time("2020-03-11 01:00:00"))
})

test_that("the admission window arguments change which admissions count", {
  res <- select_vp_admission(adm_cohort(c("A2", "A3")), adm_rows, adm_enc, adm_ed,
                             days_before = 0, days_after = 3)
  expect_equal(res$kept$StudyID, c("A2", "A3"))
  expect_equal(res$kept$admission_match, c("contains index", "starts near index"))
  res <- select_vp_admission(adm_cohort(c("A2", "A3")), adm_rows, adm_enc, adm_ed,
                             days_before = 0, days_after = 2)
  expect_equal(res$kept$StudyID, "A2")
  expect_equal(res$excluded$StudyID, "A3")
  expect_equal(res$excluded$reason, "admission outside the window")
})

test_that("an admission wins over an ED death in the same window", {
  res <- select_vp_admission(adm_cohort("A10"), adm_rows, adm_enc, adm_ed)
  expect_equal(res$kept$entry_route, "admission")
})

transfer_cohort <- data.frame(
  StudyID = c("t1", "t2", "t3", "t4", "t5", "t6", "t7"),
  entry_route = c(rep("admission", 6), "ED death"),
  enc_source = c("Transfer from a Hospital (Different Facility)", NA, NA,
                 "TDC Transfers from Another Hospital", "Non-Health Care Facility", NA, NA),
  ha_source = c(NA, "transfer from another hospital", NA, "Transfer from X", NA, NA, NA),
  ha_origin = c(NA, NA, "Transfer Center Admission", NA, NA, "Direct", NA),
  stringsAsFactors = FALSE
)

test_that("exclude_vp_transfers flags each field, counts overlaps and keeps ED deaths", {
  res <- exclude_vp_transfers(transfer_cohort)
  expect_equal(res$kept$StudyID, c("t5", "t6", "t7"))
  expect_equal(res$excluded$StudyID, c("t1", "t2", "t3", "t4"))
  b <- setNames(res$breakdown$n, res$breakdown$reason)
  expect_equal(b[["flag: encounters.AdmissionSource"]], 2)
  expect_equal(b[["flag: hospital_admissions.AdmissionSource"]], 2)
  expect_equal(b[["flag: hospital_admissions.AdmissionOrigin"]], 1)
  expect_equal(b[["combination: encounters.AdmissionSource"]], 1)
  expect_equal(b[["combination: encounters.AdmissionSource + hospital_admissions.AdmissionSource"]],
               1)
  expect_equal(b[["transfer status unknown (ED death, kept)"]], 1)
})

med_row <- function(...) {
  d <- data.frame(..., stringsAsFactors = FALSE)
  for (col in c("MedicationName", "GenericName", "SimpleGenericName", "AdministrationRoute",
                "MedRoute", "AdministrationAction", "DoseUnit")) {
    if (!col %in% names(d)) d[[col]] <- NA_character_
  }
  d$StudyID <- "p"
  d$EncounterKey <- "1"
  d$AdministrationInstant <- "2020-03-10 10:00:00"
  d
}

classify <- function(...) {
  m <- classify_vp_medications(med_row(...)) # nolint: object_usage_linter.
  paste(m$category, m$drug, m$given)
}

test_that("infusions are found through MedicationName when the generic is unspecified", {
  m <- med_row(
    MedicationName = c("NOREPINEPHRINE STD 4/250", "EPINEPHRINE 4 MG/250 ML INFUSION",
                       "VASOPRESSIN 20 UNITS/50 ML INFUSION", "PHENYLEPHRINE CONC 50/250",
                       "DOPAMINE 400 MG/250 ML", "ANGIOTENSIN II 2.5 MG/mL"),
    SimpleGenericName = "*Unspecified", GenericName = NA,
    AdministrationRoute = "IV Infusion", DoseUnit = "mcg/kg/min", AdministrationAction = "New Bag"
  )
  out <- classify_vp_medications(m)
  expect_equal(out$category, rep("infusion", 6))
  expect_equal(out$drug, c("norepinephrine", "epinephrine", "vasopressin", "phenylephrine",
                           "dopamine", "angiotensin II"))
  expect_true(all(out$given))
  expect_equal(out$time[1], at_time("2020-03-10 10:00:00"))
})

test_that("an infusion is recognised by route or by a per-time dose unit", {
  expect_equal(classify(SimpleGenericName = "norepinephrine", AdministrationRoute = "IV Infusion",
                        DoseUnit = "mcg", AdministrationAction = "Given"),
               "infusion norepinephrine TRUE")
  expect_equal(classify(SimpleGenericName = "vasopressin", AdministrationRoute = "Intravenous",
                        DoseUnit = "Units/min", AdministrationAction = "Rate Change"),
               "infusion vasopressin TRUE")
})

test_that("boluses are separate from infusions and ephedrine is never an infusion exposure", {
  expect_equal(classify(SimpleGenericName = "phenylephrine", AdministrationRoute = "Slow IV Push",
                        DoseUnit = "mcg", AdministrationAction = "Given"),
               "bolus phenylephrine TRUE")
  expect_equal(classify(SimpleGenericName = "epinephrine", AdministrationRoute = "Intravenous",
                        DoseUnit = "mg", AdministrationAction = "Given"),
               "bolus epinephrine TRUE")
  expect_equal(classify(SimpleGenericName = "ephedrine", AdministrationRoute = "Slow IV Push",
                        DoseUnit = "mg", AdministrationAction = "Given"),
               "bolus ephedrine TRUE")
  expect_equal(classify(SimpleGenericName = "ephedrine", AdministrationRoute = "IV Infusion",
                        DoseUnit = "mcg/min", AdministrationAction = "Given"),
               "none NA TRUE")
  expect_equal(classify(SimpleGenericName = "norepinephrine", AdministrationRoute = "Intravenous",
                        DoseUnit = "mg", AdministrationAction = "Given"),
               "other_vp norepinephrine TRUE")
})

test_that("excluded routes, local anaesthetic combinations and racepinephrine are not counted", {
  for (route in c("Irrigation", "Topical", "Intradermal", "Inhalation", "Subcutaneous", "Buccal",
                  "Intramuscular")) {
    expect_equal(classify(SimpleGenericName = "epinephrine", AdministrationRoute = route,
                          DoseUnit = "mg", AdministrationAction = "Given"),
                 "none NA TRUE")
  }
  expect_equal(classify(MedicationName = "LIDOCAINE-EPINEPHRINE 1%-1:100,000",
                        AdministrationRoute = "Infiltration", AdministrationAction = "Given"),
               "none NA TRUE")
  expect_equal(classify(MedicationName = "RACEPINEPHRINE 2.25% NEBULIZER",
                        AdministrationRoute = "Inhalation", AdministrationAction = "Given"),
               "none NA TRUE")
  expect_equal(classify(MedicationName = "RACEPINEPHRINE 2.25%", AdministrationRoute = "IV",
                        AdministrationAction = "Given"), "none NA TRUE")
})

test_that("dobutamine and milrinone are inotropes and midodrine is separate", {
  expect_equal(classify(SimpleGenericName = "dobutamine", AdministrationRoute = "IV Infusion",
                        DoseUnit = "mcg/kg/min", AdministrationAction = "Rate Change"),
               "inotrope dobutamine TRUE")
  expect_equal(classify(MedicationName = "MILRINONE 20 MG/100 ML",
                        SimpleGenericName = "*Unspecified", AdministrationRoute = "IV Infusion",
                        AdministrationAction = "New Bag"),
               "inotrope milrinone TRUE")
  expect_equal(classify(SimpleGenericName = "midodrine", AdministrationRoute = "Oral",
                        DoseUnit = "mg", AdministrationAction = "Given"),
               "midodrine midodrine TRUE")
})

test_that("only actions that mean the drug was given count", {
  actions <- c("Given", "New Bag", "Rate Change", "Rate Verify", "Dose/Rate Verify", "Restarted",
               "Bolus", "Given by Provider", "Canceled Entry", "Held", "Missed", "Refused",
               "Paused", "Stopped", "Order Discontinued", NA, "something else")
  m <- med_row(SimpleGenericName = "norepinephrine", AdministrationRoute = "IV Infusion",
               DoseUnit = "mcg/min", AdministrationAction = actions)
  expect_equal(classify_vp_medications(m)$given, c(rep(TRUE, 8), rep(FALSE, 9)))
})

prior_cohort <- data.frame(
  StudyID = c("p1", "p2", "p3", "p4", "p5", "p6"),
  episode_start = at_time("2020-03-10 12:00:00"), stringsAsFactors = FALSE
)

prior_meds <- function() {
  m <- med_row(
    SimpleGenericName = c("norepinephrine", "norepinephrine", "midodrine", "phenylephrine",
                          "ephedrine", "norepinephrine", "norepinephrine"),
    AdministrationRoute = c("IV Infusion", "IV Infusion", "Oral", "Slow IV Push", "Slow IV Push",
                            "IV Infusion", "IV Infusion"),
    DoseUnit = c("mcg/min", "mcg/min", "mg", "mcg", "mg", "mcg/min", "mcg/min"),
    AdministrationAction = c("Given", "Given", "Given", "Given", "Given", "Stopped", "Given")
  )
  m$StudyID <- c("p1", "p2", "p3", "p4", "p5", "p6", "p1")
  m$AdministrationInstant <- c("2020-03-01 00:00:00", "2020-02-01 00:00:00",
                               "2020-03-09 00:00:00", "2020-03-09 00:00:00",
                               "2020-03-09 00:00:00", "2020-03-09 00:00:00",
                               "2020-03-10 13:00:00")
  classify_vp_medications(m) # nolint: object_usage_linter.
}

test_that("prior vasopressor exposure counts boluses and midodrine but not ephedrine", {
  res <- exclude_vp_prior_exposure(prior_cohort, prior_meds(), days_before = 30)
  expect_equal(res$excluded$StudyID, c("p1", "p3", "p4"))
  expect_equal(res$kept$StudyID, c("p2", "p5", "p6"))
  b <- setNames(res$breakdown$n, res$breakdown$reason)
  expect_equal(b[["prior exposure includes: infusion"]], 1)
  expect_equal(b[["prior exposure includes: bolus"]], 1)
  expect_equal(b[["prior exposure includes: midodrine"]], 1)
  wide <- exclude_vp_prior_exposure(prior_cohort, prior_meds(), days_before = 60)
  expect_equal(wide$excluded$StudyID, c("p1", "p2", "p3", "p4"))
})

test_that("medication coverage needs a row in the admission by time or by key", {
  cohort <- data.frame(
    StudyID = c("m1", "m2", "m3", "m4"), admission_key = c("1", "2", "3", "4"),
    episode_start = at_time("2020-03-10 00:00:00"), episode_ed_key = c(NA, NA, NA, NA),
    admission_match = "starts near index", admission_end = at_time("2020-03-15 00:00:00"),
    stringsAsFactors = FALSE
  )
  meds <- data.frame(
    StudyID = c("m1", "m2", "m3", "m3"), EncounterKey = c("9", "2", "9", "9"),
    time = at_time(c("2020-03-12 00:00:00", "2020-04-01 00:00:00", "2020-03-01 00:00:00",
                     "2020-03-16 00:00:00")),
    given = TRUE, drug = NA, category = "none", stringsAsFactors = FALSE
  )
  res <- exclude_vp_no_med_record(cohort, meds)
  expect_equal(res$kept$StudyID, c("m1", "m2"))
  expect_equal(res$excluded$StudyID, c("m3", "m4"))
})

ed_cohort <- function() {
  data.frame(StudyID = c("E1", "E2", "E3"), first_burn_date = as.Date("2020-03-10"),
             index_date = as.Date("2020-03-10"), index_code = "T31.2", index_group = 2L,
             age_at_index = 40, stringsAsFactors = FALSE)
}
ed_enc <- data.frame(
  StudyID = c("E1", "E2", "E3", "E1", "E2", "E3"),
  EncounterKey = c("1", "2", "3", "11", "12", "13"), DerivedEncounterStatus = "Complete",
  IsDerivedFromBilling = 0, AdmissionSource = NA, ArrivalMeans = NA,
  AdmissionInstant = c("2020-03-10 06:00:00", "2020-03-10 06:00:00", "2020-03-10 06:00:00",
                       NA, NA, NA),
  DischargeInstant = "2020-03-20 12:00:00", stringsAsFactors = FALSE
)
ed_adm <- data.frame(
  StudyID = c("E1", "E2", "E3"), EncounterKey = c("1", "2", "3"), AdmissionDateKey = "20200310",
  DischargeDateKey = "20200320", PatientClass = "Inpt", AdmissionSource = NA,
  AdmissionOrigin = NA, DischargeDisposition = "Home", stringsAsFactors = FALSE
)
ed_rows <- data.frame(
  StudyID = c("E1", "E2", "E3"), EncounterKey = c("11", "12", "13"),
  ArrivalInstant = c("2020-03-09 22:00:00", "2020-03-10 20:00:00", "2020-02-01 22:00:00"),
  ArrivalMethod = "Walk-in", EdDisposition = "Admit", DischargeDisposition = NA,
  stringsAsFactors = FALSE
)

test_that("episode start is an earlier ED arrival in the window, never a later or distant one", {
  k <- select_vp_admission(ed_cohort(), ed_adm, ed_enc, ed_rows)$kept
  expect_equal(k$admission_start, rep(at_time("2020-03-10 06:00:00"), 3))
  expect_equal(k$episode_start, at_time(c("2020-03-09 22:00:00", "2020-03-10 06:00:00",
                                          "2020-03-10 06:00:00")))
  expect_equal(k$ed_arrival_before_admission, c(TRUE, FALSE, FALSE))
  expect_equal(k$episode_ed_key, c("11", NA, NA))
  died <- select_vp_admission(adm_cohort("A9"), adm_rows, adm_enc, adm_ed)$kept
  expect_equal(died$episode_start, died$admission_start)
  expect_false(died$ed_arrival_before_admission)
})

test_that("vasopressors started in the ED count as exposure, earlier ones still exclude", {
  cohort <- select_vp_admission(ed_cohort()[1, ], ed_adm, ed_enc, ed_rows)$kept
  infusion <- function(time, key) {
    m <- med_row(SimpleGenericName = "norepinephrine", AdministrationRoute = "IV Infusion",
                 DoseUnit = "mcg/min", AdministrationAction = "New Bag")
    m$StudyID <- "E1"
    m$EncounterKey <- key
    m$AdministrationInstant <- time
    classify_vp_medications(m) # nolint: object_usage_linter.
  }
  ed_meds <- infusion("2020-03-09 23:00:00", "11")
  step6 <- exclude_vp_prior_exposure(cohort, ed_meds)
  expect_equal(step6$kept$StudyID, "E1")
  expect_equal(nrow(exclude_vp_no_med_record(cohort, ed_meds)$kept), 1)
  pt <- build_vp_cohort(cohort, data.frame(StudyID = "E1", DeathDate = NA), ed_meds)
  expect_true(pt$vp_any)
  expect_true(pt$vp_started_before_admission)
  expect_equal(pt$hours_arrival_to_first_vp, 1)
  expect_equal(pt$episode_start, "2020-03-09 22:00:00")
  s <- summarise_vp_use(pt)
  expect_equal(s$n[s$variable == "vp_started_before_admission"], 1)

  early <- infusion("2020-03-04 22:00:00", "99")
  expect_equal(exclude_vp_prior_exposure(cohort, early)$excluded$StudyID, "E1")
  late <- infusion("2020-03-10 08:00:00", "1")
  pt_late <- build_vp_cohort(cohort, data.frame(StudyID = "E1", DeathDate = NA), late)
  expect_false(pt_late$vp_started_before_admission)
  expect_equal(pt_late$hours_arrival_to_first_vp, 10)
})

test_that("flow rows add up and a broken flow is refused", {
  res <- exclude_vp_low_burn_group(data.frame(StudyID = c("a", "b", "c"),
                                              index_date = as.Date(c("2020-01-01", NA, NA))))
  row <- vp_flow_row(2, "Index", "rule", res)
  expect_equal(c(row$n_in, row$n_excluded, row$n_remaining), c(3, 2, 1))
  next_row <- vp_flow_row(3, "Adults", "rule", list(kept = res$kept, excluded = res$excluded[0, ]))
  expect_equal(nrow(check_vp_flow(rbind(row, next_row))), 2)
  bad <- next_row
  bad$n_in <- 5
  expect_error(check_vp_flow(rbind(row, bad)), "does not add up")
})

test_that("build_vp_cohort and summarise_vp_use describe infusions during the admission", {
  cohort <- data.frame(
    StudyID = c("c1", "c2", "c3"), first_burn_date = as.Date("2020-03-01"),
    index_date = as.Date("2020-03-02"), index_code = "T31.2x", index_group = c(2L, 2L, 3L),
    age_at_index = 40, entry_route = c("admission", "admission", "ED death"),
    admission_match = c("starts near index", "starts near index", "ED death"),
    days_admission_to_index = c(1, 0, 0), admission_key = c("1", "2", "3"),
    admission_start = at_time("2020-03-02 00:00:00"),
    episode_start = at_time("2020-03-02 00:00:00"), ed_arrival_before_admission = FALSE,
    episode_ed_key = NA_character_,
    admission_end = at_time("2020-03-12 00:00:00"), air_ems_arrival = c(TRUE, FALSE, FALSE),
    expired = c(FALSE, FALSE, TRUE), stringsAsFactors = FALSE
  )
  m <- med_row(
    SimpleGenericName = c("norepinephrine", "vasopressin", "dobutamine", "phenylephrine",
                          "norepinephrine", "epinephrine"),
    AdministrationRoute = c("IV Infusion", "IV Infusion", "IV Infusion", "Slow IV Push",
                            "IV Infusion", "IV Infusion"),
    DoseUnit = c("mcg/min", "Units/min", "mcg/kg/min", "mcg", "mcg/min", "mcg/min"),
    AdministrationAction = c("Given", "Rate Change", "Given", "Given", "Held", "Given")
  )
  m$StudyID <- c("c1", "c1", "c1", "c2", "c2", "c3")
  m$AdministrationInstant <- c("2020-03-02 06:00:00", "2020-03-02 03:00:00",
                               "2020-03-03 00:00:00", "2020-03-04 00:00:00",
                               "2020-03-04 00:00:00", "2020-03-02 00:30:00")
  m$EncounterKey <- c("1", "1", "1", "2", "2", "3")
  demo <- data.frame(StudyID = c("c1", "c2", "c3"), DeathDate = c(NA, "2020-03-12", NA),
                     stringsAsFactors = FALSE)
  pt <- build_vp_cohort(cohort, demo, classify_vp_medications(m))
  expect_equal(pt$vp_any, c(TRUE, FALSE, TRUE))
  expect_equal(pt$vp_drugs, c("norepinephrine;vasopressin", "", "epinephrine"))
  expect_equal(pt$n_vp_drugs, c(2, 0, 1))
  expect_equal(pt$hours_arrival_to_first_vp, c(3, NA, 0.5))
  expect_equal(pt$vp_first_time[1], "2020-03-02 03:00:00")
  expect_equal(pt$inotrope_any, c(TRUE, FALSE, FALSE))
  expect_equal(pt$vp_bolus_any, c(FALSE, TRUE, FALSE))
  expect_equal(pt$died_in_hospital, c(FALSE, TRUE, TRUE))
  expect_equal(pt$length_of_stay_days, c(10, 10, 10))
  expect_equal(pt$hours_admission_to_episode_start, c(0, 0, 0))

  s <- summarise_vp_use(pt)
  get <- function(section, variable, level) {
    s[s$section == section & s$variable == variable & s$level == level, ]
  }
  expect_equal(get("overall", "vasopressor_infusion", "any")$n, 2)
  expect_equal(get("per_drug", "norepinephrine", "patients")$n, 1)
  expect_equal(get("number_of_drugs", "n_vp_drugs", "2")$n, 1)
  tt <- get("time_to_first_vasopressor_hours", "vasopressor_infusion", "all users")
  expect_equal(c(tt$median, tt$q1, tt$q3), c(1.75, 1.12, 2.38), tolerance = 0.01)
  expect_equal(get("by_index_group", "vasopressor_infusion", "group 2")$n, 1)
  expect_equal(get("other", "inotrope_any", "yes")$n, 1)
  expect_equal(get("by_admission_match", "vasopressor_infusion", "starts near index")$n, 1)
  expect_equal(get("by_admission_match", "vasopressor_infusion", "ED death")$n, 1)
})

write_vp_csv <- function(df, dir, name) {
  utils::write.csv(df, file.path(dir, name), row.names = FALSE, na = "NULL")
}

make_vp_data <- function(dir) {
  data_dir <- file.path(dir, "data")
  dir.create(data_dir)
  ids <- paste0("P", 1:10)
  birth <- c("1980-01-01", "1970-01-01", "1975-01-01", "2015-01-01", "1980-01-01", "1980-01-01",
             "1980-01-01", "1980-01-01", "1990-01-01", "1980-01-01")
  write_vp_csv(data.frame(StudyID = ids, BirthDate = birth, DeathDate = NA), data_dir,
               "demographics")
  burn_date <- c("2020-03-01", "2020-03-01", "2020-03-01", "2020-03-01", "2020-03-01",
                 "2020-03-01", "2020-03-01", "2010-01-01", "2020-03-02", "2020-03-01")
  write_vp_csv(data.frame(
    StudyID = ids, CodeType = "ICD-10-CM",
    Code = c("T31.21", "T31.30", "T31.1", "T31.21", "T31.21", "T31.21", "T31.21", "T31.21",
             "T31.40", "T31.21"),
    StartDate = burn_date, Type = "Billing Diagnosis", EncounterKey = NA
  ), data_dir, "diagnoses")
  write_vp_csv(data.frame(
    StudyID = c("P1", "P2", "P5", "P6", "P7", "P9"), EncounterKey = c(11, 21, 51, 61, 71, 91),
    DerivedEncounterStatus = "Complete", IsDerivedFromBilling = 0,
    AdmissionSource = c("Non-Health Care Facility", "Non-Health Care Facility",
                        "Transfer from a Hospital (Different Facility)", NA, NA, NA),
    ArrivalMeans = c("Air EMS", NA, NA, NA, NA, "Ground EMS"),
    AdmissionInstant = c("2020-03-01 06:00:00", "2020-03-01 06:00:00", "2020-03-01 06:00:00",
                         "2020-03-01 06:00:00", "2020-03-01 06:00:00", NA),
    DischargeInstant = c("2020-03-10 12:00:00", "2020-03-10 12:00:00", "2020-03-10 12:00:00",
                         "2020-03-10 12:00:00", "2020-03-10 12:00:00", "2020-03-03 12:00:00")
  ), data_dir, "encounters")
  write_vp_csv(data.frame(
    StudyID = c("P1", "P2", "P5", "P6", "P7"), EncounterKey = c(11, 21, 51, 61, 71),
    AdmissionDateKey = "20200301", DischargeDateKey = "20200310", PatientClass = "Inpt",
    AdmissionSource = NA, AdmissionOrigin = NA, DischargeDisposition = "Home"
  ), data_dir, "hospital_admissions")
  write_vp_csv(data.frame(
    StudyID = "P9", EncounterKey = 91, ArrivalInstant = "2020-03-02 01:00:00",
    ArrivalMethod = "Ground EMS", EdDisposition = "Expired", DischargeDisposition = "7Z- Expired"
  ), data_dir, "ed_visits")
  meds <- data.frame(
    StudyID = c("P1", "P1", "P1", "P2", "P6", "P9"),
    EncounterKey = c(11, 11, 11, 21, 61, 91),
    MedicationName = c("NOREPINEPHRINE STD 4/250", "DOBUTAMINE 500 MG/250 ML",
                       "SODIUM CHLORIDE 0.9 %", "SODIUM CHLORIDE 0.9 %",
                       "PHENYLEPHRINE CONC 50/250", "EPINEPHRINE 4 MG/250 ML INFUSION"),
    GenericName = NA,
    SimpleGenericName = c("*Unspecified", "dobutamine", "sodium chloride", "sodium chloride",
                          "*Unspecified", "*Unspecified"),
    AdministrationRoute = c("IV Infusion", "IV Infusion", "Intravenous", "Intravenous",
                            "IV Infusion", "IV Infusion"),
    MedRoute = NA,
    AdministrationAction = c("New Bag", "Given", "Given", "Given", "New Bag", "New Bag"),
    AdministrationInstant = c("2020-03-01 14:30:00", "2020-03-02 08:00:00", "2020-03-01 12:00:00",
                              "2020-03-01 12:00:00", "2020-02-10 10:00:00",
                              "2020-03-02 01:30:00"),
    DoseUnit = c("mcg/kg/min", "mcg/kg/min", "mL", "mL", "mcg/min", "mcg/min"),
    Rate = NA, Dose = NA, PharmaceuticalClass = NA
  )
  write_vp_csv(meds, data_dir, "medication_administrations")
  data_dir
}

make_vp_root <- function(dir) {
  root <- file.path(dir, "fake_root")
  dir.create(root)
  file.copy(file.path(testthat::test_path("..", ".."), "PROJECT_VERSION"), root)
  root
}

test_that("run_utmb_vp_cohort writes the expected files from synthetic tables", {
  dir <- local_output_dir()
  data_dir <- make_vp_data(dir)
  root <- make_vp_root(dir)
  run_dir <- run_utmb_vp_cohort(data_dir, root, label = "unit test", progress = function(...) NULL)

  expect_true(startsWith(normalizePath(run_dir), normalizePath(file.path(root, "output"))))
  expect_match(basename(run_dir), "^vp_cohort_[0-9]{8}_[0-9]{6}_unit_test$")
  expect_setequal(list.files(run_dir), c("cohort.csv", "cohort_flow.csv", "excluded_patients.csv",
                                         "exclusion_breakdown.csv", "figures", "summary.txt",
                                         "vasopressor_summary.csv"))
  expect_equal(list.files(file.path(run_dir, "figures")), "cohort_flow.png")
  expect_setequal(list.files(root, all.files = TRUE, no.. = TRUE), c("PROJECT_VERSION", "output"))

  read <- function(name) {
    path <- file.path(run_dir, name)
    classes <- c(StudyID = "character", admission_key = "character")
    header <- names(utils::read.csv(path, nrows = 1))
    utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "",
                    colClasses = classes[names(classes) %in% header])
  }
  flow <- read("cohort_flow.csv")
  expect_equal(flow$n_in, c(10, 9, 8, 7, 6, 5, 4))
  expect_equal(flow$n_excluded, c(1, 1, 1, 1, 1, 1, 1))
  expect_equal(flow$n_remaining, c(9, 8, 7, 6, 5, 4, 3))
  expect_equal(flow$n_in - flow$n_excluded, flow$n_remaining)
  excluded <- read("excluded_patients.csv")
  expect_equal(excluded$StudyID, c("P8", "P3", "P4", "P10", "P5", "P6", "P7"))
  expect_equal(excluded$step_excluded, 1:7)

  cohort <- read("cohort.csv")
  expect_equal(cohort$StudyID, c("P1", "P2", "P9"))
  expect_equal(cohort$entry_route, c("admission", "admission", "ED death"))
  expect_equal(cohort$vp_any, c(TRUE, FALSE, TRUE))
  expect_equal(cohort$vp_drugs, c("norepinephrine", NA, "epinephrine"))
  expect_equal(cohort$hours_arrival_to_first_vp, c(8.5, NA, 0.5))
  expect_equal(cohort$air_ems_arrival, c(TRUE, FALSE, FALSE))
  expect_equal(cohort$inotrope_any, c(TRUE, FALSE, FALSE))
  expect_equal(cohort$died_in_hospital, c(FALSE, FALSE, TRUE))
  expect_equal(cohort$first_burn_date, c("2020-03-01", "2020-03-01", "2020-03-02"))
  expect_equal(cohort$admission_match, c("starts near index", "starts near index", "ED death"))
  expect_equal(cohort$days_admission_to_index, c(0, 0, 0))
  expect_equal(cohort$hours_admission_to_episode_start, c(0, 0, 0))

  breakdown <- read("exclusion_breakdown.csv")
  expect_true(any(breakdown$step == 4 & breakdown$reason == "no inpatient admission near the burn"))
  expect_true(any(breakdown$step == 5 & grepl("^flag: ", breakdown$reason)))
  summary <- read("vasopressor_summary.csv")
  expect_equal(summary$n[summary$variable == "vasopressor_infusion" & summary$level == "any"], 2)
  expect_equal(summary$n[summary$section == "by_admission_match" &
                           summary$level == "starts near index"], 1)

  text <- readLines(file.path(run_dir, "summary.txt"))
  expect_true(any(grepl("PATIENT-LEVEL", text)))
  expect_true(any(grepl("Index window: 2014-12-02 to 2024-01-30 (widened by 30 days)", text,
                        fixed = TRUE)))
  expect_false(has_dash(text))
})

test_that("run_utmb_vp_cohort needs a confirmed root and the required tables", {
  dir <- local_output_dir()
  data_dir <- make_vp_data(dir)
  root <- make_vp_root(dir)
  bare <- file.path(dir, "bare")
  dir.create(bare)
  expect_error(run_utmb_vp_cohort(data_dir, bare, progress = function(...) NULL), "not confirmed")
  expect_false(dir.exists(file.path(bare, "output")))
  partial <- file.path(dir, "partial")
  dir.create(partial)
  file.copy(file.path(data_dir, "diagnoses"), partial)
  expect_error(run_utmb_vp_cohort(partial, root, progress = function(...) NULL),
               "demographics, encounters, hospital_admissions, ed_visits")
})

held_cohort <- function(ids) {
  data.frame(StudyID = ids, first_burn_date = as.Date("2020-03-10"),
             index_date = as.Date("2020-03-10"), index_code = "T31.2", index_group = 2L,
             age_at_index = 40, stringsAsFactors = FALSE)
}

held_enc <- data.frame(
  StudyID = c("H1", "H2", "H2", "H3", "H3"), EncounterKey = c("1", "21", "22", "31", "32"),
  DerivedEncounterStatus = "Complete", IsDerivedFromBilling = 0, AdmissionSource = NA,
  ArrivalMeans = NA,
  AdmissionInstant = c("2020-02-29 08:00:00", "2020-03-11 09:00:00", "2020-03-01 08:00:00",
                       "2020-03-01 08:00:00", "2020-03-05 20:00:00"),
  DischargeInstant = "2020-03-20 12:00:00", stringsAsFactors = FALSE
)
held_adm <- data.frame(
  StudyID = c("H1", "H2", "H2", "H3", "H3"), EncounterKey = c("1", "21", "22", "31", "32"),
  AdmissionDateKey = c("20200229", "20200311", "20200301", "20200301", "20200305"),
  DischargeDateKey = "20200320", PatientClass = "Inpt", AdmissionSource = NA,
  AdmissionOrigin = NA, DischargeDisposition = "Home", stringsAsFactors = FALSE
)
held_ed <- adm_ed[0, ]

test_that("a stay that began earlier and contains the index date is kept with its own episode", {
  res <- select_vp_admission(held_cohort("H1"), held_adm, held_enc, held_ed)
  k <- res$kept
  expect_equal(k$admission_match, "contains index")
  expect_equal(k$entry_route, "admission")
  expect_equal(k$admission_start, at_time("2020-02-29 08:00:00"))
  expect_equal(k$episode_start, at_time("2020-03-10 00:00:00"))
  expect_equal(k$days_admission_to_index, 10)
  expect_false(k$ed_arrival_before_admission)
  pt <- build_vp_cohort(k, data.frame(StudyID = "H1", DeathDate = NA), prior_meds()[0, ])
  expect_equal(pt$admission_match, "contains index")
  expect_equal(pt$hours_admission_to_episode_start, 232)
})

test_that("an admission starting in the window wins over a containing stay", {
  k <- select_vp_admission(held_cohort("H2"), held_adm, held_enc, held_ed)$kept
  expect_equal(k$admission_match, "starts near index")
  expect_equal(k$admission_key, "21")
  expect_equal(k$days_admission_to_index, -1)
})

test_that("of two containing stays the later-starting one is chosen", {
  k <- select_vp_admission(held_cohort("H3"), held_adm, held_enc, held_ed)$kept
  expect_equal(k$admission_match, "contains index")
  expect_equal(k$admission_key, "32")
  expect_equal(k$days_admission_to_index, 5)
})

test_that("a stay with a missing discharge contains the index and a finished one does not", {
  adm <- held_adm[1, ]
  adm$DischargeDateKey <- NA
  expect_equal(select_vp_admission(held_cohort("H1"), adm, held_enc, held_ed)$kept$admission_match,
               "contains index")
  adm$DischargeDateKey <- "20200309"
  res <- select_vp_admission(held_cohort("H1"), adm, held_enc, held_ed)
  expect_equal(res$excluded$reason, "admission outside the window")
})

held_infusion <- function(time, key = "1") {
  m <- med_row(SimpleGenericName = "norepinephrine", AdministrationRoute = "IV Infusion",
               DoseUnit = "mcg/min", AdministrationAction = "New Bag")
  m$StudyID <- "H1"
  m$EncounterKey <- key
  m$AdministrationInstant <- time
  classify_vp_medications(m) # nolint: object_usage_linter.
}

test_that("in a containing stay earlier vasopressors are prior exposure, later ones exposure", {
  cohort <- select_vp_admission(held_cohort("H1"), held_adm, held_enc, held_ed)$kept
  before <- held_infusion("2020-03-05 12:00:00")
  expect_equal(exclude_vp_prior_exposure(cohort, before)$excluded$StudyID, "H1")
  after <- held_infusion("2020-03-10 15:00:00")
  expect_equal(nrow(exclude_vp_prior_exposure(cohort, after)$kept), 1)
  pt <- build_vp_cohort(cohort, data.frame(StudyID = "H1", DeathDate = NA), after)
  expect_true(pt$vp_any)
  expect_equal(pt$hours_arrival_to_first_vp, 15)
  expect_false(pt$vp_started_before_admission)
})

test_that("an admission key match before the episode start does not count for a containing stay", {
  held <- select_vp_admission(held_cohort("H1"), held_adm, held_enc, held_ed)$kept
  early <- held_infusion("2020-03-05 12:00:00")
  expect_equal(exclude_vp_no_med_record(held, early)$excluded$StudyID, "H1")
  expect_equal(nrow(exclude_vp_no_med_record(held, held_infusion("2020-03-10 15:00:00"))$kept), 1)
  built <- build_vp_cohort(held, data.frame(StudyID = "H1", DeathDate = NA), early)
  expect_false(built$vp_any)
  near <- select_vp_admission(held_cohort("H2"), held_adm, held_enc, held_ed)$kept
  m <- held_infusion("2020-03-05 12:00:00", key = "21")
  m$StudyID <- "H2"
  expect_equal(nrow(exclude_vp_no_med_record(near, m)$kept), 1)
})

test_that("admission outside the window needs an Inpt row that neither starts near nor contains", {
  far <- held_adm[1, ]
  far$AdmissionDateKey <- "20200101"
  far$DischargeDateKey <- "20200105"
  res <- select_vp_admission(held_cohort("H1"), far, held_enc, held_ed)
  expect_equal(res$excluded$reason, "admission outside the window")
  none <- select_vp_admission(held_cohort("H1"), far[0, ], held_enc, held_ed)
  expect_equal(none$excluded$reason, "no inpatient admission near the burn")
})

test_that("the flow figure is written from a flow and its exclusion reasons", {
  dir <- local_output_dir()
  flow <- data.frame(step = 1:3, step_name = c("Burn record in window", "Adults", "Not a transfer"),
                     rule = "r", n_in = c(100, 90, 80), n_excluded = c(10, 10, 0),
                     n_remaining = c(90, 80, 80), stringsAsFactors = FALSE)
  reasons <- data.frame(step = c(1, 1, 2), reason = c("no record", "other reason", "age under 18"),
                        n = c(3, 7, 10), stringsAsFactors = FALSE)
  write_vp_flow_figure(dir, flow, reasons) # nolint: object_usage_linter.
  expect_true(file.exists(file.path(dir, "figures", "cohort_flow.png")))
  unlink(file.path(dir, "figures"), recursive = TRUE)
  write_vp_flow_figure(dir, flow) # nolint: object_usage_linter.
  expect_true(file.exists(file.path(dir, "figures", "cohort_flow.png")))
})

test_that("the transfer step shows one count per flagged field in the figure", {
  res <- exclude_vp_transfers(transfer_cohort)
  side <- vp_side_reasons(res) # nolint: object_usage_linter.
  expect_equal(side$reason, c("transfer flag: encounters.AdmissionSource",
                              "transfer flag: hospital_admissions.AdmissionSource",
                              "transfer flag: hospital_admissions.AdmissionOrigin"))
  expect_equal(side$n, c(2, 2, 1))
})
