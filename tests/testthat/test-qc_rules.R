cb <- read_codebook(testthat::test_path("..", "..", "metadata", "codebook.csv"))
rng <- read_qc_ranges(testthat::test_path("..", "..", "metadata", "qc_ranges.csv"))
rules <- qc_rules(cb, rng)
project_root <- normalizePath(testthat::test_path("..", ".."))

with_site <- function(d, site = "NBC") cbind(site = site, d, stringsAsFactors = FALSE)
clean <- lapply(1:3, function(s) with_site(generate_synthetic_nbc(cb, n = 100, seed = s)))

check <- function(id, df) rules[[id]]$check(df)

# A unique folder under output/test-tmp, removed (with test-tmp when left empty) after the test.
local_test_dir <- function(prefix, env = parent.frame()) {
  name <- sprintf("test-tmp/%s-%s-%d", prefix, format(Sys.time(), "%Y%m%d%H%M%OS3"),
                  Sys.getpid())
  dir <- project_output_dir(project_root, name) # nolint: object_usage_linter. Sourced by runner.
  withr::defer({
    unlink(dir, recursive = TRUE)
    parent <- dirname(dir)
    if (length(list.files(parent, all.files = TRUE, no.. = TRUE)) == 0) {
      unlink(parent, recursive = TRUE)
    }
  }, envir = env)
  dir
}
pass_fail_na <- c(FALSE, TRUE, NA)

test_that("qc_ranges.csv covers every numeric and integer column exactly once", {
  numeric_cols <- cb$name[cb$type %in% c("numeric", "integer")]
  expect_setequal(rng$name, numeric_cols)
  expect_false(anyDuplicated(rng$name) > 0)
  expect_true(all(rng$min <= rng$max))
  expect_true(all(nzchar(rng$source_note)))
  expect_equal(c(rng$min[rng$name == "age_years"], rng$max[rng$name == "age_years"]), c(18, 110))
})

test_that("read_qc_ranges rejects malformed files", {
  dir <- local_test_dir("qc-ranges")
  bad <- file.path(dir, "bad.csv")
  writeLines(c("name,min,max,source_note", "age_years,110,18,x"), bad)
  expect_error(read_qc_ranges(bad), "min <= max")
  writeLines(c("name,min,max", "age_years,18,110"), bad)
  expect_error(read_qc_ranges(bad), "source_note")
  writeLines(c("name,min,max,source_note", "a,1,2,x", "a,1,2,y"), bad)
  expect_error(read_qc_ranges(bad), "twice")
  expect_error(read_qc_ranges(file.path(dir, "absent.csv")), "not found")
})


test_that("the registry is well formed", {
  ids <- vapply(rules, `[[`, character(1), "id")
  expect_false(anyDuplicated(ids) > 0)
  expect_true(all(grepl("^[A-Z]{3}_[0-9]{3}$", ids)))
  categories <- vapply(rules, `[[`, character(1), "category")
  expect_true(all(categories %in% qc_categories))
  expect_true(all(vapply(rules, `[[`, character(1), "severity") %in% qc_severities))
  expect_true(all(nzchar(vapply(rules, `[[`, character(1), "description"))))
  expect_true(all(vapply(rules, function(r) is.function(r$check), logical(1))))
  expect_setequal(unique(categories), qc_categories)
  all_cols <- unique(unlist(lapply(rules, `[[`, "columns")))
  expect_true(all(all_cols %in% c("site", cb$name)))
  expect_equal(sum(grepl("^RNG_", ids)), nrow(rng))
  expect_equal(sum(grepl("^CAT_", ids)), sum(cb$type %in% c("binary", "categorical")))
  expect_identical(rules$RNG_002$columns, "age_years")
  for (d in clean[1]) {
    for (r in rules) expect_length(r$check(d), nrow(d))
  }
})

test_that("domain rule ids are numbered without gaps inside each category", {
  prefix <- c(unit = "UNI", derived = "DER", fluid = "FLU", hemodynamics = "HEM", lab = "LAB",
              vasopressor = "VAS", gating = "GAT", date = "DAT", outcome = "OUT")
  ids <- vapply(rules, `[[`, character(1), "id")
  categories <- vapply(rules, `[[`, character(1), "category")
  for (cat in names(prefix)) {
    in_cat <- ids[categories == cat]
    expect_true(all(startsWith(in_cat, prefix[[cat]])), info = cat)
    expect_equal(as.integer(sub(".*_", "", in_cat)), seq_along(in_cat), info = cat)
  }
  counts <- table(factor(categories, names(prefix)))
  expect_equal(as.integer(counts), c(3L, 2L, 4L, 2L, 1L, 15L, 3L, 1L, 8L))
})

test_that("clean synthetic data gives no findings, no unmapped values and no unexpected blanks", {
  for (d in clean) {
    qc <- run_qc(d, cb, rng, rules)
    expect_equal(nrow(qc$findings), 0)
    expect_equal(sum(qc$missingness$unexpected_missing), 0)
  }
  std <- standardise_values(clean[[1]][, names(clean[[1]]) != "site"], cb)
  expect_equal(nrow(attr(std, "unmapped_values")), 0)
})

test_that("every injected error is found by its expected rule on its row", {
  runs <- list(
    list(data = clean[[1]], n = 3, seed = 1),
    list(data = clean[[2]], n = 4, seed = 2),
    list(data = clean[[3]], n = 2, seed = 3)
  )
  for (run in runs) {
    bad <- corrupt_synthetic(run$data, cb, n_per_type = run$n, seed = run$seed)
    inj <- attr(bad, "injected")
    expect_setequal(unique(inj$error_type), corrupt_error_types)
    expect_false(anyDuplicated(inj$row) > 0)
    expect_true(all(inj$original != inj$corrupted | is.na(inj$original)))
    qc <- run_qc(bad, cb, rng, rules)
    found <- paste(inj$row, inj$expected_rule_id) %in%
      paste(qc$findings$row, qc$findings$rule_id)
    expect_true(all(found), info = paste(inj$error_type[!found], collapse = ", "))
    expect_equal(mean(found), 1)
  }
  inj <- attr(corrupt_synthetic(clean[[2]], cb, n_per_type = 4, seed = 2), "injected")
  expect_true(all(c("IDN_001", "IDN_002", "IDN_003", "IDN_004") %in% inj$expected_rule_id))
  expect_true(all(c("RNG_002", "FLU_001", "HEM_001", "VAS_007", "VAS_001", "OUT_001", "GAT_002",
                    "DAT_001", "DUP_001") %in% inj$expected_rule_id))
})

test_that("injected errors never put text into a numeric column", {
  inj <- attr(corrupt_synthetic(clean[[1]], cb, n_per_type = 3, seed = 1), "injected")
  numeric_cols <- cb$name[cb$type %in% c("numeric", "integer")]
  numeric_rows <- inj[inj$column %in% numeric_cols, ]
  expect_gt(nrow(numeric_rows), 0)
  expect_true(all(!is.na(suppressWarnings(as.numeric(numeric_rows$corrupted)))))
})

test_that("corrupt_synthetic is reproducible and checks its arguments", {
  a <- corrupt_synthetic(clean[[1]], cb, 2, seed = 5)
  expect_identical(a, corrupt_synthetic(clean[[1]], cb, 2, seed = 5))
  expect_identical(names(attr(a, "injected")),
                   c("row", "column", "original", "corrupted", "error_type",
                     "expected_rule_id"))
  changed <- attr(a, "injected")
  for (i in seq_len(nrow(changed))) {
    expect_equal(corrupt_text(a[[changed$column[i]]][changed$row[i]]), changed$corrupted[i])
  }
  untouched <- setdiff(seq_len(nrow(a)), changed$row)
  expect_identical(lapply(a, `[`, untouched), lapply(clean[[1]], `[`, untouched))
  expect_error(corrupt_synthetic(clean[[1]], cb, 0), "positive whole number")
  expect_error(corrupt_synthetic(clean[[1]][1:10, ], cb, 3), "at least 36")
})

test_that("structure rules report absent and extra columns once per site", {
  d <- clean[[1]][1:3, ]
  expect_identical(check("STR_001", d), rep(FALSE, 3))
  expect_identical(check("STR_002", d), rep(FALSE, 3))
  d$age_years <- NULL
  d$surprise <- 1
  expect_identical(check("STR_001", d), rep(TRUE, 3))
  expect_identical(check("STR_002", d), rep(TRUE, 3))
  qc <- run_qc(d, cb, rng, rules)
  str <- qc$findings[qc$findings$rule_id == "STR_001", ]
  expect_equal(nrow(str), 1)
  expect_true(is.na(str$row))
  expect_identical(str$values, "absent=age_years")
})

test_that("type rules flag values that are not of the codebook type", {
  expect_identical(check("TYP_002", data.frame(age_years = c("45", "abc", NA))), pass_fail_na)
  expect_identical(check("TYP_064", data.frame(graft_surgeries_total_n = c(2, 7.5, NA))),
                   pass_fail_na)
  expect_identical(check("TYP_026", data.frame(burn_date = c("2020-01-31", "31/01/2020", NA))),
                   pass_fail_na)
  expect_identical(check("TYP_027", data.frame(burn_time = c("08:30", "8.30 pm", NA))),
                   pass_fail_na)
  expect_identical(check("TYP_002", data.frame(x = 1:3)), rep(NA, 3))
})

test_that("category rules flag values outside the allowed values", {
  expect_identical(check("CAT_007", data.frame(hypertension = c("Yes", "Maybe", NA))),
                   pass_fail_na)
  comorb <- c("Hypertension, Diabetes", "Hypertension, Gout", NA)
  expect_identical(check("CAT_006", data.frame(comorbidities_list = comorb)), pass_fail_na)
  expect_identical(check("CAT_025", data.frame(burn_mechanism = c("Flame", "Fire", NA))),
                   pass_fail_na)
})

test_that("vasopressor type cells are split on the list separator", {
  vp <- c("Ephedrine", "Norepinephrine, Vasopressin", "Vasopressin, Noradrenaline", NA)
  expect_identical(check("CAT_036", data.frame(vasopressor_types_24h = vp)),
                   c(FALSE, FALSE, TRUE, NA))
  expect_identical(check("CAT_037", data.frame(vasopressor_types_48h = vp)),
                   c(FALSE, FALSE, TRUE, NA))
  expect_match(rules[["CAT_036"]]$description, "after splitting the list", fixed = TRUE)
})

test_that("range rules use qc_ranges.csv", {
  expect_identical(check("RNG_002", data.frame(age_years = c(40, 150, NA))), pass_fail_na)
  expect_identical(check("RNG_022", data.frame(tbsa_burned_pct = c(100, 100.5, NA))),
                   pass_fail_na)
  custom <- qc_rules(cb, data.frame(name = "age_years", min = 0, max = 200, source_note = "x"))
  expect_identical(custom$RNG_002$check(data.frame(age_years = 150)), FALSE)
  expect_warning(qc_rules(cb, data.frame(name = "nope", min = 0, max = 1, source_note = "x")),
                 "not in the codebook")
})

test_that("the new range limits are the documented ones", {
  limit <- function(name) c(rng$min[rng$name == name], rng$max[rng$name == name])
  expect_equal(limit("albumin5_48h_ml"), c(0, 10000))
  expect_equal(limit("albumin20_24h_ml"), c(0, 10000))
  expect_equal(limit("peak_ne_48h_ug_kg_min"), c(0, 5))
  expect_equal(limit("total_ne_24h_ug_kg"), c(0, 7200))
  expect_equal(limit("total_ne_48h_ug_kg"), c(0, 14400))
  expect_equal(limit("peak_lactate_0_48h_mmol_l"), limit("peak_lactate_0_24h_mmol_l"))
  expect_equal(limit("diuresis_0_24h_ml_kg_h"), limit("diuresis_0_48h_ml_kg_h"))
  expect_equal(limit("lowest_map_48h_mmhg"), limit("lowest_map_24h_mmhg"))
  expect_equal(limit("highest_pulse_48h_bpm"), limit("highest_pulse_24h_bpm"))
  expect_equal(limit("first_graft_surgery_time"), c(0, 8760))
  expect_equal(limit("graft_surgeries_total_n"), c(0, 60))
  expect_equal(limit("icu_los_days"), c(0, 365))
  expect_equal(limit("ne_delay_h"), c(0, 48))
})

test_that("unit rules flag probable unit mistakes", {
  expect_identical(check("UNI_001", data.frame(peak_creatinine_0_72h_umol_l = c(80, 1.1, NA))),
                   pass_fail_na)
  wh <- data.frame(admission_weight_kg = c(80, 80, NA, 176), height_cm = c(180, 1.8, 180, 176))
  expect_identical(check("UNI_002", wh), c(FALSE, TRUE, NA, TRUE))
  ne <- data.frame(peak_ne_24h_ug_kg_min = c(0.2, 0.1, NA, 6),
                   peak_ne_48h_ug_kg_min = c(NA, 12, NA, 0.1))
  expect_identical(check("UNI_003", ne), c(FALSE, TRUE, NA, TRUE))
})

test_that("derived rules check comorbidity agreement, including Others, and dialysis", {
  expect_true("comorbidity_other" %in% names(qc_comorbidity_flags))
  flags <- as.data.frame(lapply(qc_comorbidity_flags, function(x) rep("No", 3)))
  flags$hypertension <- c("Yes", "No", "Yes")
  flags$diabetes <- c("No", "No", NA)
  flags[3, setdiff(names(qc_comorbidity_flags), "hypertension")] <- NA
  flags$comorbidities_list <- c("Hypertension", "Hypertension", "Hypertension")
  expect_identical(check("DER_001", flags), c(FALSE, TRUE, FALSE))
  flags[3, "hypertension"] <- NA
  expect_identical(check("DER_001", flags)[3], NA)

  other <- function(list_cell, hypertension, comorbidity_other) {
    d <- as.data.frame(lapply(qc_comorbidity_flags, function(x) "No"))
    d$hypertension <- hypertension
    d$comorbidity_other <- comorbidity_other
    d$comorbidities_list <- list_cell
    d
  }
  rows <- rbind(
    other("Hypertension, Others", "Yes", "Yes"),
    other("Hypertension, Others", "Yes", "No"),
    other("Hypertension", "Yes", "Yes"),
    other("Others", "No", "Yes"),
    other(NA_character_, "No", "No"),
    other(NA_character_, "No", "Yes")
  )
  expect_identical(check("DER_001", rows), c(FALSE, TRUE, TRUE, FALSE, FALSE, TRUE))
  ckd <- data.frame(dialysis_dependent_ckd = c("Yes", "Yes", "Yes", "No"),
                    chronic_kidney_disease = c("Yes", "No", NA, "No"))
  expect_identical(check("DER_002", ckd), c(FALSE, TRUE, NA, FALSE))
})

test_that("fluid rules compare 48h with 24h volumes and check crystalloids per kg per TBSA", {
  cryst <- data.frame(crystalloids_24h_ml = c(1000, 1000, 1000, NA, 1000),
                      crystalloids_48h_ml = c(1500, 999, 998.9, 1500, NA))
  expect_identical(check("FLU_001", cryst), c(FALSE, FALSE, TRUE, NA, NA))
  a5 <- data.frame(albumin5_24h_ml = c(500, 500, NA), albumin5_48h_ml = c(500, 200, 200))
  expect_identical(check("FLU_002", a5), c(FALSE, TRUE, NA))
  a20 <- data.frame(albumin20_24h_ml = c(200, 200, NA), albumin20_48h_ml = c(400, 100, 100))
  expect_identical(check("FLU_003", a20), c(FALSE, TRUE, NA))
  ratio <- data.frame(crystalloids_24h_ml = c(8000, 20000, 8000, 1000),
                      admission_weight_kg = c(80, 80, NA, 80),
                      tbsa_burned_pct = c(25, 20, 25, 25))
  expect_identical(check("FLU_004", ratio), c(FALSE, TRUE, NA, TRUE))
  expect_identical(rules$FLU_004$severity, "warning")
})

test_that("hemodynamic and lab rules check that 48h extremes move one way", {
  map <- data.frame(lowest_map_24h_mmhg = c(60, 60, 60, NA),
                    lowest_map_48h_mmhg = c(55, 60, 61, 55))
  expect_identical(check("HEM_001", map), c(FALSE, FALSE, TRUE, NA))
  pulse <- data.frame(highest_pulse_24h_bpm = c(130, 130, 130, NA),
                      highest_pulse_48h_bpm = c(140, 130, 129, 140))
  expect_identical(check("HEM_002", pulse), c(FALSE, FALSE, TRUE, NA))
  lactate <- data.frame(peak_lactate_0_24h_mmol_l = c(4, 4, 4, NA),
                        peak_lactate_0_48h_mmol_l = c(5, 4, 3.9, 5))
  expect_identical(check("LAB_001", lactate), c(FALSE, FALSE, TRUE, NA))
  expect_identical(rules$LAB_001$category, "lab")
})

test_that("vasopressor flag rules check windows and listed types", {
  flags <- data.frame(vasopressor_24h = c("Yes", "Yes", "No", NA, "Yes"),
                      vasopressor_48h = c("No", "Yes", "No", "No", NA))
  expect_identical(check("VAS_001", flags), c(TRUE, FALSE, FALSE, NA, NA))
  for (w in c("24h", "48h")) {
    d <- stats::setNames(
      data.frame(c("No", "No", "Yes", NA, "No"),
                 c("Norepinephrine", NA, "Norepinephrine", "Norepinephrine", NA)),
      paste0(c("vasopressor_", "vasopressor_types_"), w)
    )
    expect_identical(check(if (w == "24h") "VAS_002" else "VAS_003", d),
                     c(TRUE, FALSE, FALSE, NA, FALSE))
    d2 <- stats::setNames(
      data.frame(c("Yes", "Yes", "No", NA), c(NA, "Norepinephrine", NA, NA)),
      paste0(c("vasopressor_", "vasopressor_types_"), w)
    )
    expect_identical(check(if (w == "24h") "VAS_004" else "VAS_005", d2),
                     c(TRUE, FALSE, FALSE, NA))
  }
  expect_identical(rules$VAS_002$severity, "error")
  expect_identical(rules$VAS_004$severity, "warning")
})

test_that("a drug of the 24h list missing from the 48h list is an error, when both are filled", {
  d <- data.frame(
    vasopressor_types_24h = c("Norepinephrine, Dobutamine", "Norepinephrine", "Norepinephrine",
                              NA, "Norepinephrine"),
    vasopressor_types_48h = c("Norepinephrine", "Norepinephrine, Dobutamine", "Epinephrine",
                              "Norepinephrine", NA)
  )
  expect_identical(check("VAS_006", d), c(TRUE, FALSE, TRUE, NA, NA))
})

test_that("a dose without norepinephrine is an error and norepinephrine without a dose a warning", {
  for (w in c("24h", "48h")) {
    cols <- c(paste0("vasopressor_", w), paste0("vasopressor_types_", w),
              paste0("peak_ne_", w, "_ug_kg_min"), paste0("total_ne_", w, "_ug_kg"))
    d <- stats::setNames(data.frame(
      c("No", "No", "Yes", "Yes", "Yes", "Yes", "No", "No"),
      c(NA, NA, "Dobutamine", "Norepinephrine", NA, NA, "Norepinephrine", NA),
      c(0.2, NA, NA, 0.2, 0.2, NA, 0.2, 0),
      c(NA, NA, 50, 50, NA, NA, 50, 0)
    ), cols)
    id <- if (w == "24h") "VAS_007" else "VAS_008"
    expect_identical(check(id, d), c(TRUE, FALSE, TRUE, FALSE, NA, NA, TRUE, FALSE))
    expect_identical(rules[[id]]$severity, "error")
    d2 <- stats::setNames(data.frame(
      c("Norepinephrine", "Norepinephrine", "Norepinephrine, Dobutamine", "Dobutamine", NA),
      c(0.2, NA, 0.2, NA, NA),
      c(50, 50, 0, NA, NA)
    ), cols[2:4])
    id2 <- if (w == "24h") "VAS_009" else "VAS_010"
    expect_identical(check(id2, d2), c(FALSE, TRUE, TRUE, FALSE, NA))
    expect_identical(rules[[id2]]$severity, "warning")
  }
})

test_that("peak and total NE cannot fall from 24h to 48h", {
  peak <- data.frame(peak_ne_24h_ug_kg_min = c(0.2, 0.2, 0.2, NA),
                     peak_ne_48h_ug_kg_min = c(0.3, 0.2, 0.1, 0.3))
  expect_identical(check("VAS_011", peak), c(FALSE, FALSE, TRUE, NA))
  total <- data.frame(total_ne_24h_ug_kg = c(50, 50, 50, NA),
                      total_ne_48h_ug_kg = c(80, 50, 40, 80))
  expect_identical(check("VAS_012", total), c(FALSE, FALSE, TRUE, NA))
})

test_that("NE delay rules use the NE status of the 48h and 24h windows", {
  d <- data.frame(vasopressor_48h = c("No", "No", "Yes", "Yes", NA, "Yes"),
                  vasopressor_types_48h = c(NA, NA, "Dobutamine", "Norepinephrine", NA, NA),
                  ne_delay_h = c(5, NA, 5, 5, 5, 5))
  expect_identical(check("VAS_013", d), c(TRUE, FALSE, TRUE, FALSE, NA, NA))
  late <- data.frame(vasopressor_types_48h = c("Norepinephrine", "Norepinephrine", "Dobutamine",
                                               NA),
                     ne_delay_h = c(5, NA, NA, NA))
  expect_identical(check("VAS_014", late), c(FALSE, TRUE, FALSE, NA))
  expect_identical(rules$VAS_014$severity, "warning")
  timing <- data.frame(
    ne_delay_h = c(5, 30, 5, 30, 30, NA, 5),
    vasopressor_24h = c("Yes", "Yes", "No", "Yes", "No", "Yes", "Yes"),
    vasopressor_types_24h = c("Norepinephrine", "Norepinephrine", NA, "Dobutamine", NA,
                              "Norepinephrine", NA)
  )
  expect_identical(check("VAS_015", timing), c(FALSE, TRUE, TRUE, FALSE, FALSE, NA, NA))
})

test_that("gating rules check ventilation and graft surgeries", {
  mv <- data.frame(mech_vent_24h = c("Yes", "Yes", "No", NA),
                   mech_vent_48h = c("No", "Yes", "No", "No"))
  expect_identical(check("GAT_001", mv), c(TRUE, FALSE, FALSE, NA))
  zero <- data.frame(graft_surgeries_total_n = c(0, 0, 2, NA),
                     first_graft_surgery_time = c(3, NA, 3, 3))
  expect_identical(check("GAT_002", zero), c(TRUE, FALSE, FALSE, NA))
  some <- data.frame(graft_surgeries_total_n = c(2, 2, 0, NA),
                     first_graft_surgery_time = c(NA, 3, NA, NA))
  expect_identical(check("GAT_003", some), c(TRUE, FALSE, FALSE, NA))
  expect_identical(rules$GAT_002$severity, "error")
  expect_identical(rules$GAT_003$severity, "warning")
})

test_that("outcome rules check nested windows and the ICU stay against 30 days", {
  pair <- function(short, long) {
    stats::setNames(data.frame(c("Yes", "Yes", "No", NA), c("No", "Yes", "No", "No")),
                    c(short, long))
  }
  expect_identical(check("OUT_001", pair("aki_kdigo_1plus_3d", "aki_kdigo_1plus_30d")),
                   c(TRUE, FALSE, FALSE, NA))
  expect_identical(check("OUT_002", pair("aki_kdigo_3_3d", "aki_kdigo_3_30d")),
                   c(TRUE, FALSE, FALSE, NA))
  expect_identical(check("OUT_003", pair("aki_kdigo_3_3d", "aki_kdigo_1plus_3d")),
                   c(TRUE, FALSE, FALSE, NA))
  expect_identical(check("OUT_004", pair("aki_kdigo_3_30d", "aki_kdigo_1plus_30d")),
                   c(TRUE, FALSE, FALSE, NA))
  rrt <- data.frame(rrt_30d = c("Yes", "Yes", "Yes", "No", "Yes", "Yes"),
                    aki_kdigo_3_30d = c("No", "Yes", "No", "No", "No", NA),
                    dialysis_dependent_ckd = c("No", "No", "Yes", "No", NA, "No"))
  expect_identical(check("OUT_005", rrt), c(TRUE, FALSE, FALSE, FALSE, NA, NA))
  expect_identical(rules$OUT_005$severity, "warning")
  overlap <- function(icu, thirty) {
    stats::setNames(
      data.frame(c("Yes", "Yes", "Yes", "No", "Yes", "Yes", "Yes"),
                 c("No", "No", "Yes", "No", "No", "No", "No"),
                 c(10, 40, 10, 10, NA, 28, 29)),
      c(icu, thirty, "icu_los_days")
    )
  }
  expected <- c(TRUE, FALSE, FALSE, FALSE, NA, TRUE, FALSE)
  expect_identical(check("OUT_006", overlap("rrt_icu", "rrt_30d")), expected)
  expect_identical(check("OUT_007", overlap("sepsis_icu", "sepsis_30d")), expected)
  expect_identical(check("OUT_008", overlap("icu_mortality", "mortality_30d")), expected)
  expect_identical(rules$OUT_006$severity, "warning")
})

test_that("date rules check the burn date period", {
  burn <- data.frame(burn_date = as.Date(c("2015-01-01", "2023-12-31", "2024-01-01", "2014-12-31",
                                           NA)))
  expect_identical(check("DAT_001", burn), c(FALSE, FALSE, TRUE, TRUE, NA))
  expect_equal(sum(vapply(rules, `[[`, character(1), "category") == "date"), 1)
})

test_that("duplicate rules work within each site", {
  ids <- data.frame(site = c("NBC", "UTMB", "NBC", "NBC", "NBC"),
                    patient_id = c("A1", "A1", "B2", "B2", NA))
  expect_identical(check("DUP_001", ids), c(FALSE, FALSE, TRUE, TRUE, TRUE))
  pat <- data.frame(site = c("NBC", "NBC", "NBC", "UTMB", "NBC"),
                    burn_date = as.Date("2020-01-01"), age_years = c(40.2, 39.8, 40, 40, NA),
                    gender = "Male", tbsa_burned_pct = c(30, 30, 31, 30, 30))
  expect_identical(check("DUP_002", pat), c(TRUE, TRUE, FALSE, FALSE, NA))
})

test_that("identifier rules flag personal numbers, SSNs, emails and phone numbers", {
  cells <- c("SYN-0001", "Flame", "Hypertension, Diabetes", "2019-01-15", "12.03.2019",
             "01019012345", "010190 12345", "123-45-6789", "jane.doe@example.com",
             "+47 912 34 567", "(409) 555-1234", "912 34 567", "NBC-2019-00123", NA)
  d <- data.frame(burn_mechanism = cells)
  flagged <- lapply(c("IDN_001", "IDN_002", "IDN_003", "IDN_004"), function(id) {
    which(check(id, d))
  })
  expect_identical(flagged[[1]], 6:7)
  expect_identical(flagged[[2]], 8L)
  expect_identical(flagged[[3]], 9L)
  expect_true(all(c(10L, 11L, 12L) %in% flagged[[4]]))
  expect_false(any(c(1:6, 13:14) %in% flagged[[4]]))
  # A blank cell cannot hold an identifier, so identifier rules are never "not evaluable".
  expect_false(any(is.na(check("IDN_001", d))))
  qc <- run_qc(with_site(data.frame(patient_id = "P1", burn_mechanism = "01019012345")), cb,
               rng, rules)
  idn <- qc$findings[qc$findings$rule_id == "IDN_001", ]
  expect_identical(idn$values, "burn_mechanism=[redacted]")
  expect_false(grepl("01019012345", idn$values, fixed = TRUE))
})

test_that("a rule that cannot be evaluated gives NA on data without the columns", {
  empty <- data.frame(patient_id = c("A", "B"))
  ids <- c("UNI_001", "DER_002", "FLU_001", "HEM_001", "LAB_001", "VAS_001", "VAS_006", "VAS_011",
           "VAS_013", "VAS_015", "GAT_001", "GAT_002", "OUT_001", "OUT_005", "OUT_006", "DAT_001")
  for (id in ids) expect_identical(check(id, empty), c(NA, NA), info = id)
})

test_that("run_qc returns findings in the documented format", {
  d <- clean[[1]][1:5, ]
  d$age_years[2] <- 150
  d$burn_date[3] <- as.Date("2014-06-01")
  qc <- run_qc(d, cb, rng, rules)
  expect_named(qc, c("findings", "rule_summary", "missingness", "parse_problems",
                     "unmapped_values", "rule_catalogue"))
  expect_named(qc$findings, c("site", "row", "patient_id", "rule_id", "category", "severity",
                              "columns", "values", "message"))
  age <- qc$findings[qc$findings$rule_id == "RNG_002", ]
  expect_equal(age$row, 2)
  expect_identical(age$patient_id, d$patient_id[2])
  expect_identical(age$values, "age_years=150")
  burn <- qc$findings[qc$findings$rule_id == "DAT_001", ]
  expect_identical(burn$values, "burn_date=2014-06-01")
  expect_identical(nrow(qc$rule_catalogue), length(rules))
  expect_named(qc$rule_catalogue, c("id", "category", "severity", "description", "columns"))
  expect_equal(nrow(qc$parse_problems), 0)
  expect_equal(nrow(qc$unmapped_values), 0)
  expect_error(run_qc(d[, -1], cb, rng, rules), "site")
})

test_that("run_qc carries over the loader and standardisation tables", {
  d <- clean[[1]][1:2, ]
  pp <- data.frame(row = 1L, column = "age_years", raw_value = "forty", expected_type = "numeric")
  um <- data.frame(column = "gender", value = "M?", n = 1L)
  attr(d, "parse_problems") <- pp
  attr(d, "unmapped_values") <- um
  qc <- run_qc(d, cb, rng, rules)
  expect_identical(qc$parse_problems, pp)
  expect_identical(qc$unmapped_values, um)
})

test_that("unexpected values do not crash QC and are flagged", {
  d <- clean[[1]][1:4, ]
  binary <- cb$name[cb$type == "binary"]
  d[binary] <- lapply(d[binary], function(x) rep("Maybe", length(x)))
  d$age_years <- as.character(d$age_years)
  d$age_years[1] <- "forty"
  d$burn_time[2] <- "25:99"
  qc <- expect_silent(run_qc(d, cb, rng, rules))
  ids <- unique(qc$findings$rule_id)
  expect_true(all(qc_position_id("CAT", cb, binary) %in% ids))
  expect_true(all(c("TYP_002", "TYP_027") %in% ids))
  broken <- c(rules["RNG_002"], list(qc_rule("ZZZ_001", "range", "error", "Broken rule.",
                                             "age_years", function(d) stop("boom"))))
  expect_warning(qc2 <- run_qc(d, cb, rng, broken), "ZZZ_001 could not be evaluated")
  expect_equal(qc2$rule_summary$n_not_evaluable[qc2$rule_summary$rule_id == "ZZZ_001"], 4)
})

test_that("rule_summary counts add up to the rows of each site", {
  d <- rbind(clean[[1]][1:30, ], with_site(generate_synthetic_nbc(cb, n = 20, seed = 7), "UTMB"))
  d <- corrupt_synthetic(d, cb, n_per_type = 2, seed = 4)
  qc <- run_qc(d, cb, rng, rules)
  s <- qc$rule_summary
  expect_named(s, c("site", "rule_id", "category", "severity", "n_rows", "n_evaluated",
                    "n_failed", "n_not_evaluable", "n_passed"))
  expect_equal(nrow(s), 2 * length(rules))
  site_rows <- c(NBC = 30, UTMB = 20)
  expect_equal(s$n_rows, unname(site_rows[s$site]))
  expect_equal(s$n_failed + s$n_not_evaluable + s$n_passed, s$n_rows)
  expect_equal(s$n_evaluated, s$n_failed + s$n_passed)
  row_findings <- qc$findings[!is.na(qc$findings$row), ]
  failed <- stats::aggregate(row ~ site + rule_id, data = row_findings, FUN = length)
  merged <- merge(failed, s, by = c("site", "rule_id"))
  expect_equal(merged$row, merged$n_failed)
})

test_that("missingness separates structural from unexpected blanks for NE-gated columns", {
  d <- with_site(data.frame(
    patient_id = paste0("P", 1:5),
    vasopressor_24h = c("Yes", "No", "Yes", "Yes", NA),
    vasopressor_48h = c("Yes", "No", "Yes", "Yes", NA),
    vasopressor_types_24h = c("Norepinephrine", NA, "Dobutamine", "Norepinephrine", NA),
    vasopressor_types_48h = c("Norepinephrine", NA, "Dobutamine", "Norepinephrine", NA),
    peak_ne_24h_ug_kg_min = c(0.2, NA, NA, NA, NA),
    ne_delay_h = c(3, NA, NA, NA, NA),
    stringsAsFactors = FALSE
  ))
  qc <- run_qc(d, cb, rng, rules)
  m <- qc$missingness
  expect_named(m, c("site", "variable", "n", "n_missing", "pct_missing", "structural_missing",
                    "unexpected_missing", "pct_unexpected_missing", "key_variable",
                    "flag_high_missing"))
  expect_equal(nrow(m), nrow(cb))
  peak <- m[m$variable == "peak_ne_24h_ug_kg_min", ]
  expect_equal(c(peak$n, peak$n_missing, peak$structural_missing, peak$unexpected_missing),
               c(5, 4, 2, 2))
  expect_equal(peak$pct_missing, 80)
  expect_true(peak$key_variable)
  expect_true(peak$flag_high_missing)
  delay <- m[m$variable == "ne_delay_h", ]
  expect_equal(c(delay$structural_missing, delay$unexpected_missing), c(2, 2))
  types <- m[m$variable == "vasopressor_types_24h", ]
  expect_equal(c(types$structural_missing, types$unexpected_missing), c(1, 1))
  expect_false(types$flag_high_missing)
  ages <- m[m$variable == "age_years", ]
  expect_equal(c(ages$n_missing, ages$unexpected_missing), c(5, 5))
})

test_that("structural missingness covers every gate of the final layout", {
  d <- with_site(data.frame(
    patient_id = paste0("P", 1:6),
    vasopressor_24h = c("Yes", "Yes", "Yes", "No", "Yes", "Yes"),
    vasopressor_48h = c("Yes", "Yes", "Yes", "No", "Yes", "Yes"),
    vasopressor_types_24h = c("Dobutamine", "Norepinephrine", NA, NA, "Dobutamine", "Dobutamine"),
    vasopressor_types_48h = c("Dobutamine", "Norepinephrine", "Norepinephrine", NA, "Dobutamine",
                              "Dobutamine"),
    peak_ne_24h_ug_kg_min = NA_real_, total_ne_24h_ug_kg = NA_real_,
    peak_ne_48h_ug_kg_min = NA_real_, total_ne_48h_ug_kg = NA_real_,
    ne_delay_h = NA_real_,
    graft_surgeries_total_n = c(0L, 0L, 2L, 2L, NA, 1L),
    first_graft_surgery_time = NA_real_,
    stringsAsFactors = FALSE
  ))
  m <- run_qc(d, cb, rng, rules)$missingness
  blank <- function(v) {
    row <- m[m$variable == v, ]
    c(row$structural_missing, row$unexpected_missing)
  }
  # Rows 1, 4, 5 and 6 have no NE in either window. Row 3 has a blank 24h list with flag Yes, so
  # its 24h NE status is unknown and a blank dose is unexpected.
  expect_equal(blank("peak_ne_24h_ug_kg_min"), c(4, 2))
  expect_equal(blank("total_ne_24h_ug_kg"), c(4, 2))
  expect_equal(blank("peak_ne_48h_ug_kg_min"), c(4, 2))
  expect_equal(blank("total_ne_48h_ug_kg"), c(4, 2))
  expect_equal(blank("ne_delay_h"), c(4, 2))
  expect_equal(blank("vasopressor_types_24h"), c(1, 1))
  expect_equal(blank("first_graft_surgery_time"), c(2, 4))
  lists <- as.data.frame(lapply(qc_comorbidity_flags, function(x) rep("No", 3)))
  lists$comorbidity_other <- c("No", "Yes", "No")
  lists$diabetes <- c("No", "No", NA)
  lists <- with_site(cbind(patient_id = paste0("P", 1:3), lists, comorbidities_list = NA_character_,
                           stringsAsFactors = FALSE))
  ml <- run_qc(lists, cb, rng, rules)$missingness
  row <- ml[ml$variable == "comorbidities_list", ]
  expect_equal(c(row$structural_missing, row$unexpected_missing), c(1, 2))
})

test_that("write_qc_outputs writes six files inside output and refuses other folders", {
  dir <- local_test_dir("qc-outputs")
  qc <- run_qc(corrupt_synthetic(clean[[1]], cb, 1, 1), cb, rng, rules)
  paths <- write_qc_outputs(qc, dir)
  expected <- c("findings.csv", "rule_summary.csv", "missingness.csv", "parse_problems.csv",
                "unmapped_values.csv", "rule_catalogue.csv")
  expect_setequal(basename(paths), expected)
  expect_setequal(list.files(dir), expected)
  back <- utils::read.csv(file.path(dir, "findings.csv"), stringsAsFactors = FALSE)
  expect_equal(nrow(back), nrow(qc$findings))
  catalogue <- utils::read.csv(file.path(dir, "rule_catalogue.csv"), stringsAsFactors = FALSE)
  expect_named(catalogue, c("id", "category", "severity", "description", "columns"))

  not_output <- file.path(project_root, "R")
  before <- list.files(not_output)
  expect_error(write_qc_outputs(qc, not_output), "inside <project root>/output/")
  expect_identical(list.files(not_output), before)
  expect_error(write_qc_outputs(qc, file.path(dir, "does-not-exist")), "Nothing was written")
  expect_error(write_qc_outputs(qc, file.path(dir, "..", "..", "..", "R")), "inside")
  expect_error(write_qc_outputs(qc[1:3], dir), "missing")
})
