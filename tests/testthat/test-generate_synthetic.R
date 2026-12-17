cb <- read_codebook(testthat::test_path("..", "..", "metadata", "codebook.csv"))
project_root <- normalizePath(testthat::test_path("..", ".."))

syn <- generate_synthetic_nbc(cb, n = 100, seed = 1)
datasets <- list(syn, generate_synthetic_nbc(cb, n = 200, seed = 2),
                 generate_synthetic_nbc(cb, n = 37, seed = 3))

yes <- function(x) x == "Yes"
all_true <- function(x) all(x, na.rm = TRUE)
drug_levels <- strsplit(cb$allowed_values[cb$name == "vasopressor_types_24h"], "|",
                        fixed = TRUE)[[1]]
comorbidity_levels <- strsplit(cb$allowed_values[cb$name == "comorbidities_list"], "|",
                               fixed = TRUE)[[1]]
items <- function(x) strsplit(ifelse(is.na(x), "", x), ", ", fixed = TRUE)
has_drug <- function(x, drug) vapply(items(x), function(i) drug %in% i, logical(1))

test_that("the data frame has the codebook layout", {
  expect_s3_class(syn, "data.frame")
  expect_equal(dim(syn), c(100L, 67L))
  expect_identical(names(syn), cb$name[order(cb$position)])
  expect_equal(nrow(generate_synthetic_nbc(cb, n = 7, seed = 4)), 7L)
  for (i in seq_len(nrow(cb))) {
    x <- syn[[cb$name[i]]]
    ok <- switch(cb$type[i], numeric = is.numeric(x), integer = is.integer(x),
                 date = inherits(x, "Date"), is.character(x))
    expect_true(ok, info = cb$name[i])
  }
  expect_true(all(grepl("^[0-9]{2}:[0-9]{2}$", syn$burn_time)))
})

test_that("the same seed gives identical output and the caller's random state is kept", {
  expect_identical(generate_synthetic_nbc(cb, 30, seed = 9), generate_synthetic_nbc(cb, 30, 9))
  expect_false(identical(generate_synthetic_nbc(cb, 30, seed = 9),
                         generate_synthetic_nbc(cb, 30, seed = 10)))
  set.seed(123)
  before <- .Random.seed
  generate_synthetic_nbc(cb, 20, seed = 5)
  expect_identical(.Random.seed, before)
})

test_that("a single patient and two patients can be generated", {
  expect_equal(nrow(generate_synthetic_nbc(cb, n = 1, seed = 2)), 1L)
  expect_equal(nrow(generate_synthetic_nbc(cb, n = 2, seed = 2)), 2L)
})

test_that("binary, categorical and text values are allowed", {
  for (d in datasets) {
    for (i in which(cb$type %in% c("binary", "categorical"))) {
      allowed <- strsplit(cb$allowed_values[i], "|", fixed = TRUE)[[1]]
      x <- d[[cb$name[i]]]
      if (cb$name[i] %in% c("comorbidities_list", drug_list_columns)) {
        x <- unlist(strsplit(x[!is.na(x)], ", ", fixed = TRUE))
      }
      expect_true(all(x[!is.na(x)] %in% allowed), info = cb$name[i])
    }
    expect_false(anyDuplicated(d$patient_id) > 0)
  }
  binary_cols <- cb$name[cb$type == "binary"]
  for (d in datasets) expect_true(all(unlist(d[binary_cols]) %in% c("Yes", "No")))
})

test_that("the cohort is plausible", {
  for (d in datasets) {
    expect_true(all(d$age_years >= 18 & d$age_years <= 90))
    expect_true(all(d$gender %in% c("Male", "Female")))
    expect_true(all(d$burn_date >= as.Date("2015-01-01") & d$burn_date <= as.Date("2023-12-31")))
    expect_true(all(d$tbsa_burned_pct >= 15 & d$tbsa_burned_pct <= 85))
    expect_true(all(d$admission_weight_kg >= 45 & d$admission_weight_kg <= 140))
    expect_true(all(d$height_cm >= 150 & d$height_cm <= 200))
  }
  expect_true(mean(syn$tbsa_burned_pct >= 20 & syn$tbsa_burned_pct <= 40) > 0.5)
  expect_equal(names(which.max(table(syn$burn_mechanism))), "Flame")
  expect_true(length(unique(syn$burn_date)) > 80)
  for (d in datasets) expect_false(anyDuplicated(d$burn_date) > 0)
})

test_that("comorbidity flags agree with the list, Others included", {
  flags <- qc_comorbidity_flags
  for (d in datasets) {
    listed <- items(d$comorbidities_list)
    for (f in names(flags)) {
      expect_identical(vapply(listed, function(l) flags[[f]] %in% l, logical(1)), yes(d[[f]]),
                       info = f)
    }
    expect_true(all(!yes(d$dialysis_dependent_ckd) | yes(d$chronic_kidney_disease)))
    prevalence <- vapply(names(flags), function(f) mean(yes(d[[f]])), numeric(1))
    expect_true(all(prevalence < 0.4))
    in_level_order <- vapply(listed, function(l) {
      identical(l, comorbidity_levels[comorbidity_levels %in% l])
    }, logical(1))
    expect_true(all(in_level_order))
  }
  expect_true(any(yes(datasets[[2]]$comorbidity_other)))
  expect_true(any(has_drug(datasets[[2]]$comorbidities_list, "Others")))
})

test_that("crystalloids and albumin are cumulative", {
  for (d in datasets) {
    expect_true(all(d$crystalloids_48h_ml >= d$crystalloids_24h_ml))
    expect_true(all(d$albumin5_48h_ml >= d$albumin5_24h_ml))
    expect_true(all(d$albumin20_48h_ml >= d$albumin20_24h_ml))
    ratio <- d$crystalloids_24h_ml / d$admission_weight_kg / d$tbsa_burned_pct
    expect_true(all(ratio >= 1 & ratio <= 6))
    expect_true(all(unlist(d[grep("_ml$", names(d))]) >= 0))
  }
})

test_that("vasopressor lists are in level order, cumulative and consistent with the flags", {
  for (d in datasets) {
    l24 <- items(d$vasopressor_types_24h)
    l48 <- items(d$vasopressor_types_48h)
    expect_true(all(vapply(l24, function(l) identical(l, drug_levels[drug_levels %in% l]),
                           logical(1))))
    expect_true(all(vapply(l48, function(l) identical(l, drug_levels[drug_levels %in% l]),
                           logical(1))))
    expect_true(all(mapply(function(a, b) all(a %in% b), l24, l48)))
    expect_identical(yes(d$vasopressor_24h), lengths(l24) > 0)
    expect_identical(yes(d$vasopressor_48h), lengths(l48) > 0)
    expect_true(all(!yes(d$vasopressor_24h) | yes(d$vasopressor_48h)))
  }
  all_items <- unlist(lapply(datasets, function(d) items(d$vasopressor_types_48h)))
  expect_true(length(setdiff(all_items, "Norepinephrine")) > 5)
  multi <- unlist(lapply(datasets, function(d) lengths(items(d$vasopressor_types_48h)) >= 3))
  expect_true(any(multi))
  other_only <- unlist(lapply(datasets, function(d) {
    lengths(items(d$vasopressor_types_48h)) > 0 & !has_drug(d$vasopressor_types_48h,
                                                            "Norepinephrine")
  }))
  expect_true(any(other_only))
})

test_that("norepinephrine fields are gated, consistent and cumulative", {
  for (d in datasets) {
    ne24 <- has_drug(d$vasopressor_types_24h, "Norepinephrine")
    ne48 <- has_drug(d$vasopressor_types_48h, "Norepinephrine")
    expect_true(all(!ne24 | ne48))
    expect_identical(!is.na(d$ne_delay_h), ne48)
    expect_identical(!is.na(d$peak_ne_24h_ug_kg_min), ne24)
    expect_identical(!is.na(d$total_ne_24h_ug_kg), ne24)
    expect_identical(!is.na(d$peak_ne_48h_ug_kg_min), ne48)
    expect_identical(!is.na(d$total_ne_48h_ug_kg), ne48)
    expect_true(all_true((d$ne_delay_h < 24) == ne24))
    expect_true(all_true(d$ne_delay_h >= 0 & d$ne_delay_h < 48))
    expect_true(all_true(d$peak_ne_48h_ug_kg_min >= d$peak_ne_24h_ug_kg_min))
    expect_true(all_true(d$total_ne_48h_ug_kg >= d$total_ne_24h_ug_kg))
    peaks <- c(d$peak_ne_24h_ug_kg_min, d$peak_ne_48h_ug_kg_min)
    expect_true(all(peaks[!is.na(peaks)] >= 0.01 & peaks[!is.na(peaks)] <= 1.5))
    expect_true(all_true(d$total_ne_24h_ug_kg > 0 & d$total_ne_48h_ug_kg > 0))
  }
  ne <- has_drug(syn$vasopressor_types_48h, "Norepinephrine")
  expect_true(mean(ne) >= 0.4 && mean(ne) <= 0.6)
})

test_that("hemodynamics and laboratory values are ordered and in range", {
  for (d in datasets) {
    expect_true(all(d$lowest_map_48h_mmhg <= d$lowest_map_24h_mmhg))
    expect_true(all(d$highest_pulse_48h_bpm >= d$highest_pulse_24h_bpm))
    expect_true(all(d$peak_lactate_0_48h_mmol_l >= d$peak_lactate_0_24h_mmol_l))
    expect_true(all(d$peak_lactate_0_24h_mmol_l >= 0.5 & d$peak_lactate_0_48h_mmol_l <= 30))
    expect_true(all(d$peak_creatinine_0_72h_umol_l >= 40 & d$peak_creatinine_0_72h_umol_l <= 600))
    expect_true(all(unlist(d[c("diuresis_0_24h_ml_kg_h", "diuresis_0_48h_ml_kg_h")]) >= 0.1 &
                      unlist(d[c("diuresis_0_24h_ml_kg_h", "diuresis_0_48h_ml_kg_h")]) <= 3))
    expect_true(all(!yes(d$intubated_pre_icu) | yes(d$mech_vent_24h)))
    expect_true(all(!yes(d$mech_vent_24h) | yes(d$mech_vent_48h)))
  }
})

test_that("outcome windows are nested and graft surgeries agree with their time", {
  for (d in datasets) {
    expect_true(all(!yes(d$aki_kdigo_1plus_3d) | yes(d$aki_kdigo_1plus_30d)))
    expect_true(all(!yes(d$aki_kdigo_3_3d) | yes(d$aki_kdigo_3_30d)))
    expect_true(all(!yes(d$aki_kdigo_3_3d) | yes(d$aki_kdigo_1plus_3d)))
    expect_true(all(!yes(d$aki_kdigo_3_30d) | yes(d$aki_kdigo_1plus_30d)))
    expect_true(all(!yes(d$rrt_30d) | yes(d$aki_kdigo_3_30d)))
    expect_true(all(!yes(d$rrt_icu) | yes(d$rrt_30d)))
    expect_true(all(!yes(d$sepsis_icu) | yes(d$sepsis_30d)))
    short <- d$icu_los_days <= 28
    expect_true(all(!yes(d$icu_mortality)[short] | yes(d$mortality_30d)[short]))
    expect_identical(is.na(d$first_graft_surgery_time), d$graft_surgeries_total_n == 0L)
    expect_true(all(d$icu_los_days >= 1 & d$icu_los_days <= 150))
  }
  rate <- function(x) mean(yes(x))
  expect_true(rate(syn$icu_mortality) >= 0.15 && rate(syn$icu_mortality) <= 0.25)
  expect_true(rate(syn$rrt_icu) >= 0.10 && rate(syn$rrt_icu) <= 0.15)
  expect_true(rate(syn$sepsis_icu) >= 0.20 && rate(syn$sepsis_icu) <= 0.35)
  dead <- yes(syn$icu_mortality)
  expect_true(mean(syn$age_years[dead]) > mean(syn$age_years[!dead]))
  expect_true(mean(syn$tbsa_burned_pct[dead]) > mean(syn$tbsa_burned_pct[!dead]))
})

test_that("only structural missingness is present", {
  always_present <- setdiff(cb$name, c("comorbidities_list", "vasopressor_types_24h",
                                       "vasopressor_types_48h", "peak_ne_24h_ug_kg_min",
                                       "peak_ne_48h_ug_kg_min", "total_ne_24h_ug_kg",
                                       "total_ne_48h_ug_kg", "ne_delay_h",
                                       "first_graft_surgery_time"))
  for (d in datasets) expect_false(anyNA(d[always_present]))
})
test_that("a written workbook reads back with the loader and matches the data", {
  out_dir <- project_output_dir(project_root, "test-tmp")
  withr::defer(unlink(out_dir, recursive = TRUE))
  path <- file.path(out_dir, "roundtrip.xlsx")
  small <- generate_synthetic_nbc(cb, n = 10, seed = 11)
  write_nbc_xlsx(small, cb, path)

  expect_identical(readxl::excel_sheets(path), "Ark1")
  raw <- suppressMessages(readxl::read_excel(path, col_names = FALSE, col_types = "text"))
  expect_equal(as.character(unlist(raw[2, ])), cb$source_name)
  sections <- unlist(raw[1, ])
  expect_equal(unname(sections[!is.na(sections)]), unique(cb$section))
  expect_equal(nrow(raw), 12L)

  back <- read_site_data(path, cb, "NBC")
  expect_equal(nrow(attr(back, "parse_problems")), 0L)
  expect_equal(nrow(back), 10L)
  expect_true(all(back$site == "NBC"))
  for (nm in names(small)) {
    expect_equal(back[[nm]], small[[nm]], tolerance = 1e-8, info = nm)
  }
})

test_that("write_nbc_xlsx rejects data that does not match the codebook", {
  out_dir <- project_output_dir(project_root, "test-tmp")
  withr::defer(unlink(out_dir, recursive = TRUE))
  expect_error(write_nbc_xlsx(syn[, -1], cb, file.path(out_dir, "bad.xlsx")),
               "must match codebook names")
  expect_false(file.exists(file.path(out_dir, "bad.xlsx")))
})

test_that("project_output_dir refuses an unconfirmed project folder and writes nothing", {
  not_root <- file.path(project_root, "R")
  before <- list.files(not_root, all.files = TRUE, recursive = TRUE)
  expect_error(project_output_dir(not_root, "generated"), "not confirmed")
  expect_identical(list.files(not_root, all.files = TRUE, recursive = TRUE), before)
  expect_false(dir.exists(file.path(not_root, "output")))
  expect_error(project_output_dir(file.path(project_root, "does-not-exist"), "x"), "not confirmed")
  expect_false(is_project_root(NA_character_))
})

test_that("project_output_dir keeps the subfolder inside output", {
  expect_error(project_output_dir(project_root, "../escape"), "inside output")
  expect_error(project_output_dir(project_root, "/tmp/escape"), "inside output")
  expect_error(project_output_dir(project_root, ""), "inside output")
  dir <- project_output_dir(project_root, "test-tmp/nested")
  withr::defer(unlink(file.path(project_root, "output", "test-tmp"), recursive = TRUE))
  expect_true(dir.exists(dir))
  expect_identical(basename(dir), "nested")
  expect_true(startsWith(dir, normalizePath(file.path(project_root, "output"), winslash = "/")))
})

test_that("is_project_root checks the Project field exactly", {
  expect_true(is_project_root(project_root))
  base <- project_output_dir(project_root, "test-tmp/roots")
  withr::defer(unlink(file.path(project_root, "output", "test-tmp"), recursive = TRUE))
  make_root <- function(name, text) {
    dir <- file.path(base, name)
    dir.create(dir)
    writeLines(text, file.path(dir, "PROJECT_VERSION"))
    dir
  }
  expect_false(is_project_root(make_root("other", c("Project: other", "Version: 1"))))
  expect_false(is_project_root(make_root("prefix", c("Project: burn_vp_copy", "Version: 1"))))
  expect_false(is_project_root(make_root("empty", "")))
  expect_true(is_project_root(make_root("good", c("Project: burn_vp", "Version: 1"))))
})
