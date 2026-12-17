qc_categories <- c(
  "structure", "type", "category", "range", "unit", "derived", "fluid", "hemodynamics", "lab",
  "vasopressor", "gating", "date", "outcome", "duplicate", "identifier"
)
qc_severities <- c("error", "warning", "info")

qc_comorbidity_flags <- c(
  hypertension = "Hypertension", diabetes = "Diabetes",
  coronary_artery_disease = "Coronary artery disease",
  chronic_kidney_disease = "Chronic kidney disease",
  dialysis_dependent_ckd = "Dialysis dependent CKD",
  congestive_heart_failure = "Congestive heart failure",
  peripheral_vascular_disease = "Peripheral vascular disease", stroke = "Stroke",
  copd = "Chronic obstructive pulmonary disease", cirrhosis = "Cirrhosis", cancer = "Cancer",
  immunosuppression = "Immunosuppression", psychiatry = "Psychiatry",
  alcohol_opioid_addiction = "Alcohol or opioid addiction", comorbidity_other = "Others"
)

qc_inclusion_start <- as.Date("2015-01-01")
qc_inclusion_end <- as.Date("2023-12-31")

# Column access. An absent column reads as all NA, so every rule can run on partial data and
# reports "not evaluable" instead of failing.
qc_col <- function(data, col) {
  if (col %in% names(data)) data[[col]] else rep(NA, nrow(data))
}

qc_num <- function(data, col) {
  x <- qc_col(data, col)
  if (is.numeric(x)) return(as.numeric(x))
  if (inherits(x, "Date")) return(rep(NA_real_, length(x)))
  suppressWarnings(as.numeric(as.character(x)))
}

qc_chr <- function(data, col) {
  x <- qc_col(data, col)
  x <- if (inherits(x, "Date")) format(x, "%Y-%m-%d") else as.character(x)
  x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
  x
}

# "Yes" is TRUE, "No" is FALSE, anything else (including unmapped values) is NA.
qc_flag <- function(data, col) {
  x <- qc_chr(data, col)
  out <- rep(NA, length(x))
  out[x %in% "Yes"] <- TRUE
  out[x %in% "No"] <- FALSE
  out
}

qc_date <- function(data, col) {
  x <- qc_col(data, col)
  if (inherits(x, "Date")) return(x)
  x <- as.character(x)
  out <- as.Date(rep(NA_character_, length(x)))
  iso <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
  out[iso] <- as.Date(x[iso], format = "%Y-%m-%d")
  out
}

qc_minutes <- function(data, col) {
  x <- qc_chr(data, col)
  ok <- !is.na(x) & grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$", x)
  out <- rep(NA_real_, length(x))
  out[ok] <- as.numeric(sub(":.*", "", x[ok])) * 60 + as.numeric(sub(".*:", "", x[ok]))
  out
}

# TRUE only for a value above 0; a blank value is not above 0.
qc_positive <- function(x) !is.na(x) & x > 0

# Applies `fail` only where `gate` is TRUE; an unknown gate makes the row not evaluable.
qc_gate <- function(gate, fail) {
  out <- gate & fail
  out[is.na(gate)] <- NA
  out
}

# TRUE when any part failed, NA when no part could be evaluated, FALSE otherwise.
qc_any_fail <- function(...) {
  parts <- list(...)
  any_true <- Reduce(`|`, lapply(parts, function(p) p %in% TRUE))
  all_na <- Reduce(`&`, lapply(parts, is.na))
  out <- any_true
  out[!any_true & all_na] <- NA
  out
}

# For a drug list column: TRUE when it names norepinephrine, FALSE when it is filled in
# without it, NA when it is blank.
qc_ne_listed <- function(d, col) {
  x <- qc_chr(d, col)
  out <- rep(NA, length(x))
  ok <- !is.na(x)
  out[ok] <- vapply(strsplit(x[ok], ", ", fixed = TRUE),
                    function(items) "Norepinephrine" %in% items, logical(1))
  out
}

# Norepinephrine in a window ("24h" or "48h"): FALSE when the vasopressor flag is No or the list
# is filled in without it, TRUE when it is listed, NA when that is unknown.
qc_ne_given <- function(d, window) {
  listed <- qc_ne_listed(d, paste0("vasopressor_types_", window))
  out <- ifelse(listed %in% TRUE, TRUE, NA)
  out[qc_flag(d, paste0("vasopressor_", window)) %in% FALSE | listed %in% FALSE] <- FALSE
  out
}

qc_rule <- function(id, category, severity, description, columns, check, detail = NULL,
                    level = "row") {
  if (!category %in% qc_categories) stop("Unknown rule category: ", category, call. = FALSE)
  if (!severity %in% qc_severities) stop("Unknown rule severity: ", severity, call. = FALSE)
  list(id = id, category = category, severity = severity, description = description,
       columns = columns, check = check, detail = detail, level = level)
}

qc_position_id <- function(prefix, codebook, name) {
  sprintf("%s_%03d", prefix, as.integer(codebook$position[match(name, codebook$name)]))
}

qc_levels <- function(codebook, name) {
  strsplit(codebook$allowed_values[codebook$name == name], "|", fixed = TRUE)[[1]]
}

# Reads metadata/qc_ranges.csv: one row per numeric or integer column with plausible limits.
read_qc_ranges <- function(path = file.path("metadata", "qc_ranges.csv")) {
  if (!file.exists(path)) stop("QC ranges file not found: ", path, call. = FALSE)
  r <- utils::read.csv(path, colClasses = "character", stringsAsFactors = FALSE,
                       fileEncoding = "UTF-8")
  needed <- c("name", "min", "max", "source_note")
  missing_cols <- setdiff(needed, names(r))
  if (length(missing_cols) > 0) {
    stop("QC ranges file is missing columns: ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  r$min <- suppressWarnings(as.numeric(r$min))
  r$max <- suppressWarnings(as.numeric(r$max))
  if (anyNA(r$min) || anyNA(r$max) || any(r$min > r$max)) {
    stop("QC ranges need numeric min <= max in every row.", call. = FALSE)
  }
  if (anyDuplicated(r$name) > 0) {
    stop("QC ranges list a column twice: ", paste(unique(r$name[duplicated(r$name)]),
                                                  collapse = ", "), call. = FALSE)
  }
  r[needed]
}

qc_structure_rules <- function(codebook) {
  missing_cols <- function(d) setdiff(codebook$name, names(d))
  extra_cols <- function(d) setdiff(names(d), c("site", codebook$name))
  list(
    qc_rule("STR_001", "structure", "error",
            "One or more codebook columns are absent from the data.", character(),
            function(d) rep(length(missing_cols(d)) > 0, nrow(d)),
            detail = function(d) {
              rep(paste0("absent=", paste(missing_cols(d), collapse = ", ")), nrow(d))
            },
            level = "dataset"),
    qc_rule("STR_002", "structure", "info",
            "The data has columns that are not in the codebook.", character(),
            function(d) rep(length(extra_cols(d)) > 0, nrow(d)),
            detail = function(d) {
              rep(paste0("extra=", paste(extra_cols(d), collapse = ", ")), nrow(d))
            },
            level = "dataset")
  )
}

qc_type_check <- function(name, type) {
  force(name)
  force(type)
  function(d) {
    x <- qc_col(d, name)
    present <- !is.na(x)
    if (is.character(x)) present <- present & nzchar(trimws(x))
    bad <- switch(type,
      numeric = ,
      integer = {
        v <- qc_num(d, name)
        out <- !is.finite(v)
        if (type == "integer") out <- out | (is.finite(v) & v != round(v))
        out
      },
      date = is.na(qc_date(d, name)),
      time = is.na(qc_minutes(d, name))
    )
    out <- bad
    out[!present] <- NA
    out
  }
}

qc_type_rules <- function(codebook) {
  rows <- which(codebook$type %in% c("numeric", "integer", "date", "time"))
  lapply(rows, function(i) {
    nm <- codebook$name[i]
    tp <- codebook$type[i]
    expected <- switch(tp, numeric = "a number", integer = "a whole number",
                       date = "a date", time = "a clock time HH:MM")
    qc_rule(qc_position_id("TYP", codebook, nm), "type", "error",
            sprintf("%s is not %s.", nm, expected), nm, qc_type_check(nm, tp))
  })
}

qc_category_rules <- function(codebook) {
  rows <- which(codebook$type %in% c("binary", "categorical"))
  lapply(rows, function(i) {
    nm <- codebook$name[i]
    allowed <- qc_levels(codebook, nm)
    # drug_list_columns lives in R/codebook.R, which lintr does not see from this file.
    split_list <- nm %in% c("comorbidities_list", drug_list_columns) # nolint: object_usage_linter.
    qc_rule(qc_position_id("CAT", codebook, nm), "category", "error",
            sprintf("%s holds a value outside the allowed values (%s)%s.", nm,
                    paste(allowed, collapse = ", "),
                    if (split_list) ", after splitting the list on \", \"" else ""),
            nm, function(d) {
              x <- qc_chr(d, nm)
              out <- rep(NA, length(x))
              ok <- !is.na(x)
              out[ok] <- if (split_list) {
                vapply(strsplit(x[ok], ", ", fixed = TRUE),
                       function(items) !all(items %in% allowed), logical(1))
              } else {
                !x[ok] %in% allowed
              }
              out
            })
  })
}

qc_range_rules <- function(codebook, ranges) {
  unknown <- setdiff(ranges$name, codebook$name)
  if (length(unknown) > 0) {
    warning("QC ranges name columns that are not in the codebook: ",
            paste(unknown, collapse = ", "), call. = FALSE)
  }
  rows <- which(ranges$name %in% codebook$name)
  lapply(rows, function(i) {
    nm <- ranges$name[i]
    lo <- ranges$min[i]
    hi <- ranges$max[i]
    qc_rule(qc_position_id("RNG", codebook, nm), "range", "error",
            sprintf("%s is outside the plausible range %s to %s.", nm, format(lo), format(hi)),
            nm, function(d) {
              x <- qc_num(d, nm)
              x < lo | x > hi
            })
  })
}

qc_unit_rules <- function() {
  list(
    qc_rule("UNI_001", "unit", "warning",
            "Peak creatinine is below 15, so it was probably entered in mg/dL, not umol/L.",
            "peak_creatinine_0_72h_umol_l",
            function(d) qc_num(d, "peak_creatinine_0_72h_umol_l") < 15),
    qc_rule("UNI_002", "unit", "warning",
            paste("Weight or height looks like the wrong unit: height below 3 suggests metres,",
                  "and weight above 150 that gives a BMI of 15 to 40 when read as pounds",
                  "suggests pounds."),
            c("admission_weight_kg", "height_cm"), function(d) {
              w <- qc_num(d, "admission_weight_kg")
              h <- qc_num(d, "height_cm")
              bmi_lb <- (w * 0.4536) / (h / 100)^2
              h < 3 | (w > 150 & bmi_lb >= 15 & bmi_lb <= 40)
            }),
    qc_rule("UNI_003", "unit", "warning",
            "A peak norepinephrine rate is above 5 ug/kg/min, which suggests a wrong unit.",
            c("peak_ne_24h_ug_kg_min", "peak_ne_48h_ug_kg_min"),
            function(d) {
              qc_any_fail(qc_num(d, "peak_ne_24h_ug_kg_min") > 5,
                          qc_num(d, "peak_ne_48h_ug_kg_min") > 5)
            })
  )
}

qc_comorbidity_mismatch <- function(d) {
  listed <- qc_chr(d, "comorbidities_list")
  items <- strsplit(ifelse(is.na(listed), "", listed), ", ", fixed = TRUE)
  parts <- lapply(names(qc_comorbidity_flags), function(f) {
    in_list <- vapply(items, function(l) qc_comorbidity_flags[[f]] %in% l, logical(1))
    qc_flag(d, f) != in_list
  })
  if (nrow(d) == 0) return(logical())
  do.call(qc_any_fail, parts)
}

qc_derived_rules <- function() {
  list(
    qc_rule("DER_001", "derived", "error",
            "The comorbidity list does not agree with the comorbidity Yes/No columns.",
            c("comorbidities_list", names(qc_comorbidity_flags)), qc_comorbidity_mismatch),
    qc_rule("DER_002", "derived", "error",
            "Dialysis dependent CKD is Yes but chronic kidney disease is not Yes.",
            c("dialysis_dependent_ckd", "chronic_kidney_disease"),
            function(d) {
              qc_flag(d, "dialysis_dependent_ckd") & !qc_flag(d, "chronic_kidney_disease")
            })
  )
}

qc_fluid_rules <- function() {
  # The volumes are cumulative from the burn, so the 48h value cannot be below the 24h value.
  cumulative <- function(id, fluid, label) {
    c24 <- paste0(fluid, "_24h_ml")
    c48 <- paste0(fluid, "_48h_ml")
    qc_rule(id, "fluid", "error",
            sprintf("%s 48h is below %s 24h by more than 1 mL, but the volumes are cumulative.",
                    label, label),
            c(c24, c48), function(d) qc_num(d, c48) < qc_num(d, c24) - 1)
  }
  list(
    cumulative("FLU_001", "crystalloids", "Crystalloids"),
    cumulative("FLU_002", "albumin5", "Albumin 5%"),
    cumulative("FLU_003", "albumin20", "Albumin 20%"),
    qc_rule("FLU_004", "fluid", "warning",
            "Crystalloids 24h per kg per % TBSA is outside 1 to 10 mL.",
            c("crystalloids_24h_ml", "admission_weight_kg", "tbsa_burned_pct"), function(d) {
              ratio <- qc_num(d, "crystalloids_24h_ml") / qc_num(d, "admission_weight_kg") /
                qc_num(d, "tbsa_burned_pct")
              ratio < 1 | ratio > 10
            })
  )
}

# The lowest value and the highest pulse are taken over the first 48 h, which contains the first
# 24 h, so they can only move in one direction between the two columns.
qc_hemodynamic_rules <- function() {
  list(
    qc_rule("HEM_001", "hemodynamics", "error",
            "Lowest MAP 0-48h is above lowest MAP 0-24h.",
            c("lowest_map_24h_mmhg", "lowest_map_48h_mmhg"),
            function(d) qc_num(d, "lowest_map_48h_mmhg") > qc_num(d, "lowest_map_24h_mmhg")),
    qc_rule("HEM_002", "hemodynamics", "error",
            "Highest pulse 0-48h is below highest pulse 0-24h.",
            c("highest_pulse_24h_bpm", "highest_pulse_48h_bpm"),
            function(d) {
              qc_num(d, "highest_pulse_48h_bpm") < qc_num(d, "highest_pulse_24h_bpm")
            })
  )
}

qc_lab_rules <- function() {
  list(
    qc_rule("LAB_001", "lab", "error",
            "Highest lactate 0-48h is below highest lactate 0-24h.",
            c("peak_lactate_0_24h_mmol_l", "peak_lactate_0_48h_mmol_l"),
            function(d) {
              qc_num(d, "peak_lactate_0_48h_mmol_l") < qc_num(d, "peak_lactate_0_24h_mmol_l")
            })
  )
}

# Names of the drugs in the first list that the second list does not repeat. The 48h list is
# cumulative, so it holds every drug of the 24h list.
qc_dropped_drug <- function(first, second) {
  out <- rep(NA, length(first))
  ok <- !is.na(first) & !is.na(second)
  out[ok] <- vapply(which(ok), function(i) {
    !all(strsplit(first[i], ", ", fixed = TRUE)[[1]] %in%
           strsplit(second[i], ", ", fixed = TRUE)[[1]])
  }, logical(1))
  out
}

qc_vasopressor_rules <- function() {
  flag <- function(w) paste0("vasopressor_", w)
  types <- function(w) paste0("vasopressor_types_", w)
  peak <- function(w) paste0("peak_ne_", w, "_ug_kg_min")
  total <- function(w) paste0("total_ne_", w, "_ug_kg")
  # One rule per window, built from `make` so that the two windows stay identical.
  no_flag_but_types <- function(id, w) {
    qc_rule(id, "vasopressor", "error",
            sprintf("Vasopressors %s is No but vasopressor types %s are listed.", w, w),
            c(flag(w), types(w)),
            function(d) qc_gate(!qc_flag(d, flag(w)), !is.na(qc_chr(d, types(w)))))
  }
  flag_but_no_types <- function(id, w) {
    qc_rule(id, "vasopressor", "warning",
            sprintf("Vasopressors %s is Yes but no vasopressor types %s are listed.", w, w),
            c(flag(w), types(w)),
            function(d) qc_gate(qc_flag(d, flag(w)), is.na(qc_chr(d, types(w)))))
  }
  dose_without_ne <- function(id, w) {
    qc_rule(id, "vasopressor", "error",
            sprintf(paste("No norepinephrine in %s (flag No, or the types list is filled in",
                          "without it), but a peak or total NE above 0 is recorded."), w),
            c(flag(w), types(w), peak(w), total(w)), function(d) {
              qc_gate(!qc_ne_given(d, w), qc_positive(qc_num(d, peak(w))) |
                        qc_positive(qc_num(d, total(w))))
            })
  }
  ne_without_dose <- function(id, w) {
    qc_rule(id, "vasopressor", "warning",
            sprintf("Norepinephrine is listed in %s but peak NE or total NE is missing or 0.", w),
            c(types(w), peak(w), total(w)), function(d) {
              qc_gate(qc_ne_listed(d, types(w)),
                      !(qc_positive(qc_num(d, peak(w))) & qc_positive(qc_num(d, total(w)))))
            })
  }
  list(
    qc_rule("VAS_001", "vasopressor", "error",
            paste("Vasopressors 24h is Yes but vasopressors 48h is No, although the 48h value is",
                  "cumulative."),
            c("vasopressor_24h", "vasopressor_48h"),
            function(d) qc_flag(d, "vasopressor_24h") & !qc_flag(d, "vasopressor_48h")),
    no_flag_but_types("VAS_002", "24h"),
    no_flag_but_types("VAS_003", "48h"),
    flag_but_no_types("VAS_004", "24h"),
    flag_but_no_types("VAS_005", "48h"),
    qc_rule("VAS_006", "vasopressor", "error",
            paste("A drug in the 24h vasopressor types list is missing from the 48h list, although",
                  "the 48h list is cumulative (checked when both lists are filled in)."),
            c("vasopressor_types_24h", "vasopressor_types_48h"), function(d) {
              qc_dropped_drug(qc_chr(d, "vasopressor_types_24h"),
                              qc_chr(d, "vasopressor_types_48h"))
            }),
    dose_without_ne("VAS_007", "24h"),
    dose_without_ne("VAS_008", "48h"),
    ne_without_dose("VAS_009", "24h"),
    ne_without_dose("VAS_010", "48h"),
    qc_rule("VAS_011", "vasopressor", "error",
            "Peak NE 48h is below peak NE 24h, although the 48h value is cumulative.",
            c("peak_ne_24h_ug_kg_min", "peak_ne_48h_ug_kg_min"),
            function(d) qc_num(d, "peak_ne_48h_ug_kg_min") < qc_num(d, "peak_ne_24h_ug_kg_min")),
    qc_rule("VAS_012", "vasopressor", "error",
            "Total NE 48h is below total NE 24h, although the 48h value is cumulative.",
            c("total_ne_24h_ug_kg", "total_ne_48h_ug_kg"),
            function(d) qc_num(d, "total_ne_48h_ug_kg") < qc_num(d, "total_ne_24h_ug_kg")),
    qc_rule("VAS_013", "vasopressor", "error",
            paste("No norepinephrine in 48 h (flag No, or the types list is filled in without it),",
                  "but an NE delay is recorded."),
            c("vasopressor_48h", "vasopressor_types_48h", "ne_delay_h"),
            function(d) qc_gate(!qc_ne_given(d, "48h"), !is.na(qc_num(d, "ne_delay_h")))),
    qc_rule("VAS_014", "vasopressor", "warning",
            "Norepinephrine is listed in the 48h types but the NE delay is missing.",
            c("vasopressor_types_48h", "ne_delay_h"),
            function(d) {
              qc_gate(qc_ne_listed(d, "vasopressor_types_48h"), is.na(qc_num(d, "ne_delay_h")))
            }),
    qc_rule("VAS_015", "vasopressor", "error",
            "An NE delay below 24 h does not match norepinephrine in the 24h types.",
            c("ne_delay_h", "vasopressor_24h", "vasopressor_types_24h"),
            function(d) (qc_num(d, "ne_delay_h") < 24) != qc_ne_given(d, "24h"))
  )
}

qc_gating_rules <- function() {
  list(
    qc_rule("GAT_001", "gating", "error",
            paste("Mechanically ventilated 24h is Yes but 48h is No, although the 48h value is",
                  "cumulative."),
            c("mech_vent_24h", "mech_vent_48h"),
            function(d) qc_flag(d, "mech_vent_24h") & !qc_flag(d, "mech_vent_48h")),
    qc_rule("GAT_002", "gating", "error",
            "Total graft surgeries is 0 but a time to the first graft surgery is recorded.",
            c("graft_surgeries_total_n", "first_graft_surgery_time"),
            function(d) {
              qc_gate(qc_num(d, "graft_surgeries_total_n") == 0,
                      !is.na(qc_num(d, "first_graft_surgery_time")))
            }),
    qc_rule("GAT_003", "gating", "warning",
            "Total graft surgeries is above 0 but the time to the first graft surgery is missing.",
            c("graft_surgeries_total_n", "first_graft_surgery_time"),
            function(d) {
              qc_gate(qc_num(d, "graft_surgeries_total_n") > 0,
                      is.na(qc_num(d, "first_graft_surgery_time")))
            })
  )
}

qc_outcome_rules <- function() {
  # The longer window contains the shorter one.
  narrower <- function(id, short, long, label) {
    qc_rule(id, "outcome", "error", sprintf("%s is Yes but %s is No.", label, long),
            c(short, long), function(d) qc_flag(d, short) & !qc_flag(d, long))
  }
  # Counting for the 30 day columns may start at the burn or at ICU admission, so a stay of up
  # to 28 days leaves room for the unknown start.
  overlap <- function(id, icu, thirty, label) {
    qc_rule(id, "outcome", "warning",
            sprintf(paste("%s is Yes for the ICU stay and No for the first 30 days, although the",
                          "ICU stay was 28 days or less, so the windows should overlap."), label),
            c(icu, thirty, "icu_los_days"), function(d) {
              qc_flag(d, icu) & !qc_flag(d, thirty) & qc_num(d, "icu_los_days") <= 28
            })
  }
  list(
    narrower("OUT_001", "aki_kdigo_1plus_3d", "aki_kdigo_1plus_30d", "AKI KDIGO 1 or higher 3d"),
    narrower("OUT_002", "aki_kdigo_3_3d", "aki_kdigo_3_30d", "AKI KDIGO 3 3d"),
    narrower("OUT_003", "aki_kdigo_3_3d", "aki_kdigo_1plus_3d", "AKI KDIGO 3 3d"),
    narrower("OUT_004", "aki_kdigo_3_30d", "aki_kdigo_1plus_30d", "AKI KDIGO 3 30d"),
    qc_rule("OUT_005", "outcome", "warning",
            paste("RRT first 30d is Yes but AKI KDIGO 3 30d is No, although KDIGO counts RRT as",
                  "stage 3 (checked when dialysis dependent CKD is No)."),
            c("rrt_30d", "aki_kdigo_3_30d", "dialysis_dependent_ckd"), function(d) {
              qc_flag(d, "rrt_30d") & !qc_flag(d, "aki_kdigo_3_30d") &
                !qc_flag(d, "dialysis_dependent_ckd")
            }),
    overlap("OUT_006", "rrt_icu", "rrt_30d", "RRT"),
    overlap("OUT_007", "sepsis_icu", "sepsis_30d", "Sepsis"),
    overlap("OUT_008", "icu_mortality", "mortality_30d", "Mortality")
  )
}

qc_date_rules <- function() {
  list(
    qc_rule("DAT_001", "date", "error",
            "Burn date is outside the inclusion period 2015-01-01 to 2023-12-31.", "burn_date",
            function(d) {
              b <- qc_date(d, "burn_date")
              b < qc_inclusion_start | b > qc_inclusion_end
            })
  )
}

qc_site_key <- function(d, ...) {
  site <- qc_chr(d, "site")
  site[is.na(site)] <- ""
  parts <- list(...)
  key <- do.call(paste, c(list(site), parts, sep = "\r"))
  key[Reduce(`|`, lapply(parts, is.na))] <- NA
  key
}

qc_duplicated_key <- function(key) {
  out <- rep(NA, length(key))
  ok <- !is.na(key)
  out[ok] <- duplicated(key[ok]) | duplicated(key[ok], fromLast = TRUE)
  out
}

qc_duplicate_rules <- function() {
  list(
    qc_rule("DUP_001", "duplicate", "error",
            "Patient ID is missing or occurs more than once within the site.",
            c("site", "patient_id"), function(d) {
              id <- trimws(qc_chr(d, "patient_id"))
              dup <- qc_duplicated_key(qc_site_key(d, id))
              is.na(id) | dup %in% TRUE
            }),
    qc_rule("DUP_002", "duplicate", "warning",
            "Possible duplicate patient: same site, burn date, age (rounded), gender and TBSA.",
            c("site", "patient_id", "burn_date", "age_years", "gender", "tbsa_burned_pct"),
            function(d) {
              qc_duplicated_key(qc_site_key(
                d, qc_chr(d, "burn_date"), round(qc_num(d, "age_years")), qc_chr(d, "gender"),
                qc_num(d, "tbsa_burned_pct")
              ))
            })
  )
}

qc_phone_like <- function(x) {
  out <- rep(FALSE, length(x))
  ok <- !is.na(x)
  # Dates have digit groups and separators like phone numbers, so they are removed first.
  y <- gsub("[0-9]{4}-[0-9]{2}-[0-9]{2}|[0-9]{1,2}[./][0-9]{1,2}[./][0-9]{2,4}", " ", x[ok])
  # A run glued to letters or a hyphen (for example "NBC-2019-00123") is a code, not a number.
  found <- regmatches(y, gregexpr("(?<![A-Za-z0-9-])\\+?\\(?[0-9][0-9 ().-]{5,}[0-9]", y,
                                  perl = TRUE))
  out[ok] <- vapply(found, function(cands) {
    digits <- nchar(gsub("[^0-9]", "", cands))
    any(digits >= 8 & digits <= 15 & grepl("^\\+|[ ().-]", cands))
  }, logical(1))
  out
}

qc_identifier_patterns <- list(
  list(id = "IDN_001", label = "an 11-digit Norwegian personal number",
       match = function(x) grepl("(^|[^0-9])[0-9]{6} ?[0-9]{5}([^0-9]|$)", x)),
  list(id = "IDN_002", label = "a US social security number",
       match = function(x) grepl("(^|[^0-9])[0-9]{3}-[0-9]{2}-[0-9]{4}([^0-9]|$)", x)),
  list(id = "IDN_003", label = "an email address",
       match = function(x) grepl("[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}", x)),
  list(id = "IDN_004", label = "a phone number", match = qc_phone_like)
)

qc_identifier_rules <- function(codebook) {
  cols <- codebook$name[codebook$type %in% c("text", "categorical")]
  lapply(qc_identifier_patterns, function(p) {
    hits <- function(d) {
      lapply(cols, function(col) {
        x <- qc_chr(d, col)
        !is.na(x) & p$match(x)
      })
    }
    qc_rule(p$id, "identifier", "error",
            sprintf("A text or categorical cell looks like %s.", p$label), cols,
            function(d) {
              if (nrow(d) == 0) return(logical())
              Reduce(`|`, hits(d))
            },
            # The matching values are identifiers, so findings show the column only.
            detail = function(d) {
              h <- hits(d)
              vapply(seq_len(nrow(d)), function(i) {
                paste0(cols[vapply(h, `[`, logical(1), i)], "=[redacted]", collapse = "; ")
              }, character(1))
            })
  })
}

# Returns every QC rule. Column rules (type, category, range) take their id number from the
# codebook position, so ids stay stable when rules are added.
qc_rules <- function(codebook, ranges = read_qc_ranges()) {
  rules <- c(
    qc_structure_rules(codebook), qc_type_rules(codebook), qc_category_rules(codebook),
    qc_range_rules(codebook, ranges), qc_unit_rules(), qc_derived_rules(), qc_fluid_rules(),
    qc_hemodynamic_rules(), qc_lab_rules(), qc_vasopressor_rules(), qc_gating_rules(),
    qc_date_rules(), qc_outcome_rules(), qc_duplicate_rules(), qc_identifier_rules(codebook)
  )
  ids <- vapply(rules, `[[`, character(1), "id")
  if (anyDuplicated(ids) > 0) {
    stop("Duplicate QC rule ids: ", paste(unique(ids[duplicated(ids)]), collapse = ", "),
         call. = FALSE)
  }
  names(rules) <- ids
  rules
}

qc_rule_catalogue <- function(rules) {
  data.frame(
    id = vapply(rules, `[[`, character(1), "id"),
    category = vapply(rules, `[[`, character(1), "category"),
    severity = vapply(rules, `[[`, character(1), "severity"),
    description = vapply(rules, `[[`, character(1), "description"),
    columns = vapply(rules, function(r) paste(r$columns, collapse = "; "), character(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# Runs one rule and returns a logical vector with one element per row. A rule that errors or
# returns the wrong shape is reported with a warning and treated as not evaluable.
qc_evaluate <- function(rule, data) {
  n <- nrow(data)
  res <- tryCatch(rule$check(data), error = function(e) {
    warning(sprintf("QC rule %s could not be evaluated: %s", rule$id, conditionMessage(e)),
            call. = FALSE)
    rep(NA, n)
  })
  if (!is.logical(res) || length(res) != n) {
    warning(sprintf("QC rule %s returned %d values for %d rows; treated as not evaluable.",
                    rule$id, length(res), n), call. = FALSE)
    res <- rep(NA, n)
  }
  as.vector(res)
}

qc_format_values <- function(data, cols, rows) {
  if (length(cols) == 0) return(rep("", length(rows)))
  parts <- lapply(cols, function(col) {
    v <- qc_chr(data, col)[rows]
    paste0(col, "=", ifelse(is.na(v), "NA", v))
  })
  do.call(paste, c(parts, sep = "; "))
}

qc_empty_findings <- function() {
  data.frame(site = character(), row = integer(), patient_id = character(),
             rule_id = character(), category = character(), severity = character(),
             columns = character(), values = character(), message = character(),
             stringsAsFactors = FALSE)
}

qc_rule_findings <- function(rule, data, res, site, patient_id) {
  failed <- which(res %in% TRUE)
  if (length(failed) == 0) return(NULL)
  values <- if (is.null(rule$detail)) {
    qc_format_values(data, rule$columns, failed)
  } else {
    rule$detail(data)[failed]
  }
  out <- data.frame(
    site = site[failed], row = failed, patient_id = patient_id[failed], rule_id = rule$id,
    category = rule$category, severity = rule$severity,
    columns = paste(rule$columns, collapse = "; "), values = values,
    message = rule$description, stringsAsFactors = FALSE
  )
  if (identical(rule$level, "dataset")) {
    out <- out[!duplicated(out$site), , drop = FALSE]
    out$row <- NA_integer_
    out$patient_id <- NA_character_
  }
  out
}

qc_rule_summary <- function(rule, res, site) {
  sites <- unique(site)
  data.frame(
    site = sites, rule_id = rule$id, category = rule$category, severity = rule$severity,
    n_rows = vapply(sites, function(s) sum(site == s), integer(1)),
    n_evaluated = vapply(sites, function(s) sum(!is.na(res[site == s])), integer(1)),
    n_failed = vapply(sites, function(s) sum(res[site == s] %in% TRUE), integer(1)),
    n_not_evaluable = vapply(sites, function(s) sum(is.na(res[site == s])), integer(1)),
    n_passed = vapply(sites, function(s) sum(res[site == s] %in% FALSE), integer(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# For each variable, TRUE where a blank cell is expected from another column, for example an
# NE dose when no NE was given. Variables without an entry are never structurally missing.
qc_structural_gates <- function() {
  # force() binds the argument now; the factories are called more than once.
  is_no <- function(col) {
    force(col)
    function(d) qc_flag(d, col) %in% FALSE
  }
  no_ne <- function(window) {
    force(window)
    function(d) qc_ne_given(d, window) %in% FALSE
  }
  list(
    vasopressor_types_24h = is_no("vasopressor_24h"),
    vasopressor_types_48h = is_no("vasopressor_48h"),
    peak_ne_24h_ug_kg_min = no_ne("24h"), total_ne_24h_ug_kg = no_ne("24h"),
    peak_ne_48h_ug_kg_min = no_ne("48h"), total_ne_48h_ug_kg = no_ne("48h"),
    ne_delay_h = no_ne("48h"),
    first_graft_surgery_time = function(d) qc_num(d, "graft_surgeries_total_n") %in% 0,
    comorbidities_list = function(d) {
      Reduce(`&`, lapply(names(qc_comorbidity_flags), function(f) is_no(f)(d)))
    }
  )
}

qc_missingness <- function(data, codebook, site) {
  gates <- qc_structural_gates()
  sites <- unique(site)
  rows <- lapply(seq_len(nrow(codebook)), function(i) {
    nm <- codebook$name[i]
    x <- qc_col(data, nm)
    missing <- is.na(x)
    if (is.character(x)) missing <- missing | !nzchar(trimws(x))
    expected <- if (is.null(gates[[nm]])) rep(FALSE, nrow(data)) else gates[[nm]](data)
    structural <- missing & expected
    lapply(sites, function(s) {
      in_site <- site == s
      n <- sum(in_site)
      unexpected <- sum(missing[in_site] & !structural[in_site])
      pct_unexpected <- if (n > 0) 100 * unexpected / n else NA_real_
      data.frame(
        site = s, variable = nm, n = n, n_missing = sum(missing[in_site]),
        pct_missing = if (n > 0) 100 * sum(missing[in_site]) / n else NA_real_,
        structural_missing = sum(structural[in_site]), unexpected_missing = unexpected,
        pct_unexpected_missing = pct_unexpected, key_variable = isTRUE(codebook$key_variable[i]),
        flag_high_missing = isTRUE(codebook$key_variable[i]) && isTRUE(pct_unexpected > 20),
        stringsAsFactors = FALSE
      )
    })
  })
  do.call(rbind, unlist(rows, recursive = FALSE))
}

qc_attr_table <- function(data, name, empty) {
  x <- attr(data, name)
  if (is.data.frame(x)) x else empty
}

# Runs every rule on data (one or more sites, with a `site` column) and returns findings,
# per-rule counts, missingness and the loader and standardisation problem tables.
run_qc <- function(data, codebook, ranges = read_qc_ranges(),
                   rules = qc_rules(codebook, ranges)) {
  if (!is.data.frame(data)) stop("'data' must be a data frame.", call. = FALSE)
  if (!"site" %in% names(data)) stop("'data' needs a 'site' column.", call. = FALSE)
  site <- qc_chr(data, "site")
  site[is.na(site)] <- "(missing)"
  patient_id <- qc_chr(data, "patient_id")

  findings <- list()
  summary <- list()
  for (rule in rules) {
    res <- qc_evaluate(rule, data)
    findings[[rule$id]] <- qc_rule_findings(rule, data, res, site, patient_id)
    summary[[rule$id]] <- qc_rule_summary(rule, res, site)
  }
  findings <- do.call(rbind, c(list(qc_empty_findings()), unname(findings)))
  rownames(findings) <- NULL
  summary <- do.call(rbind, unname(summary))
  rownames(summary) <- NULL

  list(
    findings = findings,
    rule_summary = summary,
    missingness = qc_missingness(data, codebook, site),
    parse_problems = qc_attr_table(data, "parse_problems", data.frame(
      row = integer(), column = character(), raw_value = character(),
      expected_type = character(), stringsAsFactors = FALSE
    )),
    unmapped_values = qc_attr_table(data, "unmapped_values", data.frame(
      row = integer(), column = character(), raw_value = character(), stringsAsFactors = FALSE
    )),
    rule_catalogue = qc_rule_catalogue(rules)
  )
}

# TRUE when `dir` is an existing folder at or below <project root>/output, where the project
# root is confirmed by PROJECT_VERSION.
qc_inside_output <- function(dir) {
  if (!is.character(dir) || length(dir) != 1 || is.na(dir) || !dir.exists(dir)) return(FALSE)
  p <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  repeat {
    at_output <- basename(p) == "output"
    # is_project_root() lives in R/project_paths.R, which lintr does not see from this file.
    if (at_output && is_project_root(dirname(p))) return(TRUE) # nolint: object_usage_linter.
    parent <- dirname(p)
    if (identical(parent, p)) return(FALSE)
    p <- parent
  }
}

write_qc_outputs <- function(qc, dir) {
  if (!qc_inside_output(dir)) {
    stop("'dir' must be an existing folder inside <project root>/output/ (use ",
         "project_output_dir()). Nothing was written.", call. = FALSE)
  }
  tables <- list(
    findings = qc$findings, rule_summary = qc$rule_summary, missingness = qc$missingness,
    parse_problems = qc$parse_problems, unmapped_values = qc$unmapped_values,
    rule_catalogue = qc$rule_catalogue
  )
  absent <- names(tables)[vapply(tables, is.null, logical(1))]
  if (length(absent) > 0) {
    stop("'qc' is missing: ", paste(absent, collapse = ", "), ". Nothing was written.",
         call. = FALSE)
  }
  paths <- file.path(normalizePath(dir, winslash = "/"), paste0(names(tables), ".csv"))
  for (i in seq_along(tables)) {
    utils::write.csv(tables[[i]], paths[i], row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  invisible(paths)
}
