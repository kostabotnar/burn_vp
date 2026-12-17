syn_clip <- function(x, lo, hi) pmin(pmax(x, lo), hi)

# Sets entries outside `flag` to NA, keeping the type of x.
syn_mask <- function(x, flag) {
  x[!flag] <- NA
  x
}

syn_yn <- function(flag) ifelse(flag, "Yes", "No")

syn_r10 <- function(x) round(x / 10) * 10

syn_clock <- function(minutes) {
  sprintf("%02d:%02d", as.integer(minutes %/% 60), as.integer(minutes %% 60))
}

syn_as_date <- function(day) structure(as.numeric(day), class = "Date")

# Picks round(n * frac) rows without replacement, favouring rows with a high weight. A fixed
# count keeps the prevalence of key outcomes inside the requested range for any seed.
syn_pick <- function(frac, w) {
  n <- length(w)
  k <- min(n, round(n * frac))
  out <- logical(n)
  if (k > 0) out[sample.int(n, k, prob = w)] <- TRUE
  out
}

syn_levels <- function(codebook, name) {
  strsplit(codebook$allowed_values[codebook$name == name], "|", fixed = TRUE)[[1]]
}

syn_comorbidity_levels <- c(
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

syn_comorbidity_base <- c(
  hypertension = 0.18, diabetes = 0.10, coronary_artery_disease = 0.05,
  chronic_kidney_disease = 0.03, congestive_heart_failure = 0.03,
  peripheral_vascular_disease = 0.02, stroke = 0.02, copd = 0.05, cirrhosis = 0.015,
  cancer = 0.03, immunosuppression = 0.02, psychiatry = 0.08, alcohol_opioid_addiction = 0.08,
  comorbidity_other = 0.06
)

syn_cohort <- function(n, codebook) {
  male <- stats::runif(n) < 0.7
  age <- syn_clip(round(stats::rnorm(n, 44, 17)), 18, 90)
  weight <- round(syn_clip(ifelse(male, stats::rnorm(n, 82, 14), stats::rnorm(n, 68, 13)),
                           45, 140), 1)
  height <- round(syn_clip(ifelse(male, stats::rnorm(n, 176, 7), stats::rnorm(n, 163, 6)),
                           150, 200))
  tbsa <- round(syn_clip(15 + 70 * stats::rbeta(n, 1.6, 4.5), 15, 85), 1)

  age_factor <- syn_clip(age / 45, 0.4, 2)
  flags <- lapply(syn_comorbidity_base, function(p) stats::runif(n) < p * age_factor)
  flags$dialysis_dependent_ckd <- flags$chronic_kidney_disease & stats::runif(n) < 0.15
  flags <- flags[names(syn_comorbidity_levels)]
  comorb_levels <- syn_levels(codebook, "comorbidities_list")
  unknown <- setdiff(syn_comorbidity_levels, comorb_levels)
  if (length(unknown) > 0) {
    stop("Codebook comorbidity levels do not match the generator: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  ordered_names <- names(syn_comorbidity_levels)[order(match(syn_comorbidity_levels,
                                                             comorb_levels))]
  comorb_list <- vapply(seq_len(n), function(i) {
    has <- vapply(ordered_names, function(f) flags[[f]][i], logical(1))
    paste(syn_comorbidity_levels[ordered_names][has], collapse = ", ")
  }, character(1))
  comorb_list[comorb_list == ""] <- NA_character_

  mech_levels <- syn_levels(codebook, "burn_mechanism")
  mech_weights <- c(Flame = 55, Scald = 20, "High voltage electrical" = 7,
                    "Low voltage electrical" = 4, Chemical = 5, Contact = 7, Sauna = 2)
  w <- unname(mech_weights[mech_levels])
  w[is.na(w)] <- 1
  mechanism <- mech_levels[sample.int(length(mech_levels), n, replace = TRUE, prob = w)]

  c(list(
    male = male, age = age, weight = weight, height = height, tbsa = tbsa,
    comorb_list = comorb_list, mechanism = mechanism,
    inhal = stats::runif(n) < ifelse(mechanism == "Flame", 0.28, 0.06),
    full_thick = stats::runif(n) < 0.6
  ), flags)
}

# Burn dates are all different (while the period has enough days), so two patients can never
# look like the possible duplicate that QC rule DUP_002 searches for.
syn_burn_moment <- function(n) {
  first_day <- as.numeric(as.Date("2015-01-01"))
  last_day <- as.numeric(as.Date("2023-12-31"))
  list(day = sample(first_day:last_day, n, replace = n > last_day - first_day + 1),
       minute = sample(0:1439, n, replace = TRUE))
}

# Crystalloids and albumin are cumulative from the burn: the 48h volume is the 24h volume scaled
# up. Crystalloid volumes stay below the QC range limits.
syn_fluids <- function(weight, tbsa) {
  n <- length(weight)
  ratio <- syn_clip(stats::rlnorm(n, log(3.5), 0.22), 2.3, 5.7)
  cryst24 <- pmin(syn_r10(ratio * weight * tbsa), 55000)
  cryst48 <- pmin(syn_r10(cryst24 * stats::runif(n, 1.3, 1.9)), 85000)
  use <- stats::runif(n) < 0.4
  t20 <- stats::runif(n) < 0.5
  t5 <- !t20 | stats::runif(n) < 0.2
  base20 <- ifelse(use & t20, 50 * (sample.int(9, n, replace = TRUE) + 1), 0)
  base5 <- ifelse(use & t5, 250 * sample.int(4, n, replace = TRUE), 0)
  early <- stats::runif(n) < 0.6
  at24 <- function(base) {
    ifelse(early & base > 0, ceiling(base * stats::runif(n, 0.4, 1) / 50) * 50, 0)
  }
  list(crystalloids_24h_ml = cryst24, crystalloids_48h_ml = cryst48,
       albumin5_24h_ml = at24(base5), albumin5_48h_ml = base5,
       albumin20_24h_ml = at24(base20), albumin20_48h_ml = base20)
}

# Vasopressor flags, drug lists and norepinephrine (NE) doses. NE is given from before 24 h
# ("first"), across both windows ("both") or only after 24 h ("second"). Other drugs include
# inotropes. The 48h list is cumulative, so it repeats every drug of the 24h list. Lists keep
# the order of the allowed levels.
syn_vasopressors <- function(n, ne_any, levels) {
  pattern <- sample(c("both", "first", "second"), n, replace = TRUE, prob = c(0.4, 0.4, 0.2))
  ne24 <- ne_any & pattern != "second"
  ne2448 <- ne_any & pattern != "first"
  delay <- ifelse(pattern == "second", round(stats::runif(n, 24.1, 47.5), 1),
                  round(stats::runif(n, 1, 23.5), 1))
  dose <- function() round(syn_clip(stats::rlnorm(n, log(0.12), 0.7), 0.01, 1.5), 2)
  peak24 <- dose()
  peak2 <- dose()
  peak48 <- ifelse(ne24, pmax(peak24, ifelse(ne2448, peak2, 0)), peak2)
  hours1 <- stats::runif(n, 0.25, 1) * (24 - delay)
  hours2 <- stats::runif(n, 0.3, 1) * (48 - pmax(delay, 24))
  total24 <- pmax(round(stats::runif(n, 0.3, 0.7) * peak24 * 60 * hours1, 2), 0.01)
  total2 <- pmax(round(stats::runif(n, 0.3, 0.7) * peak2 * 60 * hours2, 2), 0.01)
  total48 <- round(ifelse(ne24, total24, 0) + ifelse(ne2448, total2, 0), 2)

  drugs <- setdiff(levels, "Norepinephrine")
  pick_drugs <- function(has, pool_size) {
    vapply(seq_len(n), function(i) {
      chosen <- logical(length(drugs))
      if (has[i]) chosen[sample.int(length(drugs), min(pool_size[i], length(drugs)))] <- TRUE
      paste(chosen, collapse = ",")
    }, character(1))
  }
  decode <- function(code) lapply(strsplit(code, ",", fixed = TRUE), function(z) z == "TRUE")
  size <- sample(1:3, n, replace = TRUE, prob = c(0.7, 0.2, 0.1))
  other24 <- decode(pick_drugs(stats::runif(n) < ifelse(ne24, 0.25, 0.05), size))
  extra <- decode(pick_drugs(stats::runif(n) < 0.1, rep(1, n)))
  other48 <- Map(`|`, other24, extra)
  as_list <- function(ne, other) {
    vapply(seq_len(n), function(i) {
      items <- c(if (ne[i]) "Norepinephrine", drugs[other[[i]]])
      paste(levels[levels %in% items], collapse = ", ")
    }, character(1))
  }
  types24 <- as_list(ne24, other24)
  types48 <- as_list(ne_any, other48)
  list(
    flag24 = nzchar(types24), flag48 = nzchar(types48),
    types24 = ifelse(nzchar(types24), types24, NA_character_),
    types48 = ifelse(nzchar(types48), types48, NA_character_),
    peak24 = syn_mask(peak24, ne24), peak48 = syn_mask(peak48, ne_any),
    total24 = syn_mask(total24, ne24), total48 = syn_mask(total48, ne_any),
    delay = syn_mask(delay, ne_any), ne24 = ne24
  )
}

# Outcomes. Windows are nested: the 3 day and ICU stay values imply the 30 day values, and a
# stay of 28 days or less keeps the ICU stay and 30 day values in step.
syn_outcomes <- function(n, co, ne_any) {
  baux <- co$age + co$tbsa
  icu_dead <- syn_pick(0.2, stats::plogis((baux - 95) / 12 + 0.7 * co$inhal))
  rrt <- syn_pick(0.12, exp(0.04 * co$tbsa + 0.02 * co$age + icu_dead))
  los <- ifelse(icu_dead, pmax(1, ceiling(stats::rexp(n, 1 / 7))),
                pmax(2, round(stats::rlnorm(n, log(0.55 * co$tbsa), 0.45))))
  los <- pmin(ifelse(rrt, pmax(los, 3), los), 150)
  rrt30 <- rrt | (stats::runif(n) < 0.02)
  aki3_30 <- rrt30 | stats::runif(n) < 0.05
  aki1_30 <- aki3_30 | stats::runif(n) < 0.3
  aki3_3 <- aki3_30 & stats::runif(n) < 0.6
  aki1_3 <- aki3_3 | (aki1_30 & stats::runif(n) < 0.6)
  sepsis <- syn_pick(0.27, exp(0.03 * co$tbsa + 0.05 * los))
  mv <- syn_pick(0.6, exp(0.03 * co$tbsa + 1.2 * co$inhal))
  pre <- mv & stats::runif(n) < 0.25
  mv24 <- mv & (pre | stats::runif(n) < 0.5)
  list(
    icu_dead = icu_dead, dead30 = (icu_dead & los <= 30) | (!icu_dead & stats::runif(n) < 0.02),
    rrt = rrt, rrt30 = rrt30, aki3_30 = aki3_30, aki1_30 = aki1_30, aki3_3 = aki3_3,
    aki1_3 = aki1_3, sepsis = sepsis, sepsis30 = sepsis | stats::runif(n) < 0.03, los = los,
    pre = pre, mv24 = mv24, mv48 = mv, shock = as.numeric(ne_any)
  )
}

syn_build <- function(n, codebook) {
  co <- syn_cohort(n, codebook)
  burn <- syn_burn_moment(n)
  ne_any <- syn_pick(0.5, exp(0.03 * co$tbsa + 0.01 * co$age + 0.5 * co$inhal))
  fl <- syn_fluids(co$weight, co$tbsa)
  vp <- syn_vasopressors(n, ne_any, syn_levels(codebook, "vasopressor_types_24h"))
  oc <- syn_outcomes(n, co, ne_any)
  low24 <- syn_clip(round(stats::rnorm(n, ifelse(ne_any, 60, 70), 8)), 35, 90)
  high24 <- syn_clip(round(stats::rnorm(n, ifelse(ne_any, 125, 110), 14)), 80, 160)
  lactate24 <- round(syn_clip(stats::rlnorm(n, log(2) + 0.012 * (co$tbsa - 30) + 0.4 * oc$shock,
                                            0.5), 0.5, 15), 1)
  creat <- ifelse(oc$aki3_30, stats::rlnorm(n, log(300), 0.4),
                  ifelse(oc$aki1_30, stats::rlnorm(n, log(140), 0.3),
                         stats::rlnorm(n, log(75), 0.25)))
  diuresis <- ifelse(oc$aki3_30, stats::rnorm(n, 0.5, 0.25),
                     ifelse(oc$aki1_30, stats::rnorm(n, 0.9, 0.3), stats::rnorm(n, 1.3, 0.4)))
  grafts <- ifelse(stats::runif(n) < 0.9, pmin(8, 1 + stats::rpois(n, 2)), 0)

  d <- list(
    patient_id = sprintf("SYN-%04d", seq_len(n)), age_years = co$age,
    gender = ifelse(co$male, "Male", "Female"), admission_weight_kg = co$weight,
    height_cm = co$height, comorbidities_list = co$comorb_list,
    tbsa_burned_pct = co$tbsa, full_thickness = co$full_thick, inhalation_injury = co$inhal,
    burn_mechanism = co$mechanism, burn_date = syn_as_date(burn$day),
    burn_time = syn_clock(burn$minute),
    vasopressor_24h = vp$flag24, vasopressor_48h = vp$flag48,
    vasopressor_types_24h = vp$types24, vasopressor_types_48h = vp$types48,
    peak_ne_24h_ug_kg_min = vp$peak24, peak_ne_48h_ug_kg_min = vp$peak48,
    total_ne_24h_ug_kg = vp$total24, total_ne_48h_ug_kg = vp$total48, ne_delay_h = vp$delay,
    intubated_pre_icu = oc$pre,
    lowest_map_24h_mmhg = low24, lowest_map_48h_mmhg = low24 - round(stats::runif(n, 0, 8)),
    highest_pulse_24h_bpm = high24, highest_pulse_48h_bpm = high24 + round(stats::runif(n, 0, 15)),
    peak_creatinine_0_72h_umol_l = round(syn_clip(creat, 40, 600)),
    peak_lactate_0_24h_mmol_l = lactate24,
    peak_lactate_0_48h_mmol_l = round(lactate24 + stats::runif(n, 0, 1.5), 1),
    diuresis_0_24h_ml_kg_h = round(syn_clip(diuresis, 0.1, 3), 2),
    diuresis_0_48h_ml_kg_h = round(syn_clip(diuresis + stats::rnorm(n, 0, 0.1), 0.1, 3), 2),
    mech_vent_24h = oc$mv24, mech_vent_48h = oc$mv48,
    aki_kdigo_1plus_3d = oc$aki1_3, aki_kdigo_1plus_30d = oc$aki1_30,
    aki_kdigo_3_3d = oc$aki3_3, aki_kdigo_3_30d = oc$aki3_30,
    rrt_icu = oc$rrt, rrt_30d = oc$rrt30, sepsis_icu = oc$sepsis, sepsis_30d = oc$sepsis30,
    first_graft_surgery_time = syn_mask(1 + stats::rpois(n, 3), grafts > 0),
    graft_surgeries_total_n = as.integer(grafts), icu_mortality = oc$icu_dead,
    mortality_30d = oc$dead30, icu_los_days = oc$los
  )
  c(d, fl, co[names(syn_comorbidity_levels)])
}

# Returns n synthetic patients in the final NBC layout (one column per codebook row, in
# position order). The caller's random number state is left unchanged.
generate_synthetic_nbc <- function(codebook, n = 100, seed = 1) {
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1 || n != round(n)) {
    stop("'n' must be a single positive whole number.", call. = FALSE)
  }
  if (!is.numeric(seed) || length(seed) != 1 || is.na(seed)) {
    stop("'seed' must be a single number.", call. = FALSE)
  }
  codebook <- codebook[order(codebook$position), , drop = FALSE]
  built <- withr::with_seed(
    seed, syn_build(n, codebook),
    .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection"
  )
  absent <- setdiff(codebook$name, names(built))
  extra <- setdiff(names(built), codebook$name)
  if (length(absent) > 0 || length(extra) > 0) {
    stop("Generator and codebook disagree. Not generated: ", paste(absent, collapse = ", "),
         ". Not in codebook: ", paste(extra, collapse = ", "), call. = FALSE)
  }
  out <- lapply(seq_len(nrow(codebook)), function(i) {
    x <- built[[codebook$name[i]]]
    switch(codebook$type[i],
      numeric = as.numeric(x),
      integer = as.integer(x),
      binary = if (is.logical(x)) syn_yn(x) else x,
      date = x,
      as.character(x)
    )
  })
  names(out) <- codebook$name
  as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)
}

# Converts a column to what Excel stores: dates as day serials, times as day fractions. A value
# that cannot be converted (for example text injected into a numeric or date column) is written
# as text, which turns the whole column into text cells; the loader reports such values as
# parse problems.
xlsx_cells <- function(x, type) {
  excel_origin_offset <- 25569
  if (type == "date" && !is.character(x)) {
    return(as.numeric(x) + excel_origin_offset)
  }
  if (type == "time") {
    clock <- !is.na(x) & grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]$", x)
    fraction <- rep(NA_real_, length(x))
    parts <- strsplit(x[clock], ":", fixed = TRUE)
    fraction[clock] <- vapply(parts, function(p) (as.numeric(p[1]) * 60 + as.numeric(p[2])) / 1440,
                              numeric(1))
    if (all(clock | is.na(x))) return(fraction)
    out <- format(fraction, digits = 15, trim = TRUE)
    out[!clock] <- x[!clock]
    out[is.na(x)] <- NA_character_
    return(out)
  }
  x
}

# Writes data in the NBC file layout: section names in row 1 (first column of each section
# only), source headers in row 2, data from row 3. Writes only to `path`.
write_nbc_xlsx <- function(data, codebook, path) {
  codebook <- codebook[order(codebook$position), , drop = FALSE]
  if (!identical(names(data), codebook$name)) {
    stop("Data columns must match codebook names in position order.", call. = FALSE)
  }
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Ark1")
  n_cols <- nrow(codebook)
  first_of_section <- c(TRUE, codebook$section[-1] != codebook$section[-n_cols])
  for (i in which(first_of_section)) {
    openxlsx::writeData(wb, "Ark1", codebook$section[i], startCol = i, startRow = 1,
                        colNames = FALSE)
  }
  openxlsx::writeData(wb, "Ark1", as.data.frame(t(codebook$source_name)), startRow = 2,
                      colNames = FALSE)
  for (i in seq_len(nrow(codebook))) {
    x <- xlsx_cells(data[[i]], codebook$type[i])
    openxlsx::writeData(wb, "Ark1", x, startCol = i, startRow = 3, colNames = FALSE)
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
