`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

safe_numeric <- function(x) {
  raw <- trimws(as.character(x))
  raw[raw %in% c("", "NA", "N/A", "NaN", "Unknown", "Don't know", "Refused", "Blank")] <- NA_character_
  raw <- gsub(",", "", raw, fixed = TRUE)
  raw <- gsub("[^0-9.\\-]+", "", raw)
  suppressWarnings(as.numeric(raw))
}

fmt_num <- function(x, digits = 1) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))
}

fmt_pct <- function(x, digits = 1) {
  ifelse(is.na(x), "", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}

fmt_p <- function(p) {
  ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
}

write_csv_excel <- function(x, file) {
  x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
  lines <- utils::capture.output(utils::write.csv(x, row.names = FALSE, na = ""))
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(paste(enc2utf8(lines), collapse = "\r\n")), con)
  writeBin(charToRaw("\r\n"), con)
}

open_plot_device <- function(file, width = 3600, height = 2400, res = 360) {
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(filename = file, width = width, height = height, units = "px", res = res, background = "white")
  } else {
    png(file, width = width, height = height, res = res, bg = "white")
  }
}

charls_home_url <- function() "https://charls.charlsdata.com/"
charls_data_url <- function() "https://charls.charlsdata.com/pages/data/111/en.html"
charls_application_url <- function() "https://charls.charlsdata.com/pages/data/111/en.html"
harmonized_charls_url <- function() "https://g2aging.org/harmonized-data/overview"

normalize_name <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

first_existing <- function(data, candidates) {
  nm <- normalize_name(names(data))
  hit <- match(normalize_name(candidates), nm)
  hit <- hit[!is.na(hit)]
  if (length(hit) == 0) return(NA_character_)
  names(data)[hit[[1]]]
}

read_csv_smart <- function(path) {
  first <- try(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM"), silent = TRUE)
  if (!inherits(first, "try-error") && ncol(first) > 1) return(first)
  second <- try(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8"), silent = TRUE)
  if (!inherits(second, "try-error") && ncol(second) > 1) return(second)
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

read_charls_file <- function(path, name = basename(path)) {
  ext <- tolower(tools::file_ext(name))
  if (ext == "csv") return(standardize_charls_data(read_csv_smart(path)))
  if (ext %in% c("tsv", "txt")) {
    tab <- try(utils::read.delim(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM"), silent = TRUE)
    if (!inherits(tab, "try-error") && ncol(tab) > 1) return(standardize_charls_data(tab))
    return(standardize_charls_data(read_csv_smart(path)))
  }
  if (ext == "rds") return(standardize_charls_data(readRDS(path)))
  if (ext %in% c("dta", "sav", "por")) {
    if (requireNamespace("haven", quietly = TRUE)) {
      raw <- if (ext == "dta") haven::read_dta(path) else if (ext == "sav") haven::read_sav(path) else haven::read_por(path)
      raw <- haven::zap_labels(raw)
      raw <- haven::zap_label(raw)
      raw <- as.data.frame(raw, stringsAsFactors = FALSE)
      message("DTA/SAV labels stripped, columns: ", paste(head(names(raw), 10), collapse=", "), "...")
      return(standardize_charls_data(raw))
    }
    if (ext == "dta" && requireNamespace("foreign", quietly = TRUE)) {
      return(standardize_charls_data(as.data.frame(foreign::read.dta(path), stringsAsFactors = FALSE)))
    }
    stop("读取 DTA/SAV/POR 需要安装 haven 包；也可以先另存为 CSV 后上传。")
  }
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("读取 Excel 需要安装 readxl 包；也可以先另存为 CSV。")
    return(standardize_charls_data(as.data.frame(readxl::read_excel(path), stringsAsFactors = FALSE)))
  }
  stop("目前支持 CSV/TSV/TXT/DTA/SAV/RDS/XLSX。CHARLS 官方文件建议先用 Harmonized CHARLS 或 Stata 文件。")
}

as_yes_no <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  num <- suppressWarnings(as.numeric(raw))
  out <- rep(NA_integer_, length(raw))
  out[raw %in% c("yes", "y", "true", "1", "是", "有", "患有") | num == 1] <- 1L
  out[raw %in% c("no", "n", "false", "0", "2", "否", "无", "没有") | num %in% c(0, 2)] <- 0L
  out[num %in% c(7, 8, 9, 77, 88, 99, 999)] <- NA_integer_
  out
}

as_sex <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  num <- suppressWarnings(as.numeric(raw))
  out <- rep(NA_character_, length(raw))
  out[raw %in% c("male", "m", "man", "男", "男性") | num == 1] <- "Male"
  out[raw %in% c("female", "f", "woman", "女", "女性") | num == 2] <- "Female"
  factor(out, levels = c("Male", "Female"))
}

as_urban <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  num <- suppressWarnings(as.numeric(raw))
  out <- rep(NA_character_, length(raw))
  out[grepl("urban|city|town|城|市", raw) | num == 1] <- "Urban"
  out[grepl("rural|village|乡|村", raw) | num == 0 | num == 2] <- "Rural"
  factor(out, levels = c("Rural", "Urban"))
}

education_group <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  num <- suppressWarnings(as.numeric(raw))
  out <- rep("Unknown", length(raw))
  out[raw %in% c("no formal education", "illiterate", "none", "文盲", "未受教育") | num <= 1] <- "No formal"
  out[grepl("primary|elementary|小学", raw) | num %in% 2:3] <- "Primary"
  out[grepl("middle|junior|初中|高中|secondary|high", raw) | num %in% 4:6] <- "Secondary"
  out[grepl("college|university|大学|大专|bachelor", raw) | num >= 7] <- "College+"
  factor(out, levels = c("No formal", "Primary", "Secondary", "College+", "Unknown"))
}

married_group <- function(x) {
  raw <- trimws(tolower(as.character(x)))
  num <- suppressWarnings(as.numeric(raw))
  out <- rep(NA_character_, length(raw))
  out[grepl("married|partner|spouse|已婚|同居", raw) | num %in% c(1, 2)] <- "Married/partnered"
  out[grepl("separated|divorced|widowed|never|single|离婚|丧偶|未婚", raw) | num %in% c(3, 4, 5, 6)] <- "Not partnered"
  factor(out, levels = c("Married/partnered", "Not partnered"))
}

compact_factor <- function(x, max_levels = 8, unknown = "Unknown") {
  raw <- trimws(as.character(x))
  raw[is.na(raw) | !nzchar(raw)] <- unknown
  tab <- sort(table(raw), decreasing = TRUE)
  keep <- names(tab)[seq_len(min(max_levels, length(tab)))]
  raw[!(raw %in% keep)] <- "Other"
  factor(raw, levels = unique(c(keep, "Other")))
}

make_example_charls <- function(n_id = 1400, seed = 20260519) {
  set.seed(seed)
  waves <- data.frame(wave = 1:5, year = c(2011, 2013, 2015, 2018, 2020), stringsAsFactors = FALSE)
  id <- sprintf("CHARLS%05d", seq_len(n_id))
  sex <- sample(c("Male", "Female"), n_id, replace = TRUE, prob = c(0.48, 0.52))
  base_age <- round(pmin(82, pmax(45, rnorm(n_id, 59, 8.5))))
  urban <- sample(c("Rural", "Urban"), n_id, replace = TRUE, prob = c(0.62, 0.38))
  education <- sample(c("No formal", "Primary", "Secondary", "College+"), n_id, replace = TRUE, prob = c(0.34, 0.34, 0.24, 0.08))
  married <- sample(c("Married/partnered", "Not partnered"), n_id, replace = TRUE, prob = c(0.82, 0.18))
  province <- sample(c("Beijing", "Guangdong", "Henan", "Sichuan", "Shandong", "Zhejiang", "Hubei", "Yunnan"), n_id, replace = TRUE)
  frailty <- rnorm(n_id, 0, 1) + 0.35 * (sex == "Female") + 0.28 * (urban == "Rural") + 0.018 * (base_age - 60)
  rows <- list()
  for (w in seq_len(nrow(waves))) {
    year <- waves$year[[w]]
    wave <- waves$wave[[w]]
    age <- base_age + round((year - 2011) / 2)
    chronic_lambda <- exp(-0.25 + 0.026 * (age - 55) + 0.23 * frailty + 0.12 * (urban == "Rural"))
    chronic_count <- pmin(7, rpois(n_id, chronic_lambda))
    hypertension <- rbinom(n_id, 1, plogis(-3.2 + 0.055 * age + 0.33 * (chronic_count >= 2)))
    diabetes <- rbinom(n_id, 1, plogis(-4.2 + 0.045 * age + 0.22 * chronic_count + 0.18 * (urban == "Urban")))
    sleep_hours <- pmin(10, pmax(3, rnorm(n_id, 6.55 - 0.05 * chronic_count - 0.04 * frailty, 1.15)))
    social_activity <- rbinom(n_id, 1, plogis(0.35 - 0.18 * frailty + 0.30 * (urban == "Urban") - 0.018 * (age - 60)))
    depression_score <- pmin(30, pmax(0, round(rnorm(n_id, 7.2 + 1.15 * chronic_count + 0.58 * (sleep_hours < 6) - 0.80 * social_activity + 1.0 * frailty, 4.2))))
    adl_limitation <- rbinom(n_id, 1, plogis(-3.6 + 0.050 * age + 0.38 * chronic_count + 0.42 * frailty))
    iadl_limitation <- rbinom(n_id, 1, plogis(-2.9 + 0.045 * age + 0.32 * chronic_count + 0.40 * frailty))
    cognition_score <- pmax(0, pmin(21, rnorm(n_id, 13.6 - 0.055 * (age - 60) - 0.75 * adl_limitation - 0.28 * chronic_count + 0.70 * (education %in% c("Secondary", "College+")), 2.7)))
    bmi <- pmax(16, pmin(36, rnorm(n_id, 23.3 + 0.35 * diabetes + 0.42 * hypertension - 0.03 * (age - 60), 3.2)))
    grip_strength <- pmax(4, rnorm(n_id, 26.5 - 0.20 * (age - 60) - 2.6 * (sex == "Female") - 1.2 * adl_limitation, 6.3))
    weight <- round(runif(n_id, 0.35, 3.2) * ifelse(urban == "Rural", 1.08, 0.92), 3)
    smoking <- rbinom(n_id, 1, plogis(0.85 * (sex == "Male") - 0.25 * (age > 70) - 0.2))
    drinking <- rbinom(n_id, 1, plogis(0.45 * (sex == "Male") - 0.18 * chronic_count))
    miss <- function(x, p) {
      idx <- sample.int(length(x), size = floor(length(x) * p))
      x[idx] <- NA
      x
    }
    rows[[w]] <- data.frame(
      id = id,
      household_id = paste0("HH", substr(id, 7, 11)),
      wave = wave,
      year = year,
      age = miss(age, 0.006),
      sex = sex,
      urban = urban,
      education = education,
      married = married,
      province = province,
      weight = weight,
      chronic_count = miss(chronic_count, 0.025),
      hypertension = hypertension,
      diabetes = diabetes,
      depression_score = miss(depression_score, 0.035),
      depressive_symptoms = ifelse(depression_score >= 10, 1, 0),
      adl_limitation = adl_limitation,
      iadl_limitation = iadl_limitation,
      cognition_score = miss(round(cognition_score, 1), 0.04),
      sleep_hours = miss(round(sleep_hours, 1), 0.04),
      social_activity = social_activity,
      bmi = miss(round(bmi, 1), 0.06),
      grip_strength = miss(round(grip_strength, 1), 0.08),
      smoking = smoking,
      drinking = drinking,
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

pick_wave_col <- function(data, wave, stems) {
  candidates <- unique(c(
    paste0("r", wave, stems),
    paste0("r", wave, "_", stems),
    paste0(stems, "_w", wave),
    paste0(stems, wave)
  ))
  first_existing(data, candidates)
}

harmonized_charls_to_long <- function(data) {
  nm <- normalize_name(names(data))
  has_wave_prefix <- any(grepl("^r[1-5].+", nm))
  if (!has_wave_prefix) return(NULL)

  # Build person-level ID: prefer mergeid / IDind, fallback to hhid+pn
  id_col <- first_existing(data, c("mergeid", "id", "ID", "IDind", "respondent_id", "personid", "individual_id", "pid"))
  hhid_col <- first_existing(data, c("hhid", "household_id", "hh_id"))
  pn_col <- first_existing(data, c("pn", "person_number", "person_id"))
  if (is.na(id_col)) {
    if (!is.na(hhid_col) && !is.na(pn_col)) {
      data[["_merge_id"]] <- paste(data[[hhid_col]], data[[pn_col]], sep = "_")
      id_col <- "_merge_id"
    } else {
      id_col <- names(data)[[1]]
    }
  }

  sex_col <- first_existing(data, c("ragender", "gender", "sex", "ra_gender"))
  edu_col <- first_existing(data, c("raeduc_c", "education", "educ", "education_level", "ra_educ_c"))
  urban_col <- first_existing(data, c("urban", "hukou", "residence", "rural_urban", "ra_hukou"))
  married_col <- first_existing(data, c("married", "marital", "marital_status", "ra_marital"))
  province_col <- first_existing(data, c("province", "province_name", "region"))
  waves <- 1:5
  years <- c(2011, 2013, 2015, 2018, 2020)
  rows <- lapply(waves, function(w) {
    col <- function(stems) pick_wave_col(data, w, stems)
    get <- function(stems, default = NA) {
      cc <- col(stems)
      if (is.na(cc)) rep(default, nrow(data)) else data[[cc]]
    }
    # Compute chronic_count from individual conditions if not directly available
    cc_direct <- get(c("chronic", "chronic_count", "numchron", "num_chronic", "ncond", "n_cond"))
    if (all(is.na(cc_direct))) {
      cond_vars <- c("hibpe", "hypertension", "hbp", "diabe", "diabetes",
                     "cancre", "cancer", "lunge", "lung", "hearte", "heart",
                     "stroke", "psyche", "psych", "arthre", "arthritis")
      cc_sum <- rep(0L, nrow(data))
      for (stem in cond_vars) {
        vals <- get(c(stem))
        if (!all(is.na(vals))) {
          cc_sum <- cc_sum + ifelse(safe_numeric(vals) == 1 & !is.na(safe_numeric(vals)), 1L, 0L)
        }
      }
      cc_direct <- if (all(cc_sum == 0L)) rep(NA_integer_, nrow(data)) else cc_sum
    }
    data.frame(
      id = data[[id_col]],
      household_id = if (!is.na(hhid_col)) data[[hhid_col]] else data[[id_col]],
      wave = w,
      year = years[[w]],
      age = get(c("agey", "age", "age_years")),
      sex = if (is.na(sex_col)) NA else data[[sex_col]],
      urban = if (is.na(urban_col)) NA else data[[urban_col]],
      education = if (is.na(edu_col)) NA else data[[edu_col]],
      married = if (is.na(married_col)) NA else data[[married_col]],
      province = if (is.na(province_col)) NA else data[[province_col]],
      weight = get(c("wtresp", "weight", "indwgt", "wgt", "sample_weight")),
      chronic_count = cc_direct,
      hypertension = get(c("hibpe", "hypertension", "hbp", "highbp")),
      diabetes = get(c("diabe", "diabetes", "diab")),
      depression_score = get(c("cesd", "depression", "cesd10", "depress", "cesd_score")),
      depressive_symptoms = get(c("depres", "depressive_symptoms", "cesd10_high")),
      adl_limitation = get(c("adla", "adl", "adl_limitation", "adl_any", "adl1")),
      iadl_limitation = get(c("iadla", "iadl", "iadl_limitation", "iadl_any", "iadl1")),
      cognition_score = get(c("cogtot", "cognition", "cognition_score", "cog", "cogscore")),
      sleep_hours = get(c("sleep", "sleep_hours", "sleephrs", "sleepe")),
      social_activity = get(c("socact", "social", "social_activity", "volunteer")),
      bmi = get(c("bmi", "bmival")),
      grip_strength = get(c("grip", "grip_strength", "handgrip", "gripstr")),
      smoking = get(c("smoke", "smoking", "smokev", "smoken")),
      drinking = get(c("drink", "drinking", "drinkv", "drinkn")),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out <- out[!is.na(out$id) & nzchar(as.character(out$id)), , drop = FALSE]
  rownames(out) <- NULL
  out
}

standardize_charls_data <- function(data) {
  data <- as.data.frame(data, stringsAsFactors = FALSE, check.names = FALSE)
  wide <- harmonized_charls_to_long(data)
  if (!is.null(wide)) {
    message("Detected Harmonized CHARLS wide format (r1-r5 columns) — converted to long, ",
            nrow(wide), " records")
    data <- wide
  } else {
    message("Data treated as long format, ", nrow(data), " rows, ", ncol(data), " columns")
  }
  n <- nrow(data)
  if (n == 0) stop("No records found. The data file may be empty or in an unsupported format.")

  field_map <- list(
    id = c("id", "ID", "respondent_id", "individual_id", "person_id", "pid", "mergeid", "IDind"),
    household_id = c("household_id", "hhid", "householdid", "family_id"),
    wave = c("wave", "survey_wave", "round", "charls_wave"),
    year = c("year", "survey_year", "interview_year", "iyear"),
    age = c("age", "age_years", "age_at_interview", "r_age", "r1agey"),
    sex = c("sex", "gender", "ragender", "ra_gender"),
    urban = c("urban", "rural_urban", "residence", "hukou", "community_type"),
    education = c("education", "educ", "education_level", "raeduc_c", "edu"),
    married = c("married", "marital", "marital_status", "couple"),
    province = c("province", "province_name", "region", "city"),
    weight = c("weight", "sample_weight", "ind_weight", "indwgt", "wtresp", "wgt"),
    chronic_count = c("chronic_count", "num_chronic", "multimorbidity_count", "chronic", "numchron", "ncond"),
    hypertension = c("hypertension", "hibpe", "hbp", "high_blood_pressure", "highbp"),
    diabetes = c("diabetes", "diabe", "dm", "diabetes_mellitus", "diab"),
    depression_score = c("depression_score", "cesd10", "cesd_score", "depress_score", "cesd", "depression"),
    depressive_symptoms = c("depressive_symptoms", "depression_binary", "cesd10_high", "depressed", "depres"),
    adl_limitation = c("adl_limitation", "adl_any", "adla", "adl", "adl1"),
    iadl_limitation = c("iadl_limitation", "iadl_any", "iadla", "iadl", "iadl1"),
    cognition_score = c("cognition_score", "cogtot", "cognitive_score", "memory_score", "cogscore", "cog"),
    sleep_hours = c("sleep_hours", "sleep", "night_sleep_hours", "sleephrs"),
    social_activity = c("social_activity", "social", "socact", "social_participation", "volunteer"),
    bmi = c("bmi", "body_mass_index", "bmival"),
    grip_strength = c("grip_strength", "grip", "handgrip", "gripstr"),
    smoking = c("smoking", "smoke", "smoker", "smokev", "smoken"),
    drinking = c("drinking", "drink", "alcohol", "drinkv", "drinkn")
  )

  # Diagnostic: report which fields were found
  found_fields <- vapply(names(field_map), function(f) {
    col <- first_existing(data, field_map[[f]])
    if (is.na(col)) "NOT FOUND" else col
  }, character(1))
  missing_fields <- names(found_fields)[found_fields == "NOT FOUND"]
  if (length(missing_fields) > 0) {
    message("Fields not found in data: ", paste(missing_fields, collapse = ", "))
    message("Available columns (first 50): ", paste(head(names(data), 50), collapse = ", "))
  }

  pull <- function(field, default = NA) {
    col <- first_existing(data, field_map[[field]])
    if (is.na(col)) rep(default, n) else data[[col]]
  }
  out <- data.frame(
    id = pull("id", seq_len(n)),
    household_id = pull("household_id", NA),
    wave = safe_numeric(pull("wave", NA)),
    year = safe_numeric(pull("year", NA)),
    age = safe_numeric(pull("age", NA)),
    sex = as_sex(pull("sex", NA)),
    urban = as_urban(pull("urban", NA)),
    education = education_group(pull("education", NA)),
    married = married_group(pull("married", NA)),
    province = compact_factor(pull("province", "Unknown"), max_levels = 12),
    weight = safe_numeric(pull("weight", 1)),
    chronic_count = safe_numeric(pull("chronic_count", NA)),
    hypertension = as_yes_no(pull("hypertension", NA)),
    diabetes = as_yes_no(pull("diabetes", NA)),
    depression_score = safe_numeric(pull("depression_score", NA)),
    depressive_symptoms = as_yes_no(pull("depressive_symptoms", NA)),
    adl_limitation = as_yes_no(pull("adl_limitation", NA)),
    iadl_limitation = as_yes_no(pull("iadl_limitation", NA)),
    cognition_score = safe_numeric(pull("cognition_score", NA)),
    sleep_hours = safe_numeric(pull("sleep_hours", NA)),
    social_activity = as_yes_no(pull("social_activity", NA)),
    bmi = safe_numeric(pull("bmi", NA)),
    grip_strength = safe_numeric(pull("grip_strength", NA)),
    smoking = as_yes_no(pull("smoking", NA)),
    drinking = as_yes_no(pull("drinking", NA)),
    stringsAsFactors = FALSE
  )
  if (all(is.na(out$household_id))) out$household_id <- out$id
  if (all(is.na(out$wave)) && any(is.finite(out$year))) {
    yr <- sort(unique(out$year[is.finite(out$year)]))
    out$wave <- match(out$year, yr)
  }
  if (all(is.na(out$year)) && any(is.finite(out$wave))) {
    wave_map <- c("1" = 2011, "2" = 2013, "3" = 2015, "4" = 2018, "5" = 2020)
    out$year <- unname(wave_map[as.character(out$wave)])
  }
  if (all(is.na(out$wave))) out$wave <- 1
  if (all(is.na(out$year))) out$year <- 2011
  out$weight[!is.finite(out$weight) | out$weight <= 0] <- NA
  if (all(is.na(out$weight))) out$weight <- 1
  out$weight[is.na(out$weight)] <- stats::median(out$weight, na.rm = TRUE)
  # Derive multimorbidity from chronic_count, with better fallback
  if (all(is.na(out$chronic_count)) && any(!is.na(out$hypertension)) && any(!is.na(out$diabetes))) {
    message("Computing chronic_count from hypertension + diabetes as fallback")
    out$chronic_count <- rowSums(cbind(
      ifelse(!is.na(out$hypertension) & out$hypertension == 1, 1L, 0L),
      ifelse(!is.na(out$diabetes) & out$diabetes == 1, 1L, 0L)
    ), na.rm = TRUE)
  }
  out$multimorbidity <- ifelse(!is.na(out$chronic_count), ifelse(out$chronic_count >= 2, 1L, 0L), NA_integer_)
  # Derive depressive_symptoms from depression_score (CES-D >= 10)
  miss_dep <- is.na(out$depressive_symptoms) & is.finite(out$depression_score)
  out$depressive_symptoms[miss_dep] <- ifelse(out$depression_score[miss_dep] >= 10, 1L, 0L)
  out$adl_any <- ifelse(!is.na(out$adl_limitation) | !is.na(out$iadl_limitation),
                        ifelse((out$adl_limitation %||% 0) == 1 | (out$iadl_limitation %||% 0) == 1, 1L, 0L),
                        NA_integer_)
  if (any(is.finite(out$cognition_score), na.rm = TRUE)) {
    cut <- stats::quantile(out$cognition_score, 0.25, na.rm = TRUE, names = FALSE)
    out$cognition_low <- ifelse(is.finite(out$cognition_score), ifelse(out$cognition_score <= cut, 1L, 0L), NA_integer_)
  } else {
    out$cognition_low <- NA_integer_
  }
  out$sleep_short <- ifelse(is.finite(out$sleep_hours), ifelse(out$sleep_hours < 6, 1L, 0L), NA_integer_)
  out$social_inactive <- ifelse(!is.na(out$social_activity), ifelse(out$social_activity == 1, 0L, 1L), NA_integer_)
  out$age_group <- cut(out$age, breaks = c(-Inf, 59, 69, Inf), labels = c("45-59", "60-69", "70+"), right = TRUE)
  out$sex_label <- factor(out$sex, levels = c("Male", "Female"))
  out <- out[!is.na(out$id) & nzchar(as.character(out$id)), , drop = FALSE]
  if (nrow(out) == 0) stop("All records dropped: no valid respondent ID found. Check that the file has a person-level ID column (e.g., mergeid, IDind, hhid+pn).")
  out <- out[order(out$id, out$year, out$wave), , drop = FALSE]
  rownames(out) <- NULL

  # Final diagnostics
  n_cc <- sum(!is.na(out$chronic_count))
  n_dep <- sum(!is.na(out$depression_score))
  n_diab <- sum(!is.na(out$diabetes))
  message(sprintf("Standardized: %d records, %d unique IDs. chronic_count: %d, depression: %d, diabetes: %d",
                  nrow(out), length(unique(out$id)), n_cc, n_dep, n_diab))

  out
}

charls_topic_catalog <- function() {
  data.frame(
    topic = c("multimorbidity_depression", "sleep_depression", "social_cognition", "frailty_adl", "hypertension_cognition", "custom"),
    title = c("多病共存与抑郁症状", "睡眠时长与抑郁症状", "社会参与与认知下降", "衰弱/功能受限轨迹", "高血压与认知功能", "自定义 CHARLS 课题"),
    exposure = c("chronic_count / multimorbidity", "sleep hours / short sleep", "social participation", "grip strength / ADL / IADL", "hypertension", "按研究问题选择"),
    outcome = c("CES-D 10 >= 10", "CES-D 10 >= 10", "cognition score / cognitive impairment", "ADL/IADL limitation", "cognition score / low cognition", "自定义结局"),
    note = c(
      "变量容易定位，临床解释强，适合基线表、轨迹图、模型阶梯和亚组图。",
      "适合做生活方式与心理健康，注意睡眠的反向因果。",
      "更像老年健康行为研究，讨论时强调社会支持和活动参与。",
      "适合纵向变化和功能结局，图形会比较有表现力。",
      "适合心脑血管危险因素与老年认知，但要处理教育混杂。",
      "上传后在左侧选择暴露和结局即可。"
    ),
    stringsAsFactors = FALSE
  )
}

charls_download_manifest <- function(topic = "multimorbidity_depression") {
  catalog <- charls_topic_catalog()
  row <- catalog[catalog$topic == topic, , drop = FALSE]
  if (nrow(row) == 0) row <- catalog[1, , drop = FALSE]
  data.frame(
    item = c("官方入口", "账号与协议", "推荐数据", "波次", "核心模块", "必选变量", "建议变量", "合并键", "导出格式", "上传后分析"),
    value = c(
      charls_data_url(),
      "CHARLS user registration + data use agreement",
      "Harmonized CHARLS 或各波次 Stata/CSV 文件",
      "2011, 2013, 2015, 2018, 2020",
      "Demographic, Health Status and Functioning, Biomarkers, Weights",
      "ID; wave/year; age; sex; education; residence; weight; exposure; outcome",
      "marital status; chronic diseases; ADL/IADL; CES-D; cognition; sleep; social activity; BMI; grip strength",
      "individual ID + wave/year",
      "CSV/DTA/SAV/RDS; keep original variable names",
      paste0(row$title[[1]], "：", row$exposure[[1]], " -> ", row$outcome[[1]])
    ),
    note = c(
      "从 CHARLS 官方数据页进入，按数据使用条款下载。",
      "CHARLS 原始数据和 Harmonized CHARLS 均需遵守对应数据协议，本项目只读取用户本地合规文件。",
      "入门优先用 Harmonized CHARLS：波次已整理，变量名更稳定；正式投稿需回查 codebook。",
      "横断面可只用一个波次；纵向研究建议至少两个波次。",
      "健康结局、慢病、功能、心理和权重通常分散在多个模块。",
      "缺少 ID 或波次时只能做单次横断面描述，不建议写纵向结论。",
      "这些字段用于混杂控制、亚组和写作解释。",
      "同一受访者跨波次合并时不要只按家庭 ID。",
      "不要手动改乱列名；上传后系统会尽量自动标准化常见字段。",
      row$note[[1]]
    ),
    stringsAsFactors = FALSE
  )
}

charls_variable_template <- function() {
  data.frame(
    field = c("project", "data_version", "waves", "population", "exposure", "outcome", "covariates", "weights", "exclusions", "codebook_note"),
    value = "",
    example = c(
      "Multimorbidity and depressive symptoms in middle-aged and older Chinese adults",
      "CHARLS 2011-2020 or Harmonized CHARLS version used locally",
      "2011; 2013; 2015; 2018; 2020",
      "Age >=45, community-dwelling respondents with ID and CES-D",
      "Chronic disease count / multimorbidity >=2",
      "CES-D 10 >=10 depressive symptoms",
      "Age, sex, education, residence, marital status, smoking, drinking, BMI",
      "Individual/sample weight if available",
      "Age <45; missing ID/wave; missing exposure or outcome",
      "Record variable labels, special missing codes, units and wave-specific changes"
    ),
    stringsAsFactors = FALSE
  )
}

charls_official_steps <- function() {
  data.frame(
    step = sprintf("Step %d", 1:8),
    action = c(
      "打开 CHARLS 官方数据页",
      "注册账号并确认数据使用协议",
      "选择数据类型",
      "下载目标波次",
      "下载 codebook/questionnaire",
      "整理为长表",
      "保留原始文件与日志",
      "上传到本项目"
    ),
    detail = c(
      "优先使用 CHARLS 官方站点，避免二次转存文件。",
      "下载和发表前需遵守 CHARLS 数据使用条款。",
      "入门建议 Harmonized CHARLS；深入研究可回到各波次原始模块。",
      "至少包含基线和一次随访，横断面研究可只用一个波次。",
      "变量定义、缺失编码、跳题逻辑和量表方向都要从 codebook 核对。",
      "推荐字段：ID、wave/year、年龄、性别、教育、城乡、权重、暴露、结局。",
      "保留下载日期、数据版本、清洗脚本和变量记录表。",
      "上传 CSV/DTA/SAV/RDS；系统自动标准化常见字段并生成图表。"
    ),
    common_mistake = c(
      "从网盘找来历不明的数据。",
      "论文 Methods 不写数据版本和伦理/公开数据说明。",
      "原始模块直接硬拼，忘记波次变量和 ID 规则。",
      "只下载一个结局文件，缺少人口学协变量。",
      "把 7/8/9 或特殊缺失编码当成真实数值。",
      "把宽表/长表混在一起导致重复样本。",
      "只保留清洗后数据，无法复现。",
      "上传前手动改列名，破坏自动识别。"
    ),
    stringsAsFactors = FALSE
  )
}

charls_readiness_questions <- function() {
  data.frame(
    自查问题 = c("研究问题", "数据版本", "波次结构", "变量定义", "纵向逻辑", "权重与缺失", "写作边界"),
    合格标准 = c(
      "能写成 人群 + 暴露 + 结局 + 波次/随访 这一句话。",
      "知道使用的是 CHARLS 原始波次还是 Harmonized CHARLS，并记录下载日期。",
      "至少有 ID 与 wave/year；纵向研究至少两个波次。",
      "暴露、结局和协变量能在 codebook 中找到定义、单位和缺失编码。",
      "明确基线暴露、随访结局或重复测量轨迹，不把同波次关联写成因果。",
      "说明权重选择、缺失处理和纳入排除流程。",
      "写 association / trajectory / longitudinal change，避免过度因果。"
    ),
    产出 = c("PECO", "Methods", "data structure", "dictionary", "model", "flow chart", "limitations"),
    stringsAsFactors = FALSE
  )
}

charls_database_fit_table <- function() {
  data.frame(
    适配程度 = c("非常适合", "适合但要谨慎", "探索性", "不适合"),
    研究类型 = c(
      "中老年慢病、心理健康、功能受限、认知、生活方式和社会参与的纵向关联",
      "因果路径、中介、复杂缺失、多波次权重、死亡/失访选择偏倚",
      "预测模型、轨迹聚类、机器学习筛查工具",
      "药物疗效、手术比较、实验室精细指标、医院结局验证"
    ),
    原因 = c(
      "CHARLS 是全国性追踪调查，老年健康变量丰富，波次清楚。",
      "需要更严谨的时间顺序、权重、失访和敏感性分析。",
      "可做方法展示，但正式模型需要外部验证和透明报告。",
      "这些问题需要临床试验、院内队列或注册数据库。"
    ),
    写作边界 = c(
      "longitudinal association / trajectory / population-based aging study",
      "谨慎表达，补充敏感性分析",
      "hypothesis-generating / exploratory",
      "建议更换数据源"
    ),
    stringsAsFactors = FALSE
  )
}

charls_route_cards <- function() {
  data.frame(
    step = c("01", "02", "03", "04", "05"),
    title = c("设计", "数据包", "清洗", "建模", "交付"),
    text = c(
      "问题、变量、波次",
      "官网/G2 与 codebook",
      "字段识别与质控",
      "基线表、轨迹、模型",
      "图表、表格、写作模板"
    ),
    stringsAsFactors = FALSE
  )
}

charls_resource_catalog <- function() {
  data.frame(
    资源 = c("官方下载清单 CSV", "演示长表数据 CSV", "变量记录模板 CSV", "可复现 R 代码", "论文模板 TXT", "投稿核对清单 CSV"),
    用途 = c(
      "照着下载 CHARLS/Harmonized CHARLS、波次、模块和 codebook。",
      "离线体验上传、清洗、纵向分析、绘图和写作。",
      "记录数据版本、变量定义、缺失编码、权重和排除标准。",
      "离开网页后用 Rscript 复现主要结果。",
      "快速获得摘要、方法、结果、讨论骨架。",
      "投稿前核对 STROBE、数据版本、图表脚注和局限性。"
    ),
    stringsAsFactors = FALSE
  )
}

charls_field_summary <- function(data) {
  data <- standardize_charls_data(data)
  fields <- c("id", "wave", "year", "age", "sex", "urban", "education", "chronic_count", "depression_score", "depressive_symptoms", "adl_any", "cognition_score", "sleep_hours", "weight")
  rows <- lapply(fields, function(field) {
    vals <- data[[field]]
    missing <- mean(is.na(vals) | !nzchar(as.character(vals)))
    examples <- if (is.numeric(vals) || is.integer(vals)) {
      rng <- range(vals, na.rm = TRUE)
      if (all(is.finite(rng))) paste0(fmt_num(rng[[1]], 1), "-", fmt_num(rng[[2]], 1)) else ""
    } else {
      paste(head(sort(unique(as.character(stats::na.omit(vals)))), 8), collapse = "; ")
    }
    data.frame(
      field = field,
      label = charls_field_label(field),
      n_unique = length(unique(stats::na.omit(as.character(vals)))),
      missing = fmt_pct(missing),
      examples = examples,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

charls_field_label <- function(field) {
  labels <- c(
    id = "Respondent ID",
    wave = "Wave",
    year = "Survey year",
    age = "Age",
    sex = "Sex",
    urban = "Residence",
    education = "Education",
    chronic_count = "Chronic disease count",
    depression_score = "CES-D score",
    depressive_symptoms = "Depressive symptoms",
    adl_any = "ADL/IADL limitation",
    cognition_score = "Cognition score",
    sleep_hours = "Sleep hours",
    weight = "Sample weight"
  )
  if (field %in% names(labels)) labels[[field]] else field
}

make_analysis_code <- function() {
  paste(
    "source(file.path('R', 'data.R'), encoding = 'UTF-8')",
    "source(file.path('R', 'analysis.R'), encoding = 'UTF-8')",
    "",
    "# Read a CHARLS/Harmonized CHARLS file exported as CSV/DTA/SAV/RDS.",
    "charls <- read_charls_file('charls_export.csv')",
    "result <- analyze_charls(",
    "  charls,",
    "  exposure = 'multimorbidity',",
    "  outcome = 'depressive_symptoms',",
    "  min_age = 45",
    ")",
    "",
    "write_csv_excel(result$clean$analysis, 'charls_clean_analysis_ready.csv')",
    "write_csv_excel(result$table1, 'charls_table1.csv')",
    "write_csv_excel(result$model_table, 'charls_model_ladder.csv')",
    "",
    "open_plot_device('charls_trajectory.png', width = 3900, height = 2500, res = 360)",
    "draw_trajectory_plot(result)",
    "dev.off()",
    sep = "\n"
  )
}
