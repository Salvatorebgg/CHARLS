require_plot_packages <- function() {
  requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("scales", quietly = TRUE)
}

clinical_theme <- function() {
  list(
    ink = "#142A2E",
    muted = "#687C82",
    grid = "#E7ECEA",
    panel = "#FFFFFF",
    paper = "#F7FAF8",
    teal = "#0E7C7B",
    mint = "#8AC6B4",
    navy = "#274C77",
    red = "#B34D3E",
    amber = "#D59F32",
    violet = "#665C9E",
    blue = "#4D86B8"
  )
}

clinical_cols <- function(n) {
  pal <- c("#0E7C7B", "#B34D3E", "#274C77", "#D59F32", "#665C9E", "#4D86B8", "#5F8D4E", "#C76E52", "#59788E", "#A5688F")
  rep(pal, length.out = n)
}

heat_cols <- function(n = 9) {
  grDevices::colorRampPalette(c("#F3F8F6", "#B7DDD4", "#5CAEA0", "#0E7C7B", "#274C77", "#D59F32"))(n)
}

plot_family <- function() {
  if (.Platform$OS.type == "windows") "Microsoft YaHei" else "sans"
}

publication_theme <- function(base_size = 13, grid_y = TRUE) {
  th <- clinical_theme()
  ggplot2::theme_minimal(base_family = plot_family(), base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = th$grid, linewidth = 0.42),
      panel.grid.major.y = if (isTRUE(grid_y)) ggplot2::element_line(colour = th$grid, linewidth = 0.35) else ggplot2::element_blank(),
      axis.title = ggplot2::element_text(colour = th$ink, face = "bold", size = base_size - 1),
      axis.text = ggplot2::element_text(colour = th$ink, size = base_size - 2),
      plot.title = ggplot2::element_text(colour = th$ink, face = "bold", size = base_size + 5, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_text(colour = th$muted, size = base_size - 1, lineheight = 1.18, margin = ggplot2::margin(b = 12)),
      plot.caption = ggplot2::element_text(colour = th$muted, size = base_size - 4, hjust = 0, margin = ggplot2::margin(t = 12)),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(colour = th$ink, size = base_size - 2),
      strip.text = ggplot2::element_text(colour = th$ink, face = "bold", size = base_size - 2),
      strip.background = ggplot2::element_rect(fill = "#F2F8F6", colour = "#DCE8E3", linewidth = 0.35),
      plot.margin = ggplot2::margin(18, 26, 18, 18)
    )
}

short_label <- function(x, width = 18) {
  vapply(as.character(x), function(one) paste(strwrap(one, width = width), collapse = "\n"), character(1))
}

grid_label <- function(x, width = 42) {
  paste(strwrap(as.character(x), width = width), collapse = "\n")
}

draw_plot_message <- function(title, lines) {
  th <- clinical_theme()
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = th$paper, col = NA))
  grid::grid.roundrect(
    x = 0.5, y = 0.5, width = 0.84, height = 0.46,
    r = grid::unit(10, "pt"),
    gp = grid::gpar(fill = th$panel, col = "#DCE8E3", lwd = 1.2)
  )
  grid::grid.text(title, x = 0.16, y = 0.62, just = "left", gp = grid::gpar(col = th$ink, fontsize = 18, fontface = "bold", fontfamily = plot_family()))
  y <- 0.53
  for (line in lines) {
    grid::grid.text(grid_label(line, 48), x = 0.16, y = y, just = c("left", "center"), gp = grid::gpar(col = th$muted, fontsize = 11, lineheight = 1.2, fontfamily = plot_family()))
    y <- y - 0.08
  }
}

charls_variable_label <- function(x) {
  labels <- c(
    multimorbidity = "Multimorbidity",
    chronic_count = "Chronic disease count",
    hypertension = "Hypertension",
    diabetes = "Diabetes",
    sleep_short = "Short sleep",
    sleep_hours = "Sleep hours",
    social_inactive = "Social inactivity",
    social_activity = "Social participation",
    bmi = "BMI",
    grip_strength = "Grip strength",
    depressive_symptoms = "Depressive symptoms",
    depression_score = "CES-D 10 score",
    adl_any = "ADL/IADL limitation",
    cognition_low = "Low cognition",
    cognition_score = "Cognition score"
  )
  if (x %in% names(labels)) labels[[x]] else x
}

binary_outcomes <- function() {
  c("depressive_symptoms", "adl_any", "cognition_low", "multimorbidity", "hypertension", "diabetes")
}

valid_factor_vars <- function(data, vars) {
  vars <- vars[vars %in% names(data)]
  vars[vapply(vars, function(v) length(unique(stats::na.omit(as.character(data[[v]])))) >= 2, logical(1))]
}

weighted_mean_local <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

weighted_prop_local <- function(x, w) {
  ok <- !is.na(x) & is.finite(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum((x[ok] == 1) * w[ok]) / sum(w[ok])
}

exposure_definition <- function(d, exposure) {
  exposure <- exposure %||% "multimorbidity"
  if (!exposure %in% names(d)) exposure <- "multimorbidity"
  x <- d[[exposure]]
  numeric_x <- safe_numeric(x)
  is_binary <- exposure %in% c("multimorbidity", "hypertension", "diabetes", "sleep_short", "social_inactive", "social_activity")
  if (is_binary) {
    b <- if (all(is.na(numeric_x))) as_yes_no(x) else ifelse(numeric_x == 1, 1L, ifelse(numeric_x == 0, 0L, NA_integer_))
    return(list(
      value = b,
      group = factor(ifelse(b == 1, "Exposed", "Reference"), levels = c("Reference", "Exposed")),
      label = charls_variable_label(exposure),
      unit = paste0(charls_variable_label(exposure), ": exposed vs reference"),
      continuous = FALSE
    ))
  }
  cut <- stats::quantile(numeric_x, 0.75, na.rm = TRUE, names = FALSE)
  if (!is.finite(cut)) cut <- stats::median(numeric_x, na.rm = TRUE)
  list(
    value = numeric_x,
    group = factor(ifelse(numeric_x >= cut, "High", "Low"), levels = c("Low", "High")),
    label = charls_variable_label(exposure),
    unit = paste0(charls_variable_label(exposure), ": high vs low"),
    continuous = TRUE,
    cut = cut
  )
}

outcome_definition <- function(d, outcome) {
  outcome <- outcome %||% "depressive_symptoms"
  if (!outcome %in% names(d)) outcome <- "depressive_symptoms"
  x <- d[[outcome]]
  numeric_x <- safe_numeric(x)
  if (outcome %in% binary_outcomes()) {
    return(list(
      value = ifelse(numeric_x == 1, 1L, ifelse(numeric_x == 0, 0L, NA_integer_)),
      label = charls_variable_label(outcome),
      binary = TRUE
    ))
  }
  list(value = numeric_x, label = charls_variable_label(outcome), binary = FALSE)
}

first_last_by_id <- function(d) {
  d <- d[order(d$id, d$year, d$wave), , drop = FALSE]
  ids <- unique(d$id)
  base <- d[match(ids, d$id), , drop = FALSE]
  last_idx <- vapply(ids, function(id) tail(which(d$id == id), 1), integer(1))
  last <- d[last_idx, , drop = FALSE]
  list(baseline = base, latest = last)
}

clean_charls_data <- function(data, exposure = "multimorbidity", outcome = "depressive_symptoms",
                              min_age = 45, start_year = NULL, end_year = NULL) {
  raw <- standardize_charls_data(data)
  if (is.null(start_year) || !is.finite(start_year)) start_year <- min(raw$year, na.rm = TRUE)
  if (is.null(end_year) || !is.finite(end_year)) end_year <- max(raw$year, na.rm = TRUE)
  if (!is.finite(start_year)) start_year <- -Inf
  if (!is.finite(end_year)) end_year <- Inf
  keep <- (is.na(raw$age) | raw$age >= min_age) & raw$year >= start_year & raw$year <= end_year
  d <- raw[keep, , drop = FALSE]
  if (nrow(d) == 0) stop("当前年龄或年份筛选后没有可分析记录。")
  exp_def <- exposure_definition(d, exposure)
  out_def <- outcome_definition(d, outcome)
  d$exposure_value <- exp_def$value
  d$exposure_group <- exp_def$group
  d$outcome_value <- out_def$value
  d <- d[!is.na(d$exposure_group) & !is.na(d$outcome_value), , drop = FALSE]
  d <- d[is.finite(d$year) & !is.na(d$id), , drop = FALSE]
  if (nrow(d) == 0) stop("关键暴露或结局缺失过多，无法生成分析集。")
  bl <- first_last_by_id(d)
  baseline <- bl$baseline
  latest <- bl$latest
  person <- merge(
    baseline[, c("id", "year", "wave", "age", "sex", "urban", "education", "married", "province", "weight", "exposure_value", "exposure_group", "outcome_value", "chronic_count", "depression_score", "cognition_score", "sleep_hours", "bmi", "grip_strength"), drop = FALSE],
    latest[, c("id", "year", "wave", "outcome_value", "depression_score", "cognition_score", "adl_any", "depressive_symptoms", "weight"), drop = FALSE],
    by = "id",
    suffixes = c("_baseline", "_latest"),
    all.x = TRUE
  )
  person$age_baseline <- person$age
  person$sex_baseline <- person$sex
  person$urban_baseline <- person$urban
  person$education_baseline <- person$education
  person$married_baseline <- person$married
  person$province_baseline <- person$province
  person$exposure_value_baseline <- person$exposure_value
  person$exposure_group_baseline <- person$exposure_group
  person$followup_years <- person$year_latest - person$year_baseline
  person$outcome_latest <- person$outcome_value_latest
  person$outcome_baseline <- person$outcome_value_baseline
  person$incident_outcome <- ifelse(person$outcome_baseline == 0 & person$outcome_latest == 1, 1L,
                                    ifelse(person$outcome_baseline == 0 & person$outcome_latest == 0, 0L, NA_integer_))
  person$weight_model <- person$weight_baseline
  person$weight_model[!is.finite(person$weight_model) | person$weight_model <= 0] <- 1
  list(
    raw = raw,
    raw_n = nrow(raw),
    records_n = nrow(d),
    respondent_n = length(unique(d$id)),
    analysis = d,
    person = person,
    baseline = baseline,
    latest = latest,
    exposure = exposure,
    outcome = outcome,
    exposure_label = exp_def$label,
    exposure_unit = exp_def$unit,
    exposure_continuous = exp_def$continuous,
    outcome_label = out_def$label,
    outcome_binary = out_def$binary,
    min_age = min_age,
    start_year = start_year,
    end_year = end_year,
    excluded_n = nrow(raw) - nrow(d)
  )
}

fit_model <- function(person, vars, binary = TRUE) {
  vars <- vars[vars %in% names(person)]
  vars <- vars[vapply(vars, function(v) length(unique(stats::na.omit(as.character(person[[v]])))) >= 2 || is.numeric(person[[v]]), logical(1))]
  vars <- unique(vars)
  if (length(vars) == 0 || nrow(person) < 40) return(NULL)
  if (binary) {
    dat <- person[!is.na(person$outcome_latest), , drop = FALSE]
    if (sum(dat$outcome_latest == 1, na.rm = TRUE) < 8 || length(unique(stats::na.omit(dat$outcome_latest))) < 2) return(NULL)
    f <- stats::as.formula(paste("outcome_latest ~", paste(vars, collapse = " + ")))
    return(try(stats::glm(f, data = dat, family = stats::quasibinomial(), weights = weight_model), silent = TRUE))
  }
  dat <- person[is.finite(person$outcome_latest), , drop = FALSE]
  if (nrow(dat) < 40) return(NULL)
  f <- stats::as.formula(paste("outcome_latest ~", paste(vars, collapse = " + ")))
  try(stats::lm(f, data = dat, weights = weight_model), silent = TRUE)
}

extract_exposure_terms <- function(fit, model_label, binary = TRUE) {
  if (is.null(fit) || inherits(fit, "try-error")) {
    return(data.frame(Model = model_label, Term = "Not estimable", Estimate = NA_real_, low = NA_real_, high = NA_real_, p = NA_real_, `Estimate (95% CI)` = "", stringsAsFactors = FALSE, check.names = FALSE))
  }
  sm <- summary(fit)
  coef <- as.data.frame(sm$coefficients)
  coef$term <- rownames(coef)
  term_idx <- grep("^exposure_group|^exposure_value", coef$term)
  coef <- coef[term_idx, , drop = FALSE]
  if (nrow(coef) == 0) {
    return(data.frame(Model = model_label, Term = "No exposure term", Estimate = NA_real_, low = NA_real_, high = NA_real_, p = NA_real_, `Estimate (95% CI)` = "", stringsAsFactors = FALSE, check.names = FALSE))
  }
  beta <- coef$Estimate
  se <- coef$`Std. Error`
  p_col <- grep("Pr\\(", names(coef), value = TRUE)
  p <- if (length(p_col) > 0) coef[[p_col[[1]]]] else rep(NA_real_, nrow(coef))
  if (binary) {
    est <- exp(beta)
    low <- exp(beta - 1.96 * se)
    high <- exp(beta + 1.96 * se)
    label <- paste0(fmt_num(est, 2), " (", fmt_num(low, 2), ", ", fmt_num(high, 2), ")")
  } else {
    est <- beta
    low <- beta - 1.96 * se
    high <- beta + 1.96 * se
    label <- paste0(fmt_num(est, 2), " (", fmt_num(low, 2), ", ", fmt_num(high, 2), ")")
  }
  data.frame(
    Model = model_label,
    Term = sub("^exposure_group", "", sub("^exposure_value", "per-unit exposure", coef$term)),
    Estimate = est,
    low = low,
    high = high,
    p = p,
    `Estimate (95% CI)` = label,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

model_ladder <- function(clean) {
  p <- clean$person
  p$exposure_group <- factor(p$exposure_group_baseline)
  p$exposure_value <- safe_numeric(p$exposure_value_baseline)
  p$sex <- p$sex_baseline
  p$urban <- p$urban_baseline
  p$education <- p$education_baseline
  p$married <- p$married_baseline
  p$age <- p$age_baseline
  p$baseline_outcome <- p$outcome_baseline
  base_exposure <- if (isTRUE(clean$exposure_continuous)) "exposure_value" else "exposure_group"
  m1 <- fit_model(p, base_exposure, binary = clean$outcome_binary)
  m2 <- fit_model(p, c(base_exposure, "age", "sex"), binary = clean$outcome_binary)
  m3 <- fit_model(p, c(base_exposure, "age", "sex", "education", "urban", "married", "baseline_outcome"), binary = clean$outcome_binary)
  out <- rbind(
    extract_exposure_terms(m1, "Model 1: crude", clean$outcome_binary),
    extract_exposure_terms(m2, "Model 2: demographics", clean$outcome_binary),
    extract_exposure_terms(m3, "Model 3: adjusted", clean$outcome_binary)
  )
  rownames(out) <- NULL
  list(fits = list(m1 = m1, m2 = m2, m3 = m3), table = out)
}

table1_charls <- function(clean) {
  d <- clean$baseline
  groups <- levels(d$exposure_group)
  rows <- lapply(groups, function(g) {
    one <- d[d$exposure_group == g, , drop = FALSE]
    w <- one$weight
    data.frame(
      Group = g,
      Respondents = length(unique(one$id)),
      `Age, mean` = fmt_num(weighted_mean_local(one$age, w), 1),
      `Female` = fmt_pct(weighted_prop_local(ifelse(one$sex == "Female", 1, 0), w)),
      `Urban` = fmt_pct(weighted_prop_local(ifelse(one$urban == "Urban", 1, 0), w)),
      `Secondary+ education` = fmt_pct(weighted_prop_local(ifelse(one$education %in% c("Secondary", "College+"), 1, 0), w)),
      `Chronic diseases, mean` = fmt_num(weighted_mean_local(one$chronic_count, w), 2),
      `Depressive symptoms` = fmt_pct(weighted_prop_local(one$depressive_symptoms, w)),
      `ADL/IADL limitation` = fmt_pct(weighted_prop_local(one$adl_any, w)),
      `Cognition, mean` = fmt_num(weighted_mean_local(one$cognition_score, w), 1),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

trajectory_table <- function(clean) {
  d <- clean$analysis
  d$group <- d$exposure_group
  rows <- aggregate(cbind(outcome_value, depression_score, cognition_score, adl_any) ~ year + wave + group, data = d, FUN = function(x) mean(safe_numeric(x), na.rm = TRUE))
  n_rows <- aggregate(id ~ year + wave + group, data = d, FUN = function(x) length(unique(x)))
  names(n_rows)[4] <- "respondents"
  out <- merge(rows, n_rows, by = c("year", "wave", "group"), all.x = TRUE, sort = FALSE)
  out <- out[order(out$year, out$group), , drop = FALSE]
  rownames(out) <- NULL
  out
}

transition_table <- function(clean) {
  p <- clean$person
  p <- p[!is.na(p$outcome_baseline) & !is.na(p$outcome_latest), , drop = FALSE]
  if (nrow(p) == 0) return(data.frame())
  p$baseline <- ifelse(p$outcome_baseline == 1, "Baseline positive", "Baseline negative")
  p$latest <- ifelse(p$outcome_latest == 1, "Latest positive", "Latest negative")
  tab <- as.data.frame(table(p$exposure_group_baseline, p$baseline, p$latest), stringsAsFactors = FALSE)
  names(tab) <- c("Exposure group", "Baseline status", "Latest status", "N")
  tab <- tab[tab$N > 0, , drop = FALSE]
  tab
}

health_profile_table <- function(clean) {
  d <- clean$analysis
  metrics <- list(
    "Depressive symptoms" = function(x) mean(x$depressive_symptoms == 1, na.rm = TRUE),
    "ADL/IADL limitation" = function(x) mean(x$adl_any == 1, na.rm = TRUE),
    "Multimorbidity" = function(x) mean(x$multimorbidity == 1, na.rm = TRUE),
    "Short sleep" = function(x) mean(x$sleep_short == 1, na.rm = TRUE),
    "Cognition score" = function(x) mean(x$cognition_score, na.rm = TRUE),
    "Grip strength" = function(x) mean(x$grip_strength, na.rm = TRUE)
  )
  rows <- list()
  for (yr in sort(unique(d$year))) {
    one_year <- d[d$year == yr, , drop = FALSE]
    for (metric in names(metrics)) {
      value <- metrics[[metric]](one_year)
      rows[[length(rows) + 1]] <- data.frame(year = yr, metric = metric, value = value, stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, rows)
  out <- out[is.finite(out$value), , drop = FALSE]
  if (nrow(out) == 0) return(data.frame())
  pct_metrics <- c("Depressive symptoms", "ADL/IADL limitation", "Multimorbidity", "Short sleep")
  out$label <- ifelse(out$metric %in% pct_metrics, fmt_pct(out$value, 0), fmt_num(out$value, 1))
  out$scaled <- ave(out$value, out$metric, FUN = function(x) {
    rng <- range(x, na.rm = TRUE)
    if (!is.finite(rng[[1]]) || diff(rng) == 0) return(rep(0.55, length(x)))
    (x - rng[[1]]) / diff(rng)
  })
  out
}

retention_table <- function(clean) {
  d <- clean$analysis
  if (nrow(d) == 0) return(data.frame())
  d$group <- d$exposure_group
  tab <- aggregate(id ~ year + group, data = d, FUN = function(x) length(unique(x)))
  names(tab)[3] <- "respondents"
  retained_rows <- list()
  for (g in unique(as.character(d$group))) {
    gd <- d[as.character(d$group) == g, , drop = FALSE]
    first_year <- min(gd$year, na.rm = TRUE)
    base_ids <- unique(gd$id[gd$year == first_year])
    for (yr in sort(unique(gd$year))) {
      retained_rows[[length(retained_rows) + 1]] <- data.frame(
        group = g,
        year = yr,
        retained = length(intersect(base_ids, unique(gd$id[gd$year == yr]))),
        baseline_n = length(base_ids),
        stringsAsFactors = FALSE
      )
    }
  }
  retained <- do.call(rbind, retained_rows)
  out <- merge(tab, retained, by = c("group", "year"), all.x = TRUE, sort = FALSE)
  out$retention <- out$retained / out$baseline_n
  out <- out[order(out$year, out$group), , drop = FALSE]
  rownames(out) <- NULL
  out
}

baseline_profile_table <- function(clean) {
  d <- clean$baseline
  if (nrow(d) == 0) return(data.frame())
  metrics <- list(
    "Female" = list(type = "percent", fn = function(x) mean(x$sex == "Female", na.rm = TRUE)),
    "Urban residence" = list(type = "percent", fn = function(x) mean(x$urban == "Urban", na.rm = TRUE)),
    "Secondary+ education" = list(type = "percent", fn = function(x) mean(x$education %in% c("Secondary", "College+"), na.rm = TRUE)),
    "Hypertension" = list(type = "percent", fn = function(x) mean(x$hypertension == 1, na.rm = TRUE)),
    "Diabetes" = list(type = "percent", fn = function(x) mean(x$diabetes == 1, na.rm = TRUE)),
    "Depressive symptoms" = list(type = "percent", fn = function(x) mean(x$depressive_symptoms == 1, na.rm = TRUE)),
    "ADL/IADL limitation" = list(type = "percent", fn = function(x) mean(x$adl_any == 1, na.rm = TRUE)),
    "Short sleep" = list(type = "percent", fn = function(x) mean(x$sleep_short == 1, na.rm = TRUE)),
    "Chronic diseases" = list(type = "mean", fn = function(x) mean(x$chronic_count, na.rm = TRUE)),
    "Cognition score" = list(type = "mean", fn = function(x) mean(x$cognition_score, na.rm = TRUE)),
    "Grip strength" = list(type = "mean", fn = function(x) mean(x$grip_strength, na.rm = TRUE))
  )
  rows <- list()
  for (g in levels(d$exposure_group)) {
    one <- d[d$exposure_group == g, , drop = FALSE]
    for (metric in names(metrics)) {
      val <- metrics[[metric]]$fn(one)
      if (!is.finite(val)) next
      rows[[length(rows) + 1]] <- data.frame(
        group = g,
        metric = metric,
        value = val,
        type = metrics[[metric]]$type,
        label = if (identical(metrics[[metric]]$type, "percent")) fmt_pct(val, 0) else fmt_num(val, 1),
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0) return(data.frame())
  out <- do.call(rbind, rows)
  out$scaled <- ave(out$value, out$metric, FUN = function(x) {
    rng <- range(x, na.rm = TRUE)
    if (!is.finite(rng[[1]]) || diff(rng) == 0) return(rep(0.55, length(x)))
    (x - rng[[1]]) / diff(rng)
  })
  out
}

age_gradient_table <- function(clean) {
  p <- clean$person
  if (nrow(p) == 0 || !isTRUE(clean$outcome_binary)) return(data.frame())
  p$age_group <- cut(p$age_baseline, breaks = c(44, 54, 64, 74, Inf), labels = c("45-54", "55-64", "65-74", "75+"), right = TRUE)
  p$group <- p$exposure_group_baseline
  p <- p[!is.na(p$age_group) & !is.na(p$group) & !is.na(p$outcome_latest), , drop = FALSE]
  if (nrow(p) == 0) return(data.frame())
  rows <- aggregate(outcome_latest ~ age_group + group, data = p, FUN = function(x) mean(x == 1, na.rm = TRUE))
  n <- aggregate(id ~ age_group + group, data = p, FUN = function(x) length(unique(x)))
  ev <- aggregate(outcome_latest ~ age_group + group, data = p, FUN = function(x) sum(x == 1, na.rm = TRUE))
  names(rows)[3] <- "risk"
  names(n)[3] <- "respondents"
  names(ev)[3] <- "events"
  out <- merge(merge(rows, n, by = c("age_group", "group"), all.x = TRUE), ev, by = c("age_group", "group"), all.x = TRUE)
  out$label <- paste0(fmt_pct(out$risk, 0), "\n", out$events, "/", out$respondents)
  out
}

health_correlation_table <- function(clean) {
  d <- clean$analysis
  vars <- c("chronic_count", "depression_score", "cognition_score", "sleep_hours", "bmi", "grip_strength", "adl_any", "multimorbidity", "depressive_symptoms", "hypertension", "diabetes", "social_activity")
  vars <- vars[vars %in% names(d)]
  vars <- vars[vapply(vars, function(v) sum(is.finite(safe_numeric(d[[v]])), na.rm = TRUE) >= 40, logical(1))]
  if (length(vars) < 3) return(data.frame())
  mat <- as.data.frame(lapply(vars, function(v) safe_numeric(d[[v]])))
  names(mat) <- vars
  cor_mat <- suppressWarnings(stats::cor(mat, use = "pairwise.complete.obs"))
  idx <- expand.grid(var1 = vars, var2 = vars, stringsAsFactors = FALSE)
  idx$r <- mapply(function(a, b) cor_mat[a, b], idx$var1, idx$var2)
  idx <- idx[is.finite(idx$r), , drop = FALSE]
  idx$label1 <- vapply(idx$var1, charls_variable_label, character(1))
  idx$label2 <- vapply(idx$var2, charls_variable_label, character(1))
  idx$label <- sprintf("%.2f", idx$r)
  idx
}

forest_table_charls <- function(clean) {
  p <- clean$person
  p$exposure_group <- factor(p$exposure_group_baseline)
  p$exposure_value <- safe_numeric(p$exposure_value_baseline)
  p$sex <- p$sex_baseline
  p$urban <- p$urban_baseline
  p$education <- p$education_baseline
  p$age_group <- cut(p$age_baseline, breaks = c(-Inf, 59, 69, Inf), labels = c("45-59", "60-69", "70+"))
  p$age <- p$age_baseline
  p$baseline_outcome <- p$outcome_baseline
  exposure_term <- if (isTRUE(clean$exposure_continuous)) "exposure_value" else "exposure_group"
  fit_one <- function(df, label) {
    if (nrow(df) < 60 || sum(df$outcome_latest == 1, na.rm = TRUE) < 8 || length(unique(stats::na.omit(df$outcome_latest))) < 2) return(NULL)
    vars <- c(exposure_term, "age", "sex", "education", "urban", "baseline_outcome")
    fit <- fit_model(df, vars, binary = clean$outcome_binary)
    tab <- extract_exposure_terms(fit, label, clean$outcome_binary)
    tab <- tab[is.finite(tab$Estimate), , drop = FALSE]
    if (nrow(tab) == 0) return(NULL)
    data.frame(Subgroup = label, N = nrow(df), Events = sum(df$outcome_latest == 1, na.rm = TRUE), OR = tab$Estimate[[1]], low = tab$low[[1]], high = tab$high[[1]], p = tab$p[[1]], `OR (95% CI)` = tab$`Estimate (95% CI)`[[1]], stringsAsFactors = FALSE, check.names = FALSE)
  }
  rows <- list(fit_one(p, "Overall"))
  for (v in valid_factor_vars(p, c("sex", "age_group", "urban", "education"))) {
    vals <- head(unique(as.character(stats::na.omit(p[[v]]))), 5)
    for (val in vals) rows[[length(rows) + 1]] <- fit_one(p[p[[v]] == val, , drop = FALSE], paste0(charls_field_label(v), ": ", val))
  }
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(data.frame())
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

charls_flow_table <- function(clean) {
  data.frame(
    Step = c("Raw CHARLS import", "Field standardization", "Eligible records", "Analysis respondents", "Tables and figures"),
    N = c(clean$raw_n, clean$raw_n, clean$records_n, clean$respondent_n, clean$respondent_n),
    Description = c(
      "Imported CHARLS/Harmonized CHARLS local file or demonstration data.",
      "Mapped ID, wave/year, demographics, exposure, outcome, weight and key health domains.",
      paste0("Filtered age >= ", clean$min_age, " and years ", clean$start_year, "-", clean$end_year, "."),
      paste0("Built baseline-to-latest respondent file for ", clean$exposure_label, " and ", clean$outcome_label, "."),
      "Generated Table 1, trajectory, retention, clinical profile, model, transition, heatmap, age-gradient, correlation, forest plot and manuscript scaffold."
    ),
    Handling = c(
      "Archive the original downloaded file unchanged.",
      "Review codebook before submission, especially special missing codes and scale direction.",
      "Rows with missing exposure or outcome were excluded from the analysis-ready set.",
      "Baseline is each respondent's first eligible wave; latest is the last eligible wave.",
      "Treat outputs as manuscript-ready drafts that still need clinical review."
    ),
    stringsAsFactors = FALSE
  )
}

charls_insights <- function(result) {
  t1 <- result$table1
  model <- result$model_table
  traj <- result$trajectory
  high <- t1[t1$Group == tail(t1$Group, 1), , drop = FALSE]
  m3 <- model[model$Model == "Model 3: adjusted" & is.finite(model$Estimate), , drop = FALSE]
  if (nrow(m3) == 0) m3 <- model[is.finite(model$Estimate), , drop = FALSE]
  latest <- traj[traj$year == max(traj$year, na.rm = TRUE), , drop = FALSE]
  latest_focus <- latest[which.max(latest$outcome_value), , drop = FALSE]
  est_word <- if (isTRUE(result$clean$outcome_binary)) "OR" else "beta"
  c(
    paste0("A total of ", format(result$clean$respondent_n, big.mark = ","), " respondents and ", format(result$clean$records_n, big.mark = ","), " wave-records were included after cleaning."),
    paste0("At baseline, the higher exposure group showed a depressive symptom proportion of ", high$`Depressive symptoms`[[1]] %||% "", " and ADL/IADL limitation of ", high$`ADL/IADL limitation`[[1]] %||% "", "."),
    if (nrow(m3) > 0) paste0("In the adjusted baseline-to-latest model, ", result$clean$exposure_label, " was associated with ", result$clean$outcome_label, " (", est_word, " ", m3$`Estimate (95% CI)`[[1]], ", P=", fmt_p(m3$p[[1]]), ").") else "The adjusted model could not produce a stable estimate; review event counts and missingness before reporting.",
    paste0("The latest-wave trajectory panel identified ", latest_focus$group[[1]], " as the group with the highest observed outcome level in ", latest_focus$year[[1]], ".")
  )
}

charls_paper_template <- function(result) {
  clean <- result$clean
  title <- paste0(clean$exposure_label, " and ", clean$outcome_label, " among middle-aged and older Chinese adults: a longitudinal analysis of CHARLS")
  methods <- c(
    paste0("Data were drawn from the China Health and Retirement Longitudinal Study (CHARLS). Eligible records were restricted to respondents aged ", clean$min_age, " years or older with available respondent ID, survey wave/year, exposure, and outcome variables."),
    paste0("The primary exposure was ", clean$exposure_label, ", and the primary outcome was ", clean$outcome_label, ". Baseline was defined as each respondent's first eligible wave and follow-up as the latest eligible wave within ", clean$start_year, "-", clean$end_year, "."),
    "Baseline characteristics were summarized by exposure group. Longitudinal patterns were visualized across survey waves, and baseline-to-latest associations were estimated using sequential regression models with demographic and socioeconomic adjustment.",
    "All automatically generated estimates should be checked against the CHARLS codebook, wave-specific variable definitions, missing-value rules, and the prespecified statistical analysis plan."
  )
  results <- c(
    result$insights[[1]],
    result$insights[[3]],
    "Trajectory figures suggested visible separation between exposure groups across follow-up waves, supporting a clinically interpretable longitudinal pattern.",
    "Subgroup estimates were used to examine consistency across sex, age, residence and education strata, and should be interpreted cautiously when sparse."
  )
  abstract <- c(
    "Background: Population ageing has made chronic disease burden, mental health, functional limitation and cognitive decline major clinical and public-health concerns in China.",
    paste0("Methods: We analyzed CHARLS records from ", clean$start_year, " to ", clean$end_year, ", focusing on ", clean$exposure_label, " and ", clean$outcome_label, " among adults aged ", clean$min_age, " years or older."),
    paste0("Results: ", result$insights[[1]], " ", result$insights[[3]]),
    "Conclusions: The findings provide a reproducible, population-based description of ageing-related health patterns and should be interpreted as longitudinal associations rather than definitive causal effects."
  )
  discussion <- c(
    "The main finding should be framed around the direction, magnitude and consistency of the association, rather than only statistical significance.",
    "Potential mechanisms may involve multimorbidity burden, inflammation, sleep quality, social participation, functional reserve and socioeconomic disadvantage.",
    "Clinical implications should focus on screening and integrated management for older adults with higher risk profiles.",
    "Strengths include the national longitudinal design and repeated ageing-related measurements. Limitations include self-reported variables, attrition, missingness, residual confounding and the need to verify variable harmonization across waves."
  )
  list(title = title, abstract = abstract, methods = methods, results = results, discussion = discussion)
}

analyze_charls <- function(data, exposure = "multimorbidity", outcome = "depressive_symptoms",
                           min_age = 45, start_year = NULL, end_year = NULL) {
  clean <- clean_charls_data(data, exposure, outcome, min_age, start_year, end_year)
  model <- model_ladder(clean)
  out <- list(
    clean = clean,
    flow = charls_flow_table(clean),
    table1 = table1_charls(clean),
    trajectory = trajectory_table(clean),
    transition = transition_table(clean),
    health_profile = health_profile_table(clean),
    retention = retention_table(clean),
    baseline_profile = baseline_profile_table(clean),
    age_gradient = age_gradient_table(clean),
    health_correlation = health_correlation_table(clean),
    model_table = model$table,
    model_fits = model$fits,
    forest = forest_table_charls(clean)
  )
  out$insights <- charls_insights(out)
  out$paper <- charls_paper_template(out)
  out
}

analysis_report_lines <- function(result) {
  c(
    "CHARLS analysis report",
    paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    "",
    "Scope",
    paste0("- Exposure: ", result$clean$exposure_label),
    paste0("- Outcome: ", result$clean$outcome_label),
    paste0("- Years: ", result$clean$start_year, "-", result$clean$end_year),
    paste0("- Minimum age: ", result$clean$min_age),
    paste0("- Respondents: ", result$clean$respondent_n),
    "",
    "Key findings",
    paste0("- ", result$insights),
    "",
    "Methods draft",
    paste0("- ", result$paper$methods),
    "",
    "Limitations",
    "- Results depend on user-provided CHARLS files and local variable harmonization.",
    "- Check official codebooks, wave definitions, missing-value coding and weights before submission."
  )
}

cleaning_report_lines <- function(result) {
  c(
    "CHARLS cleaning report",
    paste0("Source rows after import: ", result$clean$raw_n),
    paste0("Analysis wave-records: ", result$clean$records_n),
    paste0("Unique respondents: ", result$clean$respondent_n),
    paste0("Excluded rows: ", result$clean$excluded_n),
    paste0("Age rule: age >= ", result$clean$min_age),
    paste0("Year window: ", result$clean$start_year, "-", result$clean$end_year),
    paste0("Exposure: ", result$clean$exposure_label),
    paste0("Outcome: ", result$clean$outcome_label),
    "",
    "Cleaning rules",
    "- Standardized common CHARLS/Harmonized CHARLS columns to id, wave/year, demographics, health domains and weights.",
    "- Converted common yes/no encodings to 1/0 and derived multimorbidity, depressive symptoms, cognition-low and sleep-short indicators.",
    "- Excluded rows missing exposure or outcome after the age/year filter.",
    "- Built a respondent-level baseline-to-latest file for model estimates."
  )
}

manuscript_text_lines <- function(result) {
  c(
    paste0("Title: ", result$paper$title),
    "",
    "Abstract",
    result$paper$abstract,
    "",
    "Methods",
    result$paper$methods,
    "",
    "Results",
    result$paper$results,
    "",
    "Discussion",
    result$paper$discussion
  )
}

charls_submission_checklist <- function() {
  data.frame(
    item = c("CHARLS 版本", "下载与权限", "波次说明", "变量 codebook", "样本流程", "权重说明", "缺失处理", "纵向定义", "模型调整", "图表脚注", "因果边界", "代码复现"),
    check = c(
      "写清原始 CHARLS 波次或 Harmonized CHARLS 版本、下载日期。",
      "说明公开数据来源、数据使用协议和伦理审批/公开数据性质。",
      "列出纳入的 survey waves/years。",
      "暴露、结局和协变量均能对应到官方变量说明。",
      "提供原始记录、年龄筛选、缺失排除和最终样本。",
      "说明是否使用 CHARLS 权重以及选择依据。",
      "说明特殊缺失编码、量表缺失和完整案例规则。",
      "定义 baseline、latest/follow-up，避免混淆横断面与纵向。",
      "至少调整年龄、性别、教育、城乡、婚姻和基线结局。",
      "每张图说明波次、结局定义、暴露组和样本口径。",
      "写 longitudinal association，不写未验证的因果效应。",
      "保存原始数据路径、变量记录表、清洗脚本和 R session 信息。"
    ),
    stringsAsFactors = FALSE
  )
}

draw_charls_flow_plot <- function(result) {
  d <- result$flow
  th <- clinical_theme()
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = th$paper, col = NA))
  grid::grid.roundrect(x = 0.5, y = 0.5, width = 0.94, height = 0.90, r = grid::unit(13, "pt"), gp = grid::gpar(fill = th$panel, col = "#DDEAE6", lwd = 1.2))
  grid::grid.text("Figure 1. CHARLS analytic cohort flow", x = 0.07, y = 0.91, just = "left", gp = grid::gpar(col = th$ink, fontsize = 19, fontface = "bold", fontfamily = plot_family()))
  grid::grid.text("From local CHARLS file to baseline-to-latest analysis set", x = 0.07, y = 0.865, just = "left", gp = grid::gpar(col = th$muted, fontsize = 10.5, fontfamily = plot_family()))
  y_positions <- seq(0.76, 0.25, length.out = nrow(d))
  fills <- c("#F4FAF8", "#F4F6FF", "#FFF7EF", "#EFF8F4", "#F8F5FE")
  borders <- c(th$teal, "#A7B4E8", "#D59F32", "#6EB79E", "#BBA8E6")
  for (i in seq_len(nrow(d))) {
    y <- y_positions[[i]]
    grid::grid.roundrect(x = 0.5, y = y, width = 0.80, height = 0.125, r = grid::unit(11, "pt"), gp = grid::gpar(fill = fills[(i - 1) %% length(fills) + 1], col = borders[(i - 1) %% length(borders) + 1], lwd = 1.5))
    grid::grid.circle(x = 0.17, y = y, r = 0.030, gp = grid::gpar(fill = th$panel, col = borders[(i - 1) %% length(borders) + 1], lwd = 1.4))
    grid::grid.text(sprintf("%02d", i), x = 0.17, y = y, gp = grid::gpar(col = th$red, fontsize = 11.5, fontface = "bold", fontfamily = plot_family()))
    grid::grid.text(grid_label(d$Step[[i]], 18), x = 0.225, y = y + 0.026, just = "left", gp = grid::gpar(col = th$ink, fontsize = 12.5, fontface = "bold", fontfamily = plot_family()))
    grid::grid.text(paste0("N = ", format(d$N[[i]], big.mark = ",")), x = 0.225, y = y - 0.031, just = "left", gp = grid::gpar(col = th$red, fontsize = 13.5, fontface = "bold", fontfamily = plot_family()))
    grid::grid.text(grid_label(d$Description[[i]], 42), x = 0.48, y = y + 0.018, just = "left", gp = grid::gpar(col = "#405960", fontsize = 9.8, lineheight = 1.08, fontfamily = plot_family()))
    grid::grid.roundrect(x = 0.70, y = y - 0.033, width = 0.32, height = 0.035, r = grid::unit(7, "pt"), gp = grid::gpar(fill = "#FFF6EA", col = "#F2D0B7", lwd = 0.8))
    grid::grid.text(grid_label(d$Handling[[i]], 38), x = 0.555, y = y - 0.033, just = "left", gp = grid::gpar(col = "#8A3F18", fontsize = 8.5, lineheight = 1.0, fontfamily = plot_family()))
    if (i < nrow(d)) {
      grid::grid.segments(x0 = 0.5, y0 = y - 0.072, x1 = 0.5, y1 = y_positions[[i + 1]] + 0.072, arrow = grid::arrow(length = grid::unit(7, "pt"), type = "closed"), gp = grid::gpar(col = "#8BA59F", lwd = 1.6))
    }
  }
}

draw_missingness_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$clean$analysis
  vars <- c("age", "sex", "urban", "education", "weight", "exposure_value", "outcome_value", "chronic_count", "depression_score", "cognition_score", "sleep_hours", "bmi", "grip_strength")
  vars <- vars[vars %in% names(d)]
  tab <- data.frame(
    variable = vars,
    label = vapply(vars, function(v) charls_variable_label(v) %||% charls_field_label(v), character(1)),
    missing = vapply(vars, function(v) mean(is.na(d[[v]]) | !nzchar(as.character(d[[v]]))), numeric(1)),
    stringsAsFactors = FALSE
  )
  tab <- tab[order(tab$missing, decreasing = TRUE), , drop = FALSE]
  tab <- head(tab, if (preview) 10 else 14)
  tab$complete <- 1 - tab$missing
  tab$label <- factor(tab$label, levels = rev(tab$label))
  long <- rbind(
    data.frame(label = tab$label, status = "Complete", prop = tab$complete, missing = tab$missing),
    data.frame(label = tab$label, status = "Missing", prop = tab$missing, missing = tab$missing)
  )
  th <- clinical_theme()
  p <- ggplot2::ggplot(long, ggplot2::aes(prop, label, fill = status)) +
    ggplot2::geom_col(width = 0.66, colour = "#FFFFFF", linewidth = 0.25) +
    ggplot2::geom_text(data = tab, ggplot2::aes(x = 0.02, y = label, label = paste0("Missing ", fmt_pct(missing, 0))), inherit.aes = FALSE, hjust = 0, colour = th$ink, fontface = "bold", size = if (preview) 2.8 else 3.4, family = plot_family()) +
    ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1), expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::scale_fill_manual(values = c(Complete = th$teal, Missing = "#D59F32")) +
    ggplot2::labs(title = if (preview) "Variable completeness" else "Variable completeness profile", subtitle = paste0("Analysis wave-records, N=", format(nrow(d), big.mark = ",")), x = "Record proportion", y = NULL) +
    publication_theme(base_size = if (preview) 11 else 14) +
    ggplot2::theme(legend.position = "top", axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}

draw_trajectory_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$trajectory
  if (nrow(d) == 0) {
    draw_plot_message("轨迹图未生成", c("当前数据没有足够波次或结局记录。"))
    return(invisible(NULL))
  }
  th <- clinical_theme()
  ylab <- if (isTRUE(result$clean$outcome_binary)) paste0("Observed prevalence of ", result$clean$outcome_label) else result$clean$outcome_label
  if (isTRUE(result$clean$outcome_binary)) {
    d$se <- sqrt(pmax(d$outcome_value * (1 - d$outcome_value) / pmax(d$respondents, 1), 0))
    d$ymin <- pmax(0, d$outcome_value - 1.96 * d$se)
    d$ymax <- pmin(1, d$outcome_value + 1.96 * d$se)
  }
  p <- ggplot2::ggplot(d, ggplot2::aes(year, outcome_value, colour = group, fill = group, group = group)) +
    {
      if (isTRUE(result$clean$outcome_binary)) {
        ggplot2::geom_ribbon(ggplot2::aes(ymin = ymin, ymax = ymax), colour = NA, alpha = 0.12, show.legend = FALSE)
      }
    } +
    ggplot2::geom_line(linewidth = 1.25, alpha = 0.92) +
    ggplot2::geom_point(shape = 21, size = 3.6, colour = "#FFFFFF", stroke = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = if (isTRUE(result$clean$outcome_binary)) fmt_pct(outcome_value, 0) else fmt_num(outcome_value, 1)), nudge_y = 0.035 * max(d$outcome_value, na.rm = TRUE), size = if (preview) 2.7 else 3.2, fontface = "bold", family = plot_family(), show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = clinical_cols(length(unique(d$group)))) +
    ggplot2::scale_fill_manual(values = clinical_cols(length(unique(d$group)))) +
    ggplot2::scale_x_continuous(breaks = sort(unique(d$year))) +
    ggplot2::scale_y_continuous(labels = if (isTRUE(result$clean$outcome_binary)) scales::percent_format(accuracy = 1) else scales::label_number(accuracy = 0.1), expand = ggplot2::expansion(mult = c(0.08, 0.16))) +
    ggplot2::labs(
      title = if (preview) "Longitudinal trajectory" else "Longitudinal outcome trajectory by baseline exposure group",
      subtitle = paste0(result$clean$exposure_label, " | ", result$clean$outcome_label, " | CHARLS ", result$clean$start_year, "-", result$clean$end_year),
      x = NULL,
      y = ylab,
      caption = "Points show observed wave-level means/proportions; formal models should account for repeated measures and attrition."
    ) +
    publication_theme(base_size = if (preview) 11 else 14) +
    ggplot2::theme(legend.position = "top")
  print(p)
}

draw_model_ladder_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$model_table
  d <- d[is.finite(d$Estimate) & is.finite(d$low) & is.finite(d$high), , drop = FALSE]
  if (nrow(d) == 0) {
    draw_plot_message("模型阶梯图未生成", c("模型没有稳定估计值，请检查事件数、样本量或缺失情况。"))
    return(invisible(NULL))
  }
  d$Model <- factor(d$Model, levels = unique(d$Model))
  th <- clinical_theme()
  if (isTRUE(result$clean$outcome_binary)) {
    xlim <- range(c(d$low, d$high, 1), na.rm = TRUE)
    xlim <- c(max(0.08, xlim[1] / 1.35), xlim[2] * 1.35)
    p <- ggplot2::ggplot(d, ggplot2::aes(Estimate, Model, colour = Model)) +
      ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.7, linetype = "22") +
      ggplot2::geom_errorbar(ggplot2::aes(xmin = low, xmax = high), orientation = "y", width = 0.14, linewidth = 0.82) +
      ggplot2::geom_point(size = if (preview) 3.8 else 4.8) +
      ggplot2::scale_x_log10(limits = xlim, breaks = c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 5, 8), labels = scales::label_number(accuracy = 0.01)) +
      ggplot2::labs(x = "Odds ratio, log scale")
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(Estimate, Model, colour = Model)) +
      ggplot2::geom_vline(xintercept = 0, colour = th$navy, linewidth = 0.7, linetype = "22") +
      ggplot2::geom_errorbar(ggplot2::aes(xmin = low, xmax = high), orientation = "y", width = 0.14, linewidth = 0.82) +
      ggplot2::geom_point(size = if (preview) 3.8 else 4.8) +
      ggplot2::labs(x = "Beta estimate")
  }
  p <- p +
    ggplot2::geom_text(ggplot2::aes(label = `Estimate (95% CI)`), nudge_y = 0.18, hjust = 0.5, size = if (preview) 2.7 else 3.2, family = plot_family(), colour = th$ink, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = clinical_cols(length(unique(d$Model)))) +
    ggplot2::labs(
      title = if (preview) "Model ladder" else "Sequential regression model estimates",
      subtitle = paste0(result$clean$exposure_label, " -> ", result$clean$outcome_label),
      y = NULL,
      caption = "Model 1 crude; Model 2 adjusted for age and sex; Model 3 additionally adjusted for education, residence, marital status and baseline outcome."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(legend.position = "none", axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}

draw_health_profile_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$health_profile
  if (nrow(d) == 0) {
    draw_plot_message("健康域热图未生成", c("当前数据缺少健康域变量。"))
    return(invisible(NULL))
  }
  d$metric <- factor(d$metric, levels = unique(d$metric))
  th <- clinical_theme()
  d$text_col <- ifelse(d$scaled > 0.42, "#FFFFFF", th$ink)
  p <- ggplot2::ggplot(d, ggplot2::aes(factor(year), metric, fill = scaled)) +
    ggplot2::geom_tile(colour = "#FFFFFF", linewidth = 1.0, width = 0.92, height = 0.84) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = text_col), fontface = "bold", size = if (preview) 3.0 else 3.8, family = plot_family()) +
    ggplot2::scale_fill_gradientn(colours = heat_cols(11), limits = c(0, 1), guide = "none") +
    ggplot2::scale_colour_identity() +
    ggplot2::labs(
      title = if (preview) "Health-domain matrix" else "CHARLS health-domain matrix across survey waves",
      subtitle = "Each metric is colour-scaled across waves; labels retain the original unit.",
      x = NULL,
      y = NULL,
      caption = "Use this figure as an overview; clinical interpretation should refer to the raw metric and codebook definition."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text = ggplot2::element_text(face = "bold"), axis.text.x = ggplot2::element_text(angle = 0), plot.caption = ggplot2::element_text(colour = th$muted, hjust = 0))
  print(p)
}

draw_forest_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$forest
  d <- d[is.finite(d$OR) & is.finite(d$low) & is.finite(d$high) & d$low > 0 & d$high > 0, , drop = FALSE]
  if (nrow(d) == 0) {
    draw_plot_message("森林图未生成", c("当前亚组样本或事件数不足，无法稳定估计。"))
    return(invisible(NULL))
  }
  d <- head(d, 14)
  d$Subgroup <- factor(short_label(d$Subgroup, 24), levels = rev(short_label(d$Subgroup, 24)))
  xlim <- range(c(d$low, d$high, 1), na.rm = TRUE)
  xlim <- c(max(0.08, xlim[1] / 1.4), xlim[2] * 1.58)
  th <- clinical_theme()
  p <- ggplot2::ggplot(d, ggplot2::aes(y = Subgroup)) +
    ggplot2::geom_vline(xintercept = 1, colour = th$navy, linewidth = 0.7, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = Subgroup), colour = th$red, linewidth = 0.92, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = OR, size = sqrt(N)), shape = 21, fill = th$red, colour = "#FFFFFF", stroke = 0.85, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(x = xlim[2] * 0.96, label = `OR (95% CI)`), hjust = 1, size = if (preview) 2.7 else 3.3, family = plot_family(), colour = th$ink) +
    ggplot2::scale_x_log10(limits = xlim, breaks = c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 5, 8), labels = scales::label_number(accuracy = 0.01)) +
    ggplot2::scale_size_continuous(range = c(3.2, 5.8)) +
    ggplot2::labs(
      title = if (preview) "Subgroup forest plot" else "Subgroup association estimates",
      subtitle = paste0(result$clean$exposure_label, " -> ", result$clean$outcome_label),
      x = "Odds ratio, log scale",
      y = NULL,
      caption = "Reference line OR=1. Subgroup estimates are descriptive and should be interpreted cautiously when sparse."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "bold")) +
    ggplot2::coord_cartesian(clip = "off")
  print(p)
}

draw_transition_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$transition
  if (nrow(d) == 0) {
    draw_plot_message("转归图未生成", c("当前数据无法形成 baseline-to-latest 转归表。"))
    return(invisible(NULL))
  }
  d$cell <- paste(d$`Baseline status`, d$`Latest status`, sep = " -> ")
  d$prop <- ave(d$N, d$`Exposure group`, FUN = function(x) x / sum(x))
  th <- clinical_theme()
  rng <- range(d$prop, na.rm = TRUE)
  scaled <- if (!is.finite(rng[[1]]) || diff(rng) == 0) rep(0.55, nrow(d)) else (d$prop - rng[[1]]) / diff(rng)
  d$text_col <- ifelse(scaled > 0.42, "#FFFFFF", th$ink)
  p <- ggplot2::ggplot(d, ggplot2::aes(cell, `Exposure group`, fill = prop)) +
    ggplot2::geom_tile(colour = "#FFFFFF", linewidth = 1.0, width = 0.92, height = 0.84) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(N, "\n", fmt_pct(prop, 0)), colour = text_col), fontface = "bold", size = if (preview) 2.8 else 3.5, family = plot_family()) +
    ggplot2::scale_fill_gradientn(colours = heat_cols(11), labels = scales::percent_format(accuracy = 1), guide = "none") +
    ggplot2::scale_colour_identity() +
    ggplot2::labs(
      title = if (preview) "Baseline-latest transition" else "Baseline-to-latest outcome transition",
      subtitle = paste0(result$clean$outcome_label, " status by exposure group"),
      x = NULL,
      y = NULL,
      caption = "Cells show respondent count and within-exposure proportion."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(angle = 18, hjust = 1, face = "bold"), axis.text.y = ggplot2::element_text(face = "bold"))
  print(p)
}

draw_retention_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$retention
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("随访结构图未生成", c("当前数据没有足够波次形成样本保留图。"))
    return(invisible(NULL))
  }
  th <- clinical_theme()
  cols <- clinical_cols(length(unique(d$group)))
  p_counts <- ggplot2::ggplot(d, ggplot2::aes(factor(year), respondents, fill = group)) +
    ggplot2::geom_col(width = 0.68, colour = "#FFFFFF", linewidth = 0.4) +
    ggplot2::geom_text(ggplot2::aes(label = scales::comma(respondents)), position = ggplot2::position_stack(vjust = 0.5), colour = "#FFFFFF", fontface = "bold", size = if (preview) 2.8 else 3.4, family = plot_family()) +
    ggplot2::scale_fill_manual(values = cols) +
    ggplot2::scale_y_continuous(labels = scales::comma, expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::labs(title = "Wave sample structure", subtitle = "Respondents by baseline exposure group", x = NULL, y = "Respondents") +
    publication_theme(base_size = if (preview) 10 else 13) +
    ggplot2::theme(legend.position = "top", plot.title = ggplot2::element_text(size = if (preview) 14 else 17))
  p_ret <- ggplot2::ggplot(d, ggplot2::aes(year, retention, colour = group, fill = group)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(shape = 21, size = if (preview) 3.2 else 4.2, colour = "#FFFFFF", stroke = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = fmt_pct(retention, 0)), nudge_y = 0.045, size = if (preview) 2.7 else 3.2, fontface = "bold", family = plot_family(), show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::scale_fill_manual(values = cols) +
    ggplot2::scale_x_continuous(breaks = sort(unique(d$year))) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, max(1.08, max(d$retention, na.rm = TRUE) * 1.08)), expand = ggplot2::expansion(mult = c(0.02, 0.04))) +
    ggplot2::labs(title = "Retention from first eligible wave", subtitle = "Within exposure group", x = NULL, y = "Retention") +
    publication_theme(base_size = if (preview) 10 else 13) +
    ggplot2::theme(legend.position = "none", plot.title = ggplot2::element_text(size = if (preview) 14 else 17))
  if (requireNamespace("patchwork", quietly = TRUE)) {
    patch <- p_counts + p_ret +
      patchwork::plot_layout(widths = c(1.05, 1)) +
      patchwork::plot_annotation(
        title = if (preview) "Cohort retention" else "CHARLS cohort retention and wave-level sample structure",
        subtitle = paste0("Analysis records, N=", format(result$clean$records_n, big.mark = ","), "; respondents, N=", format(result$clean$respondent_n, big.mark = ",")),
        caption = "Bars show wave-level available respondents; line panel shows retention relative to the first eligible wave.",
        theme = ggplot2::theme(
          plot.title = ggplot2::element_text(family = plot_family(), face = "bold", size = if (preview) 17 else 22, colour = th$ink),
          plot.subtitle = ggplot2::element_text(family = plot_family(), size = if (preview) 10 else 13, colour = th$muted),
          plot.caption = ggplot2::element_text(family = plot_family(), size = if (preview) 8 else 10, colour = th$muted, hjust = 0)
        )
      )
    print(patch)
  } else {
    print(p_counts)
  }
}

draw_baseline_profile_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$baseline_profile
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("基线画像未生成", c("当前数据缺少可展示的基线健康域变量。"))
    return(invisible(NULL))
  }
  metric_levels <- rev(unique(d$metric))
  d$metric <- factor(d$metric, levels = metric_levels)
  d$group <- factor(d$group, levels = unique(d$group))
  th <- clinical_theme()
  d$text_col <- ifelse(d$scaled > 0.42, "#FFFFFF", th$ink)
  p <- ggplot2::ggplot(d, ggplot2::aes(group, metric, fill = scaled)) +
    ggplot2::geom_tile(colour = "#FFFFFF", linewidth = 1.05, width = 0.9, height = 0.82) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = text_col), fontface = "bold", size = if (preview) 3.1 else 3.8, family = plot_family()) +
    ggplot2::scale_fill_gradientn(colours = heat_cols(12), limits = c(0, 1), guide = "none") +
    ggplot2::scale_colour_identity() +
    ggplot2::labs(
      title = if (preview) "Baseline clinical profile" else "Baseline clinical and demographic profile by exposure group",
      subtitle = paste0(result$clean$exposure_label, " groups at first eligible CHARLS wave"),
      x = NULL,
      y = NULL,
      caption = "Rows are scaled independently; labels retain percent or mean units."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text = ggplot2::element_text(face = "bold"))
  print(p)
}

draw_age_gradient_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$age_gradient
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("年龄梯度图未生成", c("该图仅适用于二分类结局，或当前样本量不足。"))
    return(invisible(NULL))
  }
  th <- clinical_theme()
  rng <- range(d$risk, na.rm = TRUE)
  scaled <- if (!is.finite(rng[[1]]) || diff(rng) == 0) rep(0.55, nrow(d)) else (d$risk - rng[[1]]) / diff(rng)
  d$text_col <- ifelse(scaled > 0.42, "#FFFFFF", th$ink)
  p <- ggplot2::ggplot(d, ggplot2::aes(age_group, group, fill = risk)) +
    ggplot2::geom_tile(colour = "#FFFFFF", linewidth = 1.1, width = 0.9, height = 0.82) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = text_col), fontface = "bold", lineheight = 0.95, size = if (preview) 3.0 else 3.7, family = plot_family()) +
    ggplot2::scale_fill_gradientn(colours = heat_cols(12), labels = scales::percent_format(accuracy = 1), guide = "none") +
    ggplot2::scale_colour_identity() +
    ggplot2::labs(
      title = if (preview) "Age-risk gradient" else "Age-stratified latest-wave outcome risk",
      subtitle = paste0(result$clean$outcome_label, " by baseline age group and ", result$clean$exposure_label),
      x = "Baseline age group",
      y = NULL,
      caption = "Cell labels show risk and events/respondents at latest eligible wave."
    ) +
    publication_theme(base_size = if (preview) 11 else 14, grid_y = FALSE) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text = ggplot2::element_text(face = "bold"))
  print(p)
}

draw_health_correlation_plot <- function(result, preview = FALSE) {
  if (!require_plot_packages()) {
    draw_plot_message("缺少绘图包", c("请安装 ggplot2 与 scales 后重新运行。"))
    return(invisible(NULL))
  }
  d <- result$health_correlation
  if (is.null(d) || nrow(d) == 0) {
    draw_plot_message("相关矩阵未生成", c("当前数据可计算的连续或二分类健康域不足。"))
    return(invisible(NULL))
  }
  labs <- unique(d$label1)
  d$label1 <- factor(d$label1, levels = rev(labs))
  d$label2 <- factor(d$label2, levels = labs)
  p <- ggplot2::ggplot(d, ggplot2::aes(label2, label1, fill = r)) +
    ggplot2::geom_tile(colour = "#FFFFFF", linewidth = 0.62, width = 0.94, height = 0.94) +
    ggplot2::geom_text(ggplot2::aes(label = label), colour = "#FFFFFF", fontface = "bold", size = if (preview) 2.5 else 3.0, family = plot_family()) +
    ggplot2::scale_fill_gradient2(low = "#B34D3E", mid = "#F3F7F5", high = "#0E7C7B", midpoint = 0, limits = c(-1, 1), guide = "none") +
    ggplot2::labs(
      title = if (preview) "Health-domain correlation" else "Correlation structure across CHARLS health domains",
      subtitle = "Pairwise complete Pearson correlations after field standardization",
      x = NULL,
      y = NULL,
      caption = "Correlations summarize observed wave-records and do not imply causal pathways."
    ) +
    publication_theme(base_size = if (preview) 10 else 13, grid_y = FALSE) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(angle = 38, hjust = 1, face = "bold"), axis.text.y = ggplot2::element_text(face = "bold")) +
    ggplot2::coord_equal()
  print(p)
}
