# ==========================================================================
# CHARLS Analysis & Visualization — aligned with NHANES_fix_zhong / GBD
# Theme, palette, plot parameters and result-area content design strictly
# mirror the sibling projects (SD-blue shell, teal #2F7775 / coral #D95F33).
# ==========================================================================

# ---- Plot family / Theme ----
plot_family <- function() if (.Platform$OS.type == "windows") "Microsoft YaHei" else "sans"

theme_charls_cns <- function(base_size = 13, font_family = plot_family()) {
  ggplot2::theme_minimal(base_family = font_family, base_size = base_size) +
    ggplot2::theme(
      plot.background    = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.background   = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      panel.grid.major   = ggplot2::element_line(colour = "#E5ECF5", linewidth = 0.32),
      panel.grid.minor   = ggplot2::element_blank(),
      axis.line          = ggplot2::element_line(colour = "#17233A", linewidth = 0.4),
      axis.ticks         = ggplot2::element_line(colour = "#17233A", linewidth = 0.4),
      axis.ticks.length  = ggplot2::unit(3, "pt"),
      axis.title         = ggplot2::element_text(colour = "#17233A", size = base_size - 1, face = "bold"),
      axis.text          = ggplot2::element_text(colour = "#3A4A5A", size = base_size - 2),
      plot.title         = ggplot2::element_text(colour = "#17233A", size = base_size + 6, face = "bold", margin = ggplot2::margin(b = 6)),
      plot.subtitle      = ggplot2::element_text(colour = "#607086", size = base_size - 1, margin = ggplot2::margin(b = 12)),
      plot.caption       = ggplot2::element_text(colour = "#95A5A6", size = base_size - 4, hjust = 0, margin = ggplot2::margin(t = 12)),
      legend.position    = "top",
      legend.title       = ggplot2::element_blank(),
      legend.text        = ggplot2::element_text(colour = "#17233A", size = base_size - 2),
      legend.key.size    = ggplot2::unit(10, "pt"),
      strip.text         = ggplot2::element_text(colour = "#17233A", face = "bold", size = base_size - 1),
      strip.background   = ggplot2::element_rect(fill = "#F4F8FC", colour = "#D8E4EE", linewidth = 0.3),
      plot.margin        = ggplot2::margin(18, 26, 18, 18)
    )
}

# ---- Settings (live theme / title / colors, aligned with GBD plot settings) ----
charls_theme_presets <- function() list(
  "期刊蓝绿" = list(color_a = "#2F7775", color_b = "#D95F33"),
  "临床蓝"   = list(color_a = "#1F73FF", color_b = "#0EA5E9"),
  "稳健灰"   = list(color_a = "#52687A", color_b = "#8C5A4A")
)

charls_plot_settings <- function() {
  s <- getOption("charls.plot.settings")
  if (!is.list(s)) s <- list()
  defaults <- list(color_a = "#2F7775", color_b = "#D95F33", theme = "期刊蓝绿", title = "")
  utils::modifyList(defaults, s)
}

charls_cols <- function(n = 8) {
  s <- charls_plot_settings()
  pal <- unique(c(s$color_a, s$color_b,
    "#1F73FF", "#2A9D8F", "#C44E52", "#E3A21A", "#6F5BD4",
    "#1F4E79", "#5AA9E6", "#7FB069", "#B07AA1", "#F28E2B"))
  rep(pal, length.out = max(1, n))
}

charls_seq <- function() {
  s <- charls_plot_settings()
  c("#F7F9FC", "#D4E6F1", "#7FB3D8", s$color_a, "#1A5276")
}
charls_div <- function() c("#246B8E", "#F7FBFA", "#B34D3E")

# Backward-compatible static palettes (default look)
cns_palette    <- c("#2F7775", "#D95F33", "#1F73FF", "#2A9D8F", "#C44E52", "#E3A21A", "#6F5BD4", "#1F4E79")
cns_sequential <- c("#F7F9FC", "#D4E6F1", "#7FB3D8", "#2F7775", "#1A5276")
cns_diverging  <- c("#246B8E", "#F7FBFA", "#B34D3E")

# Apply user title override (colors resolved at scale time via charls_cols)
apply_charls_settings <- function(p, settings = charls_plot_settings()) {
  if (!is.null(settings$title) && nzchar(settings$title)) {
    p <- p + ggplot2::labs(title = settings$title)
  }
  p
}

# ---- Plot Export ----
save_charls_plot <- function(plot, file, width = 10, height = 7, dpi = 360) {
  ext <- tolower(tools::file_ext(file))
  if (ext == "png") {
    if (requireNamespace("ragg", quietly = TRUE)) {
      ragg::agg_png(file, width = width, height = height, units = "in", res = dpi, bg = "white")
    } else {
      grDevices::png(file, width = width, height = height, units = "in", res = dpi, bg = "white")
    }
  } else if (ext == "svg") {
    grDevices::svg(file, width = width, height = height, bg = "white")
  } else if (ext == "pdf") {
    grDevices::cairo_pdf(file, width = width, height = height, bg = "white")
  } else if (ext == "tiff") {
    if (requireNamespace("ragg", quietly = TRUE)) {
      ragg::agg_tiff(file, width = width, height = height, units = "in", res = dpi, bg = "white", compression = "lzw")
    } else {
      grDevices::tiff(file, width = width, height = height, units = "in", res = dpi, bg = "white", compression = "lzw")
    }
  } else {
    grDevices::png(file, width = width, height = height, units = "in", res = dpi, bg = "white")
  }
  print(plot)
  grDevices::dev.off()
  invisible(TRUE)
}

# ---- Utility ----
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
safe_num <- function(x) suppressWarnings(as.numeric(as.character(x)))
fmt_n <- function(x, d = 1) ifelse(is.na(x), "", formatC(x, format = "f", digits = d, big.mark = ","))
fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))

# ==========================================================================
# Core Analysis Pipeline
# ==========================================================================

analyze_charls <- function(data, exposure = "multimorbidity", outcome = "depressive_symptoms",
                           min_age = 45, start_year = NULL, end_year = NULL) {
  d <- standardize_charls_data(data)
  if (is.null(start_year) || !is.finite(start_year)) start_year <- suppressWarnings(min(d$year[is.finite(d$year)], na.rm = TRUE))
  if (is.null(end_year)   || !is.finite(end_year))   end_year   <- suppressWarnings(max(d$year[is.finite(d$year)], na.rm = TRUE))
  if (!is.finite(start_year)) start_year <- 2011
  if (!is.finite(end_year))   end_year   <- 2020

  keep <- (is.na(d$age) | d$age >= min_age) & d$year >= start_year & d$year <= end_year
  d <- d[keep, , drop = FALSE]

  # Define exposure
  exp_var <- exposure %||% "multimorbidity"
  if (!exp_var %in% names(d)) exp_var <- "multimorbidity"
  is_bin_exp <- exp_var %in% c("multimorbidity", "hypertension", "diabetes", "sleep_short", "social_inactive")
  exp_vals <- safe_num(d[[exp_var]])
  if (is_bin_exp) {
    exp_group <- factor(ifelse(!is.na(exp_vals) & exp_vals == 1, "Exposed", "Reference"), levels = c("Reference", "Exposed"))
  } else {
    cut <- stats::quantile(exp_vals, 0.75, na.rm = TRUE, names = FALSE)
    if (!is.finite(cut)) cut <- stats::median(exp_vals, na.rm = TRUE)
    exp_group <- factor(ifelse(exp_vals >= cut, "High", "Low"), levels = c("Low", "High"))
  }
  d$exp_group <- exp_group
  d$exp_val   <- exp_vals

  # Define outcome
  out_var <- outcome %||% "depressive_symptoms"
  if (!out_var %in% names(d)) out_var <- "depressive_symptoms"
  out_vals <- safe_num(d[[out_var]])
  is_bin_out <- out_var %in% c("depressive_symptoms", "adl_any", "cognition_low", "multimorbidity", "hypertension", "diabetes")
  d$out_val <- if (is_bin_out) ifelse(!is.na(out_vals), ifelse(out_vals == 1, 1L, 0L), NA_integer_) else out_vals

  # Filter complete cases
  d <- d[!is.na(d$exp_group) & !is.na(d$out_val) & is.finite(d$year) & !is.na(d$id), , drop = FALSE]
  if (nrow(d) == 0) stop("No records with complete exposure and outcome data.")

  # Build baseline-latest person file
  d <- d[order(d$id, d$year, d$wave), , drop = FALSE]
  ids <- unique(d$id)
  base_idx <- match(ids, d$id)
  last_idx <- vapply(ids, function(id) tail(which(d$id == id), 1L), integer(1L))
  baseline <- d[base_idx, , drop = FALSE]
  latest   <- d[last_idx, , drop = FALSE]
  person <- baseline[, c("id", "age", "sex", "urban", "education", "married", "province", "weight", "exp_group", "exp_val", "out_val", "chronic_count", "depression_score", "cognition_score", "sleep_hours", "bmi", "grip_strength", "adl_any", "smoking", "drinking"), drop = FALSE]
  names(person)[names(person) == "age"]         <- "age_bl"
  names(person)[names(person) == "sex"]         <- "sex_bl"
  names(person)[names(person) == "urban"]       <- "urban_bl"
  names(person)[names(person) == "education"]   <- "edu_bl"
  names(person)[names(person) == "exp_group"]   <- "exp_grp_bl"
  names(person)[names(person) == "exp_val"]     <- "exp_val_bl"
  names(person)[names(person) == "out_val"]     <- "out_bl"
  person$followup   <- latest$year[match(person$id, latest$id)] - baseline$year
  person$out_latest <- latest$out_val[match(person$id, latest$id)]
  person$wgt        <- person$weight; person$wgt[!is.finite(person$wgt) | person$wgt <= 0] <- 1

  exp_label <- if (exp_var %in% names(charls_variable_label_call())) charls_variable_label_call()[[exp_var]] else exp_var
  out_label <- if (out_var %in% names(charls_variable_label_call())) charls_variable_label_call()[[out_var]] else out_var

  # ---- Model fitting (OR) ----
  mdat <- person[!is.na(person$out_latest), , drop = FALSE]
  model_rows <- list()
  if (nrow(mdat) >= 40 && is_bin_out) {
    fit_crude <- tryCatch(suppressWarnings(stats::glm(out_latest ~ exp_grp_bl, data = mdat, family = stats::binomial(), weights = wgt)), error = function(e) NULL)
    fit_demo  <- tryCatch(suppressWarnings(stats::glm(out_latest ~ exp_grp_bl + age_bl + sex_bl, data = mdat, family = stats::binomial(), weights = wgt)), error = function(e) NULL)
    fit_full  <- tryCatch(suppressWarnings(stats::glm(out_latest ~ exp_grp_bl + age_bl + sex_bl + edu_bl + urban_bl, data = mdat, family = stats::binomial(), weights = wgt)), error = function(e) NULL)
    for (m in list(list(fit_crude, "Crude", "Model 1: 未调整"), list(fit_demo, "Age + Sex", "Model 2: 调整年龄、性别"), list(fit_full, "Adjusted", "Model 3: 调整年龄、性别、教育、城乡"))) {
      fit <- m[[1]]; lbl <- m[[2]]; desc <- m[[3]]
      if (!is.null(fit)) {
        sm <- summary(fit)$coefficients
        erow <- grep("exp_grp_bl", rownames(sm), value = TRUE)
        if (length(erow) > 0) {
          beta <- sm[erow[1], "Estimate"]; se <- sm[erow[1], "Std. Error"]
          or <- exp(beta); lo <- exp(beta - 1.96 * se); hi <- exp(beta + 1.96 * se)
          pv <- sm[erow[1], grep("Pr", colnames(sm))[1]]
          if (is.finite(or) && or > 0 && or < 100) {
            model_rows[[length(model_rows) + 1]] <- data.frame(Model = lbl, Description = desc, OR = or, low = lo, high = hi, p = pv, label = sprintf("%.2f (%.2f–%.2f)", or, lo, hi), stringsAsFactors = FALSE)
          }
        }
      }
    }
  }
  model_tab <- if (length(model_rows) > 0) do.call(rbind, model_rows) else data.frame(Model = character(0), Description = character(0), OR = numeric(0), low = numeric(0), high = numeric(0), p = numeric(0), label = character(0), stringsAsFactors = FALSE)

  # ---- Subgroup forest ----
  forest_rows <- list()
  if (nrow(model_tab) > 0) {
    forest_rows[[1]] <- data.frame(Subgroup = "Overall", N = nrow(mdat), Events = sum(mdat$out_latest == 1, na.rm = TRUE), OR = model_tab$OR[nrow(model_tab)], low = model_tab$low[nrow(model_tab)], high = model_tab$high[nrow(model_tab)], p = model_tab$p[nrow(model_tab)], label = model_tab$label[nrow(model_tab)], stringsAsFactors = FALSE)
    sub_labels <- c(sex_bl = "性别", urban_bl = "城乡", edu_bl = "教育")
    for (sub_var in names(sub_labels)) {
      if (!sub_var %in% names(mdat)) next
      for (lvl in head(unique(stats::na.omit(mdat[[sub_var]])), 4)) {
        subd <- mdat[!is.na(mdat[[sub_var]]) & mdat[[sub_var]] == lvl, , drop = FALSE]
        if (nrow(subd) < 60 || sum(subd$out_latest == 1, na.rm = TRUE) < 5) next
        fit_s <- tryCatch(suppressWarnings(stats::glm(out_latest ~ exp_grp_bl + age_bl + sex_bl + edu_bl + urban_bl, data = subd, family = stats::binomial(), weights = wgt)), error = function(e) NULL)
        if (is.null(fit_s)) next
        sm <- summary(fit_s)$coefficients
        erow <- grep("exp_grp_bl", rownames(sm), value = TRUE)
        if (length(erow) == 0) next
        beta <- sm[erow[1], "Estimate"]; se <- sm[erow[1], "Std. Error"]
        or <- exp(beta); lo <- exp(beta - 1.96 * se); hi <- exp(beta + 1.96 * se)
        if (is.finite(or) && or > 0 && or < 100) {
          forest_rows[[length(forest_rows) + 1]] <- data.frame(Subgroup = paste0(sub_labels[[sub_var]], ": ", lvl), N = nrow(subd), Events = sum(subd$out_latest == 1, na.rm = TRUE), OR = or, low = lo, high = hi, p = sm[erow[1], grep("Pr", colnames(sm))[1]], label = sprintf("%.2f (%.2f–%.2f)", or, lo, hi), stringsAsFactors = FALSE)
        }
      }
    }
  }
  forest_tab <- if (length(forest_rows) > 0) do.call(rbind, forest_rows) else data.frame(Subgroup = character(0), N = integer(0), Events = integer(0), OR = numeric(0), low = numeric(0), high = numeric(0), p = numeric(0), label = character(0), stringsAsFactors = FALSE)

  # ---- Trajectory table ----
  d$traj_grp <- d$exp_group
  traj_tab <- tryCatch({
    aggregate(out_val ~ year + traj_grp, data = d, FUN = function(x) mean(x, na.rm = TRUE), na.action = NULL)
  }, error = function(e) data.frame())

  # ---- 基线表 ----
  t1 <- baseline
  tab1_rows <- list()
  for (g in levels(t1$exp_group)) {
    one <- t1[t1$exp_group == g, , drop = FALSE]
    w <- one$weight; w[!is.finite(w) | w <= 0] <- 1
    tab1_rows[[length(tab1_rows) + 1]] <- data.frame(
      Group = g, N = nrow(one),
      Age = sprintf("%.1f", sum(one$age * w, na.rm = TRUE) / sum(w[is.finite(one$age)], na.rm = TRUE)),
      Female = sprintf("%.1f%%", 100 * sum((one$sex == "Female") * w, na.rm = TRUE) / sum(w, na.rm = TRUE)),
      Urban = sprintf("%.1f%%", 100 * sum((one$urban == "Urban") * w, na.rm = TRUE) / sum(w, na.rm = TRUE)),
      SecondaryEdu = sprintf("%.1f%%", 100 * sum((one$education %in% c("Secondary", "College+")) * w, na.rm = TRUE) / sum(w, na.rm = TRUE)),
      ChronicN = sprintf("%.1f", sum(one$chronic_count * w, na.rm = TRUE) / sum(w[is.finite(one$chronic_count)], na.rm = TRUE)),
      Depression = sprintf("%.1f%%", 100 * sum((one$depressive_symptoms == 1) * w, na.rm = TRUE) / sum(w, na.rm = TRUE)),
      ADL = sprintf("%.1f%%", 100 * sum((one$adl_any == 1) * w, na.rm = TRUE) / sum(w, na.rm = TRUE)),
      Cognition = sprintf("%.1f", sum(one$cognition_score * w, na.rm = TRUE) / sum(w[is.finite(one$cognition_score)], na.rm = TRUE)),
      stringsAsFactors = FALSE, check.names = FALSE
    )
  }
  table1 <- do.call(rbind, tab1_rows)

  # ---- Retention ----
  ret_tab <- tryCatch({
    d$rgrp <- d$exp_group
    r1 <- aggregate(id ~ year + rgrp, data = d, FUN = function(x) length(unique(x)), na.action = NULL)
    names(r1)[3] <- "n"
    rr <- do.call(rbind, lapply(unique(as.character(d$rgrp)), function(g) {
      gd <- d[as.character(d$rgrp) == g, , drop = FALSE]
      fy <- min(gd$year, na.rm = TRUE)
      bids <- unique(gd$id[gd$year == fy])
      do.call(rbind, lapply(sort(unique(gd$year)), function(yr) {
        data.frame(rgrp = g, year = yr, retained = length(intersect(bids, unique(gd$id[gd$year == yr]))), bl_n = length(bids), stringsAsFactors = FALSE)
      }))
    }))
    rr$retention <- rr$retained / rr$bl_n
    merge(r1, rr, by = c("rgrp", "year"), all.x = TRUE)
  }, error = function(e) data.frame())

  # ---- Health profile across waves ----
  hp_metrics <- list(
    "Depression" = function(x) mean(x$depressive_symptoms == 1, na.rm = TRUE),
    "ADL/IADL"   = function(x) mean(x$adl_any == 1, na.rm = TRUE),
    "Multimorbidity" = function(x) mean(x$multimorbidity == 1, na.rm = TRUE),
    "Short sleep" = function(x) mean(x$sleep_short == 1, na.rm = TRUE),
    "Cognition"   = function(x) mean(x$cognition_score, na.rm = TRUE),
    "Grip strength" = function(x) mean(x$grip_strength, na.rm = TRUE)
  )
  hp_rows <- list()
  for (yr in sort(unique(d$year))) {
    dy <- d[d$year == yr, , drop = FALSE]
    for (m in names(hp_metrics)) {
      v <- hp_metrics[[m]](dy)
      if (is.finite(v)) hp_rows[[length(hp_rows) + 1]] <- data.frame(year = yr, metric = m, value = v, stringsAsFactors = FALSE)
    }
  }
  hp_tab <- if (length(hp_rows) > 0) do.call(rbind, hp_rows) else data.frame()
  if (nrow(hp_tab) > 0) {
    hp_tab$scaled <- ave(hp_tab$value, hp_tab$metric, FUN = function(x) { r <- range(x, na.rm = TRUE); if (diff(r) == 0) rep(0.5, length(x)) else (x - r[1]) / diff(r) })
  }

  # ---- Baseline profile ----
  bp_rows <- list()
  for (g in levels(baseline$exp_group)) {
    one <- baseline[baseline$exp_group == g, , drop = FALSE]
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Female", value = mean(one$sex == "Female", na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Urban", value = mean(one$urban == "Urban", na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Secondary+ Edu", value = mean(one$education %in% c("Secondary", "College+"), na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Hypertension", value = mean(one$hypertension == 1, na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Diabetes", value = mean(one$diabetes == 1, na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Depression", value = mean(one$depressive_symptoms == 1, na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "ADL/IADL", value = mean(one$adl_any == 1, na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Short sleep", value = mean(one$sleep_short == 1, na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Chronic N", value = mean(one$chronic_count, na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Cognition", value = mean(one$cognition_score, na.rm = TRUE), stringsAsFactors = FALSE)
    bp_rows[[length(bp_rows) + 1]] <- data.frame(group = g, metric = "Grip strength", value = mean(one$grip_strength, na.rm = TRUE), stringsAsFactors = FALSE)
  }
  bp_tab <- do.call(rbind, bp_rows)
  if (nrow(bp_tab) > 0) {
    bp_tab$scaled <- ave(bp_tab$value, bp_tab$metric, FUN = function(x) { r <- range(x, na.rm = TRUE); if (diff(r) == 0) rep(0.5, length(x)) else (x - r[1]) / diff(r) })
  }

  # ---- Covariate balance (SMD between exposure groups at baseline) ----
  balance_tab <- charls_covariate_balance(baseline)

  # ---- Correlation ----
  cor_vars <- c("chronic_count", "depression_score", "cognition_score", "sleep_hours", "bmi", "grip_strength", "adl_any", "multimorbidity", "depressive_symptoms", "hypertension", "diabetes")
  cor_vars <- cor_vars[cor_vars %in% names(d)]
  cor_mat <- NULL
  cor_tab <- data.frame()
  if (length(cor_vars) >= 3) {
    cm <- as.data.frame(lapply(cor_vars, function(v) safe_num(d[[v]]))); names(cm) <- cor_vars
    cor_mat <- suppressWarnings(stats::cor(cm, use = "pairwise.complete.obs"))
    idx <- expand.grid(v1 = cor_vars, v2 = cor_vars, stringsAsFactors = FALSE)
    idx$r <- mapply(function(a, b) cor_mat[a, b], idx$v1, idx$v2)
    idx <- idx[is.finite(idx$r), , drop = FALSE]
    idx$label <- sprintf("%.2f", idx$r)
    cor_tab <- idx
  }

  # ---- Flow table ----
  flow_tab <- data.frame(
    Step = c("导入原始数据", "标准化字段", "年龄与年份筛选", "完整案例", "分析样本"),
    N = c(nrow(data), nrow(d), nrow(d), nrow(d), length(unique(d$id))),
    说明 = c("上传文件全部记录", "字段标准化与衍生变量", paste0("年龄>=", min_age, "，年份", start_year, "-", end_year), "暴露与结局均完整", "唯一受访者人数"),
    stringsAsFactors = FALSE
  )

  # ---- Age gradient ----
  age_tab <- data.frame()
  if (is_bin_out && nrow(person) > 0) {
    person$age_grp <- cut(person$age_bl, breaks = c(44, 54, 64, 74, Inf), labels = c("45-54", "55-64", "65-74", "75+"), right = TRUE)
    psub <- person[!is.na(person$age_grp) & !is.na(person$exp_grp_bl) & !is.na(person$out_latest), , drop = FALSE]
    if (nrow(psub) > 0) {
      age_tab <- tryCatch(aggregate(out_latest ~ age_grp + exp_grp_bl, data = psub, FUN = function(x) mean(x == 1, na.rm = TRUE), na.action = NULL), error = function(e) data.frame())
      if (nrow(age_tab) > 0) names(age_tab)[3] <- "risk"
    }
  }

  # ---- Transition ----
  trans_tab <- data.frame()
  if (nrow(person) > 0 && !all(is.na(person$out_bl)) && !all(is.na(person$out_latest))) {
    p2 <- person[!is.na(person$out_bl) & !is.na(person$out_latest), , drop = FALSE]
    if (nrow(p2) > 0) {
      p2$bl_st <- ifelse(p2$out_bl == 1, "阳性", "阴性")
      p2$lt_st <- ifelse(p2$out_latest == 1, "阳性", "阴性")
      trans_tab <- as.data.frame(table(p2$exp_grp_bl, p2$bl_st, p2$lt_st), stringsAsFactors = FALSE)
      if (ncol(trans_tab) >= 4) names(trans_tab) <- c("Exposure", "Baseline", "Latest", "N")
    }
  }

  # ---- Diagnostic table (field completeness for QC page) ----
  diag_tab <- charls_diagnostic_table(d, raw_n = nrow(data))

  # ---- Composed text artifacts ----
  ctx <- list(clean = d, person = person, model = model_tab, forest = forest_tab, trajectory = traj_tab,
              retention = ret_tab, flow = flow_tab, table1 = table1, exposure_label = exp_label, outcome_label = out_label,
              outcome_binary = is_bin_out, respondent_n = length(unique(d$id)), records_n = nrow(d),
              raw_n = nrow(data), start_year = start_year, end_year = end_year, min_age = min_age,
              covariate_balance = balance_tab, diagnostic = diag_tab, baseline_profile = bp_tab,
              health_profile = hp_tab, exposure = exp_var, outcome = out_var)
  insights <- charls_interpretation_lines(ctx)
  paper <- charls_paper(ctx)
  conclusions <- charls_conclusions(model_tab, forest_tab, exp_label, out_label)

  list(
    clean    = d,
    person   = person,
    baseline = baseline,
    latest   = latest,
    flow     = flow_tab,
    table1   = table1,
    model    = model_tab,
    model_table = model_tab,
    forest   = forest_tab,
    trajectory = traj_tab,
    retention  = ret_tab,
    health_profile = hp_tab,
    baseline_profile = bp_tab,
    covariate_balance = balance_tab,
    correlation = cor_tab,
    age_gradient = age_tab,
    transition = trans_tab,
    diagnostic = diag_tab,
    insights  = insights,
    paper     = paper,
    conclusions = conclusions,
    exposure_label = exp_label,
    outcome_label  = out_label,
    outcome_binary = is_bin_out,
    exposure       = exp_var,
    outcome        = out_var,
    exposure_binary = is_bin_exp,
    respondent_n   = length(unique(d$id)),
    records_n      = nrow(d),
    raw_n          = nrow(data),
    start_year     = start_year,
    end_year       = end_year,
    min_age        = min_age
  )
}

charls_variable_label_call <- function() {
  c(multimorbidity = "多病共存", chronic_count = "慢性病数量", hypertension = "高血压",
    diabetes = "糖尿病", sleep_short = "睡眠不足", sleep_hours = "睡眠时长",
    social_inactive = "社会参与不足", bmi = "体质指数", grip_strength = "握力",
    depressive_symptoms = "抑郁症状", depression_score = "抑郁量表得分",
    adl_any = "ADL/IADL 功能受限", cognition_low = "认知功能偏低", cognition_score = "认知得分")
}

# ---- Covariate balance (SMD) ----
charls_covariate_balance <- function(baseline) {
  groups <- levels(baseline$exp_group)
  if (length(groups) < 2) return(data.frame(Variable = character(0), SMD = numeric(0), stringsAsFactors = FALSE))
  g1 <- baseline[baseline$exp_group == groups[1], , drop = FALSE]
  g2 <- baseline[baseline$exp_group == groups[2], , drop = FALSE]
  smd <- function(x1, x2) {
    x1 <- x1[is.finite(x1)]; x2 <- x2[is.finite(x2)]
    if (length(x1) < 2 || length(x2) < 2) return(NA_real_)
    m1 <- mean(x1); m2 <- mean(x2); v1 <- stats::var(x1); v2 <- stats::var(x2)
    denom <- sqrt((v1 + v2) / 2)
    if (!is.finite(denom) || denom == 0) return(NA_real_)
    abs((m1 - m2) / denom)
  }
  rows <- list()
  add <- function(name, v1, v2) rows[[length(rows) + 1]] <<- data.frame(Variable = name, SMD = smd(v1, v2), stringsAsFactors = FALSE)
  if ("age" %in% names(baseline)) add("年龄", safe_num(g1$age), safe_num(g2$age))
  if ("chronic_count" %in% names(baseline)) add("慢病数", safe_num(g1$chronic_count), safe_num(g2$chronic_count))
  if ("depression_score" %in% names(baseline)) add("CES-D 分数", safe_num(g1$depression_score), safe_num(g2$depression_score))
  if ("cognition_score" %in% names(baseline)) add("认知总分", safe_num(g1$cognition_score), safe_num(g2$cognition_score))
  if ("sleep_hours" %in% names(baseline)) add("睡眠时长", safe_num(g1$sleep_hours), safe_num(g2$sleep_hours))
  if ("bmi" %in% names(baseline)) add("BMI", safe_num(g1$bmi), safe_num(g2$bmi))
  if ("grip_strength" %in% names(baseline)) add("握力", safe_num(g1$grip_strength), safe_num(g2$grip_strength))
  if ("sex" %in% names(baseline)) add("女性比例", as.numeric(g1$sex == "Female"), as.numeric(g2$sex == "Female"))
  if ("urban" %in% names(baseline)) add("城镇比例", as.numeric(g1$urban == "Urban"), as.numeric(g2$urban == "Urban"))
  if ("hypertension" %in% names(baseline)) add("高血压", safe_num(g1$hypertension), safe_num(g2$hypertension))
  if ("diabetes" %in% names(baseline)) add("糖尿病", safe_num(g1$diabetes), safe_num(g2$diabetes))
  if ("adl_any" %in% names(baseline)) add("ADL/IADL", safe_num(g1$adl_any), safe_num(g2$adl_any))
  if ("smoking" %in% names(baseline)) add("吸烟", safe_num(g1$smoking), safe_num(g2$smoking))
  if ("drinking" %in% names(baseline)) add("饮酒", safe_num(g1$drinking), safe_num(g2$drinking))
  out <- do.call(rbind, rows)
  out <- out[!is.na(out$SMD), , drop = FALSE]
  if (nrow(out) > 0) out$Variable <- factor(out$Variable, levels = rev(out$Variable))
  out
}

# ---- Diagnostic table for QC page ----
charls_diagnostic_table <- function(d, raw_n) {
  fields <- c("id", "year", "age", "sex", "urban", "education", "chronic_count", "depressive_symptoms",
              "adl_any", "cognition_score", "sleep_hours", "bmi", "grip_strength", "weight")
  fields <- fields[fields %in% names(d)]
  rows <- lapply(fields, function(f) {
    v <- d[[f]]
    mis <- mean(is.na(v) | !nzchar(as.character(v)))
    data.frame(
      字段 = f, 含义 = charls_field_label(f),
      完整数 = sum(!is.na(v) & nzchar(as.character(v))),
      缺失率 = sprintf("%.1f%%", 100 * mis),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# ==========================================================================
# Plots — settings-aware, aligned with sibling publication_theme
# ==========================================================================

empty_plot <- function(msg = "暂无可用数据") {
  ggplot2::ggplot() + ggplot2::annotate("text", x = 1, y = 1, label = msg, size = 6, colour = "#95A5A6", fontface = "italic") +
    theme_charls_cns(13) + ggplot2::theme(axis.text = ggplot2::element_blank(), axis.title = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
}

# 1. Cohort Flow Diagram
plot_flow <- function(result, preview = TRUE) {
  d <- result$flow
  if (nrow(d) == 0) return(empty_plot("无样本流程数据"))
  d$Step <- factor(d$Step, levels = rev(d$Step))
  d$x <- 1
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = Step)) +
    ggplot2::geom_col(ggplot2::aes(fill = N), width = 0.62, colour = NA) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(Step, "\nN = ", format(N, big.mark = ","))),
                       hjust = -0.05, size = 4.2, fontface = "bold", colour = "#17233A") +
    ggplot2::scale_fill_gradientn(colours = charls_seq(), guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.6))) +
    ggplot2::labs(title = "CHARLS 分析样本流程", subtitle = paste0("原始记录：", format(result$raw_n, big.mark = ",")), x = NULL, y = NULL) +
    theme_charls_cns(13) +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank())
  apply_charls_settings(p)
}

# 2. Longitudinal Trajectory
plot_trajectory <- function(result, preview = TRUE) {
  d <- result$trajectory
  if (nrow(d) == 0) return(empty_plot("数据不足以绘制轨迹"))
  names(d)[names(d) == "traj_grp"] <- "group"
  names(d)[names(d) == "out_val"]  <- "outcome"
  d <- d[is.finite(d$outcome), , drop = FALSE]
  if (nrow(d) == 0) return(empty_plot("无有效结局数值"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = year, y = outcome, colour = group, group = group)) +
    ggplot2::geom_line(linewidth = 1.2, alpha = 0.9) +
    ggplot2::geom_point(size = 4.2, shape = 21, fill = "white", stroke = 0.8) +
    ggplot2::scale_colour_manual(values = charls_cols(length(unique(d$group)))) +
    ggplot2::scale_x_continuous(breaks = sort(unique(d$year))) +
    ggplot2::scale_y_continuous(labels = scales::label_number(accuracy = 0.01), expand = ggplot2::expansion(mult = c(0.1, 0.15))) +
    ggplot2::labs(title = "纵向结局轨迹", subtitle = paste(result$exposure_label, "→", result$outcome_label), x = NULL, y = paste("均值", result$outcome_label)) +
    theme_charls_cns(13)
  apply_charls_settings(p)
}

# 3. Model ladder (sequential OR)
plot_model_forest <- function(result, preview = TRUE) {
  d <- result$model
  if (nrow(d) == 0) return(empty_plot("模型不可估计（样本或事件数不足）"))
  d <- d[is.finite(d$OR) & d$OR > 0, , drop = FALSE]
  if (nrow(d) == 0) return(empty_plot("无有效 OR 估计"))
  d$Model <- factor(d$Model, levels = rev(unique(d$Model)))
  xmax <- max(d$high, na.rm = TRUE) * 1.3
  xmin <- max(0.05, min(d$low, na.rm = TRUE) * 0.7)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = OR, y = Model, colour = Model)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "#95A5A6", linewidth = 0.6) +
    ggplot2::geom_point(size = 5, shape = 18) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = low, xmax = high), width = 0.15, linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(x = xmax * 0.92, label = label), hjust = 1, size = 3.8, colour = "#17233A") +
    ggplot2::scale_x_continuous(trans = "log10", limits = c(xmin, xmax), breaks = c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 5, 8), labels = scales::label_number(accuracy = 0.01)) +
    ggplot2::scale_colour_manual(values = charls_cols(nrow(d))) +
    ggplot2::labs(title = "逐步校正模型阶梯", subtitle = paste(result$exposure_label, "→", result$outcome_label, "(OR, 95% CI)"), x = "Odds Ratio (对数轴)", y = NULL, caption = "Model 1 未调整 | Model 2 年龄+性别 | Model 3 +教育+城乡") +
    theme_charls_cns(13) + ggplot2::theme(legend.position = "none")
  apply_charls_settings(p)
}

# 4. Subgroup Forest Plot
plot_subgroup_forest <- function(result, preview = TRUE) {
  d <- result$forest
  if (nrow(d) == 0) return(empty_plot("亚组样本或事件数不足"))
  d <- d[is.finite(d$OR) & d$OR > 0, , drop = FALSE]
  if (nrow(d) == 0) return(empty_plot("无有效亚组估计"))
  d <- head(d, 12)
  d$Subgroup <- factor(d$Subgroup, levels = rev(d$Subgroup))
  xmax <- max(d$high, na.rm = TRUE) * 1.4
  xmin <- max(0.08, min(d$low, na.rm = TRUE) * 0.6)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = OR, y = Subgroup)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "#95A5A6", linewidth = 0.6) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = low, xmax = high), width = 0.12, colour = "#17233A", linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(size = sqrt(N)), fill = charls_plot_settings()$color_b, shape = 21, colour = "white", stroke = 0.8) +
    ggplot2::geom_text(ggplot2::aes(x = xmax * 0.94, label = label), hjust = 1, size = 3.5, colour = "#17233A") +
    ggplot2::scale_x_continuous(trans = "log10", limits = c(xmin, xmax), breaks = c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 5, 8), labels = scales::label_number(accuracy = 0.01)) +
    ggplot2::scale_size_continuous(range = c(3, 7), guide = "none") +
    ggplot2::labs(title = "亚组关联估计", subtitle = paste(result$exposure_label, "→", result$outcome_label), x = "Odds Ratio (对数轴)", y = NULL) +
    theme_charls_cns(13) + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  apply_charls_settings(p)
}

# 5. Cohort Retention
plot_retention <- function(result, preview = TRUE) {
  d <- result$retention
  if (nrow(d) == 0) return(empty_plot("无随访结构数据"))
  names(d)[names(d) == "rgrp"] <- "group"
  p1 <- ggplot2::ggplot(d, ggplot2::aes(x = factor(year), y = n, fill = group)) +
    ggplot2::geom_col(width = 0.65, colour = "white", linewidth = 0.3) +
    ggplot2::geom_text(ggplot2::aes(label = scales::comma(n)), position = ggplot2::position_stack(vjust = 0.5), colour = "white", fontface = "bold", size = 3.4) +
    ggplot2::scale_fill_manual(values = charls_cols(length(unique(d$group)))) +
    ggplot2::labs(title = "各波次样本结构", x = NULL, y = "受访者数") +
    theme_charls_cns(11) + ggplot2::theme(legend.position = "none")
  p2 <- ggplot2::ggplot(d, ggplot2::aes(x = year, y = retention, colour = group)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 3.4, shape = 21, fill = "white", stroke = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = scales::percent(retention, accuracy = 1)), nudge_y = 0.04, size = 3.1, fontface = "bold", show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = charls_cols(length(unique(d$group)))) +
    ggplot2::scale_x_continuous(breaks = sort(unique(d$year))) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1.1)) +
    ggplot2::labs(title = "保留率", x = NULL, y = "Retention") +
    theme_charls_cns(11) + ggplot2::theme(legend.position = "none")
  p <- if (requireNamespace("patchwork", quietly = TRUE)) {
    patchwork::wrap_plots(p1, p2, nrow = 1, widths = c(1.05, 1)) +
      patchwork::plot_annotation(title = "CHARLS 队列随访结构", subtitle = paste("N =", format(result$respondent_n, big.mark = ","), "名受访者"), theme = ggplot2::theme(plot.title = ggplot2::element_text(colour = "#17233A", size = 18, face = "bold"), plot.subtitle = ggplot2::element_text(colour = "#607086", size = 12)))
  } else p1
  apply_charls_settings(p)
}

# 6. Health Domain Heatmap
plot_heatmap <- function(result, preview = TRUE) {
  d <- result$health_profile
  if (nrow(d) == 0) return(empty_plot("无健康域数据"))
  d$metric <- factor(d$metric, levels = rev(unique(d$metric)))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = factor(year), y = metric, fill = scaled)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.2, width = 0.9, height = 0.85) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", value), colour = ifelse(scaled > 0.45, "white", "black")), fontface = "bold", size = 4, show.legend = FALSE) +
    ggplot2::scale_fill_gradientn(colours = charls_seq(), limits = c(0, 1), guide = "none") +
    ggplot2::scale_colour_manual(values = c(white = "#FFFFFF", black = "#17233A")) +
    ggplot2::labs(title = "CHARLS 健康域矩阵", subtitle = "各波次指标标准化展示", x = NULL, y = NULL) +
    theme_charls_cns(13) + ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
  apply_charls_settings(p)
}

# 7. Baseline Clinical Profile
plot_baseline_profile <- function(result, preview = TRUE) {
  d <- result$baseline_profile
  if (nrow(d) == 0) return(empty_plot("无基线数据"))
  d$metric <- factor(d$metric, levels = rev(unique(d$metric)))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = group, y = metric, fill = scaled)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.2, width = 0.9, height = 0.85) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", value), colour = ifelse(scaled > 0.45, "white", "black")), fontface = "bold", size = 4, show.legend = FALSE) +
    ggplot2::scale_fill_gradientn(colours = charls_seq(), limits = c(0, 1), guide = "none") +
    ggplot2::scale_colour_manual(values = c(white = "#FFFFFF", black = "#17233A")) +
    ggplot2::labs(title = "按暴露分组的基线画像", subtitle = result$exposure_label, x = NULL, y = NULL) +
    theme_charls_cns(13) + ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
  apply_charls_settings(p)
}

# 8. Age-Stratified Risk Gradient
plot_age_gradient <- function(result, preview = TRUE) {
  d <- result$age_gradient
  if (nrow(d) == 0) return(empty_plot("无年龄梯度数据"))
  names(d)[names(d) == "exp_grp_bl"] <- "group"
  names(d)[names(d) == "age_grp"]    <- "age"
  names(d)[names(d) == "risk"]       <- "risk"
  p <- ggplot2::ggplot(d, ggplot2::aes(x = age, y = group, fill = risk)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.2, width = 0.9, height = 0.82) +
    ggplot2::geom_text(ggplot2::aes(label = scales::percent(risk, accuracy = 0.1), colour = ifelse(risk > 0.5, "white", "black")), fontface = "bold", size = 4.5, show.legend = FALSE) +
    ggplot2::scale_fill_gradientn(colours = charls_seq(), labels = scales::percent_format(), limits = c(0, 1), guide = ggplot2::guide_colourbar(title = "风险")) +
    ggplot2::scale_colour_manual(values = c(white = "#FFFFFF", black = "#17233A")) +
    ggplot2::labs(title = "年龄分层结局风险", subtitle = paste(result$exposure_label, "→", result$outcome_label), x = "年龄组", y = NULL) +
    theme_charls_cns(13) + ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
  apply_charls_settings(p)
}

# 9. Health Domain Correlation Matrix
plot_correlation <- function(result, preview = TRUE) {
  d <- result$correlation
  if (nrow(d) == 0) return(empty_plot("数据不足以计算相关"))
  labs <- unique(d$v1)
  d$v1 <- factor(d$v1, levels = rev(labs))
  d$v2 <- factor(d$v2, levels = labs)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = v2, y = v1, fill = r)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6, width = 0.94, height = 0.94) +
    ggplot2::geom_text(ggplot2::aes(label = label), colour = "white", fontface = "bold", size = 3.4) +
    ggplot2::scale_fill_gradient2(low = "#246B8E", mid = "#F7FBFA", high = "#B34D3E", midpoint = 0, limits = c(-1, 1), guide = "none") +
    ggplot2::labs(title = "健康域相关结构", subtitle = "成对 Pearson 相关", x = NULL, y = NULL) +
    theme_charls_cns(12) + ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(angle = 35, hjust = 1)) +
    ggplot2::coord_equal()
  apply_charls_settings(p)
}

# 10. Transition Matrix
plot_transition <- function(result, preview = TRUE) {
  d <- result$transition
  if (nrow(d) == 0) return(empty_plot("无转归数据"))
  d$cell <- paste(d$Baseline, "→", d$Latest)
  d$pct <- ave(d$N, d$Exposure, FUN = function(x) x / sum(x))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = cell, y = Exposure, fill = pct)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.2, width = 0.9, height = 0.82) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(N, "\n(", scales::percent(pct, accuracy = 0.1), ")"), colour = ifelse(pct > 0.4, "white", "black")), fontface = "bold", size = 4, lineheight = 0.9, show.legend = FALSE) +
    ggplot2::scale_fill_gradientn(colours = charls_seq(), limits = c(0, 1), guide = "none") +
    ggplot2::scale_colour_manual(values = c(white = "#FFFFFF", black = "#17233A")) +
    ggplot2::labs(title = "基线-末次结局转归", subtitle = result$outcome_label, x = NULL, y = NULL) +
    theme_charls_cns(13) + ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
  apply_charls_settings(p)
}

# 11. Exposure distribution (violin + box by exposure group)
plot_exposure_distribution <- function(result, preview = TRUE) {
  d <- result$person
  if (is.null(d) || nrow(d) == 0) return(empty_plot("无暴露分布数据"))
  d <- d[!is.na(d$exp_grp_bl), , drop = FALSE]
  val <- if ("chronic_count" %in% names(d)) safe_num(d$chronic_count) else safe_num(d$exp_val_bl)
  d$val <- val
  d <- d[is.finite(d$val), , drop = FALSE]
  if (nrow(d) == 0) return(empty_plot("无有效暴露数值"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = exp_grp_bl, y = val, fill = exp_grp_bl)) +
    ggplot2::geom_violin(trim = TRUE, alpha = 0.55, colour = NA) +
    ggplot2::geom_boxplot(width = 0.18, outlier.size = 0.8, fill = "white", colour = "#17233A", linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = charls_cols(length(unique(d$exp_grp_bl)))) +
    ggplot2::labs(title = "暴露剂量分布", subtitle = paste("按基线暴露分组 ·", result$exposure_label), x = "暴露分组", y = "慢病数量 / 暴露值") +
    theme_charls_cns(13) + ggplot2::theme(legend.position = "none")
  apply_charls_settings(p)
}

# 12. Dose-response (RCS of baseline exposure vs latest outcome)
plot_dose_response <- function(result, preview = TRUE) {
  d <- result$person
  if (is.null(d) || nrow(d) == 0) return(empty_plot("无剂量反应数据"))
  d <- d[!is.na(d$exp_val_bl) & !is.na(d$out_latest), , drop = FALSE]
  if (nrow(d) < 60) return(empty_plot("样本不足以拟合剂量反应"))
  d$exp_val_bl <- safe_num(d$exp_val_bl); d$out_latest <- safe_num(d$out_latest)
  d <- d[is.finite(d$exp_val_bl) & is.finite(d$out_latest), , drop = FALSE]
  if (nrow(d) < 60 || length(unique(d$exp_val_bl)) < 5) {
    stat <- aggregate(out_latest ~ exp_grp_bl, data = d, FUN = mean)
    p <- ggplot2::ggplot(stat, ggplot2::aes(x = exp_grp_bl, y = out_latest, fill = exp_grp_bl)) +
      ggplot2::geom_col(width = 0.55) +
      ggplot2::scale_fill_manual(values = charls_cols(nrow(stat))) +
      ggplot2::scale_y_continuous(labels = scales::percent_format(), expand = ggplot2::expansion(mult = c(0, 0.05))) +
      ggplot2::labs(title = "暴露-结局关联（分组）", subtitle = paste(result$exposure_label, "→", result$outcome_label), x = "暴露分组", y = "末次结局发生率") +
      theme_charls_cns(13) + ggplot2::theme(legend.position = "none")
    return(apply_charls_settings(p))
  }
  rng <- range(d$exp_val_bl)
  df <- data.frame(x = d$exp_val_bl, y = d$out_latest)
  fit <- tryCatch(suppressWarnings(stats::glm(y ~ splines::ns(x, df = 4), data = df, family = stats::binomial())), error = function(e) NULL)
  if (is.null(fit)) return(empty_plot("剂量反应曲线拟合失败"))
  newx <- seq(rng[1], rng[2], length.out = 120)
  pred <- tryCatch(stats::predict(fit, newdata = data.frame(x = newx), type = "link", se.fit = TRUE), error = function(e) NULL)
  if (is.null(pred)) return(empty_plot("剂量反应预测失败"))
  pr <- stats::plogis(pred$fit)
  lo <- stats::plogis(pred$fit - 1.96 * pred$se.fit)
  hi <- stats::plogis(pred$fit + 1.96 * pred$se.fit)
  grid <- data.frame(x = newx, fit = pr, lo = lo, hi = hi)
  p <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(ggplot2::aes(x = x, ymin = lo, ymax = hi), data = grid, fill = charls_plot_settings()$color_a, alpha = 0.18) +
    ggplot2::geom_line(ggplot2::aes(x = x, y = fit), data = grid, colour = charls_plot_settings()$color_a, linewidth = 1.3) +
    ggplot2::geom_rug(ggplot2::aes(x = x), data = d, alpha = 0.05, colour = "#17233A") +
    ggplot2::scale_y_continuous(labels = scales::percent_format(), limits = c(0, NA)) +
    ggplot2::labs(title = "暴露-结局剂量反应曲线", subtitle = paste("限制性立方样条 ·", result$exposure_label, "→", result$outcome_label), x = result$exposure_label, y = "预测结局概率") +
    theme_charls_cns(13)
  apply_charls_settings(p)
}

# 13. Covariate balance (SMD bar)
plot_covariate_balance <- function(result, preview = TRUE) {
  d <- result$covariate_balance
  if (is.null(d) || nrow(d) == 0) return(empty_plot("无协变量平衡数据"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = Variable, y = SMD)) +
    ggplot2::geom_col(fill = charls_plot_settings()$color_a, width = 0.6, alpha = 0.9) +
    ggplot2::geom_hline(yintercept = 0.1, linetype = "dashed", colour = "#E3A21A", linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = 0.25, linetype = "dashed", colour = "#C44E52", linewidth = 0.5) +
    ggplot2::coord_flip() +
    ggplot2::labs(title = "协变量平衡 (标准化均差 SMD)", subtitle = paste("暴露组间基线比较 ·", result$exposure_label), x = NULL, y = "标准化均差 |SMD|", caption = "虚线：0.10（小幅）/ 0.25（显著失衡）") +
    theme_charls_cns(13)
  apply_charls_settings(p)
}

# 14. Follow-up duration and outcome
plot_followup_outcome <- function(result, preview = TRUE) {
  d <- result$person
  if (is.null(d) || nrow(d) == 0) return(empty_plot("无随访数据"))
  d <- d[is.finite(d$followup) & !is.na(d$out_latest), , drop = FALSE]
  if (nrow(d) == 0) return(empty_plot("无随访时长数据"))
  d$fu <- d$followup
  d$out <- factor(d$out_latest, levels = c(0, 1), labels = c("阴性", "阳性"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = out, y = fu, fill = out)) +
    ggplot2::geom_violin(trim = TRUE, alpha = 0.5, colour = NA) +
    ggplot2::geom_boxplot(width = 0.2, outlier.size = 0.6, fill = "white", colour = "#17233A", linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = charls_cols(2)) +
    ggplot2::labs(title = "随访时长与结局", subtitle = paste("按末次结局分组 ·", result$outcome_label), x = "末次结局", y = "随访年数") +
    theme_charls_cns(13) + ggplot2::theme(legend.position = "none")
  apply_charls_settings(p)
}

# 15. Comorbidity composition across waves
plot_comorbidity <- function(result, preview = TRUE) {
  d <- result$clean
  if (is.null(d) || nrow(d) == 0) return(empty_plot("无慢病数据"))
  d$cc <- safe_num(d$chronic_count)
  d <- d[is.finite(d$cc) & is.finite(d$year), , drop = FALSE]
  if (nrow(d) == 0) return(empty_plot("无慢病计数"))
  d$cat <- cut(d$cc, breaks = c(-0.5, 0.5, 1.5, 2.5, Inf), labels = c("0 种", "1 种", "2 种", "≥3 种"), right = TRUE)
  stat <- as.data.frame(table(d$year, d$cat), stringsAsFactors = FALSE)
  names(stat) <- c("year", "cat", "n")
  stat$year <- as.numeric(as.character(stat$year))
  stat$pct <- ave(stat$n, stat$year, FUN = function(x) x / sum(x))
  p <- ggplot2::ggplot(stat, ggplot2::aes(x = factor(year), y = pct, fill = cat)) +
    ggplot2::geom_col(width = 0.7, colour = "white", linewidth = 0.3) +
    ggplot2::scale_fill_manual(values = charls_cols(length(unique(stat$cat)))) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(), expand = c(0, 0)) +
    ggplot2::labs(title = "慢病共病构成（按波次）", subtitle = "慢性病数量分布比例", x = NULL, y = "比例", fill = "慢病数") +
    theme_charls_cns(13) + ggplot2::theme(legend.position = "top")
  apply_charls_settings(p)
}

# 16. Variable completeness (moved from QC to visualization)
plot_missingness <- function(result, preview = TRUE) {
  d <- result$diagnostic
  if (is.null(d) || nrow(d) == 0) return(empty_plot("无变量完整率数据"))
  m <- as.numeric(sub("%", "", d$缺失率))
  d$mis <- m
  d$字段 <- factor(d$字段, levels = d$字段[order(m)])
  p <- ggplot2::ggplot(d, ggplot2::aes(x = 字段, y = 100 - mis, fill = 100 - mis)) +
    ggplot2::geom_col(width = 0.62) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", 100 - mis)), hjust = -0.1, size = 3.3, colour = "#17233A") +
    ggplot2::scale_fill_gradientn(colours = charls_seq(), guide = "none") +
    ggplot2::coord_flip() +
    ggplot2::scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
    ggplot2::labs(title = "变量完整率", subtitle = "分析样本各字段非缺失比例", x = NULL, y = "完整率 (%)") +
    theme_charls_cns(13)
  apply_charls_settings(p)
}

# ---- All plots registry (single source for UI + downloads) ----
charls_plot_registry <- function() list(
  flow              = list(fn = plot_flow,                  label = "样本流程",   w = 10, h = 7),
  retention         = list(fn = plot_retention,             label = "随访结构",   w = 12, h = 7),
  missingness       = list(fn = plot_missingness,           label = "变量完整率", w = 10, h = 7),
  trajectory        = list(fn = plot_trajectory,            label = "纵向轨迹",   w = 10, h = 7),
  transition        = list(fn = plot_transition,            label = "转归矩阵",   w = 10, h = 6),
  model             = list(fn = plot_model_forest,          label = "模型阶梯",   w = 10, h = 7),
  forest            = list(fn = plot_subgroup_forest,       label = "亚组森林",   w = 10, h = 8),
  health_profile    = list(fn = plot_heatmap,               label = "健康域热图", w = 10, h = 7),
  baseline_profile  = list(fn = plot_baseline_profile,      label = "基线画像",   w = 10, h = 7),
  age_gradient      = list(fn = plot_age_gradient,          label = "年龄梯度",   w = 9,  h = 6),
  correlation       = list(fn = plot_correlation,           label = "健康相关",   w = 10, h = 9),
  exposure_dist     = list(fn = plot_exposure_distribution, label = "暴露分布",   w = 9,  h = 6),
  dose_response     = list(fn = plot_dose_response,         label = "剂量反应",   w = 9,  h = 6),
  covariate_balance = list(fn = plot_covariate_balance,     label = "协变量平衡", w = 9,  h = 6),
  followup_outcome  = list(fn = plot_followup_outcome,      label = "随访与结局", w = 9,  h = 6),
  comorbidity       = list(fn = plot_comorbidity,           label = "慢病构成",   w = 10, h = 6)
)

# Which plots can be generated from the current result (hide the rest from the UI).
charls_plot_available <- function(result, key) {
  if (is.null(result)) return(FALSE)
  r <- result
  has <- function(x) !is.null(x[[1]]) && NROW(x[[1]]) > 0
  switch(key,
    "model"             = NROW(r$model) > 0,
    "forest"            = NROW(r$forest) > 0,
    "trajectory"        = NROW(r$trajectory) > 0,
    "transition"        = NROW(r$transition) > 0,
    "retention"         = NROW(r$retention) > 0,
    "health_profile"    = NROW(r$health_profile) > 0,
    "baseline_profile"  = NROW(r$baseline_profile) > 0,
    "correlation"       = NROW(r$correlation) >= 3,
    "age_gradient"      = NROW(r$age_gradient) > 0,
    "covariate_balance" = NROW(r$covariate_balance) > 0,
    "missingness"       = NROW(r$diagnostic) > 0,
    "flow"              = NROW(r$flow) > 0,
    "exposure_dist"     = !is.null(r$person) && sum(!is.na(r$person$exp_grp_bl)) > 0,
    "dose_response"     = !is.null(r$person) && sum(!is.na(r$person$exp_val_bl) & !is.na(r$person$out_latest)) >= 60,
    "followup_outcome"  = !is.null(r$person) && sum(is.finite(r$person$followup) & !is.na(r$person$out_latest)) > 0,
    "comorbidity"       = !is.null(r$clean) && sum(is.finite(safe_num(r$clean$chronic_count)) & is.finite(r$clean$year)) > 0,
    TRUE
  )
}

# Batch pre-render all registry plots to PNG files (for report bundles / smoke)
render_charls_plots <- function(result, out_dir, dpi = 150) {
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  reg <- charls_plot_registry()
  out <- list()
  for (nm in names(reg)) {
    fp <- file.path(out_dir, paste0(nm, ".png"))
    p <- tryCatch(reg[[nm]]$fn(result, preview = FALSE), error = function(e) empty_plot("渲染失败"))
    ok <- tryCatch({ save_charls_plot(p, fp, width = reg[[nm]]$w, height = reg[[nm]]$h, dpi = dpi); TRUE }, error = function(e) FALSE)
    out[[nm]] <- if (ok) paste0(nm, ".png") else NA_character_
  }
  out
}

# Visualization tab order (16 figures)
charls_viz_registry <- function() {
  reg <- charls_plot_registry()
  keys <- c("trajectory", "model", "forest", "dose_response", "exposure_dist",
            "covariate_balance", "age_gradient", "transition", "comorbidity",
            "retention", "missingness", "flow", "health_profile", "baseline_profile",
            "correlation", "followup_outcome")
  heights <- c(560, 560, 620, 560, 560, 620, 500, 480, 560, 560, 520, 560, 560, 560, 620, 560)
  do.call(rbind, lapply(seq_along(keys), function(i) data.frame(
    key = keys[[i]], label = reg[[keys[[i]]]]$label, height = heights[[i]], stringsAsFactors = FALSE)))
}

# ==========================================================================
# Report / text artifacts
# ==========================================================================

charls_group_label <- function(x) {
  x <- as.character(x)
  map <- c(
    Reference = "参照组", Exposed = "暴露组", Low = "低水平组", High = "高水平组",
    Overall = "总体", Male = "男性", Female = "女性", Rural = "农村", Urban = "城镇",
    "No formal" = "未受教育", Primary = "小学", Secondary = "中学", "College+" = "大学及以上"
  )
  for (nm in names(map)) x[x == nm] <- unname(map[[nm]])
  x <- gsub("性别: Male", "性别：男性", x, fixed = TRUE)
  x <- gsub("性别: Female", "性别：女性", x, fixed = TRUE)
  x <- gsub("城乡: Rural", "城乡：农村", x, fixed = TRUE)
  x <- gsub("城乡: Urban", "城乡：城镇", x, fixed = TRUE)
  x <- gsub("教育: No formal", "教育：未受教育", x, fixed = TRUE)
  x <- gsub("教育: Primary", "教育：小学", x, fixed = TRUE)
  x <- gsub("教育: Secondary", "教育：中学", x, fixed = TRUE)
  x <- gsub("教育: College+", "教育：大学及以上", x, fixed = TRUE)
  x
}

charls_pct_num <- function(x) suppressWarnings(as.numeric(gsub("%", "", as.character(x))))
charls_num_from <- function(x) suppressWarnings(as.numeric(as.character(x)))
charls_pp <- function(x) ifelse(is.na(x), "", sprintf("%.1f 个百分点", abs(x)))
charls_diff_phrase <- function(group2, group1, value, unit, up = "高", down = "低") {
  if (!is.finite(value)) return(NA_character_)
  if (value >= 0) sprintf("%s比%s%s %.1f%s", group2, group1, up, abs(value), unit)
  else sprintf("%s比%s%s %.1f%s", group2, group1, down, abs(value), unit)
}

charls_model_sentence <- function(full, exp_label, out_label) {
  if (is.null(full) || nrow(as.data.frame(full)) == 0 || !is.finite(full$OR)) {
    return(sprintf("当前样本量或事件数不足，暂时不能稳定估计「%s」与「%s」的关联。", exp_label, out_label))
  }
  direction <- if (!is.na(full$OR) && full$OR > 1) "风险更高" else if (!is.na(full$OR) && full$OR < 1) "风险更低" else "差异不明显"
  ci_note <- if (!is.na(full$low) && !is.na(full$high) && full$low <= 1 && full$high >= 1) "置信区间跨过 1，结果稳定性一般" else "置信区间未跨过 1，结果更稳定"
  sig <- if (!is.na(full$p) && full$p < 0.05) "达到统计学显著" else "未达到统计学显著"
  sprintf("完全调整后，暴露组随访期出现「%s」的可能性%s：OR=%.2f，95%%CI %.2f–%.2f，p=%s；%s，%s。", out_label, direction, full$OR, full$low, full$high, fmt_p(full$p), sig, ci_note)
}

charls_conclusions <- function(model_tab, forest_tab, exp_label, out_label) {
  if (nrow(model_tab) == 0) {
    return(sprintf("当前数据不足以稳定估计「%s」与「%s」之间的模型结果。建议优先检查结局事件数、暴露组人数和关键变量缺失。", exp_label, out_label))
  }
  full <- model_tab[nrow(model_tab), ]
  crude <- model_tab[1, ]
  main <- charls_model_sentence(full, exp_label, out_label)
  confound_note <- ""
  if (!is.na(crude$OR) && !is.na(full$OR) && crude$OR > 0) {
    change <- abs((full$OR - crude$OR) / crude$OR * 100)
    if (is.finite(change) && change >= 15) {
      confound_note <- sprintf("从未调整到完全调整，OR 改变 %.1f%%，说明年龄、性别、教育或城乡等因素对结果有影响，结论应以完全调整模型为主。", change)
    } else {
      confound_note <- "未调整模型与完全调整模型差异较小，提示主要结果受已纳入协变量影响有限。"
    }
  }
  subgroup_note <- ""
  if (!is.null(forest_tab) && nrow(forest_tab) > 1) {
    sig_sub <- forest_tab[!is.na(forest_tab$p) & forest_tab$p < 0.05 & forest_tab$Subgroup != "Overall", ]
    if (nrow(sig_sub) > 0) {
      subgroup_note <- sprintf("亚组中，%s 的结果更值得关注。", paste(charls_group_label(sig_sub$Subgroup[seq_len(min(3, nrow(sig_sub)))]), collapse = "、"))
    } else {
      subgroup_note <- "亚组结果未显示特别突出的高危人群，建议把亚组分析作为探索性结果呈现。"
    }
  }
  paste(c(main, confound_note, subgroup_note), collapse = " ")
}

charls_interpretation_lines <- function(r) {
  lines <- c()
  exp_label <- r$exposure_label
  out_label <- r$outcome_label
  drop_pct <- round((1 - r$records_n / max(r$raw_n, 1)) * 100, 1)
  keep_pct <- max(0, 100 - drop_pct)

  lines <- c(lines, sprintf("【这次分析在问什么】把基线「%s」作为研究因素，把随访末次「%s」作为结局；通俗理解就是看一开始有无/高低暴露的人，后面发生结局的概率是否不同。", exp_label, out_label))
  lines <- c(lines, sprintf("【样本是否够用】原始数据 %s 条，经过年龄、年份、暴露和结局完整性筛选后，进入分析 %s 条记录、%s 名受访者，记录保留率 %.1f%%。这个数字越高，结果越稳；若明显偏低，应回到上传数据检查变量缺失。", format(r$raw_n, big.mark = ","), format(r$records_n, big.mark = ","), format(r$respondent_n, big.mark = ","), keep_pct))

  if (!is.null(r$table1) && nrow(r$table1) >= 2) {
    g1 <- r$table1[1, ]; g2 <- r$table1[2, ]
    d_age <- charls_num_from(g2$Age) - charls_num_from(g1$Age)
    d_chronic <- charls_num_from(g2$ChronicN) - charls_num_from(g1$ChronicN)
    d_dep <- charls_pct_num(g2$Depression) - charls_pct_num(g1$Depression)
    d_adl <- charls_pct_num(g2$ADL) - charls_pct_num(g1$ADL)
    d_urban <- charls_pct_num(g2$Urban) - charls_pct_num(g1$Urban)
    diff_df <- data.frame(
      指标 = c("年龄", "慢性病数量", "抑郁症状比例", "ADL/IADL 功能受限比例", "城镇居住比例"),
      差值 = c(abs(d_age), abs(d_chronic), abs(d_dep), abs(d_adl), abs(d_urban)),
      方向 = c(
        charls_diff_phrase(charls_group_label(g2$Group), charls_group_label(g1$Group), d_age, " 岁", "大", "小"),
        charls_diff_phrase(charls_group_label(g2$Group), charls_group_label(g1$Group), d_chronic, " 种", "多", "少"),
        charls_diff_phrase(charls_group_label(g2$Group), charls_group_label(g1$Group), d_dep, " 个百分点", "高", "低"),
        charls_diff_phrase(charls_group_label(g2$Group), charls_group_label(g1$Group), d_adl, " 个百分点", "高", "低"),
        charls_diff_phrase(charls_group_label(g2$Group), charls_group_label(g1$Group), d_urban, " 个百分点", "高", "低")
      ), stringsAsFactors = FALSE
    )
    diff_df <- diff_df[is.finite(diff_df$差值), , drop = FALSE]
    if (nrow(diff_df) > 0) {
      top <- diff_df[order(-diff_df$差值), , drop = FALSE]
      top <- top[seq_len(min(3, nrow(top))), , drop = FALSE]
      lines <- c(lines, sprintf("【基线画像怎么看】%s %s 人，%s %s 人。两组最明显差异集中在：%s。若这些差异较大，不能只看简单比例，必须看后面的多变量模型。", charls_group_label(g1$Group), g1$N, charls_group_label(g2$Group), g2$N, paste(top$方向, collapse = "；")))
    }
  }

  if (!is.null(r$covariate_balance) && nrow(r$covariate_balance) > 0) {
    b <- r$covariate_balance[!is.na(r$covariate_balance$SMD), , drop = FALSE]
    if (nrow(b) > 0) {
      b <- b[order(-b$SMD), , drop = FALSE]
      topb <- b[seq_len(min(3, nrow(b))), , drop = FALSE]
      flag <- if (any(topb$SMD > 0.25, na.rm = TRUE)) "其中存在明显失衡变量" else if (any(topb$SMD > 0.10, na.rm = TRUE)) "存在轻中度组间差异" else "整体组间可比性较好"
      lines <- c(lines, sprintf("【组间可比性】SMD 用来判断两组起点是否相似，通常 >0.10 需注意、>0.25 需重点控制。本数据中 %s；排在前面的变量为：%s。", flag, paste(sprintf("%s=%.3f", topb$Variable, topb$SMD), collapse = "；")))
    }
  }

  if (!is.null(r$trajectory) && nrow(r$trajectory) > 0) {
    tr <- r$trajectory[order(r$trajectory$traj_grp, r$trajectory$year), , drop = FALSE]
    tr_sum <- do.call(rbind, lapply(split(tr, tr$traj_grp), function(x) {
      data.frame(组别 = charls_group_label(unique(as.character(x$traj_grp))[1]), 开始 = head(x$out_val, 1), 末次 = tail(x$out_val, 1), 变化 = tail(x$out_val, 1) - head(x$out_val, 1), stringsAsFactors = FALSE)
    }))
    tr_sum <- tr_sum[is.finite(tr_sum$变化), , drop = FALSE]
    if (nrow(tr_sum) > 0) {
      lines <- c(lines, sprintf("【趋势图读法】%d–%d 年间，%s。轨迹图主要用于判断差距是持续存在、逐渐扩大，还是逐渐缩小；它提示趋势，但不能单独证明因果。", r$start_year, r$end_year, paste(sprintf("%s从 %.2f 变为 %.2f（变化 %.2f）", tr_sum$组别, tr_sum$开始, tr_sum$末次, tr_sum$变化), collapse = "；")))
    }
  }

  if (!is.null(r$model) && nrow(r$model) > 0) {
    full <- r$model[nrow(r$model), ]
    crude <- r$model[1, ]
    lines <- c(lines, paste0("【核心模型结果】", charls_model_sentence(full, exp_label, out_label)))
    if (!is.na(crude$OR) && !is.na(full$OR) && crude$OR > 0) {
      change <- (full$OR - crude$OR) / crude$OR * 100
      lines <- c(lines, sprintf("【混杂影响】未调整 OR=%.2f，完全调整 OR=%.2f，变化 %.1f%%。变化越大，说明年龄、性别、教育、城乡等背景因素越可能影响暴露与结局的表面关系。", crude$OR, full$OR, change))
    }
  } else {
    lines <- c(lines, "【核心模型结果】当前结局事件数或有效样本不足，模型未能稳定估计。建议先查看结局阳性人数、暴露组人数和字段缺失率。")
  }

  if (!is.null(r$forest) && nrow(r$forest) > 1) {
    subs <- r$forest[r$forest$Subgroup != "Overall" & is.finite(r$forest$OR), , drop = FALSE]
    if (nrow(subs) > 0) {
      sig_subs <- subs[!is.na(subs$p) & subs$p < 0.05, , drop = FALSE]
      pick <- if (nrow(sig_subs) > 0) sig_subs else subs[order(-abs(log(subs$OR))), , drop = FALSE]
      pick <- pick[seq_len(min(3, nrow(pick))), , drop = FALSE]
      lines <- c(lines, sprintf("【亚组提示】最值得查看的亚组是：%s。亚组分析用于找可能更敏感的人群，但属于探索性结果，不建议直接写成确定性结论。", paste(sprintf("%s（OR=%.2f，p=%s）", charls_group_label(pick$Subgroup), pick$OR, fmt_p(pick$p)), collapse = "；")))
    }
  }

  if (!is.null(r$diagnostic) && nrow(r$diagnostic) > 0) {
    mis_rates <- suppressWarnings(as.numeric(sub("%", "", r$diagnostic$缺失率)))
    high_miss <- r$diagnostic[!is.na(mis_rates) & mis_rates > 10, , drop = FALSE]
    if (nrow(high_miss) > 0) {
      high_miss <- high_miss[seq_len(min(3, nrow(high_miss))), , drop = FALSE]
      lines <- c(lines, sprintf("【数据质量提醒】缺失率较高的字段包括：%s。小白用户优先处理这些字段，否则模型可能只使用一部分人，导致结果不稳定。", paste(sprintf("%s（%s）", high_miss$字段, high_miss$缺失率), collapse = "；")))
    } else {
      lines <- c(lines, "【数据质量提醒】关键字段缺失率整体可控，当前数据适合继续做基线表、趋势图、回归模型和亚组分析。")
    }
  }

  lines <- c(lines, "【一句话结论写法】先写完全调整模型的 OR、95%CI 和 p 值；再说明是否存在组间基线差异与亚组提示；最后强调这是 CHARLS 观察性队列，只能表述为“关联”，不要写成“导致”。")
  lines
}

charls_paper <- function(r) {
  exp_label <- r$exposure_label; out_label <- r$outcome_label
  full <- if (nrow(r$model) > 0) r$model[nrow(r$model), ] else NULL
  crude <- if (nrow(r$model) > 0) r$model[1, ] else NULL

  model_text <- charls_model_sentence(full, exp_label, out_label)
  or_body <- if (!is.null(full) && is.finite(full$OR)) sprintf("完全调整模型：OR=%.2f（95%%CI %.2f–%.2f），p=%s。", full$OR, full$low, full$high, fmt_p(full$p)) else "模型暂未稳定估计。"

  smd_note <- ""
  if (!is.null(r$covariate_balance) && nrow(r$covariate_balance) > 0) {
    b <- r$covariate_balance[!is.na(r$covariate_balance$SMD), , drop = FALSE]
    if (nrow(b) > 0) {
      b <- b[order(-b$SMD), , drop = FALSE]
      top <- b[seq_len(min(3, nrow(b))), , drop = FALSE]
      smd_note <- sprintf("组间差异较突出的协变量包括 %s。", paste(sprintf("%s（SMD=%.3f）", top$Variable, top$SMD), collapse = "、"))
    }
  }

  forest_summary <- "亚组分析作为探索性分析呈现。"
  if (!is.null(r$forest) && nrow(r$forest) > 1) {
    sig_sub <- r$forest[!is.na(r$forest$p) & r$forest$p < 0.05 & r$forest$Subgroup != "Overall", , drop = FALSE]
    if (nrow(sig_sub) > 0) {
      forest_summary <- sprintf("亚组分析提示 %s 等人群的关联更明显。", paste(charls_group_label(sig_sub$Subgroup[seq_len(min(3, nrow(sig_sub)))]), collapse = "、"))
    } else {
      forest_summary <- "亚组结果未发现特别稳定的效应修饰信号。"
    }
  }

  title <- sprintf("%s 与中国中老年人群 %s 的纵向关联：基于 CHARLS %d–%d 年数据", exp_label, out_label, r$start_year, r$end_year)

  abstract <- c(
    sprintf("目的：基于 CHARLS %d–%d 年数据，分析基线「%s」与随访「%s」之间的纵向关联。", r$start_year, r$end_year, exp_label, out_label),
    sprintf("方法：纳入年龄 ≥%d 岁且暴露、结局信息完整的 %s 名受访者。以基线暴露分组，以末次随访结局为主要结局，采用逐步校正 Logistic 回归，并按性别、城乡和教育水平进行亚组分析。", r$min_age, format(r$respondent_n, big.mark = ",")),
    sprintf("结果：%s %s", model_text, smd_note),
    sprintf("结论：本研究提示「%s」与「%s」存在值得关注的纵向关联。由于 CHARLS 为观察性数据，结果应解释为关联证据，仍需进一步因果研究验证。", exp_label, out_label)
  )

  methods <- c(
    sprintf("数据来源于 CHARLS %d–%d 年调查。研究对象为年龄 ≥%d 岁、具有有效 ID、基线暴露和随访结局完整的社区中老年人。", r$start_year, r$end_year, r$min_age),
    sprintf("暴露变量为「%s」，结局变量为「%s」。二分类暴露按有无分组；连续暴露按上四分位数划分高/低水平。", exp_label, out_label),
    "统计分析采用逐步校正 Logistic 回归：模型1未调整，模型2调整年龄和性别，模型3进一步调整教育水平和城乡分布。报告 OR、95%CI 和 p 值。"
  )

  results <- c(
    sprintf("共纳入 %s 名受访者、%s 条波次记录。基线表用于描述两组起点差异，SMD 用于判断协变量平衡。%s", format(r$respondent_n, big.mark = ","), format(r$records_n, big.mark = ","), smd_note),
    sprintf("主分析显示：%s", or_body),
    sprintf("趋势图用于展示 %d–%d 年不同暴露组的结局变化；森林图用于观察不同人群中的结果一致性。%s", r$start_year, r$end_year, forest_summary)
  )

  discussion <- c(
    sprintf("主要发现是：基线「%s」与随访「%s」之间存在可量化的纵向关联，核心判断应以完全调整模型为准。", exp_label, out_label),
    sprintf("解释结果时需要同时看三点：第一，OR 的方向和置信区间；第二，基线差异和 SMD 是否提示混杂；第三，亚组结果是否只是探索性信号。%s", forest_summary),
    "研究局限包括观察性设计不能证明因果、自报变量可能存在测量误差、失访可能带来选择偏倚，以及未测量混杂仍可能存在。"
  )

  list(
    title = title,
    abstract = abstract,
    methods = methods,
    results = results,
    discussion = discussion,
    limitations = c(
      "观察性纵向设计，关联不等于因果。",
      "暴露与结局多为自报数据，存在测量偏倚可能。",
      "失访可能导致选择偏倚。",
      "无法排除未测量混杂的影响。",
      "部分亚组样本量有限，效应估计精度不足。"
    )
  )
}

charls_submission_checklist <- function() {
  data.frame(
    类别 = c("数据", "数据", "数据", "方法", "方法", "方法", "结果", "结果", "结果", "图表", "图表", "伦理"),
    核对项 = c("数据版本与下载日期", "波次与样本量", "权重使用说明", "暴露与结局定义", "缺失处理", "统计模型与调整变量", "效应估计与95%CI", "亚组与敏感性分析", "P值与临床意义区分", "图注完整", "表注与缩写说明", "公开数据声明"),
    状态 = "待核对",
    stringsAsFactors = FALSE
  )
}

cleaning_report_lines <- function(result) {
  r <- result
  c(
    "CHARLS 数据清洗报告",
    "============================",
    "生成时间：分析完成时",
    "",
    sprintf("原始记录数：%s", format(r$raw_n, big.mark = ",")),
    sprintf("标准化后记录数：%s", format(r$records_n, big.mark = ",")),
    sprintf("受访者人数：%s", format(r$respondent_n, big.mark = ",")),
    sprintf("年份范围：%d–%d", r$start_year, r$end_year),
    sprintf("年龄下限：≥%d 岁", r$min_age),
    sprintf("暴露：%s → 结局：%s", r$exposure_label, r$outcome_label),
    "",
    "清洗步骤：",
    "1. 字段标准化与衍生（多病共存、ADL/IADL、短睡眠、低认知等）",
    "2. 年龄与年份筛选",
    "3. 暴露与结局完整案例保留",
    "4. 基线-末次随访配对构建",
    "",
    "字段完整率见「数据质控」标签页诊断表。"
  )
}

analysis_report_lines <- function(result) {
  r <- result
  c(
    "CHARLS 分析报告",
    "============================",
    sprintf("研究问题：%s → %s", r$exposure_label, r$outcome_label),
    sprintf("样本：%s 名受访者，%d 条记录，%d–%d 波", format(r$respondent_n, big.mark = ","), r$records_n, r$start_year, r$end_year),
    "",
    "基线表（基线特征）：见数据质控。",
    "",
    "模型阶梯（OR, 95% CI）：",
    if (nrow(r$model) > 0) paste(sprintf("  %s: %s (p=%s)", r$model$Model, r$model$label, sapply(r$model$p, fmt_p)), collapse = "\n") else "  模型不可估计",
    "",
    "亚组森林：",
    if (nrow(r$forest) > 0) paste(sprintf("  %s (N=%d): %s", r$forest$Subgroup, r$forest$N, r$forest$label), collapse = "\n") else "  亚组样本不足",
    "",
    sprintf("结论：%s", r$conclusions),
    "",
    "局限：观察性设计，关联非因果；自报偏倚与失访需讨论。"
  )
}

manuscript_text_lines <- function(result) {
  p <- result$paper
  c(
    result$paper$title,
    "============================",
    "",
    "【摘要】",
    paste(p$abstract, collapse = "\n\n"),
    "",
    "【方法】",
    paste(p$methods, collapse = "\n\n"),
    "",
    "【结果】",
    paste(p$results, collapse = "\n\n"),
    "",
    "【讨论】",
    paste(p$discussion, collapse = "\n\n"),
    "",
    "【局限性】",
    paste(p$limitations, collapse = "\n")
  )
}
