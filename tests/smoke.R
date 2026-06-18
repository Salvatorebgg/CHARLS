source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

example <- make_example_charls(900)
stopifnot(nrow(example) == 4500)
std <- standardize_charls_data(example)
stopifnot(all(c("id", "wave", "year", "age", "sex", "multimorbidity", "depressive_symptoms") %in% names(std)))
stopifnot(nrow(charls_download_manifest()) >= 8)
stopifnot(nrow(charls_field_summary(std)) >= 8)

result <- analyze_charls(
  std,
  exposure = "multimorbidity",
  outcome = "depressive_symptoms",
  min_age = 45
)

stopifnot(result$respondent_n > 500)
stopifnot(nrow(result$table1) >= 2)
stopifnot(nrow(result$model) >= 1)
stopifnot(nrow(result$flow) == 5)
stopifnot(nrow(result$trajectory) >= 6)
stopifnot(nrow(result$health_profile) >= 10)
stopifnot(nrow(result$retention) >= 6)
stopifnot(nrow(result$baseline_profile) >= 12)
stopifnot(nrow(result$age_gradient) >= 4)
stopifnot(nrow(result$correlation) >= 9)

# Test all 10 plot functions return ggplot objects
for (nm in names(charls_plot_registry())) {
  fn <- charls_plot_registry()[[nm]]$fn
  p <- fn(result)
  stopifnot(inherits(p, "ggplot"))
  cat("  Plot OK:", nm, "\n")
}

# Test PNG export
tmp <- tempfile(fileext = ".png")
save_charls_plot(plot_trajectory(result), tmp, width = 10, height = 7, dpi = 120)
stopifnot(file.exists(tmp), file.info(tmp)$size > 1000)

tmp2 <- tempfile(fileext = ".png")
save_charls_plot(plot_model_forest(result), tmp2, width = 10, height = 7, dpi = 120)
stopifnot(file.exists(tmp2), file.info(tmp2)$size > 1000)

tmp3 <- tempfile(fileext = ".png")
save_charls_plot(plot_heatmap(result), tmp3, width = 10, height = 7, dpi = 120)
stopifnot(file.exists(tmp3), file.info(tmp3)$size > 1000)

tmp4 <- tempfile(fileext = ".svg")
save_charls_plot(plot_retention(result), tmp4, width = 12, height = 7, dpi = 120)
stopifnot(file.exists(tmp4), file.info(tmp4)$size > 1000)

# Test pre-render of all plots to a directory
pre_dir <- file.path(tempdir(), "charls_smoke_plots")
unlink(pre_dir, recursive = TRUE)
pre <- render_charls_plots(result, pre_dir, dpi = 120)
stopifnot(length(pre) == 16)
stopifnot(all(!is.na(unlist(pre))))
for (nm in names(pre)) {
  fp <- file.path(pre_dir, pre[[nm]])
  stopifnot(file.exists(fp), file.info(fp)$size > 1000)
}
cat("  Pre-render OK:", length(pre), "plots\n")

message("CHARLS smoke test passed.")
