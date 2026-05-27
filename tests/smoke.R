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

stopifnot(result$clean$respondent_n > 500)
stopifnot(nrow(result$table1) >= 2)
stopifnot(nrow(result$model_table) >= 1)
stopifnot(nrow(result$flow) == 5)
stopifnot(nrow(result$trajectory) >= 6)
stopifnot(nrow(result$health_profile) >= 10)
stopifnot(nrow(result$retention) >= 6)
stopifnot(nrow(result$baseline_profile) >= 12)
stopifnot(nrow(result$age_gradient) >= 4)
stopifnot(nrow(result$health_correlation) >= 9)
stopifnot(length(result$paper$methods) >= 3)

tmp <- tempfile(fileext = ".png")
open_plot_device(tmp, width = 1200, height = 800, res = 120)
draw_trajectory_plot(result, preview = TRUE)
dev.off()
stopifnot(file.exists(tmp), file.info(tmp)$size > 1000)

tmp2 <- tempfile(fileext = ".png")
open_plot_device(tmp2, width = 1400, height = 900, res = 120)
draw_model_ladder_plot(result, preview = TRUE)
dev.off()
stopifnot(file.exists(tmp2), file.info(tmp2)$size > 1000)

tmp3 <- tempfile(fileext = ".png")
open_plot_device(tmp3, width = 1400, height = 900, res = 120)
draw_health_profile_plot(result, preview = TRUE)
dev.off()
stopifnot(file.exists(tmp3), file.info(tmp3)$size > 1000)

tmp4 <- tempfile(fileext = ".png")
open_plot_device(tmp4, width = 1500, height = 900, res = 120)
draw_retention_plot(result, preview = TRUE)
dev.off()
stopifnot(file.exists(tmp4), file.info(tmp4)$size > 1000)

tmp5 <- tempfile(fileext = ".png")
open_plot_device(tmp5, width = 1300, height = 1000, res = 120)
draw_baseline_profile_plot(result, preview = TRUE)
dev.off()
stopifnot(file.exists(tmp5), file.info(tmp5)$size > 1000)

tmp6 <- tempfile(fileext = ".png")
open_plot_device(tmp6, width = 1200, height = 800, res = 120)
draw_age_gradient_plot(result, preview = TRUE)
dev.off()
stopifnot(file.exists(tmp6), file.info(tmp6)$size > 1000)

tmp7 <- tempfile(fileext = ".png")
open_plot_device(tmp7, width = 1200, height = 1000, res = 120)
draw_health_correlation_plot(result, preview = TRUE)
dev.off()
stopifnot(file.exists(tmp7), file.info(tmp7)$size > 1000)

message("CHARLS smoke test passed.")
