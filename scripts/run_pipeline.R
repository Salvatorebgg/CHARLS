args <- commandArgs(trailingOnly = TRUE)
input <- if (length(args) >= 1) args[[1]] else ""
out_dir <- if (length(args) >= 2) args[[2]] else "outputs"

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
charls <- if (nzchar(input)) read_charls_file(input) else make_example_charls()
result <- analyze_charls(charls, exposure = "multimorbidity", outcome = "depressive_symptoms", min_age = 45)

write_csv_excel(result$clean$analysis, file.path(out_dir, "charls_clean_analysis_ready.csv"))
write_csv_excel(result$table1, file.path(out_dir, "charls_table1.csv"))
write_csv_excel(result$model_table, file.path(out_dir, "charls_model_ladder.csv"))
write_csv_excel(result$forest, file.path(out_dir, "charls_subgroup_forest_table.csv"))
writeLines(analysis_report_lines(result), file.path(out_dir, "charls_analysis_report.txt"), useBytes = TRUE)
writeLines(manuscript_text_lines(result), file.path(out_dir, "charls_manuscript_draft.txt"), useBytes = TRUE)

open_plot_device(file.path(out_dir, "figure_cohort_flow.png"), width = 3600, height = 2500, res = 360)
draw_charls_flow_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_trajectory.png"), width = 3900, height = 2500, res = 360)
draw_trajectory_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_cohort_retention.png"), width = 4300, height = 2500, res = 360)
draw_retention_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_baseline_clinical_profile.png"), width = 3700, height = 2900, res = 360)
draw_baseline_profile_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_model_ladder.png"), width = 3700, height = 2400, res = 360)
draw_model_ladder_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_transition.png"), width = 3700, height = 2400, res = 360)
draw_transition_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_health_domain_matrix.png"), width = 3900, height = 2500, res = 360)
draw_health_profile_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_age_risk_gradient.png"), width = 3700, height = 2300, res = 360)
draw_age_gradient_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_health_domain_correlation.png"), width = 3800, height = 3300, res = 360)
draw_health_correlation_plot(result)
dev.off()

open_plot_device(file.path(out_dir, "figure_subgroup_forest.png"), width = 3700, height = 2600, res = 360)
draw_forest_plot(result)
dev.off()

message("CHARLS pipeline finished: ", normalizePath(out_dir, winslash = "/", mustWork = TRUE))
