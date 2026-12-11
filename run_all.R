# Run from the repository root: Rscript run_all.R
scripts <- c("00_download", "02_model", "03_chart", "04_clean", "05_demand", "07_interactions",
             "08_chart_passthrough", "10_zones", "11_chart_linkage", "12_chart_relationships", "13_dummy_test",
             "15_retail_download", "21_change_2019", "22_change_2019_sources", "23_change_charts")
for (s in scripts) {
  message("== ", s)
  if (system2("Rscript", file.path("R", paste0(s, ".R")), stdout = FALSE) != 0) stop(s, " failed")
}
