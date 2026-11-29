# Step 12. Companion workbook: one workbook of the aggregate tables behind the exhibits (outputs/tables_dental_jkn_en.xlsx), one sheet for each table.
# Reads the list A (R/01_bundle.R); writes the workbook.
write_workbook <- function() {
  if (requireNamespace("writexl", quietly = TRUE)) {
    writexl::write_xlsx(list(
      INDEX = data.frame(Sheet = c("cohort", "prev_year", "util_year", "cond_mix", "cond_year", "cond_age", "fktp_dx", "fkrtl_dx", "extraction", "cost_year", "cost_age", "cbg", "served_prov", "equity_seg", "equity_urban", "bench"),
                         Description = c("Cohort flow", "Served per year", "Visits per year", "Condition spectrum", "Conditions per year", "Conditions per age", "FKTP dx", "FKRTL dx", "Surgery proxy", "Cost per year", "Cost per age", "INA-CBG", "Rate per province", "Equity segment", "Equity city/district", "Benchmark")),
      cohort = as.data.frame(A$cohort_flow), prev_year = as.data.frame(A$prev_year), util_year = as.data.frame(A$util_year),
      cond_mix = as.data.frame(A$cond_mix), cond_year = as.data.frame(A$cond_year), cond_age = as.data.frame(A$cond_age),
      fktp_dx = as.data.frame(A$fktp_dx_top), fkrtl_dx = as.data.frame(A$fkrtl_dx_top), extraction = as.data.frame(A$extraction_year),
      cost_year = as.data.frame(A$cost_year), cost_age = as.data.frame(A$cost_age), cbg = as.data.frame(A$cbg_top),
      served_prov = as.data.frame(A$served_rate_prov), equity_seg = as.data.frame(A$equity_segment),
      equity_urban = as.data.frame(A$equity_urban_rate), bench = as.data.frame(A$bench_gap)),
      file.path("outputs", "tables_dental_jkn_en.xlsx"))
  }
  invisible(NULL)
}
