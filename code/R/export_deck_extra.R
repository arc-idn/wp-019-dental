# Export aggregates that the deck needs but tables/ did not yet carry.
# Deterministic re-export from the analysis bundle; nothing is recomputed.
a <- readRDS("dental_jkn_aggregates.rds")
T <- "tables"
w <- function(x, f) write.csv(x, file.path(T, f), row.names = FALSE)
w(a$child_year,   "A6_child_year.csv")
w(a$top_kab,      "A7_top_kab.csv")
w(a$util_ageband, "A8_util_ageband.csv")
r <- readRDS("data/dental_jkn_geo_resfac_island.rds")
w(as.data.frame(r), "E2_resfac_island.csv")
cat("ok\n")
