## R/05_classification_check.R: which rule for the hospital admission diagnosis reproduces the 3 July 2026 edition? (run by hand once the rows exist; the report does not source it)
## The live bundle of 5 October 2026 (07:00) gives the same 384,256 patients and 80,264 hospital patients as the 3 July edition, but splits them differently into
## "dental in the admission diagnosis" (70,012 printed) and "dental only in a secondary diagnosis" (10,252 printed; the bundle has 68,363 and 11,901), and counts
## 197,013 pulpitis/periapical (K04) patients (the bundle 196,493). This script classifies the hospital rows under two rules and prints both against the printed values.
##   rule "engine":  code = FKL15A when it is filled, else the first dental code in FKL16, FKL17A, FKL18 (R/sql_engine/engine_dental.R, 5 Oct 2026);
##                   admission diagnosis = FKL15A dental, or FKL15A empty and FKL16/17A/18 dental.
##   rule "any":     code = the first dental code among FKL15A, FKL16, FKL17A, FKL18, whichever field holds it;
##                   admission diagnosis = a dental code in any of those four fields.
## It also prints the ten most frequent primary diagnoses of the claims of patients with dental only in a secondary diagnosis (printed Table L0.4: Z09 4,212, Z01 1,069,
## S02 853, R50 809, Z03 726 claims) under each rule, because that table and Table D.2 are the two exhibits the 07:04 bundle of 5 October 2026 still does not reproduce.
## Reads:  data/dental_claim_rows.rds (written by R/00_extract.R). Writes: outputs/classification_check.csv and prints the comparison.
suppressPackageStartupMessages(library(dplyr))
DENT_RE <- "^K0[0-9]|^K1[0-4]"
rows <- readRDS("data/dental_claim_rows.rds")
d3 <- function(x) { x <- toupper(substr(trimws(as.character(x)), 1, 3)); x[x == ""] <- NA_character_; x }
isd <- function(x) !is.na(x) & grepl(DENT_RE, x)
h <- rows$fkrtl; h$a <- d3(h$FKL15A); h$b <- d3(h$FKL16); h$c <- d3(h$FKL17A); h$d <- d3(h$FKL18); h$w <- as.numeric(h$PSTV15)
first_dental <- ifelse(isd(h$a), h$a, ifelse(isd(h$b), h$b, ifelse(isd(h$c), h$c, ifelse(isd(h$d), h$d, NA_character_))))
h$code_engine <- ifelse(!is.na(h$a), h$a, ifelse(isd(h$b), h$b, ifelse(isd(h$c), h$c, ifelse(isd(h$d), h$d, h$b))))
h$prim_engine <- isd(h$a) | (is.na(h$a) & (isd(h$b) | isd(h$c) | isd(h$d)))
h$code_any <- first_dental
h$prim_any <- isd(h$a) | isd(h$b) | isd(h$c) | isd(h$d)
summarise_rule <- function(rule) {
  prim <- h[[paste0("prim_", rule)]]; code <- h[[paste0("code_", rule)]]
  p <- h |> mutate(prim = prim, k04 = !is.na(code) & grepl("^K04", code)) |> group_by(pid) |>
    summarise(w = max(w), prim = any(prim), k04 = any(k04), .groups = "drop")
  data.frame(rule = rule, primary_sample = sum(p$prim), secondary_only_sample = sum(!p$prim), primary_weighted = round(sum(p$w[p$prim])),
             secondary_only_weighted = round(sum(p$w[!p$prim])), k04_sample_hospital_only = sum(p$k04))
}
out <- rbind(summarise_rule("engine"), summarise_rule("any"))
printed <- data.frame(rule = "printed 3 July 2026", primary_sample = 70012, secondary_only_sample = 10252, primary_weighted = 5266604,
                      secondary_only_weighted = 808736, k04_sample_hospital_only = NA)
out <- rbind(out, printed)
print(out, row.names = FALSE)
sdx_mix <- function(rule) {
  prim <- h[[paste0("prim_", rule)]]; code <- h[[paste0("code_", rule)]]
  has <- tapply(prim, h$pid, any)
  head(sort(table(code[!prim & !has[h$pid] & !is.na(code) & code != ""]), decreasing = TRUE), 10)
}
for (rule in c("engine", "any")) { cat("\nTop codes among claims of patients with dental only in a secondary diagnosis, rule", rule, "\n"); print(sdx_mix(rule)) }
dir.create("outputs", showWarnings = FALSE)
write.csv(out, "outputs/classification_check.csv", row.names = FALSE)
message("The rule whose primary and secondary counts equal the printed row is the one the 3 July run used. K04 is shown for the hospital rows only (the printed 197,013 also counts primary-care patients).")
