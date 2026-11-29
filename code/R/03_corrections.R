## R/03_corrections.R: edition 3 changes that are not in the 3 July objects.
## (1) Cost figures name the amount they sum: FKL48, the verified amount (the engine already sums FKL48; FKL47 is the claimed amount and is not used).
## (2) The diagnoses by number of visits (Tables B.5 and B.6, reviewer comment of 16 July 2026) are computed from the claim rows when
##     data/dental_claim_rows.rds is present (R/00_extract.R writes it; it needs the database).
## Reads:  CAP (R/01_bundle.R), data/dental_claim_rows.rds (optional). Adds: CAPC, HAS_ROWS and, when the rows exist, A$visits_dx.
CAPC <- paste0(CAP, " | cost = verified amount (FKL48)")
source("R/04_visits_by_diagnosis.R")
