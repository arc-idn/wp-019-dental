## R/04_visits_by_diagnosis.R: which diagnoses go with each number of visits (Tables B.5 and B.6), from the claim rows in data/dental_claim_rows.rds.
## Reviewer question (comment of 16 July 2026): which diagnoses appear in each visit-count category, which bring patients back most often,
## which are finished in a few visits and which leave patients not returning.
## Reads:  data/dental_claim_rows.rds (written by R/00_extract.R), the bundle object A$visits_per_pt (Table B.4) for the check.
## Adds to A (only when the rows are present): visits_dx = list(patients, profile, composition, sens_from).
## Definitions, the same as Table B.4: a visit is one claim row (one hospital claim, or one primary-care visit); a patient's number of visits is the
## count of that patient's rows over 2015-2024; categories 1, 2, 3, 4-5 and 6+. The patient's diagnosis group is the group of the FIRST recorded
## dental code in a main diagnosis field (hospital FKL15A, or FKL16/17A/18 when FKL15A is empty, as in the engine; primary care FKP14A/FKP15);
## a patient whose only dental code sits in the hospital secondary-diagnosis field (SDX) is a group of its own. Shares are weighted (PSTV15).
DENT_RE <- "^K0[0-9]|^K1[0-4]"
VISIT_LEVELS <- c("1", "2", "3", "4-5", "6+")
DX_GROUP <- function(code) {                  # ICD-10 three-character code -> diagnosis group shown in the tables
  g <- rep("Other oral diseases (K09-K11, K13-K14)", length(code))
  g[code == "K00"] <- "Developmental and eruption disorders (K00)"
  g[code == "K01"] <- "Embedded and impacted teeth (K01)"
  g[code == "K02"] <- "Dental caries (K02)"
  g[code == "K03"] <- "Other diseases of hard tissues of teeth (K03)"
  g[code == "K04"] <- "Pulpitis and periapical disease (K04)"
  g[code == "K05"] <- "Gingivitis and periodontal disease (K05)"
  g[code %in% c("K06", "K07", "K08")] <- "Other gingival, dentofacial and tooth disorders (K06-K08)"
  g[code == "K12"] <- "Stomatitis and related lesions (K12)"
  g
}
SDX_GROUP <- "Dental code in a secondary diagnosis only (hospital)"

# rows: list(fkrtl, fktp) as written by R/00_extract.R. check = TRUE stops unless the visit counts equal Table B.4 of the bundle.
visits_by_dx <- function(rows, expected = NULL, check = TRUE) {
  d3 <- function(x) { x <- toupper(substr(trimws(as.character(x)), 1, 3)); x[x == ""] <- NA_character_; x }
  isd <- function(x) !is.na(x) & grepl(DENT_RE, x)
  h <- rows$fkrtl
  h$a <- d3(h$FKL15A); h$b <- d3(h$FKL16); h$c <- d3(h$FKL17A); h$d <- d3(h$FKL18)
  # the engine's rule: the code of the visit is FKL15A when it is filled, else the first dental code among FKL16, FKL17A, FKL18
  h$code <- ifelse(!is.na(h$a), h$a, ifelse(isd(h$b), h$b, ifelse(isd(h$c), h$c, ifelse(isd(h$d), h$d, h$b))))
  h$prim <- isd(h$a) | (is.na(h$a) & (isd(h$b) | isd(h$c) | isd(h$d)))
  h$when <- as.Date(substr(h$FKL03, 1, 10), tryFormats = c("%Y-%m-%d", "%Y/%m/%d", "%d-%m-%Y", "%d/%m/%Y"), optional = TRUE)
  h$src <- "FKRTL"
  p <- rows$fktp
  p$code <- d3(p$dx); p$prim <- TRUE
  p$when <- as.Date(substr(p$date_kap, 1, 10), tryFormats = c("%Y-%m-%d", "%Y/%m/%d", "%d-%m-%Y", "%d/%m/%Y"), optional = TRUE)
  p$src <- "FKTP"
  cols <- c("pid", "yr", "PSTV15", "code", "prim", "when", "src")
  v <- rbind(h[, cols], p[, cols])
  miss <- is.na(v$when)                                                       # a missing date falls back to mid-year
  if (any(miss)) v$when[miss] <- as.Date(paste0(v$yr[miss], "-07-01"))
  v$PSTV15 <- as.numeric(v$PSTV15)
  v <- v[order(v$pid, v$when, v$code), ]
  # one row per patient: weight (max, as the engine), number of visits, first dental code in a main diagnosis field, first year seen
  v$main <- ifelse(v$prim & isd(v$code), v$code, NA_character_)
  pt <- v |> dplyr::group_by(pid) |>
    dplyr::summarise(w = max(PSTV15), nv = dplyr::n(), first_year = min(yr), first_main = main[!is.na(main)][1], .groups = "drop") |>
    as.data.frame()
  pt$group <- ifelse(is.na(pt$first_main), SDX_GROUP, DX_GROUP(pt$first_main))
  pt$visits <- cut(pt$nv, c(0, 1, 2, 3, 5, Inf), labels = VISIT_LEVELS)
  if (check && !is.null(expected)) {                       # the visit categories must be Table B.4
    got <- as.numeric(table(pt$visits)[VISIT_LEVELS]); want <- expected$raw[match(VISIT_LEVELS, as.character(expected$nv_cat))]
    if (!isTRUE(all(got == want))) stop("Visit categories differ from Table B.4: ", toString(got), " versus ", toString(want))
    gotw <- as.numeric(tapply(pt$w, pt$visits, sum)[VISIT_LEVELS]); wantw <- expected$wt[match(VISIT_LEVELS, as.character(expected$nv_cat))]
    if (!isTRUE(all(abs(gotw - wantw) <= 0.5 * 5 + 1))) stop("Weighted visit categories differ from Table B.4")
  }
  wtab <- tapply(pt$w, list(pt$group, pt$visits), sum); wtab[is.na(wtab)] <- 0
  ntab <- table(pt$group, pt$visits)
  grp_n <- rowSums(ntab)
  prof <- data.frame(group = rownames(wtab), patients_wt = rowSums(wtab), patients_n = grp_n[rownames(wtab)], stringsAsFactors = FALSE)
  for (l in VISIT_LEVELS) prof[[l]] <- 100 * wtab[, l] / rowSums(wtab)
  mv <- vapply(split(pt, pt$group), function(g) sum(g$w * g$nv) / sum(g$w), numeric(1))
  prof$mean_visits <- mv[prof$group]
  early <- pt[pt$first_year <= 2021, ]                      # seen first in 2015-2021: at least three calendar years to return
  e1 <- vapply(split(early, early$group), function(g) 100 * sum(g$w[g$nv == 1]) / sum(g$w), numeric(1))
  prof$one_visit_early <- e1[prof$group]
  prof <- prof[order(-prof[["1"]]), ]
  comp <- data.frame(group = rownames(wtab), stringsAsFactors = FALSE)
  for (l in VISIT_LEVELS) comp[[l]] <- 100 * wtab[, l] / sum(wtab[, l])
  comp <- comp[match(prof$group, comp$group), ]
  list(patients = pt, profile = prof, composition = comp, n_patients = nrow(pt), n_rows = nrow(v))
}

ROWS_FILE <- "data/dental_claim_rows.rds"
HAS_ROWS <- file.exists(ROWS_FILE)
if (HAS_ROWS) {
  A$visits_dx <- visits_by_dx(readRDS(ROWS_FILE), expected = A$visits_per_pt)
}
