## R/01_bundle.R: reads the aggregate bundle written by the SQL engine (R/sql_engine/engine_dental.R, 5 October 2026 run),
## repairs integer64 counts, defines the English display labels, the chart palette, helpers, and then runs the two scripts below.
## Reads:  dental_jkn_aggregates.rds (analysis/, stays at this path: the supply-side report NCD-F-03 and the manuscript read it), data/icd3_label.csv.
## Writes: nothing here; R/04_tables_out.R writes tables/*.csv (analysis/tables/ stays: the Oral Health Flagship NCD-F-05 reads it).
CODE <- "NCD-F-01"
BUNDLE <- "dental_jkn_aggregates.rds"
A <- readRDS(BUNDLE)
fix64 <- function(x){if(is.data.frame(x)){x[]<-lapply(x,function(c)if(inherits(c,"integer64"))as.numeric(c)else c);x}else if(is.list(x))lapply(x,fix64)else if(inherits(x,"integer64"))as.numeric(x)else x}; A <- fix64(A)
OUT_DIR <- "outputs"; if(!dir.exists(OUT_DIR)) dir.create(OUT_DIR); TBL <- "tables"; if(!dir.exists(TBL)) dir.create(TBL)
wcsv <- function(df, n){write.csv(df, file.path(TBL, paste0(n, ".csv")), row.names=FALSE); df}
ICDLAB <- tryCatch(read.csv("data/icd3_label.csv", stringsAsFactors=FALSE), error=function(e) data.frame(icd3=character(), disease=character()))

## ---- Centre palette by name (NCD = navy centre): lead, tint, gold accent and the fixed hues of the house palette (R/arc_style.R) ----
NAVY <- arc_palette(CODE, "lead"); BLUE <- arc_palette(CODE, "tint"); GOLD <- arc_palette(CODE, "accent")
TEAL <- ARC_FIX[["teal"]]; RUST <- ARC_FIX[["rust"]]; PURPLE <- ARC_FIX[["purple"]]; GREEN <- ARC_FIX[["green"]]
ORANGE <- ARC_FIX[["orange"]]; GREY <- ARC_FIX[["grey"]]
## the report's former colour names, now on the house palette (one place to change)
CORAL <- ORANGE; AMBER <- GOLD; INDIGO <- TEAL; PLUM <- PURPLE; SKY <- BLUE; ROSE <- RUST; SLATE <- GREY
## sequential ramp for gt data_color (light to centre colour)
SEQ <- c(arc_palette(CODE, "seq")[1], arc_palette(CODE, "seq")[6])
INK <- ARC_INK; NAVY2 <- ARC_INK
th <- function(b = 12) theme_arc(b)     # ARC chart theme: black x and y axes, no grid
gfmt <- function(g) gt_arc(g)           # ARC table style
## islands: distinct hues; keys are the English island names
## ===== EN display relabelling (bundle stores ID category strings; numbers untouched) =====
ISL_EN<-c("Jawa"="Java","Sumatera"="Sumatra","Sulawesi"="Sulawesi","Kalimantan"="Kalimantan","Bali-Nusra"="Bali-Nusa Tenggara","Maluku-Papua"="Maluku-Papua","Tidak diketahui"="Unknown")
isl_en<-function(x) ifelse(!is.na(ISL_EN[as.character(x)]),unname(ISL_EN[as.character(x)]),as.character(x))
ISL_COLS<-c("Java"=NAVY,"Sumatra"=CORAL,"Sulawesi"=INDIGO,"Kalimantan"=GREEN,"Bali-Nusa Tenggara"=AMBER,"Maluku-Papua"=PLUM,"Unknown"=SLATE)
## conditions: ordered clinical severity gets an ordered hue slice (early->late)
COND_COLS<-c("karies"=AMBER,"pulpa"=CORAL,"periodontal"=NAVY,"impaksi"=PLUM,"perkembangan"=SKY,"stomatitis"=GREEN,
  "Karies"=AMBER,"Pulpa"=CORAL,"Periodontal"=NAVY,"Impaksi"=PLUM,"Perkembangan"=SKY,"Stomatitis"=GREEN,
  "Caries"=AMBER,"Pulp"=CORAL,"Developmental"=SKY,"Impaction"=PLUM)
LVL_EN<-c("FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient")
LVL_COLS<-c("FKTP"=NAVY,"FKRTL Outpatient"=INDIGO,"FKRTL Inpatient"=CORAL,"FKTP (Primary)"=NAVY)
KLAB<-c(K00="Developmental & eruption disorders of teeth (K00)",K01="Embedded/impacted teeth (K01)",K02="Dental caries (K02)",
 K03="Other diseases of hard tissues of teeth (K03)",K04="Diseases of pulp & periapical tissues (K04)",K05="Gingivitis & periodontal disease (K05)",
 K06="Other disorders of gingiva/alveolar ridge (K06)",K07="Dentofacial anomalies/malocclusion (K07)",K08="Other disorders of teeth & supporting structures (K08)",
 K09="Cysts of oral region (K09)",K10="Other diseases of jaws (K10)",K11="Diseases of salivary glands (K11)",
 K12="Stomatitis & related lesions (K12)",K13="Diseases of lip & oral mucosa (K13)",K14="Diseases of tongue (K14)")
klab<-function(c) ifelse(!is.na(KLAB[c]),unname(KLAB[c]),c)
fmt<-function(x)formatC(round(as.numeric(x)),format="d",big.mark=",")
pc1<-function(x)paste0(formatC(x,format="f",digits=1),"%")
yrx<-function()scale_x_continuous(breaks=2015:2024,labels=function(x)paste0("'",substr(x,3,4)))
CAP<-"Source: BPJS Kesehatan Sample Data 2015-2024 | regular sample | ICD-10 K00-K14 | PSTV15-weighted (national projection of JKN members)"
SHORT<-function()label_number(scale_cut=cut_short_scale())
cf<-A$cohort_flow
COND_LAB<-c(karies="Caries (K02)",pulpa="Pulp/periapical (K04)",periodontal="Periodontal (K05)",impaksi="Impaction (K01)",perkembangan="Developmental (K00)",stomatitis="Stomatitis (K12)")
## condition spectrum strings stored in bundle (cond_mix$kondisi) -> EN
CONDMIX_EN<-c("Penyakit pulpa/periapikal (K04)"="Pulp/periapical disease (K04)","Karies gigi (K02)"="Dental caries (K02)",
 "Gingiva/periodontal (K05)"="Gingiva/periodontal (K05)","Gangguan perkembangan gigi (K00)"="Developmental tooth disorder (K00)",
 "Stomatitis (K12)"="Stomatitis (K12)","Gigi terbenam/impaksi (K01)"="Embedded/impacted teeth (K01)")
condmix_en<-function(x) ifelse(!is.na(CONDMIX_EN[as.character(x)]),unname(CONDMIX_EN[as.character(x)]),as.character(x))
## coverage groups, FKRTL setting, cost setting, segment, urban, dx-split EN maps
COV_EN<-c("FKTP saja"="FKTP only","FKTP + FKRTL"="FKTP + FKRTL","FKRTL saja"="FKRTL only")
SET_EN<-c("Rawat Jalan"="Outpatient","Rawat Inap"="Inpatient")
URB_EN<-c("Kabupaten"="District (kabupaten)","Kota"="City (kota)")
PBI_EN<-c("PBI (disubsidi)"="PBI (subsidised)","Non-PBI"="Non-PBI")
SEG_EN<-c("PPU"="PPU (salaried)","PBPU (Mandiri)"="PBPU (self-paying)","Bukan Pekerja"="Non-worker","PBI APBN"="PBI APBN","PBI APBD"="PBI APBD")
SDX_EN<-c("Gigi sebagai dx utama"="Dental as primary dx","Gigi hanya dx sekunder (SDX)"="Dental as secondary dx only (SDX)")

## ---- objects of the 3 July 2026 edition that the bundle lacks, and the edition 3 corrections ----
source("R/02_rebuilt_objects.R")
source("R/03_corrections.R")
