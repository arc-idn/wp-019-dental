# Step 7. House look of the exhibits: a chart has no title, subtitle or source line of its own (the caption in the text carries all three),
# the English labels of the segments and referrers that two exhibits need, and the source lines quoted in the captions. Reads R/01_bundle.R
# (palette, helpers, A) through the setup chunk; writes nothing by itself.

# ---- a chart has no title, subtitle or source line of its own: the caption in the text carries all three ----------------------------
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

# ---- English labels used by the referral and the equity exhibits (the bundle holds the engine's strings) ----------------------------
REF_EN <- c("Klinik Pratama" = "Primary clinic (Klinik Pratama)", "Puskesmas (FKTP)" = "Puskesmas (FKTP)", "Rumah Sakit" = "Hospital",
            "Dokter Umum/Praktik" = "GP/practice", "Klinik Utama" = "Specialist clinic", "Faskes lain" = "Other facility", "Tidak tercatat" = "Not recorded")
refen <- function(x) { o <- unname(REF_EN[as.character(x)]); ifelse(is.na(o), as.character(x), o) }
SEGEN <- c("Bukan Pekerja" = "Non-worker", "PBI APBN" = "PBI APBN", "PBI APBD" = "PBI APBD", "PBPU (Mandiri)" = "PBPU (self-paying)", "PPU" = "PPU (salaried)")
segen <- function(x) { o <- unname(SEGEN[as.character(x)]); ifelse(is.na(o), as.character(x), o) }
