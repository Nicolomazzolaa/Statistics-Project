# ============================================================
# Age-adjusted mortality (INDIRECT standardisation), by province and cause
# Output: prov_tasso_indiretto.csv  and  prov_over65.csv
# ------------------------------------------------------------
# Files needed in the working folder (rename yours if needed):
#   1. dati_per_analisi_gini.csv     your merged file (observed deaths per province x cause)
#   2. POSAS_2023_it_Province.csv    population by single year of age, per province
#   3. causa_eta_italia.csv          ISTAT "Causa ed eta" file with ITALY (REF_AREA = ITTOT), year 2023
#                                    (NOT the one for 2024 / macro-areas)
# ============================================================

rm(list = ls())
getwd()

# ---------- 0. Helper: make province names comparable ----------
# lower case, remove accents, remove everything that is not a letter
norm <- function(x) {
  x <- tolower(x)
  x <- chartr("\u00e0\u00e8\u00e9\u00ec\u00f2\u00f9", "aeeiou", x)
  gsub("[^a-z]", "", x)
}
# function that turns all names into a standard form

# ---------- 1. Observed deaths (from your own file) ----------
dati <- read.csv("dati_per_analisi_gini.csv", check.names = FALSE)
col_causa <- grep("causa", names(dati), value = TRUE)[1]
col_prov  <- "territorio"

# short name for each of the 8 causes + the ISTAT code used in the age file
cause <- data.frame(
  codice = c("1", "2", "5", "6", "7", "8", "17", "20"),
  breve  = c("Infettive", "Tumori", "Psichici", "Nervoso",
             "Circolatorio", "Respiratorio", "Cause esterne", "Covid"),
  lunga  = c("Alcune malattie infettive e parassitarie", "Tumori",
             "Disturbi psichici e comportamentali",
             "Malattie del sistema nervoso e degli organi di senso",
             "Malattie del sistema circolatorio",
             "Malattie del sistema respiratorio",
             "Cause esterne di traumatismo e avvelenamento", "Covid-19"),
  stringsAsFactors = FALSE)

dati$breve <- cause$breve[match(dati[[col_causa]], cause$lunga)] #adding the short name of the cause to the total table
stopifnot(!any(is.na(dati$breve)))            # every row must be one of the 8 causes
dati$key <- norm(dati[[col_prov]]) #adding the normalised name of the province

# matrix: provinces (rows) x causes (columns) with observed deaths
O <- tapply(dati$Decessi, list(dati$key, dati$breve), sum)
O <- O[, cause$breve]                          # fix the column order
stopifnot(nrow(O) == 107, !anyNA(O))

# ---------- 2. Population by single year of age (POSAS) ----------
pos <- read.csv("POSAS_2023_it_Province.csv", sep = ";", skip = 1, check.names = FALSE,
                encoding = "UTF-8", stringsAsFactors = FALSE)
names(pos)[1:3] <- c("cod", "prov", "eta")     # by position: safe with the BOM / accents
pos$tot <- pos[[ncol(pos)]]                    # last column = "Totale" (both sexes)
pos <- pos[pos$eta != 999, ]                   # 999 = total row, remove it

pos$key <- norm(pos$prov)
pos$key[pos$key == "bolzanobozen"] <- "bolzanonabozen"                    # name differs in your file
pos$key[pos$key == "valledaostavalleedaoste"] <- "valledaosta"
if (!all(rownames(O) %in% pos$key)) {
  print(setdiff(rownames(O), pos$key))
  stop("Some province names do not match: add an alias above")
}
pos <- pos[pos$key %in% rownames(O), ]

# 5-year age classes, in the same format as the ISTAT death file
classe <- function(e) {
  ifelse(e == 0, "Y0",
         ifelse(e <= 4, "Y1-4",
                ifelse(e >= 95, "Y_GE95",
                       paste0("Y", (e %/% 5) * 5, "-", (e %/% 5) * 5 + 4))))
}
pos$classe <- classe(pos$eta)
et <- c("Y0", "Y1-4", paste0("Y", seq(5, 90, 5), "-", seq(9, 94, 5)), "Y_GE95")  # 21 classes
P  <- tapply(pos$tot, list(pos$key, pos$classe), sum)
P  <- P[rownames(O), et]                       # same province order as O
stopifnot(!anyNA(P))

# ---------- 3. Italian deaths by cause and age (ISTAT file) ----------
txt <- readLines("causa_eta_italia.csv", encoding = "UTF-8", warn = FALSE)
txt <- gsub("\"'", "\u2019", txt, fixed = TRUE)    # ISTAT writes apostrophes in a odd way: fix
et_df <- read.csv(text = txt, quote = "'", colClasses = "character", check.names = FALSE)
stopifnot(all(et_df$REF_AREA == "ITTOT"), all(et_df$TIME_PERIOD == "2023"), all(et_df$SEX == "9"))
et_df$n <- as.numeric(et_df$Osservazione)
et_df <- et_df[et_df$UNDERLY_DEATH_EUSL %in% cause$codice & et_df$AGE %in% et, ]
D <- tapply(et_df$n, list(et_df$UNDERLY_DEATH_EUSL, et_df$AGE), sum)
D <- D[cause$codice, et]
D[is.na(D)] <- 0                               # a missing cell = no deaths in that class

# ---------- 4. National death rate for each cause and age class ----------
Pit <- colSums(P)                              # Italian population in each age class
Rn  <- sweep(D, 2, Pit, "/")                   # causes x ages : deaths per person

# ---------- 5. Expected deaths: province population x national rate ----------
E <- P %*% t(Rn)                               # provinces x causes
# tiny calibration so that, in Italy, expected = observed (files differ by ~0-2%)
E <- sweep(E, 2, colSums(O) / colSums(E), "*")

# ---------- 6. SMR and age-adjusted rate ----------
SMR       <- O / E                             # observed / expected
tasso_naz <- colSums(O) / sum(P) * 10000       # national crude rate per 10,000
IS        <- sweep(SMR, 2, tasso_naz, "*")     # age-adjusted rate per 10,000

# ---------- 7. Save with the province names written as in YOUR dataset ----------
nomi <- dati[[col_prov]][match(rownames(IS), dati$key)]
out  <- data.frame(territorio = nomi, IS, check.names = FALSE)
colnames(out)[-1] <- cause$breve
write.csv(out, "prov_tasso_indiretto.csv", row.names = FALSE)

# Bonus: share of residents aged 65+ and 75+ (age control used in the regression)
tot_p <- tapply(pos$tot, pos$key, sum)[rownames(O)]
q65   <- tapply(ifelse(pos$eta >= 65, pos$tot, 0), pos$key, sum)[rownames(O)] / tot_p * 100
q75   <- tapply(ifelse(pos$eta >= 75, pos$tot, 0), pos$key, sum)[rownames(O)] / tot_p * 100
write.csv(data.frame(territorio = nomi, popolazione = as.numeric(tot_p),
                     quota65 = as.numeric(q65), quota75 = as.numeric(q75)),
          "prov_over65.csv", row.names = FALSE)

print(head(out, 5), digits = 4)
print(round(tasso_naz, 2))

# ---------- 8. (ADDED) Table with the SMR, observed and expected deaths ----------
# SMR = observed / expected (1 = as expected for the age structure of the province)
smr_out <- data.frame(territorio = nomi, SMR, check.names = FALSE)
colnames(smr_out)[-1] <- cause$breve
write.csv(smr_out, "prov_SMR.csv", row.names = FALSE)

# optional: observed and expected deaths (needed only for the Poisson test of Part D)
oss <- data.frame(territorio = nomi, O, check.names = FALSE); colnames(oss)[-1] <- cause$breve
att <- data.frame(territorio = nomi, E, check.names = FALSE); colnames(att)[-1] <- cause$breve
write.csv(oss, "prov_osservate.csv", row.names = FALSE)
write.csv(att, "prov_attese.csv",     row.names = FALSE)
print(head(smr_out, 5), digits = 3)