rm(list = ls())

getwd()

dati <- read.csv("dati_per_analisi_gini.csv", check.names = FALSE)
totale <- read.csv("province_tasso_standardizzato_totale.csv")

#one row per province, keeping region and gini 
prov <- unique(dati[, c("territorio", "regione", "gini_regionale", "pil_pro_capite")])

#add the all-causes mortality (crude and standardised)
prov <- merge(prov, totale, by = "territorio")

nrow(prov)
sum(is.na(prov$tasso_std_totale))

cor.test(prov$pil_pro_capite, prov$tasso_grezzo_totale, method = "spearman", exact = FALSE)
cor.test(prov$pil_pro_capite, prov$tasso_std_totale, method = "spearman", exact = FALSE)

