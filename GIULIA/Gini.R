rm(list = ls())

setwd("C:/Users/giuli/OneDrive - Università degli Studi di Milano/Desktop/STATISTICS/STATISTICS PROJ/Statistics-Project")
getwd()
list.files()

closeAllConnections()

dati <- read.csv("DATI_PER_ANALISI.csv")
gini <- read.csv("Gini_index.csv")
names(gini)[1] <- "Regions"

head(dati)
str(dati)

head(gini)
str(gini)

gini$regione <- gini$Regions
gini$gini_regionale <- gini$Value

# The name of Valle d'Aosta has broken quote characters: we replace it
gini$regione[grepl("Aosta", gini$regione)] <- "Valle d'Aosta"

# Trentino-Alto Adige appears 3 times (the region + the 2 provinces, all with
# the same value). We keep the region only and remove the two province rows.
gini$regione[grepl("Trentino", gini$regione)] <- "Trentino-Alto Adige"
gini <- gini[!grepl("Provincia Autonoma", gini$regione), ]

# Keep only the two useful columns
gini <- gini[, c("regione", "gini_regionale")]

nrow(gini)      # must be 20 (the 20 Italian regions)

# ------------------------------------------------------------
# STEP 3 - BUILD THE PROVINCE -> REGION TABLE
# ------------------------------------------------------------
# For each region we list its provinces, written exactly as in the dataset
# (including "napoli" in lowercase and "Bolzano na Bozen").
regioni <- list(
  "Piemonte" = c("Alessandria", "Asti", "Biella", "Cuneo", "Novara", "Torino",
                 "Verbano-Cusio-Ossola", "Vercelli"),
  "Valle d'Aosta" = c("Valle d'Aosta"),
  "Liguria" = c("Genova", "Imperia", "La Spezia", "Savona"),
  "Lombardia" = c("Bergamo", "Brescia", "Como", "Cremona", "Lecco", "Lodi",
                  "Mantova", "Milano", "Monza e della Brianza", "Pavia",
                  "Sondrio", "Varese"),
  "Trentino-Alto Adige" = c("Bolzano na Bozen", "Trento"),
  "Veneto" = c("Belluno", "Padova", "Rovigo", "Treviso", "Venezia", "Verona",
               "Vicenza"),
  "Friuli-Venezia Giulia" = c("Gorizia", "Pordenone", "Trieste", "Udine"),
  "Emilia-Romagna" = c("Bologna", "Ferrara", "Forli - Cesena", "Modena",
                       "Parma", "Piacenza", "Ravenna", "Reggio nell'Emilia",
                       "Rimini"),
  "Toscana" = c("Arezzo", "Firenze", "Grosseto", "Livorno", "Lucca",
                "Massa-Carrara", "Pisa", "Pistoia", "Prato", "Siena"),
  "Umbria" = c("Perugia", "Terni"),
  "Marche" = c("Ancona", "Ascoli Piceno", "Fermo", "Macerata",
               "Pesaro e Urbino"),
  "Lazio" = c("Frosinone", "Latina", "Rieti", "Roma", "Viterbo"),
  "Abruzzo" = c("Chieti", "L'Aquila", "Pescara", "Teramo"),
  "Molise" = c("Campobasso", "Isernia"),
  "Campania" = c("Avellino", "Benevento", "Caserta", "Salerno", "napoli"),
  "Puglia" = c("Bari", "Barletta-Andria-Trani", "Brindisi", "Foggia", "Lecce",
               "Taranto"),
  "Basilicata" = c("Matera", "Potenza"),
  "Calabria" = c("Catanzaro", "Cosenza", "Crotone", "Reggio di Calabria",
                 "Vibo Valentia"),
  "Sicilia" = c("Agrigento", "Caltanissetta", "Catania", "Enna", "Messina",
                "Palermo", "Ragusa", "Siracusa", "Trapani"),
  "Sardegna" = c("Cagliari", "Nuoro", "Oristano", "Sassari", "Sud Sardegna")
)

# Turn the list into a table with two columns: territorio and regione
lookup <- data.frame(
  territorio = unlist(regioni, use.names = FALSE),
  regione    = rep(names(regioni), times = lengths(regioni))
)

nrow(lookup)    # must be 107 (the 107 provinces)

# ------------------------------------------------------------
# STEP 4 - MERGE EVERYTHING
# ------------------------------------------------------------
# 4a. add the region to each province
dati2 <- merge(dati, lookup, by = "territorio", all.x = TRUE)

# 4b. add the Gini to each region
dati2 <- merge(dati2, gini, by = "regione", all.x = TRUE)

# ------------------------------------------------------------
# STEP 5 - CHECKS (do not skip these)
# ------------------------------------------------------------
nrow(dati)                    # rows before
nrow(dati2)                   # rows after: must be the SAME number (1277)
sum(is.na(dati2$regione))     # provinces without a region: must be 0
sum(is.na(dati2$gini_regionale))   # rows without a Gini: must be 0

# Which provinces were not matched (empty if everything is fine)?
unique(dati2$territorio[is.na(dati2$regione)])

# One row per region, to see that the Gini values are right
unique(dati2[, c("regione", "gini_regionale")])

# ------------------------------------------------------------
# STEP 6 - SAVE THE NEW DATASET
# ------------------------------------------------------------
write.csv(dati2, "dati_per_analisi_gini.csv", row.names = FALSE)
