# ==========================================================
# PIL PER PROVINCIA: ISTOGRAMMA (STILE GGPLOT) E BOXPLOT CON PUNTINI
# ==========================================================

dir.create("GIULIA/risultati", recursive = TRUE, showWarnings = FALSE)

dir.create("GIULIA/risultati", recursive = TRUE, showWarnings = FALSE)

png("GIULIA/risultati/pil_pro_capite.png", width = 1100, height = 500, res = 100)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2) + 0.1)

# ----------------------------------------------------------
# 1. ISTOGRAMMA CON ASSI PULITI (Stile simile al secondo grafico)
# ----------------------------------------------------------
hist_data <- hist(province$pil_pc_k, breaks = 12, plot = FALSE)

# Disegniamo il grafico senza assi predefiniti (axes = FALSE)
plot(hist_data, 
     col = "#3468A3",         # Blu elegante e professionale
     border = "white", 
     main = "PIL pro capite delle province (2023)",
     xlab = "Migliaia di euro per abitante", 
     ylab = "Numero di province",
     axes = FALSE,            # Rimuoviamo gli assi di default
     col.main = "#1B365D",
     font.main = 2)

# Griglia orizzontale di sfondo (come in ggplot)
grid(nx = NA, ny = NULL, col = "gainsboro", lty = "solid")

# Ridisegniamo le barre sopra la griglia per pulizia
plot(hist_data, col = "#3468A3", border = "white", add = TRUE)

# Asse X personalizzato (solo la linea orizzontale e le etichette)
axis(1, at = pretty(province$pil_pc_k), col = "gray40", col.axis = "black", lwd = 1)

# Asse Y personalizzato (pulito a sinistra, senza linea verticale, solo i numeri)
axis(2, at = pretty(hist_data$counts), las = 1, col = "transparent", col.axis = "black")

# Linee di media e mediana
abline(v = mean(province$pil_pc_k), col = "#D9534F", lwd = 2, lty = 2)
abline(v = median(province$pil_pc_k), col = "#2C3E50", lwd = 2, lty = 3)
legend("topright", legend = c(paste("Media =", round(mean(province$pil_pc_k), 1)),
                              paste("Mediana =", round(median(province$pil_pc_k), 1))),
       col = c("#D9534F", "#2C3E50"), lty = c(2, 3), lwd = 2, cex = 0.8, bty = "n")

# ----------------------------------------------------------
# 2. BOXPLOT CON PUNTINI DELLE PROVINCE (JITTER)
# ----------------------------------------------------------
b <- boxplot(province$pil_pc_k, 
             col = "#D4E6F1",         # Azzurro pastello delicato
             border = "#1B365D",      # Bordi blu scuro
             main = "PIL pro capite", 
             ylab = "Migliaia di euro per abitante",
             las = 1,
             col.main = "#1B365D",
             font.main = 2)

# Aggiunta dei puntini corrispondenti a ogni provincia
stripchart(province$pil_pc_k, 
           method = "jitter", 
           vertical = TRUE, 
           add = TRUE, 
           pch = 19, 
           col = rgb(0.1, 0.3, 0.6, 0.6), # Blu semitrasparente
           cex = 0.9)

dev.off()
par(mfrow = c(1, 1)) # Ripristina il layout predefinito