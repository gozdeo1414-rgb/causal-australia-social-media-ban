# İngilizce tarih formatı
Sys.setlocale("LC_TIME", "C")

df <- read.csv("data/processed/au_bluesky_panel.csv", stringsAsFactors = FALSE)
# Haftalık (YYYY-MM-DD) veya Aylık (YYYY-MM) tarih formatını otomatik tanı
if (nchar(df$tarih[1]) == 7) {
  df$tarih <- as.Date(paste0(df$tarih, "-01"))
} else {
  df$tarih <- as.Date(df$tarih)
}

# Avustralya 16 Yaş Altı Sosyal Medya Yasağı Yürürlük Tarihi: 10 Aralık 2025
yasak_tarihi <- as.Date("2025-12-01")

df$mudahale_grubu <- ifelse(df$ulke == "AU", 1, 0)
df$yasak_sonrasi <- ifelse(df$tarih >= yasak_tarihi, 1, 0)
df$did_etkisi <- df$mudahale_grubu * df$yasak_sonrasi

# 1. İKİ YÖNLÜ SABİT ETKİLİ DiD REGRESYONU
did_model <- lm(bluesky_ilgi ~ did_etkisi + factor(ulke) + factor(tarih), data = df)
print("--- FARKLARIN FARKI (DiD) NEDENSEL ETKİ SONUCU ---")
print(summary(did_model)$coefficients["did_etkisi", ])

# 2. PLASEBO TESTİ (Sahte Yasak Tarihi: 1 Haziran 2025 - Sadece yasak öncesi dönem)
df_plasebo <- subset(df, tarih < yasak_tarihi)
df_plasebo$sahte_sonrasi <- ifelse(df_plasebo$tarih >= as.Date("2025-06-01"), 1, 0)
df_plasebo$plasebo_did <- df_plasebo$mudahale_grubu * df_plasebo$sahte_sonrasi

plasebo_model <- lm(bluesky_ilgi ~ plasebo_did + factor(ulke) + factor(tarih), data = df_plasebo)
print("--- PLASEBO TESTİ SONUCU (Haziran 2025 Sahte Tarih) ---")
print(summary(plasebo_model)$coefficients["plasebo_did", ])

# 3. SENTETİK AVUSTRALYA (SYNTHETIC AUSTRALIA) HESAPLAMASI
tarihler <- sort(unique(df$tarih))
genis <- data.frame(tarih = tarihler)
for (u in c("AU", "NZ", "CA", "IE")) {
  alt <- subset(df, ulke == u)
  genis[[u]] <- alt$bluesky_ilgi[match(genis$tarih, alt$tarih)]
}

oncesi <- subset(genis, tarih < yasak_tarihi)
sc_model <- lm(AU ~ NZ + CA + IE, data = oncesi)
genis$Synthetic_AU <- predict(sc_model, newdata = genis)

sonrasi <- subset(genis, tarih >= yasak_tarihi)
sc_etki <- mean(sonrasi$AU - sonrasi$Synthetic_AU, na.rm = TRUE)
print(paste("Sentetik Kontrol Ortalama Nedensel Etki (Puan):", round(sc_etki, 2)))

# --- GRAFİK 1: AVUSTRALYA VS SENTETİK AVUSTRALYA ---
png("visuals/01_au_bluesky_editorial_main.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

plot(genis$tarih, genis$AU, type = "n", ylim = c(0, 108), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(0, 100, by = 20), col = "#E6DFD9", lwd = 1)
rect(yasak_tarihi, 0, max(genis$tarih), 108, col = rgb(0.85, 0.2, 0.2, 0.06), border = NA)

lines(genis$tarih, genis$Synthetic_AU, col = "#4A6FE3", lwd = 2.8, lty = 2)
lines(genis$tarih, genis$AU, col = "#D33F49", lwd = 3.5, lty = 1)
points(genis$tarih, genis$AU, col = "#D33F49", pch = 16, cex = 0.85)

axis.Date(1, at = seq(min(genis$tarih), max(genis$tarih), by = "3 months"), format = "%b %Y", col = "#8C827A", col.axis = "#333333", cex.axis = 0.95)
axis(2, at = seq(0, 100, by = 20), las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Google Search Interest Index (0-100)", side = 2, line = 3, col = "#333333", cex = 0.95)

abline(v = yasak_tarihi, col = "#B22222", lty = 3, lwd = 2)
text(yasak_tarihi, 92, labels = "  Australia Under-16\n  Social Media Ban\n  (Dec 2025)", adj = 0, col = "#B22222", font = 2, cex = 0.88)

mtext("Did Australia's Under-16 Social Media Ban Spark a Shift to Bluesky?", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.25, col = "#1A1A1A")
mtext("Search interest for 'Bluesky' in Australia vs. Synthetic Australia counterfactual (NZ, CA, IE)", side = 3, line = 2.1, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: Google Trends (2024–2026) | Causal DiD & Synthetic Control evaluation of Dec 2025 legislation.", side = 1, line = 3.6, adj = 0, cex = 0.78, col = "#666666")

legend("topright", legend = c("Australia (Observed)", "Synthetic Australia (Counterfactual)"),
       col = c("#D33F49", "#4A6FE3"), lty = c(1, 2), lwd = c(3.5, 2.8), bty = "n", cex = 0.95)
dev.off()

# --- GRAFİK 2: OLAY ÇALIŞMASI (EVENT STUDY) ---
df$ay_farki <- round(as.numeric(difftime(df$tarih, yasak_tarihi, units = "days")) / 30.44)
df$ay_faktor <- relevel(factor(df$ay_farki), ref = "-1")

es_model <- lm(bluesky_ilgi ~ mudahale_grubu:ay_faktor + factor(ulke) + factor(tarih), data = df)
katsayilar <- summary(es_model)$coefficients
es_satirlar <- katsayilar[grep("mudahale_grubu:ay_faktor", rownames(katsayilar)), ]

aylar <- as.numeric(gsub("mudahale_grubu:ay_faktor", "", rownames(es_satirlar)))
sirali <- order(aylar)
aylar <- aylar[sirali]
tahmin <- es_satirlar[sirali, "Estimate"]
hata <- es_satirlar[sirali, "Std. Error"]

png("visuals/02_au_bluesky_event_study.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

y_min <- min(tahmin - 2*hata, na.rm = TRUE) - 3
y_max <- max(tahmin + 2*hata, na.rm = TRUE) + 5

plot(aylar, tahmin, type = "n", ylim = c(y_min, y_max), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(-40, 40, by = 10), col = "#E6DFD9", lwd = 1)
abline(h = 0, col = "#333333", lwd = 1.2)

arrows(aylar, tahmin - 1.96*hata, aylar, tahmin + 1.96*hata, length = 0.04, angle = 90, code = 3, col = "#2A9D8F", lwd = 1.8)
lines(aylar, tahmin, col = "#264653", lwd = 2.5)
points(aylar, tahmin, pch = 19, col = "#264653", cex = 1.0)

abline(v = -0.5, col = "#B22222", lty = 3, lwd = 2)
text(-0.3, y_max - 3, labels = "Ban Enforced (Month 0)", adj = 0, col = "#B22222", font = 2, cex = 0.9)

axis(1, at = seq(min(aylar), max(aylar), by = 2), col = "#8C827A", col.axis = "#333333", cex.axis = 0.95)
axis(2, las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Months Relative to Dec 2025 Ban (Ref = -1)", side = 1, line = 2.7, col = "#333333", cex = 0.95)
mtext("Estimated Causal Effect (Index Points)", side = 2, line = 3, col = "#333333", cex = 0.95)

mtext("Dynamic Event Study: Pre- and Post-Ban Divergence in Search Behavior", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.2, col = "#1A1A1A")
mtext("Monthly DiD point estimates with 95% confidence intervals relative to November 2025", side = 3, line = 2.1, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: Author's Two-Way Fixed Effects Event Study model using Google Trends panel data.", side = 1, line = 3.9, adj = 0, cex = 0.78, col = "#666666")
dev.off()

# --- GRAFİK 3: 4 ÜLKE KARŞILAŞTIRMA PANELİ ---
ulkeler_meta <- list(
  AU = list(ad = "Australia (Treatment)", renk = "#D33F49", kalinlik = 3.2),
  NZ = list(ad = "New Zealand (Control)", renk = "#4A6FE3", kalinlik = 2.4),
  CA = list(ad = "Canada (Control)", renk = "#4A6FE3", kalinlik = 2.4),
  IE = list(ad = "Ireland (Control)", renk = "#4A6FE3", kalinlik = 2.4)
)

png("visuals/03_au_country_small_multiples.png", width = 1350, height = 850, res = 150)
par(mfrow = c(2, 2), bg = "#FFF9F5", mar = c(3.5, 3.8, 3.5, 1.5), oma = c(2.5, 1, 4.5, 1), family = "sans")

for (kod in names(ulkeler_meta)) {
  alt <- subset(df, ulke == kod)
  alt <- alt[order(alt$tarih), ]
  bilgi <- ulkeler_meta[[kod]]
  
  plot(alt$tarih, alt$bluesky_ilgi, type = "n", ylim = c(0, 105), axes = FALSE, xlab = "", ylab = "")
  abline(h = seq(0, 100, by = 20), col = "#E6DFD9", lwd = 1)
  rect(yasak_tarihi, 0, max(alt$tarih), 105, col = rgb(0.5, 0.5, 0.5, 0.06), border = NA)
  
  lines(alt$tarih, alt$bluesky_ilgi, col = bilgi$renk, lwd = bilgi$kalinlik)
  points(alt$tarih, alt$bluesky_ilgi, col = bilgi$renk, pch = 16, cex = 0.7)
  abline(v = yasak_tarihi, col = "#B22222", lty = 3, lwd = 1.6)
  
  axis.Date(1, at = seq(min(alt$tarih), max(alt$tarih), by = "6 months"), format = "%b %y", col = "#8C827A", cex.axis = 0.85)
  axis(2, at = seq(0, 100, by = 20), las = 1, col = NA, cex.axis = 0.85)
  title(main = bilgi$ad, adj = 0, cex.main = 1.05, col.main = ifelse(kod == "AU", "#D33F49", "#222222"))
}

mtext("Cross-National Comparison: Bluesky Search Trajectories Across Anglosphere", outer = TRUE, side = 3, line = 2.2, adj = 0, font = 2, cex = 1.2, col = "#1A1A1A")
mtext("Google search interest for 'Bluesky' in Australia vs. control countries (dashed red line: Dec 2025 ban)", outer = TRUE, side = 3, line = 0.7, adj = 0, cex = 0.93, col = "#555555")
mtext("Source: Google Trends (2024–2026) | Evaluating platform migration around Australia's Online Safety Amendment.", outer = TRUE, side = 1, line = 1, adj = 0, cex = 0.78, col = "#666666")
dev.off()

print("3. Proje analiz ve 3 editoryel grafik basariyla tamamlandi!")
 