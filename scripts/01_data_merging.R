# 4 ülkenin (AU, NZ, CA, IE) Google Trends Bluesky arama verilerini birleştirme
dosyalar <- list(
  AU = "data/raw/au_bluesky.csv",
  NZ = "data/raw/nz_bluesky.csv",
  CA = "data/raw/ca_bluesky.csv",
  IE = "data/raw/ie_bluesky.csv"
)

veri_listesi <- lapply(names(dosyalar), function(ulke) {
  satirlar <- readLines(dosyalar[[ulke]], warn = FALSE)
  baslangic <- grep("^(Time|Hafta|Ay|Week|Month)", satirlar)[1]
  if (is.na(baslangic)) baslangic <- 3
  
  df <- read.csv(dosyalar[[ulke]], skip = baslangic - 1, stringsAsFactors = FALSE)
  colnames(df) <- c("tarih", "bluesky_ilgi")
  df <- df[df$tarih != "" & !is.na(df$tarih), ]
  df$ulke <- ulke
  df$bluesky_ilgi <- as.numeric(gsub("<1", "0.5", df$bluesky_ilgi))
  return(df)
})

panel_veri <- do.call(rbind, veri_listesi)
write.csv(panel_veri, "data/processed/au_bluesky_panel.csv", row.names = FALSE)

print(head(panel_veri, 8))
print(table(panel_veri$ulke))
 