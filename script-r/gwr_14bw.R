library(readxl); library(sf); library(sp); library(spdep)
library(car); library(lmtest); library(GWmodel)

# Data & peta
df <- read_excel("C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\ARIA\\gwr_dataset.xlsx")
shp_maros <- st_read("C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\Bahan TA\\Hasil TA\\peta_maros.shp", quiet = TRUE)
shp_utm <- st_transform(shp_maros, crs = 32750)
data_sf <- merge(shp_utm, df, by.x = "nm_kecamat", by.y = "kecamatan")
data_sp <- as(data_sf, "Spatial")
n_obs   <- nrow(data_sp)

# Bobot spasial Queen
nb_queen    <- poly2nb(data_sf, queen = TRUE)
listw_queen <- nb2listw(nb_queen, style = "W", zero.policy = TRUE)

# Variabel X
var_x <- c("kepadatan_penduduk_km2", "kepadatan_jaringan_jalan",
           "midrange_elevasi", "rasio_tenaga_kesehatan_per_seribu_penduduk",
           "dtks_persen")

# Fungsi: OLS -> VIF -> BP -> Moran OLS -> GWR Gaussian -> arah pengaruh
analisis_arah <- function(var_y) {
  f <- as.formula(paste(var_y, "~", paste(var_x, collapse = " + ")))
  #cat("\n##################################################\n")
  cat("SKEMA:", var_y, "\n")
  
  # 1. OLS
  cat("\n--- OLS ---\n")
  ols <- lm(f, data = data_sp)
  print(summary(ols))
  
  # 2. VIF
  cat("\n--- VIF (batas 10) ---\n")
  print(vif(ols))
  
  # 3. Breusch-Pagan
  cat("\n--- BREUSCH-PAGAN ---\n")
  print(bptest(ols))
  
  # 4. Moran's I residual OLS
  cat("\n--- MORAN'S I RESIDUAL OLS ---\n")
  print(lm.morantest(ols, listw = listw_queen, zero.policy = TRUE))
  
  # 5. Bandwidth adaptif, kernel Gaussian saja.

  cat("\n--- SCAN BANDWIDTH (Gaussian, adaptif) ---\n")
  skan <- data.frame()
  for (b in 8:n_obs) {
    m <- tryCatch(
      gwr.basic(f, data = data_sp, bw = b, kernel = "gaussian", adaptive = TRUE),
      error = function(e) NULL)
    if (!is.null(m)) {
      skan <- rbind(skan, data.frame(bw = b, AICc = m$GW.diagnostic$AICc))
    }
  }
  print(skan)
  best_bw <- skan$bw[which.min(skan$AICc)]
  cat("Bandwidth terpilih (AICc terkecil):", best_bw, "\n")
  
  # 6. GWR
  gwr_mod <- gwr.basic(f, data = data_sp, bw = best_bw,
                       kernel = "gaussian", adaptive = TRUE)
  print(gwr_mod)
  
  koef_df <- as.data.frame(gwr_mod$SDF)
  pval_df <- as.data.frame(gwr.t.adjust(gwr_mod)$SDF)
  
  # 7. Tabel koefisien lokal & p-value lokal
  tabel_koef <- cbind(kecamatan = data_sp$nm_kecamat,
                      koef_df[, c(var_x, "Local_R2")])
  tabel_p    <- cbind(kecamatan = data_sp$nm_kecamat,
                      pval_df[, paste0(var_x, "_p")])
  cat("\n--- KOEFISIEN LOKAL & LOCAL R2 ---\n")
  print(tabel_koef)
  cat("\n--- P-VALUE LOKAL (< 0.05 = signifikan) ---\n")
  print(tabel_p)

  # 8. Tabel ARAH pengaruh per kecamatan: "+" = IA naik (akses memburuk),
  #    "-" = IA turun (akses membaik); tanda * = signifikan (p < 0.05)
  arah <- data.frame(kecamatan = data_sp$nm_kecamat)
  for (v in var_x) {
    tanda <- ifelse(koef_df[[v]] > 0, "+", "-")
    sig   <- ifelse(pval_df[[paste0(v, "_p")]] < 0.05, "*", "")
    arah[[v]] <- paste0(tanda, sig)
  }
  cat("\n--- ARAH PENGARUH PER KECAMATAN (+ memperburuk akses, - memperbaiki) ---\n")
  print(arah)
  
  # 9. Ringkasan per variabel: arah OLS vs jumlah kecamatan + / -
  ringkas <- data.frame(
    variabel      = var_x,
    arah_OLS      = ifelse(coef(ols)[var_x] > 0, "+", "-"),
    n_kec_positif = sapply(var_x, function(v) sum(koef_df[[v]] > 0)),
    n_kec_negatif = sapply(var_x, function(v) sum(koef_df[[v]] < 0)),
    n_kec_sig     = sapply(var_x, function(v) sum(pval_df[[paste0(v, "_p")]] < 0.05)),
    row.names = NULL)
  cat("\n--- RINGKASAN ARAH PER VARIABEL ---\n")
  print(ringkas)
  
  # 10. Moran's I residual GWR
  cat("\n--- MORAN'S I RESIDUAL GWR ---\n")
  print(moran.test(koef_df$residual, listw = listw_queen, zero.policy = TRUE))
  
  invisible(list(ols = ols, gwr = gwr_mod, skan = skan,
                 koef = tabel_koef, pval = tabel_p,
                 arah = arah, ringkas = ringkas))
}

# SKEMA 1: IA gabungan
hasil_gabungan <- analisis_arah("ia_gabungan")
# SKEMA 2: IA rumah sakit
hasil_rs <- analisis_arah("ia_rs")
# SKEMA 3: IA puskesmas
hasil_pkm <- analisis_arah("ia_pkm")
# SKEMA 4: IA klinik
hasil_klinik <- analisis_arah("ia_klinik")
