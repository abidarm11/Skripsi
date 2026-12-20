library(readxl)
library(sf)
library(sp)
library(spdep)
library(car)
library(lmtest)
library(GWmodel)

# 1. Baca Data & Gabungkan dengan Peta
df <- read_excel("C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\ARIA\\gwr_dataset.xlsx")
shp_maros <- st_read("C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\Bahan TA\\Hasil TA\\peta_maros.shp")
shp_utm <- st_transform(shp_maros, crs = 32750)

data_sf <- merge(shp_utm, df, by.x = "nm_kecamat", by.y = "kecamatan")
data_sp <- as(data_sf, "Spatial")

#OLS (5 Variabel X), VIF, Moran's I, & Breusch-Pagan
f_gabungan <- ia_gabungan ~ kepadatan_penduduk_km2 + kepadatan_jaringan_jalan + midrange_elevasi + rasio_tenaga_kesehatan_per_seribu_penduduk + dtks_persen

cat("HASIL OLS & VIF (ia_gabungan)")
ols_gabungan <- lm(f_gabungan, data = data_sp)
print(summary(ols_gabungan))
print(vif(ols_gabungan))

cat("UJI MORAN'S I RESIDUAL OLS (QUEEN CONTIGUITY)")
nb_queen <- poly2nb(data_sf, queen = TRUE)
listw_queen <- nb2listw(nb_queen, style = "W", zero.policy = TRUE)
print(lm.morantest(ols_gabungan, listw = listw_queen, zero.policy = TRUE))

cat("UJI HETEROGENITAS SPASIAL (BREUSCH-PAGAN)")
print(bptest(ols_gabungan))

#Proses Pemodelan GWR (Adaptive Gaussian)
cat("HASIL ESTIMASI GWR - ADAPTIVE GAUSSIAN (ia_gabungan)")
bw_opt <- bw.gwr(f_gabungan, data = data_sp, approach = "AICc", kernel = "gaussian", adaptive = TRUE)
gwr_gabungan <- gwr.basic(f_gabungan, data = data_sp, bw = bw_opt, kernel = "gaussian", adaptive = TRUE)
print(gwr_gabungan)

#Koefisien Lokal, P-Value Lokal, & Residual GWR
gwr_pval <- gwr.t.adjust(gwr_gabungan)
koef_df <- as.data.frame(gwr_gabungan$SDF)
pval_df <- as.data.frame(gwr_pval$SDF)

tabel_gabungan <- cbind(
  kecamatan = data_sp$nm_kecamat,
  koef_df[, c("kepadatan_penduduk_km2", "kepadatan_jaringan_jalan", "midrange_elevasi", "rasio_tenaga_kesehatan_per_seribu_penduduk", "dtks_persen", "Local_R2")],
  pval_df[, c("kepadatan_penduduk_km2_p", "kepadatan_jaringan_jalan_p", "midrange_elevasi_p", "rasio_tenaga_kesehatan_per_seribu_penduduk_p", "dtks_persen_p")]
)

cat("KOEFISIEN LOKAL & LOCAL R2 (ia_gabungan)")
print(tabel_gabungan[, 1:7])

cat("P-VALUE LOKAL (< 0.05 = SIGNIFIKAN)")
print(tabel_gabungan[, c(1, 8:12)])

cat("UJI MORAN'S I RESIDUAL GWR")
print(moran.test(koef_df$residual, listw = listw_queen, zero.policy = TRUE))

#========================= TEST 3 VARIABEL =============================#
#OLS (3 Variabel X), VIF, Moran's I, & Breusch-Pagan
f_gabungan3 <- ia_gabungan ~ midrange_elevasi + rasio_tenaga_kesehatan_per_seribu_penduduk + dtks_persen

cat("HASIL OLS & VIF (ia_gabungan)")
ols_gabungan3 <- lm(f_gabungan3, data = data_sp)
print(summary(ols_gabungan3))
print(vif(ols_gabungan3))

cat("UJI MORAN'S I RESIDUAL OLS (QUEEN CONTIGUITY)")
nb_queen3 <- poly2nb(data_sf, queen = TRUE)
listw_queen3 <- nb2listw(nb_queen3, style = "W", zero.policy = TRUE)
print(lm.morantest(ols_gabungan3, listw = listw_queen3, zero.policy = TRUE))

cat("UJI HETEROGENITAS SPASIAL (BREUSCH-PAGAN)")
print(bptest(ols_gabungan3))

cat("HASIL ESTIMASI GWR - ADAPTIVE GAUSSIAN (ia_gabungan)")
bw_opt3 <- bw.gwr(f_gabungan3, data = data_sp, approach = "AICc", kernel = "gaussian", adaptive = TRUE)
gwr_gabungan3 <- gwr.basic(f_gabungan3, data = data_sp, bw = bw_opt3, kernel = "gaussian", adaptive = TRUE)
print(gwr_gabungan3)

#Koefisien Lokal, P-Value Lokal, & Residual GWR
gwr_pval3 <- gwr.t.adjust(gwr_gabungan3)
koef_df3 <- as.data.frame(gwr_gabungan3$SDF)
pval_df3 <- as.data.frame(gwr_pval3$SDF)

tabel_gabungan3 <- cbind(
  kecamatan = data_sp$nm_kecamat,
  koef_df3[, c("midrange_elevasi", "rasio_tenaga_kesehatan_per_seribu_penduduk", "dtks_persen", "Local_R2")],
  pval_df3[, c("midrange_elevasi_p", "rasio_tenaga_kesehatan_per_seribu_penduduk_p", "dtks_persen_p")]
)

cat("KOEFISIEN LOKAL & LOCAL R2 (ia_gabungan)")
print(tabel_gabungan3[, 1:5])

cat("P-VALUE LOKAL (< 0.05 = SIGNIFIKAN)")
print(tabel_gabungan3[, c(1, 6:8)])

cat("UJI MORAN'S I RESIDUAL GWR")
print(moran.test(koef_df3$residual, listw = listw_queen3, zero.policy = TRUE))

#========================= TEST 2 VARIABEL =============================#
#OLS (2 Variabel X), VIF, Moran's I, & Breusch-Pagan
f_gabungan2 <- ia_gabungan ~ midrange_elevasi + dtks_persen 

cat("HASIL OLS & VIF (ia_gabungan)")
ols_gabungan2 <- lm(f_gabungan2, data = data_sp)
print(summary(ols_gabungan2))
print(vif(ols_gabungan2))

cat("UJI MORAN'S I RESIDUAL OLS (QUEEN CONTIGUITY)")
nb_queen2 <- poly2nb(data_sf, queen = TRUE)
listw_queen2 <- nb2listw(nb_queen2, style = "W", zero.policy = TRUE)
print(lm.morantest(ols_gabungan2, listw = listw_queen2, zero.policy = TRUE))

cat("UJI HETEROGENITAS SPASIAL (BREUSCH-PAGAN)")
print(bptest(ols_gabungan2))

cat("HASIL ESTIMASI GWR - ADAPTIVE GAUSSIAN (ia_gabungan)")
bw_opt2 <- bw.gwr(f_gabungan2, data = data_sp, approach = "AICc", kernel = "gaussian", adaptive = TRUE)
gwr_gabungan2 <- gwr.basic(f_gabungan2, data = data_sp, bw = bw_opt2, kernel = "gaussian", adaptive = TRUE)
print(gwr_gabungan2)

#Koefisien Lokal, P-Value Lokal, & Residual GWR
gwr_pval2 <- gwr.t.adjust(gwr_gabungan2)
koef_df2 <- as.data.frame(gwr_gabungan2$SDF)
pval_df2 <- as.data.frame(gwr_pval2$SDF)

tabel_gabungan2 <- cbind(
  kecamatan = data_sp$nm_kecamat,
  koef_df2[, c("midrange_elevasi", "dtks_persen", "Local_R2")],
  pval_df2[, c("midrange_elevasi_p", "dtks_persen_p")]
)

cat("KOEFISIEN LOKAL & LOCAL R2 (ia_gabungan)")
print(tabel_gabungan2[, 1:4])

cat("P-VALUE LOKAL (< 0.05 = SIGNIFIKAN)")
print(tabel_gabungan2[, c(1, 5:6)])

cat("UJI MORAN'S I RESIDUAL GWR")
print(moran.test(koef_df2$residual, listw = listw_queen2, zero.policy = TRUE))
