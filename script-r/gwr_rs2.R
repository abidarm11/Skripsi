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
f_rs <- ia_rs ~ kepadatan_penduduk_km2 + kepadatan_jaringan_jalan + midrange_elevasi + rasio_tenaga_kesehatan_per_seribu_penduduk + dtks_persen

cat("HASIL OLS & VIF (ia_rs)")
ols_rs <- lm(f_rs, data = data_sp)
print(summary(ols_rs))
print(vif(ols_rs))

cat("UJI MORAN'S I RESIDUAL OLS (QUEEN CONTIGUITY)")
nb_queen <- poly2nb(data_sf, queen = TRUE)
listw_queen <- nb2listw(nb_queen, style = "W", zero.policy = TRUE)
print(lm.morantest(ols_rs, listw = listw_queen, zero.policy = TRUE))

cat("UJI HETEROGENITAS SPASIAL (BREUSCH-PAGAN)")
print(bptest(ols_rs))

#Proses Pemodelan GWR (Adaptive Gaussian)
cat("HASIL ESTIMASI GWR - ADAPTIVE GAUSSIAN (ia_rs)")
bw_opt <- bw.gwr(f_rs, data = data_sp, approach = "AICc", kernel = "gaussian", adaptive = TRUE)
gwr_rs <- gwr.basic(f_rs, data = data_sp, bw = bw_opt, kernel = "gaussian", adaptive = TRUE)
body(bw.gwr)
print(gwr_rs)

#Koefisien Lokal, P-Value Lokal, & Residual GWR
gwr_pval <- gwr.t.adjust(gwr_rs)
koef_df <- as.data.frame(gwr_rs$SDF)
pval_df <- as.data.frame(gwr_pval$SDF)

tabel_rs <- cbind(
  kecamatan = data_sp$nm_kecamat,
  koef_df[, c("kepadatan_penduduk_km2", "kepadatan_jaringan_jalan", "midrange_elevasi", "rasio_tenaga_kesehatan_per_seribu_penduduk", "dtks_persen", "Local_R2")],
  pval_df[, c("kepadatan_penduduk_km2_p", "kepadatan_jaringan_jalan_p", "midrange_elevasi_p", "rasio_tenaga_kesehatan_per_seribu_penduduk_p", "dtks_persen_p")]
)

cat("KOEFISIEN LOKAL & LOCAL R2 (ia_rs)")
print(tabel_rs[, 1:7])

cat("P-VALUE LOKAL (< 0.05 = SIGNIFIKAN)")
print(tabel_rs[, c(1, 8:12)])

cat("UJI MORAN'S I RESIDUAL GWR")
print(moran.test(koef_df$residual, listw = listw_queen, zero.policy = TRUE))

#========================= TEST 3 VARIABEL =============================#
#OLS (3 Variabel X), VIF, Moran's I, & Breusch-Pagan
f_rs3 <- ia_rs ~ kepadatan_jaringan_jalan + midrange_elevasi + dtks_persen

cat("HASIL OLS & VIF (ia_rs)")
ols_rs3 <- lm(f_rs3, data = data_sp)
print(summary(ols_rs3))
print(vif(ols_rs3))

cat("UJI MORAN'S I RESIDUAL OLS (QUEEN CONTIGUITY)")
nb_queen3 <- poly2nb(data_sf, queen = TRUE)
listw_queen3 <- nb2listw(nb_queen3, style = "W", zero.policy = TRUE)
print(lm.morantest(ols_rs3, listw = listw_queen3, zero.policy = TRUE))

cat("UJI HETEROGENITAS SPASIAL (BREUSCH-PAGAN)")
print(bptest(ols_rs3))

cat("HASIL ESTIMASI GWR - ADAPTIVE GAUSSIAN (ia_rs)")
bw_opt3 <- bw.gwr(f_rs3, data = data_sp, approach = "AICc", kernel = "gaussian", adaptive = TRUE)
gwr_rs3 <- gwr.basic(f_rs3, data = data_sp, bw = bw_opt3, kernel = "gaussian", adaptive = TRUE)
print(gwr_rs3)

#Koefisien Lokal, P-Value Lokal, & Residual GWR
gwr_pval3 <- gwr.t.adjust(gwr_rs3)
koef_df3 <- as.data.frame(gwr_rs3$SDF)
pval_df3 <- as.data.frame(gwr_pval3$SDF)

tabel_rs3 <- cbind(
  kecamatan = data_sp$nm_kecamat,
  koef_df3[, c("kepadatan_jaringan_jalan", "midrange_elevasi", "dtks_persen", "Local_R2")],
  pval_df3[, c("kepadatan_jaringan_jalan_p", "midrange_elevasi_p", "dtks_persen_p")]
)

cat("KOEFISIEN LOKAL & LOCAL R2 (ia_rs)")
print(tabel_rs3[, 1:5])

cat("P-VALUE LOKAL (< 0.05 = SIGNIFIKAN)")
print(tabel_rs3[, c(1, 6:8)])

cat("UJI MORAN'S I RESIDUAL GWR")
print(moran.test(koef_df3$residual, listw = listw_queen3, zero.policy = TRUE))

#========================= TEST 2 VARIABEL =============================#
#OLS (2 Variabel X), VIF, Moran's I, & Breusch-Pagan
f_rs2 <- ia_rs ~ midrange_elevasi + dtks_persen 

cat("HASIL OLS & VIF (ia_rs)")
ols_rs2 <- lm(f_rs2, data = data_sp)
print(summary(ols_rs2))
print(vif(ols_rs2))

cat("UJI MORAN'S I RESIDUAL OLS (QUEEN CONTIGUITY)")
nb_queen2 <- poly2nb(data_sf, queen = TRUE)
listw_queen2 <- nb2listw(nb_queen2, style = "W", zero.policy = TRUE)
print(lm.morantest(ols_rs2, listw = listw_queen2, zero.policy = TRUE))

cat("UJI HETEROGENITAS SPASIAL (BREUSCH-PAGAN)")
print(bptest(ols_rs2))

cat("HASIL ESTIMASI GWR - ADAPTIVE GAUSSIAN (ia_rs)")
bw_opt2 <- bw.gwr(f_rs2, data = data_sp, approach = "AICc", kernel = "gaussian", adaptive = TRUE)
gwr_rs2 <- gwr.basic(f_rs2, data = data_sp, bw = bw_opt2, kernel = "gaussian", adaptive = TRUE)
print(gwr_rs2)

#Koefisien Lokal, P-Value Lokal, & Residual GWR
gwr_pval2 <- gwr.t.adjust(gwr_rs2)
koef_df2 <- as.data.frame(gwr_rs2$SDF)
pval_df2 <- as.data.frame(gwr_pval2$SDF)

tabel_rs2 <- cbind(
  kecamatan = data_sp$nm_kecamat,
  koef_df2[, c("midrange_elevasi", "dtks_persen", "Local_R2")],
  pval_df2[, c("midrange_elevasi_p","dtks_persen_p")]
)

cat("KOEFISIEN LOKAL & LOCAL R2 (ia_rs)")
print(tabel_rs2[, 1:4])

cat("P-VALUE LOKAL (< 0.05 = SIGNIFIKAN)")
print(tabel_rs2[, c(1, 5:6)])

cat("UJI MORAN'S I RESIDUAL GWR")
print(moran.test(koef_df2$residual, listw = listw_queen2, zero.policy = TRUE))
