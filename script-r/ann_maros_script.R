# 1. Panggil library yang dibutuhkan
install.packages("readxl")
library(readr)
library(tidyverse)
library(sf)
library(spatstat)

# LANGKAH 1: LOAD PETA KABUPATEN MAROS & PASTIKAN CRS-NYA
peta_maros <- st_read("C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\Bahan TA\\Hasil TA\\peta_maros.shp")

# Transformasi ke UTM Zone 50S (EPSG: 32750) agar satuan jarak & luasnya METER
peta_maros <- st_transform(peta_maros, 32750)

# Hitung luas wilayah Kabupaten Maros secara presisi langsung dari poligon peta (dalam m2)
luas_maros_m2 <- sum(as.numeric(st_area(peta_maros)))
cat("Luas Kabupaten Maros dari Peta:", luas_maros_m2, "meter persegi\n")

#================================================================================
####KLINIK#####
# 1. Baca data Excel fasilitas kesehatan (klinik)
dt_klinik <- read_delim("C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\R\\ann\\ann_maros\\data_klinik1.csv")

# 2. BERSIHKAN KOORDINAT OTOMATIS DI R
# Karena angkanya membengkak, kita bagi kembali dengan 10^15 (1e15) agar kembali ke format desimal asli (119.x dan -5.x)
dt_klinik$x <- as.numeric(dt_klinik$x) / 1e7
dt_klinik$y <- as.numeric(dt_klinik$y) / 1e9

# Cek 3 baris pertama untuk memastikan apakah sudah berubah jadi bentuk 119.5 dan -5.0
# Memaksa R menampilkan digit angka secara penuh (misal 10 digit di belakang koma)
head(dt_klinik[, c("nama", "x", "y")])
#View(dt_klinik)

# LANGKAH 2: MENGHITUNG ANN
# =========================================================================
sf_klinik <- st_as_sf(dt_klinik, coords = c("x", "y"), crs = 4326)
sf_klinik <- st_transform(sf_klinik, 32750)
sf_klinik <- st_intersection(sf_klinik, peta_maros)
coords_klinik <- st_coordinates(sf_klinik)
n_klinik <- nrow(coords_klinik)

#ANN
ppp_klinik <- ppp(coords_klinik[, 1], coords_klinik[, 2], window = owin(xrange = range(coords_klinik[, 1]), yrange = range(coords_klinik[, 2])))
nnd_klinik <- nndist(ppp_klinik, k = 1)
Do_klinik <- mean(nnd_klinik)
De_klinik <- 0.5 / sqrt(n_klinik / luas_maros_m2)
ann_klinik <- Do_klinik / De_klinik

#Uji Statistik
se_klinik <- 0.26136 / sqrt(n_klinik^2 / luas_maros_m2)
z_klinik <- (Do_klinik - De_klinik) / se_klinik
p_klinik <- 2 * pnorm(-abs(z_klinik))

cat("=== HASIL KLINIK ===\n")
cat("Jumlah (n):", n_klinik, "\n")
cat("ANN (R):", ann_klinik, "\n")
cat("Z-Score:", z_klinik, "\n")
cat("P-Value:", p_klinik, "\n\n")
###################################################
# 1. Hitung jarak ke tetangga terdekat (d_i) dalam meter & ubah ke km
jarak_m_klinik  <- nndist(ppp_klinik, k = 1)
jarak_km_klinik <- jarak_m_klinik / 1000
# 2. Mencari fasilitas mana yang menjadi tetangga terdekat
indeks_tetangga_klinik <- nnwhich(ppp_klinik, k=1)
nama_tetangga_klinik   <- sf_klinik$nama[indeks_tetangga_klinik]
# 3. Membuat tabel hasil
di_klinik <- data.frame(
  No                = 1:nrow(sf_klinik),
  Faskes_Asal       = sf_klinik$nama,
  Tetangga_Terdekat = nama_tetangga_klinik,
  Jarak_di_Meter    = round(jarak_m_klinik, 2),
  Jarak_di_Km       = round(jarak_km_klinik, 4)
)

# Menampilkan hasil serta nilai Expected dan Observed Distance
print(di_klinik)
cat("Observed Mean Distance (Do) dalam km :", round(Do_klinik / 1000, 4), "\n")
cat("Expected Mean Distance (De) dalam km :", round(De_klinik / 1000, 4), "\n")

# Download hasil tetangga
write.csv(di_klinik, "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\R\\ann\\ann_maros\\hasil_jarak_tetangga_klinik.csv", row.names = FALSE)


####PUSKESMAS#####
# 1. Baca data Excel fasilitas kesehatan (klinik)
dt_pkm <- read_delim("C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\R\\ann\\ann_maros\\data_pkm1.csv")
# 2. BERSIHKAN KOORDINAT OTOMATIS DI R
# Karena angkanya membengkak, kita bagi kembali dengan 10^15 (1e15) agar kembali ke format desimal asli (119.x dan -5.x)
dt_pkm$x <- as.numeric(dt_pkm$x) / 1e7
dt_pkm$y <- as.numeric(dt_pkm$y) / 1e9

# Cek 3 baris pertama untuk memastikan apakah sudah berubah jadi bentuk 119.5 dan -5.0
# Memaksa R menampilkan digit angka secara penuh (misal 10 digit di belakang koma)
head(dt_pkm[, c("nama", "x", "y")])
#View(dt_pkm)

# LANGKAH 2: MENGHITUNG ANN
# =========================================================================
sf_pkm <- st_as_sf(dt_pkm, coords = c("x", "y"), crs = 4326)
sf_pkm <- st_transform(sf_pkm, 32750)
sf_pkm <- st_intersection(sf_pkm, peta_maros)
coords_pkm <- st_coordinates(sf_pkm)
n_pkm <- nrow(coords_pkm)

#ANN
ppp_pkm <- ppp(coords_pkm[, 1], coords_pkm[, 2], window = owin(xrange = range(coords_pkm[, 1]), yrange = range(coords_pkm[, 2])))
nnd_pkm <- nndist(ppp_pkm, k = 1)
Do_pkm <- mean(nnd_pkm)
De_pkm <- 0.5 / sqrt(n_pkm / luas_maros_m2)
ann_pkm <- Do_pkm / De_pkm

#Uji Statistik
se_pkm <- 0.26136 / sqrt(n_pkm^2 / luas_maros_m2)
z_pkm <- (Do_pkm - De_pkm) / se_pkm
p_pkm <- 2 * pnorm(-abs(z_pkm))

cat("=== HASIL PUSKESMAS ===\n")
cat("Jumlah (n):", n_pkm, "\n")
cat("ANN (R):", ann_pkm, "\n")
cat("Z-Score:", z_pkm, "\n")
cat("P-Value:", p_pkm, "\n\n")

###################################################
# 1. Hitung jarak ke tetangga terdekat (d_i) dalam meter & ubah ke km
jarak_m_pkm  <- nndist(ppp_pkm, k = 1)
jarak_km_pkm <- jarak_m_pkm / 1000
# 2. Mencari fasilitas mana yang menjadi tetangga terdekat
indeks_tetangga_pkm <- nnwhich(ppp_pkm, k=1)
nama_tetangga_pkm   <- sf_pkm$nama[indeks_tetangga_pkm]
# 3. Membuat tabel hasil
di_pkm <- data.frame(
  No                = 1:nrow(sf_pkm),
  Faskes_Asal       = sf_pkm$nama,
  Tetangga_Terdekat = nama_tetangga_pkm,
  Jarak_di_Meter    = round(jarak_m_pkm, 2),
  Jarak_di_Km       = round(jarak_km_pkm, 4)
)

# Menampilkan hasil serta nilai Expected dan Observed Distance
print(di_pkm)
cat("Observed Mean Distance (Do) dalam km :", round(Do_pkm / 1000, 4), "\n")
cat("Expected Mean Distance (De) dalam km :", round(De_pkm / 1000, 4), "\n")

# Download hasil tetangga
write.csv(di_pkm, "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\R\\ann\\ann_maros\\hasil_jarak_tetangga_pkm.csv", row.names = FALSE)


####################RUMAH SAKIT#############################
# 1. Baca data Excel fasilitas kesehatan (rumah sakit)
dt_rs <- read_delim("C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\R\\ann\\ann_maros\\data_rs1.csv")
# 2. BERSIHKAN KOORDINAT OTOMATIS DI R
# Karena angkanya membengkak, kita bagi kembali dengan 10^15 (1e15) agar kembali ke format desimal asli (119.x dan -5.x)
dt_rs$x <- as.numeric(dt_rs$x) / 1e6
dt_rs$y <- as.numeric(dt_rs$y) / 1e9

# Cek 3 baris pertama untuk memastikan apakah sudah berubah jadi bentuk 119.5 dan -5.0
# Memaksa R menampilkan digit angka secara penuh (misal 10 digit di belakang koma)
head(dt_rs[, c("nama", "x", "y")])
#View(dt_rs)

# LANGKAH 2: MENGHITUNG ANN
# =========================================================================
sf_rs <- st_as_sf(dt_rs, coords = c("x", "y"), crs = 4326)
sf_rs <- st_transform(sf_rs, 32750)
sf_rs <- st_intersection(sf_rs, peta_maros)
coords_rs <- st_coordinates(sf_rs)
n_rs <- nrow(coords_rs)

ppp_rs <- ppp(coords_rs[, 1], coords_rs[, 2], window = owin(xrange = range(coords_rs[, 1]), yrange = range(coords_rs[, 2])))
nnd_rs <- nndist(ppp_rs, k = 1)
Do_rs <- mean(nnd_rs)
De_rs <- 0.5 / sqrt(n_rs / luas_maros_m2)
ann_rs <- Do_rs / De_rs
se_rs <- 0.26136 / sqrt(n_rs^2 / luas_maros_m2)
z_rs <- (Do_rs - De_rs) / se_rs
p_rs <- 2 * pnorm(-abs(z_rs))

cat("=== HASIL RUMAH SAKIT ===\n")
cat("Jumlah (n):", n_rs, "\n")
cat("ANN (R):", ann_rs, "\n")
cat("Z-Score:", z_rs, "\n")
cat("P-Value:", p_rs, "\n")

###################################################
# 1. Hitung jarak ke tetangga terdekat (d_i) dalam meter & ubah ke km
jarak_m_rs  <- nndist(ppp_rs, k = 1)
jarak_km_rs <- jarak_m_rs / 1000
# 2. Mencari fasilitas mana yang menjadi tetangga terdekat
indeks_tetangga_rs <- nnwhich(ppp_rs, k=1)
nama_tetangga_rs   <- sf_rs$nama[indeks_tetangga_rs]
# 3. Membuat tabel hasil
di_rs <- data.frame(
  No                = 1:nrow(sf_rs),
  Faskes_Asal       = sf_rs$nama,
  Tetangga_Terdekat = nama_tetangga_rs,
  Jarak_di_Meter    = round(jarak_m_rs, 2),
  Jarak_di_Km       = round(jarak_km_rs, 4)
)

# Menampilkan hasil serta nilai Expected dan Observed Distance
print(di_rs)
cat("Observed Mean Distance (Do) dalam km :", round(Do_rs / 1000, 4), "\n")
cat("Expected Mean Distance (De) dalam km :", round(De_rs / 1000, 4), "\n")

# Download hasil tetangga
write.csv(di_rs, "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\R\\ann\\ann_maros\\hasil_jarak_tetangga_rs.csv", row.names = FALSE)
