library(sf)
library(spatstat)

##BANTIMURUNG
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Bantimurung.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 151676000 

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Bantimurung",                 # Diganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##BONTOA
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Bontoa.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 64134710

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Bontoa",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##CENRANA
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Cenrana.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 208409741 

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Cenrana",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##LAU
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Lau.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 41710908 

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Lau",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##MALLAWA
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Mallawa.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 231036985 

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Mallawa",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##MANDAI
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Mandai.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 38141834 

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Mandai",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##MAROS BARU
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Maros Baru.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 39603781 

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Maros Baru",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##MARUSU
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Marusu.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 48670001

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Marusu",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##MONCONGLOE
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Moncongloe.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 38234711 

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Moncongloe",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##SIMBANG
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Simbang.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 101433475

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Simbang",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##TANRALILI
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Tanralili.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 77129978

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Tanralili",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##TOMPOBULU
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Tompobulu.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 259753560 

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Tompobulu",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

print(hasil_kecamatan)

##TURIKALE
# 2. Masukkan path file .gpkg kecamatan
file_path <- "C:\\Users\\LENOVO\\OneDrive - Telkom University\\Collage\\TA NEW\\QGIS\\ann_new\\kec_gpkg\\kecamatan_Turikale.gpkg"

# 3. Baca data spasial .gpkg
pt_kec <- st_read(file_path)

# 4. Pastikan sistem koordinat (CRS) sudah UTM Zone 50S (EPSG: 32750)
pt_kec <- st_transform(pt_kec, 32750)

# 5. Ambil koordinat titik dan hitung jumlah faskesnya
coords <- st_coordinates(pt_kec)
n_pts <- nrow(pt_kec)

# Input luas wilayah
luas_kec <- 23201953

# 6. Buat bingkai wilayah (window) berdasarkan titik terluar dan objek point pattern (ppp)
win <- owin(range(coords[,1]), range(coords[,2]))
ppp_kec <- ppp(coords[,1], coords[,2], window = win)

# 7. Hitung jarak terdekat (Observed), jarak teoretis (Expected), dan NNI
#obs_dist <- mean(nndist(ppp_kec))         # Rata-rata jarak nyata terdekat
#area_win <- area(win)                     # Luas area wilayah
#exp_dist <- 0.5 / sqrt(n_pts / area_win)  # Jarak teoretis pola acak
#nni_val <- obs_dist / exp_dist            # Nilai Indeks Nearest Neighbor

# 8. Perhitungan Manual ANN, Z-Score, dan P-Value
nnd <- nndist(ppp_kec, k = 1)            # Hitung jarak ke tetangga terdekat (k=1)
d_o <- mean(nnd)                         # Jarak rata-rata observasi nyata
d_e <- 0.5 / sqrt(n_pts / luas_kec)      # Jarak harapan teoretis jika pola acak
ann <- d_o / d_e                         # Indeks Nearest Neighbor

# Menghitung Standard Error (SE) dan Z-score
se <- 0.26136 / sqrt(n_pts^2 / luas_kec)
z_score <- (d_o - d_e) / se

# Menghitung P-value (dua sisi)
p_value <- 2 * pnorm(-abs(z_score))

pola <- ifelse(p_value < 0.05 & ann < 1, "Mengelompok (Signifikan)",
               ifelse(p_value < 0.05 & ann > 1, "Menyebar (Signifikan)",
                      ifelse(p_value >= 0.05 & ann < 1, "Mengelompok (Tidak Signifikan)",
                             ifelse(p_value >= 0.05 & ann > 1, "Menyebar (Tidak Signifikan)", "Acak"))))

# 8. Tampilkan hasil akhirnya dalam bentuk tabel ringkas
hasil_kecamatan <- data.frame(
  Kecamatan = "Turikale",                 # Ganti nama kecamatan sesuai file yang dihitung
  Jumlah_Faskes = n_pts,
  Observed_Mean_Dist = d_o, #obs_dist,
  Expected_Mean_Dist = d_e, #exp_dist,
  NNI = ann, #nni_val,
  Z_Score = z_score,
  P_Value = p_value,
  pola = pola
  
)

#print(hasil_kecamatan)

