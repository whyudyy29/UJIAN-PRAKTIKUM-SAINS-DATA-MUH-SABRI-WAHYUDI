#Nama  : Muh. Sabri Wahyudi
#Nim   : F1A224037
#Kelas : A
#Paket : C

library(caret)
library(randomForest)

set.seed(42)

#lokasi penyimoanan file
folder_hasil <- "C:/Users/ACER/Downloads"

if (!dir.exists(folder_hasil)) {
  dir.create(folder_hasil, recursive = TRUE)
}

# 1. DATA COLLECTION DAN EXPLORATORY DATA ANALYSIS

# Membaca dataset
profil <- read.csv("https://raw.githubusercontent.com/irzal/dataset-kuliah/refs/heads/main/profil_belajar_siswa.csv")
nilai <- read.csv("https://raw.githubusercontent.com/irzal/dataset-kuliah/refs/heads/main/nilai_siswa.csv")
advertising <- read.csv("https://raw.githubusercontent.com/YBIFoundation/Dataset/main/Advertising.csv")

# Fungsi untuk menampilkan informasi setiap dataset
lihat_data <- function(data, nama) {
  cat("\n====================================\n")
  cat("DATASET:", nama, "\n")
  cat("====================================\n")
  
  cat("\nDimensi data (baris dan kolom):\n")
  print(dim(data))
  
  cat("\nNama variabel:\n")
  print(names(data))
  
  cat("\nTipe data setiap variabel:\n")
  str(data)
  
  cat("\nRingkasan statistik:\n")
  print(summary(data))
  
  cat("\nStatistik deskriptif variabel numerik:\n")
  kolom_angka <- sapply(data, is.numeric)
  if (any(kolom_angka)) {
    print(summary(data[, kolom_angka, drop = FALSE]))
  } else {
    cat("Tidak ada variabel numerik.\n")
  }
  
  cat("\nFrekuensi variabel kategorik:\n")
  kolom_kategori <- names(data)[sapply(data, function(x) is.character(x) || is.factor(x))]
  # Kolom identitas tidak ditampilkan tabel frekuensinya karena jumlah kategorinya banyak
  kolom_kategori <- setdiff(kolom_kategori, c("NIS", "ID_Nilai", "Nama"))
  
  if (length(kolom_kategori) > 0) {
    for (kolom in kolom_kategori) {
      cat("\nFrekuensi", kolom, ":\n")
      print(table(data[[kolom]], useNA = "ifany"))
    }
  } else {
    cat("Tidak ada variabel kategorik.\n")
  }
}

# Menampilkan EDA untuk setiap dataset secara terpisah
lihat_data(profil, "Profil Belajar Siswa")
lihat_data(nilai, "Nilai Siswa")
lihat_data(advertising, "Advertising")

# Semester disimpan sebagai angka, tetapi juga dapat dilihat sebagai kategori
cat("\nFrekuensi Semester pada dataset Nilai Siswa:\n")
print(table(nilai$Semester, useNA = "ifany"))



# 2. DATA CLEANING DAN FEATURE ENGINEERING
cat("\n====================================\n")
cat("PEMERIKSAAN KUALITAS DATA\n")
cat("====================================\n")

# Memeriksa missing value pada setiap dataset
cat("\nMissing value pada Profil Siswa:\n")
print(colSums(is.na(profil)))

cat("\nMissing value pada Nilai Siswa:\n")
print(colSums(is.na(nilai)))

cat("\nMissing value pada Advertising:\n")
print(colSums(is.na(advertising)))

# Memeriksa jumlah data duplikat
cat("\nJumlah data duplikat:\n")
cat("Profil Siswa:", sum(duplicated(profil)), "\n")
cat("Nilai Siswa:", sum(duplicated(nilai)), "\n")
cat("Advertising:", sum(duplicated(advertising)), "\n")

# Menghapus data duplikat
profil <- profil[!duplicated(profil), ]
nilai <- nilai[!duplicated(nilai), ]
advertising <- advertising[!duplicated(advertising), ]

# Menyamakan tipe data NIS agar dapat digunakan untuk menggabungkan data
profil$NIS <- as.character(profil$NIS)
nilai$NIS <- as.character(nilai$NIS)

# Memeriksa nilai yang tidak wajar pada data profil
cat("\nJumlah kehadiran di luar 0-100:",
    sum(profil$Kehadiran_Persen < 0 | profil$Kehadiran_Persen > 100, na.rm = TRUE), "\n")
cat("Jumlah jam belajar di luar 0-168:",
    sum(profil$Jam_Belajar_Per_Minggu < 0 | profil$Jam_Belajar_Per_Minggu > 168, na.rm = TRUE), "\n")

profil$Kehadiran_Persen[profil$Kehadiran_Persen < 0 | profil$Kehadiran_Persen > 100] <- NA
profil$Jam_Belajar_Per_Minggu[profil$Jam_Belajar_Per_Minggu < 0 | profil$Jam_Belajar_Per_Minggu > 168] <- NA

# Nilai rata-rata pada profil juga harus berada pada rentang 0-100
kolom_profil_nilai <- c("Rata_Tugas_Smt1", "Rata_UTS_Smt1", "Rata_Akhir_Smt1")
for (kolom in kolom_profil_nilai) {
  profil[[kolom]][profil[[kolom]] < 0 | profil[[kolom]] > 100] <- NA
}

# Memeriksa nilai tugas, UTS, UAS, dan nilai akhir harus berada pada rentang 0-100
kolom_nilai <- c("Nilai_Tugas", "Nilai_UTS", "Nilai_UAS", "Nilai_Akhir")
for (kolom in kolom_nilai) {
  nilai[[kolom]][nilai[[kolom]] < 0 | nilai[[kolom]] > 100] <- NA
}

# Semester yang digunakan hanya semester 1 dan 2
nilai$Semester[!nilai$Semester %in% c(1, 2)] <- NA

# Memeriksa nilai yang tidak wajar pada Advertising
kolom_advertising <- c("TV", "Radio", "Newspaper", "Sales")
for (kolom in kolom_advertising) {
  advertising[[kolom]][advertising[[kolom]] < 0] <- NA
}

# Mengisi data kosong: median untuk angka dan nilai paling sering untuk kategori
isi_data_kosong <- function(data) {
  for (kolom in names(data)) {
    if (any(is.na(data[[kolom]]))) {
      if (is.numeric(data[[kolom]])) {
        nilai_tengah <- median(data[[kolom]], na.rm = TRUE)
        if (is.finite(nilai_tengah)) {
          data[[kolom]][is.na(data[[kolom]])] <- nilai_tengah
        }
      } else {
        data_ada <- data[[kolom]][!is.na(data[[kolom]])]
        if (length(data_ada) > 0) {
          nilai_sering <- names(sort(table(data_ada), decreasing = TRUE))[1]
          data[[kolom]][is.na(data[[kolom]])] <- nilai_sering
        }
      }
    }
  }
  return(data)
}

profil <- isi_data_kosong(profil)
nilai <- isi_data_kosong(nilai)
advertising <- isi_data_kosong(advertising)

# Membuat dua fitur baru dari data profil siswa
profil$Kategori_Jam_Belajar <- ifelse(
  profil$Jam_Belajar_Per_Minggu <= 5, "Rendah",
  ifelse(profil$Jam_Belajar_Per_Minggu <= 10, "Sedang", "Tinggi")
)

profil$Kategori_Kehadiran <- ifelse(
  profil$Kehadiran_Persen < 75, "Rendah",
  ifelse(profil$Kehadiran_Persen <= 85, "Sedang", "Tinggi")
)

# Menghitung rata-rata nilai semester 1 setiap siswa
# Nilai semester 2 tidak digunakan agar tidak membocorkan informasi target Status_Smt2
nilai_smt1 <- nilai[nilai$Semester == 1, ]
rata_nilai <- stats::aggregate(
  x = nilai_smt1$Nilai_Akhir,
  by = list(NIS = nilai_smt1$NIS),
  FUN = mean
)
names(rata_nilai)[2] <- "Rata_Nilai_Smt1"

# Menggabungkan profil siswa dengan rata-rata nilai semester 1
student_integrated <- merge(profil, rata_nilai, by = "NIS", all.x = TRUE)
student_integrated <- isi_data_kosong(student_integrated)

# Memeriksa kembali missing value setelah proses cleaning
cat("\nMissing value setelah cleaning:\n")
cat("Profil Siswa:\n")
print(colSums(is.na(profil)))
cat("Nilai Siswa:\n")
print(colSums(is.na(nilai)))
cat("Advertising:\n")
print(colSums(is.na(advertising)))
cat("Data Siswa Gabungan:\n")
print(colSums(is.na(student_integrated)))

# Menampilkan ukuran data hasil cleaning
cat("\nDimensi Profil setelah cleaning:\n")
print(dim(profil))
cat("Dimensi Nilai setelah cleaning:\n")
print(dim(nilai))
cat("Dimensi Advertising setelah cleaning:\n")
print(dim(advertising))
cat("Dimensi Data Siswa Gabungan:\n")
print(dim(student_integrated))

# Mengekspor dataset hasil cleaning dan feature engineering
write.csv(profil, file.path(folder_hasil, "profil_belajar_clean.csv"), row.names = FALSE)
write.csv(nilai, file.path(folder_hasil, "nilai_siswa_clean.csv"), row.names = FALSE)
write.csv(advertising, file.path(folder_hasil, "advertising_clean.csv"), row.names = FALSE)
write.csv(student_integrated, file.path(folder_hasil, "student_integrated.csv"), row.names = FALSE)



# 3. SUPERVISED LEARNING: KLASIFIKASI STATUS_SMT2
cat("\n====================================\n")
cat("KLASIFIKASI STATUS SEMESTER 2\n")
cat("====================================\n")

# NIS hanya identitas, sehingga tidak digunakan sebagai fitur model
data_model <- student_integrated[, !(names(student_integrated) %in% "NIS")]

# Mengubah kolom teks menjadi kategori agar dapat diproses model
for (kolom in names(data_model)) {
  if (is.character(data_model[[kolom]])) {
    data_model[[kolom]] <- as.factor(data_model[[kolom]])
  }
}

data_model$Status_Smt2 <- as.factor(data_model$Status_Smt2)

# Membagi data menjadi 80% training dan 20% testing secara stratifikasi
set.seed(42)
baris_train <- createDataPartition(
  data_model$Status_Smt2,
  p = 0.80,
  list = FALSE
)

data_train <- data_model[baris_train, ]
data_test <- data_model[-baris_train, ]

cat("Jumlah data training:", nrow(data_train), "\n")
cat("Jumlah data testing:", nrow(data_test), "\n")

# Membuat model Random Forest
set.seed(42)
model_rf <- randomForest(
  Status_Smt2 ~ .,
  data = data_train,
  ntree = 100
)

# Melakukan prediksi pada data testing
hasil_prediksi <- predict(model_rf, newdata = data_test)

# Menampilkan confusion matrix
hasil_cm <- caret::confusionMatrix(
  data = hasil_prediksi,
  reference = data_test$Status_Smt2,
  positive = "Perlu Pendampingan"
)
cat("\nConfusion Matrix:\n")
print(hasil_cm)

# Menghitung accuracy, precision, recall, dan F1-score
aktual <- data_test$Status_Smt2
positif <- "Perlu Pendampingan"

TP <- sum(hasil_prediksi == positif & aktual == positif)
FP <- sum(hasil_prediksi == positif & aktual != positif)
FN <- sum(hasil_prediksi != positif & aktual == positif)

accuracy <- mean(hasil_prediksi == aktual)
precision <- ifelse(TP + FP == 0, 0, TP / (TP + FP))
recall <- ifelse(TP + FN == 0, 0, TP / (TP + FN))
F1_score <- ifelse(precision + recall == 0, 0,
                   2 * precision * recall / (precision + recall))

cat("\nHasil evaluasi klasifikasi:\n")
cat("Accuracy :", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall   :", round(recall, 4), "\n")
cat("F1-score :", round(F1_score, 4), "\n")

# Menyimpan hasil prediksi klasifikasi
classification_predictions <- data.frame(
  NIS = student_integrated$NIS[-baris_train],
  Status_Aktual = aktual,
  Status_Prediksi = hasil_prediksi
)
write.csv(
  classification_predictions,
  file.path(folder_hasil, "classification_predictions.csv"),
  row.names = FALSE
)

# Menyimpan metrik klasifikasi
classification_metrics <- data.frame(
  Metrik = c("Accuracy", "Precision", "Recall", "F1-score"),
  Nilai = c(accuracy, precision, recall, F1_score)
)
write.csv(
  classification_metrics,
  file.path(folder_hasil, "classification_metrics.csv"),
  row.names = FALSE
)

# Menyimpan confusion matrix sebagai PNG
png(file.path(folder_hasil, "confusion_matrix.png"), width = 1000, height = 800, res = 120)
fourfoldplot(as.table(hasil_cm$table), color = c("lightblue", "lightgreen"),
             main = "Confusion Matrix Random Forest")
dev.off()

# Menampilkan grafik di panel Plots jika program dijalankan melalui RStudio
if (interactive()) {
  fourfoldplot(as.table(hasil_cm$table), color = c("lightblue", "lightgreen"),
               main = "Confusion Matrix Random Forest")
}



# 4. UNSUPERVISED LEARNING: CLUSTERING SISWA
cat("\n====================================\n")
cat("CLUSTERING SISWA\n")
cat("====================================\n")

# Mengambil variabel angka saja; NIS dan Status_Smt2 tidak ikut digunakan
kolom_angka <- names(student_integrated)[sapply(student_integrated, is.numeric)]
data_cluster <- student_integrated[, kolom_angka, drop = FALSE]

# Menyamakan skala setiap variabel
data_cluster_scaled <- scale(data_cluster)

# Membentuk tiga kelompok siswa menggunakan K-means
set.seed(42)
hasil_cluster <- kmeans(data_cluster_scaled, centers = 3, nstart = 25)

# Menambahkan nomor cluster ke data siswa
student_clustered <- student_integrated
student_clustered$Cluster <- as.factor(hasil_cluster$cluster)

cat("Jumlah siswa pada setiap cluster:\n")
print(table(student_clustered$Cluster))

# Menyimpan hasil clustering
write.csv(
  student_clustered,
  file.path(folder_hasil, "student_clustered.csv"),
  row.names = FALSE
)

# Membuat dan menyimpan grafik clustering
warna_cluster <- c("red", "blue", "green")
png(file.path(folder_hasil, "hasil_clustering.png"), width = 1000, height = 800, res = 120)
plot(
  student_integrated$Kehadiran_Persen,
  student_integrated$Rata_Nilai_Smt1,
  col = warna_cluster[hasil_cluster$cluster],
  pch = 19,
  xlab = "Persentase Kehadiran",
  ylab = "Rata-rata Nilai Semester 1",
  main = "Hasil Clustering Siswa"
)
legend("bottomright", legend = c("Cluster 1", "Cluster 2", "Cluster 3"),
       col = warna_cluster, pch = 19)
dev.off()

if (interactive()) {
  plot(
    student_integrated$Kehadiran_Persen,
    student_integrated$Rata_Nilai_Smt1,
    col = warna_cluster[hasil_cluster$cluster],
    pch = 19,
    xlab = "Persentase Kehadiran",
    ylab = "Rata-rata Nilai Semester 1",
    main = "Hasil Clustering Siswa"
  )
  legend("bottomright", legend = c("Cluster 1", "Cluster 2", "Cluster 3"),
         col = warna_cluster, pch = 19)
}



# 5. REGRESI LINEAR DATA ADVERTISING
cat("\n====================================\n")
cat("REGRESI LINEAR ADVERTISING\n")
cat("====================================\n")

# Membagi data Advertising menjadi 80% training dan 20% testing
set.seed(42)
baris_train_regresi <- createDataPartition(
  advertising$Sales,
  p = 0.80,
  list = FALSE
)

train_regresi <- advertising[baris_train_regresi, ]
test_regresi <- advertising[-baris_train_regresi, ]

cat("Jumlah data training regresi:", nrow(train_regresi), "\n")
cat("Jumlah data testing regresi:", nrow(test_regresi), "\n")

# Membuat model regresi linear untuk memprediksi Sales
model_regresi <- lm(
  Sales ~ TV + Radio + Newspaper,
  data = train_regresi
)

cat("\nRingkasan model regresi:\n")
print(summary(model_regresi))

# Melakukan prediksi Sales pada data testing
prediksi_sales <- predict(model_regresi, newdata = test_regresi)

# Menghitung MAE, RMSE, dan R-squared
mae <- mean(abs(test_regresi$Sales - prediksi_sales))
rmse <- sqrt(mean((test_regresi$Sales - prediksi_sales)^2))
r_squared <- 1 - sum((test_regresi$Sales - prediksi_sales)^2) /
  sum((test_regresi$Sales - mean(test_regresi$Sales))^2)

cat("\nHasil evaluasi regresi:\n")
cat("MAE      :", round(mae, 4), "\n")
cat("RMSE     :", round(rmse, 4), "\n")
cat("R-squared:", round(r_squared, 4), "\n")

# Menyimpan tabel metrik regresi
regression_metrics <- data.frame(
  Metrik = c("MAE", "RMSE", "R-squared"),
  Nilai = c(mae, rmse, r_squared)
)
write.csv(
  regression_metrics,
  file.path(folder_hasil, "regression_metrics.csv"),
  row.names = FALSE
)

# Menyimpan hasil prediksi regresi
regression_predictions <- data.frame(
  Sales_Aktual = test_regresi$Sales,
  Sales_Prediksi = prediksi_sales
)
write.csv(
  regression_predictions,
  file.path(folder_hasil, "regression_predictions.csv"),
  row.names = FALSE
)

# Membuat dan menyimpan grafik nilai aktual dan prediksi
png(file.path(folder_hasil, "regresi_aktual_prediksi.png"), width = 1000, height = 800, res = 120)
plot(
  test_regresi$Sales,
  prediksi_sales,
  xlab = "Sales Aktual",
  ylab = "Sales Prediksi",
  main = "Sales Aktual dan Prediksi",
  pch = 19
)
abline(0, 1, col = "red", lwd = 2)
dev.off()

if (interactive()) {
  plot(
    test_regresi$Sales,
    prediksi_sales,
    xlab = "Sales Aktual",
    ylab = "Sales Prediksi",
    main = "Sales Aktual dan Prediksi",
    pch = 19
  )
  abline(0, 1, col = "red", lwd = 2)
}



# 6. MEMERIKSA DAFTAR FILE HASIL
cat("\n====================================\n")
cat("DAFTAR FILE YANG DIHASILKAN\n")
cat("====================================\n")
print(list.files(folder_hasil))

cat("\nLokasi penyimpanan:")
cat(folder_hasil, "\n")
cat("Program selesai dijalankan.\n")
