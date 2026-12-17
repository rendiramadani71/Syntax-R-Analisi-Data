
paket <- c("tidyverse", "janitor")
baru <- paket[!paket %in% rownames(installed.packages())]
if (length(baru)) install.packages(baru)
library(tidyverse)
library(janitor)

file_path <- file.choose()
output_dir <- file.path(dirname(file_path), "hasil_eda")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

simpan_plot <- function(p, nama, w = 8, h = 5) {
  ggsave(file.path(output_dir, nama), p, width = w, height = h, dpi = 300)
}

# 1. IMPORT
data_raw <- read_csv(file_path, na = c("", "NA", "N/A", "NULL", "null"),
                     show_col_types = FALSE)
cat("\nDATA AWAL:", nrow(data_raw), "baris x", ncol(data_raw), "kolom\n")
write_csv(data_raw, file.path(output_dir, "data_awal_import.csv"))

# 2. PEMERIKSAAN AWAL
missing_report <- tibble(
  variabel = names(data_raw),
  jumlah_missing = map_int(data_raw, ~sum(is.na(.x))),
  persen_missing = round(map_dbl(data_raw, ~mean(is.na(.x))*100), 2)
)
print(missing_report)
write_csv(missing_report, file.path(output_dir, "laporan_missing_value.csv"))

jumlah_duplikat <- sum(duplicated(data_raw))
data_duplikat <- data_raw %>% filter(duplicated(data_raw))
write_csv(data_duplikat, file.path(output_dir, "baris_duplikat.csv"))
cat("Jumlah baris duplikat:", jumlah_duplikat, "\n")

# 3. CLEANING
data_clean <- data_raw %>%
  clean_names() %>%
  mutate(across(where(is.character), str_trim))

kolom_wajib <- c("hours_studied", "previous_scores",
                 "extracurricular_activities", "sleep_hours",
                 "sample_question_papers_practiced", "performance_index")
kolom_hilang <- setdiff(kolom_wajib, names(data_clean))
if (length(kolom_hilang)) {
  stop(paste("Kolom tidak ditemukan:", paste(kolom_hilang, collapse = ", "),
             "- periksa nama kolom dataset."))
}

data_clean <- data_clean %>%
  mutate(
    extracurricular_activities = case_when(
      str_to_lower(extracurricular_activities) == "yes" ~ "Yes",
      str_to_lower(extracurricular_activities) == "no" ~ "No",
      TRUE ~ extracurricular_activities
    ),
    across(c(hours_studied, previous_scores, sleep_hours,
             sample_question_papers_practiced, performance_index),
           ~parse_number(as.character(.x)))
  ) %>%
  distinct()

duplikat_dihapus <- nrow(data_raw) - nrow(data_clean)

validasi_nilai <- tibble(
  pemeriksaan = c("Hours Studied di luar 0-24",
                  "Previous Scores di luar 0-100",
                  "Sleep Hours di luar 0-24",
                  "Sample Question Papers Practiced negatif",
                  "Performance Index di luar 0-100",
                  "Kategori ekstrakurikuler selain Yes/No"),
  jumlah = c(
    sum(data_clean$hours_studied < 0 | data_clean$hours_studied > 24, na.rm=TRUE),
    sum(data_clean$previous_scores < 0 | data_clean$previous_scores > 100, na.rm=TRUE),
    sum(data_clean$sleep_hours < 0 | data_clean$sleep_hours > 24, na.rm=TRUE),
    sum(data_clean$sample_question_papers_practiced < 0, na.rm=TRUE),
    sum(data_clean$performance_index < 0 | data_clean$performance_index > 100, na.rm=TRUE),
    sum(!data_clean$extracurricular_activities %in% c("Yes","No") &
          !is.na(data_clean$extracurricular_activities))
  )
)
print(validasi_nilai)
write_csv(validasi_nilai, file.path(output_dir, "laporan_validasi_nilai.csv"))

missing_after <- tibble(
  variabel = names(data_clean),
  jumlah_missing = map_int(data_clean, ~sum(is.na(.x))),
  persen_missing = round(map_dbl(data_clean, ~mean(is.na(.x))*100), 2)
)
write_csv(missing_after, file.path(output_dir, "missing_setelah_cleaning.csv"))

# Simpan dengan nama file yang sama persis dengan yang digunakan pada EDA.
write_csv(data_clean, file.path(output_dir, "Student_Performance_Cleaned.csv"))

cat("\nRINGKASAN CLEANING\n")
cat("Baris awal:", nrow(data_raw), "\nBaris bersih:", nrow(data_clean),
    "\nDuplikat dihapus:", duplikat_dihapus, "\n")

# 4. TABEL EDA - menggunakan data_clean langsung (tanpa read.csv ulang)
variabel_numerik <- c("hours_studied", "previous_scores", "sleep_hours",
                      "sample_question_papers_practiced", "performance_index")
numeric_data <- data_clean %>% select(all_of(variabel_numerik))

statistik_deskriptif <- numeric_data %>%
  pivot_longer(everything(), names_to="variabel", values_to="nilai") %>%
  group_by(variabel) %>%
  summarise(
    N=sum(!is.na(nilai)), Missing=sum(is.na(nilai)),
    Mean=if(all(is.na(nilai))) NA_real_ else mean(nilai,na.rm=TRUE),
    SD=if(sum(!is.na(nilai))<2) NA_real_ else sd(nilai,na.rm=TRUE),
    Minimum=if(all(is.na(nilai))) NA_real_ else min(nilai,na.rm=TRUE),
    Q1=if(all(is.na(nilai))) NA_real_ else as.numeric(quantile(nilai,.25,na.rm=TRUE)),
    Median=if(all(is.na(nilai))) NA_real_ else median(nilai,na.rm=TRUE),
    Q3=if(all(is.na(nilai))) NA_real_ else as.numeric(quantile(nilai,.75,na.rm=TRUE)),
    Maksimum=if(all(is.na(nilai))) NA_real_ else max(nilai,na.rm=TRUE),
    .groups="drop"
  ) %>% mutate(across(where(is.numeric), ~round(.x,2)))
print(statistik_deskriptif)
write_csv(statistik_deskriptif, file.path(output_dir,"tabel_statistik_deskriptif.csv"))

tabel_frekuensi_ekstrakurikuler <- data_clean %>%
  count(extracurricular_activities, name="Frekuensi") %>%
  mutate(Persentase=round(Frekuensi/sum(Frekuensi)*100,2))
print(tabel_frekuensi_ekstrakurikuler)
write_csv(tabel_frekuensi_ekstrakurikuler,
          file.path(output_dir,"tabel_frekuensi_ekstrakurikuler.csv"))

tabel_perbandingan_aktivitas <- data_clean %>%
  group_by(extracurricular_activities) %>%
  summarise(
    Jumlah=sum(!is.na(performance_index)),
    Rata_rata=mean(performance_index,na.rm=TRUE),
    Median=median(performance_index,na.rm=TRUE),
    SD=sd(performance_index,na.rm=TRUE),
    Minimum=min(performance_index,na.rm=TRUE),
    Maksimum=max(performance_index,na.rm=TRUE), .groups="drop"
  ) %>% mutate(across(where(is.numeric), ~round(.x,2)))
print(tabel_perbandingan_aktivitas)
write_csv(tabel_perbandingan_aktivitas,
          file.path(output_dir,"tabel_perbandingan_aktivitas.csv"))

matriks_korelasi <- cor(numeric_data, use="pairwise.complete.obs", method="pearson")
print(round(matriks_korelasi,3))
write_csv(as.data.frame(round(matriks_korelasi,3)) %>% rownames_to_column("variabel"),
          file.path(output_dir,"tabel_matriks_korelasi.csv"))

prediktor <- setdiff(variabel_numerik,"performance_index")
korelasi_performance <- tibble(
  Variabel=prediktor,
  Korelasi=map_dbl(prediktor, ~cor(data_clean[[.x]],
    data_clean$performance_index, use="complete.obs", method="pearson"))
) %>% mutate(Korelasi=round(Korelasi,3))
print(korelasi_performance)
write_csv(korelasi_performance,
          file.path(output_dir,"tabel_korelasi_performance.csv"))

# 5. OUTLIER IQR: ditandai untuk ditinjau, tidak otomatis dihapus
tabel_outlier <- map_dfr(variabel_numerik, function(v) {
  x <- data_clean[[v]]
  z <- x[!is.na(x)]
  if (!length(z)) return(tibble(Variabel=v, Q1=NA_real_, Q3=NA_real_,
    IQR=NA_real_, Batas_Bawah=NA_real_, Batas_Atas=NA_real_,
    Jumlah_Outlier=0L, Persentase_Outlier=NA_real_))
  q1 <- quantile(z,.25); q3 <- quantile(z,.75); iq <- IQR(z)
  nout <- sum(z < q1-1.5*iq | z > q3+1.5*iq)
  tibble(Variabel=v,Q1=as.numeric(q1),Q3=as.numeric(q3),IQR=iq,
    Batas_Bawah=as.numeric(q1-1.5*iq),Batas_Atas=as.numeric(q3+1.5*iq),
    Jumlah_Outlier=nout,Persentase_Outlier=nout/length(z)*100)
}) %>% mutate(across(where(is.numeric), ~round(.x,2)))
print(tabel_outlier)
write_csv(tabel_outlier, file.path(output_dir,"tabel_identifikasi_outlier.csv"))

observasi_outlier <- map_dfr(variabel_numerik, function(v) {
  x <- data_clean[[v]]; z <- x[!is.na(x)]
  if (!length(z)) return(tibble())
  q1 <- quantile(z,.25); q3 <- quantile(z,.75); iq <- IQR(z)
  idx <- which(!is.na(x) & (x < q1-1.5*iq | x > q3+1.5*iq))
  if (!length(idx)) return(tibble())
  tibble(Nomor_Baris_Data_Bersih=idx,Variabel=v,Nilai=x[idx],
         Batas_Bawah=as.numeric(q1-1.5*iq),Batas_Atas=as.numeric(q3+1.5*iq))
})
write_csv(observasi_outlier, file.path(output_dir,"observasi_outlier_iqr.csv"))

# 6. VISUALISASI
for (v in variabel_numerik) {
  p <- ggplot(data_clean,aes(x=.data[[v]])) +
    geom_histogram(bins=30,fill="steelblue",color="white",na.rm=TRUE) +
    labs(title=paste("Distribusi",str_to_title(str_replace_all(v,"_"," "))),
         x=str_to_title(str_replace_all(v,"_"," ")),y="Frekuensi") +
    theme_minimal()
  simpan_plot(p,paste0("histogram_",v,".png"))
}
for (v in variabel_numerik) {
  p <- ggplot(data_clean,aes(y=.data[[v]])) +
    geom_boxplot(fill="lightblue",color="gray30",na.rm=TRUE) +
    labs(title=paste("Boxplot",str_to_title(str_replace_all(v,"_"," "))),
         x=NULL,y=str_to_title(str_replace_all(v,"_"," "))) +
    theme_minimal()
  simpan_plot(p,paste0("boxplot_",v,".png"),6,5)
}
p_ekskul <- ggplot(data_clean,aes(x=extracurricular_activities)) +
  geom_bar(fill="darkseagreen3",na.rm=TRUE) +
  labs(title="Frekuensi Aktivitas Ekstrakurikuler",
       x="Aktivitas Ekstrakurikuler",y="Jumlah") + theme_minimal()
simpan_plot(p_ekskul,"bar_aktivitas_ekstrakurikuler.png")

for (v in prediktor) {
  p <- ggplot(data_clean,aes(x=.data[[v]],y=performance_index)) +
    geom_point(alpha=.35,color="steelblue",na.rm=TRUE) +
    geom_smooth(method="lm",se=TRUE,color="firebrick",na.rm=TRUE) +
    labs(title=paste(str_to_title(str_replace_all(v,"_"," ")),
                     "dan Performance Index"),
         x=str_to_title(str_replace_all(v,"_"," ")),
         y="Performance Index") + theme_minimal()
  simpan_plot(p,paste0("scatter_",v,"_performance_index.png"))
}

korelasi_long <- as.data.frame(matriks_korelasi) %>%
  rownames_to_column("variabel_1") %>%
  pivot_longer(-variabel_1,names_to="variabel_2",values_to="korelasi")
p_korelasi <- ggplot(korelasi_long,aes(variabel_1,variabel_2,fill=korelasi)) +
  geom_tile(color="white") +
  geom_text(aes(label=round(korelasi,2)),size=3) +
  scale_fill_gradient2(low="firebrick",mid="white",high="steelblue",
                       midpoint=0,limits=c(-1,1),na.value="grey90") +
  labs(title="Matriks Korelasi Variabel Numerik",x=NULL,y=NULL,fill="Korelasi") +
  theme_minimal() + theme(axis.text.x=element_text(angle=45,hjust=1))
simpan_plot(p_korelasi,"heatmap_korelasi.png",9,7)

# 7. RINGKASAN DAN SELESAI
sink(file.path(output_dir,"ringkasan_eda.txt"))
cat("RINGKASAN DATA WRANGLING DAN EDA\nTanggal:",as.character(Sys.Date()),"\n")
cat("Dimensi awal:",nrow(data_raw),"x",ncol(data_raw),"\n")
cat("Dimensi bersih:",nrow(data_clean),"x",ncol(data_clean),"\n")
cat("Duplikat dihapus:",duplikat_dihapus,"\n\n")
cat("Missing setelah cleaning:\n"); print(missing_after)
cat("\nValidasi nilai:\n"); print(validasi_nilai)
cat("\nStatistik deskriptif:\n"); print(statistik_deskriptif)
cat("\nFrekuensi ekstrakurikuler:\n"); print(tabel_frekuensi_ekstrakurikuler)
cat("\nKorelasi Performance Index:\n"); print(korelasi_performance)
cat("\nOutlier IQR:\n"); print(tabel_outlier)
sink()

cat("\nSELESAI! Seluruh hasil tersimpan di:\n",output_dir,"\n")
cat("Data bersih:",nrow(data_clean),"baris x",ncol(data_clean),"kolom\n")


# Import data
data <- read.csv("C:/Users/Asus/Downloads/Student_Performance.csv")

# Melihat data
head(data)
str(data)
dim(data)
names(data)

# Memeriksa data
colSums(is.na(data))
sum(duplicated(data))

# Mengubah variabel Extracurricular Activities menjadi numerik
data$Extracurricular.Activities <- ifelse(
  tolower(trimws(data$Extracurricular.Activities)) == "yes",
  1,
  0
)

# Memeriksa hasil pengkodean
table(data$`Extracurricular Activities`)

# Membagi data menjadi training dan testing
set.seed(123)

indeks <- sample(
  1:nrow(data),
  size = floor(0.8 * nrow(data))
)

data_train <- data[indeks, ]
data_test <- data[-indeks, ]

# Melihat jumlah data training dan testing
nrow(data_train)
nrow(data_test)

# Membentuk model regresi linear berganda
model <- lm(
  Performance.Index ~
    Hours.Studied +
    Previous.Scores +
    Extracurricular.Activities +
    Sleep.Hours +
    Sample.Question.Papers.Practiced,
  data = data_train
)

# Melihat hasil regresi
summary(model)

# Melihat koefisien regresi
coef(model)

# Melakukan prediksi menggunakan data testing
prediksi <- predict(model, newdata = data_test)

# Mengambil nilai aktual
aktual <- data_test$Performance.Index

# Menghitung nilai evaluasi model
R2 <- 1 - sum((aktual - prediksi)^2) /
  sum((aktual - mean(aktual))^2)

MSE <- mean((aktual - prediksi)^2)

MAE <- mean(abs(aktual - prediksi))

# Menampilkan hasil evaluasi
hasil_evaluasi <- data.frame(
  Ukuran = c("R-squared", "MSE", "MAE"),
  Hasil = c(R2, MSE, MAE)
)

print(hasil_evaluasi)

# Membandingkan hasil dengan artikel
perbandingan <- data.frame(
  Ukuran = c("R-squared", "MSE", "MAE"),
  Hasil_Artikel = c(0.98, 4.22, 1.62),
  Hasil_Reproduksi = c(R2, MSE, MAE)
)

perbandingan$Selisih <- abs(
  perbandingan$Hasil_Artikel -
    perbandingan$Hasil_Reproduksi
)

print(perbandingan)

# Melihat hasil prediksi
hasil_prediksi <- data.frame(
  Aktual = aktual,
  Prediksi = prediksi
)

head(hasil_prediksi)

# Menyimpan hasil analisis
write.csv(
  hasil_evaluasi,
  "hasil_evaluasi_regresi.csv",
  row.names = FALSE
)

write.csv(
  perbandingan,
  "perbandingan_hasil_regresi.csv",
  row.names = FALSE
)

write.csv(
  hasil_prediksi,
  "hasil_prediksi_regresi.csv",
  row.names = FALSE
)
