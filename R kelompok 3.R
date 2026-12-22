# 1. Baca file CSV di folder aktif (ganti nama file jika punya lebih dari 1 CSV)
file_csv <- list.files(pattern = "\\.csv$")[1]
df_raw   <- read.csv(file_csv, stringsAsFactors = FALSE)

# 2. Samakan nama kolom & bersihkan kolom pm10 menjadi angka
names(df_raw) <- tolower(names(df_raw))
df_raw$pm10   <- suppressWarnings(as.numeric(df_raw$pm10))
df_valid      <- df_raw[!is.na(df_raw$pm10), ]

# 3. Hitung rata-rata dan median
mean_pm10 <- mean(df_valid$pm10)
med_pm10  <- median(df_valid$pm10)

# 4. Atur tata letak 2 panel atas-bawah (rasio tinggi 3:1)
layout(matrix(c(1, 2), nrow = 2), heights = c(3, 1.3))

# --- PANEL ATAS: HISTOGRAM ---
par(mar = c(0.5, 4.5, 3, 2))
h <- hist(df_valid$pm10,
          breaks = seq(0, max(110, max(df_valid$pm10) + 5), by = 3),
          xlim = c(0, 110),
          col = "#F28E2B", border = "white",
          main = "Distribusi & Deteksi Nilai Ekstrem Indeks PM10 di Stasiun DKI1 (Bundaran HI)",
          ylab = "Frekuensi (Hari)", xlab = "", xaxt = "n", las = 1)

abline(v = mean_pm10, col = "#1F3B4D", lty = 2, lwd = 2)
abline(v = med_pm10,  col = "#1F77B4", lty = 3, lwd = 2.2)

y_atas <- max(h$counts) * 0.92
text(mean_pm10 + 1.5, y_atas, labels = paste0("Rata-rata = ", round(mean_pm10, 2)),
     col = "#1F3B4D", adj = 0, cex = 0.85, font = 2)
text(med_pm10 - 1.5, y_atas * 0.88, labels = paste0("Median = ", round(med_pm10, 1)),
     col = "#1F77B4", adj = 1, cex = 0.85, font = 2)

# --- PANEL BAWAH: BOXPLOT HORIZONTAL ---
par(mar = c(4.5, 4.5, 0.5, 2))
boxplot(df_valid$pm10, horizontal = TRUE, ylim = c(0, 110),
        col = "#F5B041", border = "#333333",
        outpch = 16, outcol = "#8B0000", outcex = 0.8,
        xlab = "Indeks PM10 (ISPU)", frame = FALSE)

layout(1)
