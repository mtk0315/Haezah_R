hasil_biseksi <- biseksi(
  f = f,
  a = 1,
  b = 2,
  tol = 1e-6
)

hasil_biseksi$akar
hasil_biseksi$tabel

# Visualisasi konvergensi biseksi
plot(
  hasil_biseksi$tabel$iterasi,
  hasil_biseksi$tabel$c,
  type = "b",
  xlab = "Iterasi",
  ylab = "Estimasi akar",
  main = "Konvergensi Metode Biseksi"
)
abline(h = hasil_biseksi$akar, lty = 2)