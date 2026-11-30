# =====================================================
# Analisis Tren dan Pola Musiman Inflasi Bulanan Provinsi DIY
# Sumber data : BPS Provinsi DI Yogyakarta (diunduh 29 Nov 2026)
# Cara pakai  : buka proyek inflasi-diy.Rproj, lalu jalankan semua baris
#               (Session > Restart R, lalu Source / Ctrl+Shift+S)
# =====================================================

# 0. Paket dan pengaturan awal ------------------------
library(tidyverse)
library(lubridate)

dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

nama_bulan  <- c("Januari","Februari","Maret","April","Mei","Juni",
                 "Juli","Agustus","September","Oktober","November","Desember")
nama_pendek <- c("Jan","Feb","Mar","Apr","Mei","Jun",
                 "Jul","Agu","Sep","Okt","Nov","Des")
sumber <- "Sumber: BPS Provinsi DI Yogyakarta (diunduh 29 Nov 2026)"


# 1. Impor dan pembersihan data -------------------------
# Baca mentah: semua kolom sebagai teks, tanpa nama kolom,
# karena header file BPS bertingkat (tahun ada di baris ke-3)
mentah <- read_csv("data/raw/inflasi_diy_bps_mentah.csv",
                   col_names = FALSE,
                   col_types = cols(.default = col_character()))

tahun <- as.character(mentah[3, 2:9])   # "2019" ... "2026"
bulan_lengkap <- mentah[4:15, ]         # 12 baris bulan

# Blok IHK dan blok Inflasi, masing-masing diubah dari lebar ke panjang
ihk <- bulan_lengkap[, 1:9] |>
  set_names(c("bulan", tahun)) |>
  pivot_longer(-bulan, names_to = "tahun", values_to = "ihk")

inflasi <- bulan_lengkap[, c(1, 10:17)] |>
  set_names(c("bulan", tahun)) |>
  pivot_longer(-bulan, names_to = "tahun", values_to = "inflasi_mtm")

# Gabungkan, ubah tipe data, buang bulan yang belum terbit ("-")
data_bersih <- ihk |>
  left_join(inflasi, by = c("bulan", "tahun")) |>
  mutate(
    tahun    = as.integer(tahun),
    bulan_no = match(bulan, nama_bulan),
    across(c(ihk, inflasi_mtm), ~ as.numeric(na_if(.x, "-"))),
    tanggal  = make_date(tahun, bulan_no, 1)
  ) |>
  filter(!is.na(inflasi_mtm)) |>
  arrange(tanggal) |>
  select(tanggal, tahun, bulan_no, bulan, ihk, inflasi_mtm)

# Pemeriksaan (berhenti dengan pesan jelas kalau ada yang tidak sesuai)
# Kalau nanti data diperbarui, sesuaikan angka 94 ini.
stopifnot("Jumlah baris bukan 94" = nrow(data_bersih) == 94,
          "Ada NA di inflasi_mtm" = sum(is.na(data_bersih$inflasi_mtm)) == 0,
          "Ada tanggal ganda"     = anyDuplicated(data_bersih$tanggal) == 0)
print(range(data_bersih$tanggal))
print(summary(data_bersih$inflasi_mtm))
print(head(data_bersih, 3)); print(tail(data_bersih, 3))

write_csv(data_bersih, "data/clean/inflasi_diy_bulanan.csv")


# 2. Eksplorasi -----------------------------------------
# 2a. Lima bulan inflasi tertinggi dan terendah
print(data_bersih |> slice_max(inflasi_mtm, n = 5) |> select(tanggal, inflasi_mtm))
print(data_bersih |> slice_min(inflasi_mtm, n = 5) |> select(tanggal, inflasi_mtm))

# 2b. Ringkasan per bulan kalender, DENGAN semua tahun
ringkas_semua <- data_bersih |>
  group_by(bulan_no, bulan) |>
  summarise(rata2  = round(mean(inflasi_mtm), 3),
            median = median(inflasi_mtm), .groups = "drop")

# 2c. Uji kepekaan: ringkasan yang sama TANPA 2025
ringkas_tanpa2025 <- data_bersih |>
  filter(tahun != 2025) |>
  group_by(bulan_no, bulan) |>
  summarise(rata2  = round(mean(inflasi_mtm), 3),
            median = median(inflasi_mtm), .groups = "drop")

# 2d. Bandingkan berdampingan
perbandingan <- left_join(ringkas_semua, ringkas_tanpa2025,
                          by = c("bulan_no", "bulan"),
                          suffix = c("_semua", "_tanpa2025"))
print(perbandingan, n = 12, width = Inf)
write_csv(perbandingan, "output/uji_kepekaan_tanpa2025.csv")


# 3. Grafik 1 dan Grafik 2 ------------------------------
# Grafik 1: tren inflasi bulanan
g1 <- ggplot(data_bersih, aes(x = tanggal, y = inflasi_mtm)) +
  # area abu-abu = penanda KASAR masa COVID-19, bukan batas resmi
  annotate("rect", xmin = as.Date("2020-03-01"), xmax = as.Date("2021-12-31"),
           ymin = -Inf, ymax = Inf, alpha = 0.12) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line() +
  geom_point(size = 1.2) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "Inflasi Bulanan (m-to-m) Provinsi DIY, Jan 2019 - Okt 2026",
       subtitle = "Area abu-abu: Mar 2020 - Des 2021 (penanda kasar masa COVID-19)",
       x = NULL, y = "Inflasi m-to-m (%)", caption = sumber) +
  theme_minimal()
print(g1)
ggsave("output/grafik1_tren.png", g1, width = 10, height = 5, dpi = 300)

# Grafik 2: perbandingan antartahun per bulan (garis)
g2 <- ggplot(data_bersih,
             aes(x = bulan_no, y = inflasi_mtm,
                 color = factor(tahun), group = tahun)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line() +
  geom_point(size = 1.2) +
  scale_x_continuous(breaks = 1:12, labels = nama_pendek) +
  scale_color_viridis_d(name = "Tahun") +
  labs(title = "Inflasi m-to-m per Bulan, Dibandingkan Antartahun",
       x = NULL, y = "Inflasi m-to-m (%)", caption = sumber) +
  theme_minimal()
print(g2)
ggsave("output/grafik2_antartahun.png", g2, width = 10, height = 5, dpi = 300)

# Grafik 2 alternatif (bonus): heatmap tahun x bulan
g2b <- ggplot(data_bersih,
              aes(x = factor(bulan_no, levels = 1:12, labels = nama_pendek),
                  y = factor(tahun))) +
  geom_tile(aes(fill = inflasi_mtm), color = "white") +
  geom_text(aes(label = sprintf("%.2f", inflasi_mtm)), size = 3) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b",
                       midpoint = 0, name = "m-to-m (%)") +
  scale_y_discrete(limits = rev) +
  labs(title = "Heatmap Inflasi m-to-m: Tahun x Bulan",
       x = NULL, y = NULL, caption = sumber) +
  theme_minimal()
print(g2b)
ggsave("output/grafik2b_heatmap.png", g2b, width = 10, height = 5, dpi = 300)


# 4. Dekomposisi STL dan Grafik 3 -----------------------
# Model aditif; STL robust agar nilai ekstrem (mis. 2025) tidak
# terlalu menarik estimasi; s.window = "periodic" = pola musiman
# diasumsikan SAMA tiap tahun.
inflasi_ts <- ts(data_bersih$inflasi_mtm, start = c(2019, 1), frequency = 12)
print(length(inflasi_ts)); print(start(inflasi_ts)); print(end(inflasi_ts))

hasil_stl <- stl(inflasi_ts, s.window = "periodic", robust = TRUE)

komponen <- as_tibble(as.data.frame(hasil_stl$time.series)) |>
  mutate(tanggal  = data_bersih$tanggal,
         bulan_no = data_bersih$bulan_no,
         amatan   = data_bersih$inflasi_mtm)

print(head(komponen))
# cek: data asli = musiman + tren + sisa
print(all.equal(komponen$amatan,
                komponen$seasonal + komponen$trend + komponen$remainder))

# Pola musiman rata-rata per bulan
pola_musiman <- komponen |>
  group_by(bulan_no) |>
  summarise(musiman = round(mean(seasonal), 3), .groups = "drop") |>
  mutate(bulan = nama_pendek[bulan_no])
print(pola_musiman, n = 12)
write_csv(pola_musiman, "output/pola_musiman_stl.csv")

# Perbandingan besar variasi tiap komponen
print(c(sd_musiman = sd(komponen$seasonal),
        sd_sisa    = sd(komponen$remainder),
        sd_data    = sd(komponen$amatan)))

# Grafik 3
g3 <- komponen |>
  pivot_longer(c(amatan, trend, seasonal, remainder),
               names_to = "komponen", values_to = "nilai") |>
  mutate(komponen = factor(komponen,
                           levels = c("amatan", "trend", "seasonal", "remainder"),
                           labels = c("Data asli", "Tren", "Musiman", "Sisa"))) |>
  ggplot(aes(x = tanggal, y = nilai)) +
  geom_line() +
  facet_wrap(~ komponen, ncol = 1, scales = "free_y") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "Dekomposisi STL Inflasi m-to-m Provinsi DIY",
       subtitle = "Model aditif, pola musiman tetap (periodic), robust",
       x = NULL, y = "Inflasi m-to-m (%)", caption = sumber) +
  theme_minimal()
print(g3)
ggsave("output/grafik3_stl.png", g3, width = 10, height = 8, dpi = 300)


# 5. Catatan lingkungan (untuk reproduksibilitas) -------
writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")
message("Selesai. Cek folder output/ untuk grafik dan tabel.")



