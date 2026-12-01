# Denyut Harga Jogja: Tren dan Pola Musiman Inflasi Bulanan Provinsi DIY

**Dashboard interaktif:** https://connect.posit.cloud/shofisalsabila/content/01a22bd8-b581-e51d-7c66-d47c8165df11

Analisis runtun waktu dasar dengan R atas inflasi bulanan (month-to-month) Provinsi DI Yogyakarta, Januari 2019 – Oktober 2026. Analisis ini bersifat **deskriptif**: tidak menguji penyebab dan tidak meramal.

## Pertanyaan analisis
1. Ke arah mana inflasi bulanan DIY bergerak dari waktu ke waktu?
2. Apakah bulan tertentu cenderung lebih tinggi atau lebih rendah setiap tahun?
3. Seberapa besar naik-turun itu yang bersifat musiman dibanding acak?
4. Apakah inflasi tahunan (y-on-y) DIY bergerak searah dengan inflasi nasional?

## Sumber data
- BPS Provinsi DI Yogyakarta, tabel *Indeks Harga Konsumen dan Inflasi Bulanan (Persen)*: https://yogyakarta.bps.go.id/id/statistics-table/2/MzM0IzI=/indeks-harga-konsumen-dan-inflasi-bulanan--persen-.html 
- Diunduh 29 November 2026. Cakupan: 94 bulan (Jan 2019 – Okt 2026). November–Desember 2026 belum terbit.
- File mentah: `data/raw/`; data bersih: `data/clean/inflasi_diy_bulanan.csv`.
- Inflasi nasional y-on-y: tabel Bank Indonesia (https://www.bi.go.id/id/statistik/indikator/data-inflasi.aspx), disalin ke `data/raw/inflasi_nasional_bi_yoy.txt` pada. Data sampai September 2026.

## Metode singkat
1. **Pembersihan:** tabel BPS berbentuk lebar diubah menjadi satu baris per bulan. Dipakai kolom inflasi m-to-m resmi, bukan dihitung ulang dari IHK, karena tahun dasar IHK berubah (terlihat dari lompatan IHK pada Jan 2020 dan Jan 2024).
2. **Eksplorasi:** rata-rata dan median per bulan, plus uji kepekaan dengan membuang 2025.
3. **Dekomposisi STL** (model aditif, `robust = TRUE`, pola musiman `periodic`) pada deret waktu bulanan.
4. **Perbandingan DIY vs nasional:** inflasi y-on-y DIY diturunkan dari m-to-m BPS dengan mengalikan 12 faktor bulanan terakhir, (1+m1/100)×…×(1+m12/100)−1, lalu dibandingkan dengan y-on-y nasional (Des 2019 – Sep 2026). Rumus dicek terhadap dua angka y-on-y DIY yang diterbitkan BPS (Mar dan Apr 2025); selisihnya 0,01 poin akibat pembulatan.

## Tiga temuan utama
**1. Inflasi bulanan umumnya kecil, dengan satu tahun yang ekstrem.** Separuh bulan berada di antara 0,05% dan 0,42% (median 0,23%). Nilai terendah (−0,86%, Feb 2025) dan tertinggi (+1,67%, Apr 2025) terjadi di tahun yang sama dan masuk ke komponen *sisa*, bukan pola tahunan.

**2. Ada pola musiman yang konsisten di akhir dan pertengahan tahun.** Desember cenderung paling tinggi (komponen musiman +0,34 poin persentase), sedangkan Juli–Agustus cenderung rendah (Agustus −0,21). Pola ini tetap terlihat dengan maupun tanpa 2025 (rata-rata Desember 0,54 vs 0,52; Agustus 0,00 vs 0,03).

**3. Pola musiman lemah dibanding variasi acak.** Simpangan baku komponen musiman 0,14, sedangkan komponen sisa 0,31. Angka Januari–April sensitif terhadap 2025 (mis. rata-rata April 0,43 menjadi 0,25 tanpa 2025), sehingga bulan-bulan itu tidak bisa disimpulkan "musiman tinggi".

## Grafik
![Tren](output/grafik1_tren.png)
![Antartahun](output/grafik2_antartahun.png)
![Dekomposisi STL](output/grafik3_stl.png)

## Keterbatasan
- Hanya 7–8 siklus tahunan, dan masa COVID-19 (2020–2021) ikut terhitung.
- STL `periodic` mengasumsikan pola musiman **sama setiap tahun**; pergeseran pola tidak terdeteksi. Perpindahan Ramadan/Idulfitri antar bulan Masehi mungkin berpengaruh, tetapi ini dugaan dan tidak diuji.
- Tahun 2025 memuat nilai ekstrem pada Jan–Apr yang tidak dikoreksi dan tidak dibuang; penyebabnya tidak diuji di sini.
- Dua sel IHK di tabel sumber tampak janggal (Jan 2023 dan Mar 2025: nilainya sama dengan bulan/tahun lain dan tidak cocok dengan m-to-m terbit). Kolom IHK tidak dipakai untuk analisis.
- Tahun dasar IHK berubah dan cakupan wilayah hitungan IHK mungkin berubah antarperiode; hal ini belum dipastikan.
- Hanya inflasi umum; tidak ada pemisahan per kelompok pengeluaran.
- Y-on-y DIY adalah angka turunan, bukan angka terbitan langsung BPS (galat pembulatan sekitar 0,01–0,02 poin).
- Bobot belanja DIY dan nasional berbeda, dan y-on-y menghapus pola musiman, sehingga perbandingan ini tidak bisa menyimpulkan perbedaan pola musiman.

## Cara menjalankan
Buka `inflasi-diy.Rproj` di RStudio → *Session → Restart R* → *Source* `analisis_inflasi_diy.R`. Dibuat dengan R 4.4.1; paket: `tidyverse`, `lubridate`.
Dashboard interaktif: setelah skrip analisis dijalankan, buka `app.R` di RStudio lalu klik *Run App* (butuh paket `shiny`).

## Struktur repositori
```
inflasi-diy/
├── README.md
├── analisis_inflasi_diy.R
├── app.R
├── data/raw/inflasi_diy_bps_mentah.csv
├── data/clean/inflasi_diy_bulanan.csv
└── output/   (grafik dan tabel hasil)
```

Dibuat oleh Shofi Salsabila, Statistika UII — https://github.com/24611052-sho
