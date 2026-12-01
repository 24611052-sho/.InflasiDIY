# =====================================================
# Denyut Harga Jogja (v3)
# Inflasi Provinsi DIY (BPS) dan perbandingan dengan nasional (BI).
# Prasyarat: data/clean/inflasi_diy_bulanan.csv dan data/raw/inflasi_nasional_bi_yoy.txt.
# Paket: shiny, tidyverse, lubridate saja (manifest.json tidak perlu diubah).
# Semua angka dan kalimat temuan dihitung dari data; tidak ada kesimpulan tetap.
# =====================================================
library(shiny)
library(tidyverse)
library(lubridate)

# ---- Data (bagian ini tidak diubah dari versi sebelumnya) ----
nama_bulan  <- c("Januari","Februari","Maret","April","Mei","Juni",
                 "Juli","Agustus","September","Oktober","November","Desember")
nama_pendek <- c("Jan","Feb","Mar","Apr","Mei","Jun","Jul","Agu","Sep","Okt","Nov","Des")
fmt <- function(x) format(round(x, 2), nsmall = 2, decimal.mark = ",")
tgl <- function(d) paste(nama_pendek[month(d)], year(d))

# DIY: inflasi m-to-m BPS
data_bersih <- read_csv("data/clean/inflasi_diy_bulanan.csv", show_col_types = FALSE) |>
  arrange(tanggal)

# Nasional: y-on-y (tabel BI yang disalin ke file teks)
baris <- readLines("data/raw/inflasi_nasional_bi_yoy.txt", warn = FALSE, encoding = "UTF-8")
cocok <- regmatches(baris, regexec("([A-Za-z]+)\\s+([0-9]{4})\\s+(-?[0-9]+,[0-9]+)\\s*%", baris))
mat <- do.call(rbind, cocok[lengths(cocok) == 4])
stopifnot("Data nasional tidak terbaca; cek isi file .txt" = !is.null(mat))
nasional <- tibble(bulan = mat[, 2], tahun = as.integer(mat[, 3]),
                   nasional_yoy = as.numeric(sub(",", ".", mat[, 4]))) |>
  mutate(tanggal = make_date(tahun, match(bulan, nama_bulan), 1)) |>
  arrange(tanggal)

# DIY y-on-y = hasil kali 12 bulan m-to-m terakhir (dihitung lewat log supaya mudah dijumlah)
roll12 <- as.numeric(stats::filter(log(1 + data_bersih$inflasi_mtm / 100), rep(1, 12), sides = 1))
diy_yoy <- data_bersih |> mutate(diy_yoy = (exp(roll12) - 1) * 100) |> select(tanggal, diy_yoy)
banding <- inner_join(diy_yoy, select(nasional, tanggal, nasional_yoy), by = "tanggal") |>
  filter(!is.na(diy_yoy)) |>
  mutate(selisih = diy_yoy - nasional_yoy)

# Dekomposisi STL
inflasi_ts <- ts(data_bersih$inflasi_mtm,
                 start = c(data_bersih$tahun[1], data_bersih$bulan_no[1]), frequency = 12)
komponen <- as_tibble(as.data.frame(stl(inflasi_ts, s.window = "periodic", robust = TRUE)$time.series)) |>
  mutate(tanggal = data_bersih$tanggal, bulan_no = data_bersih$bulan_no, amatan = data_bersih$inflasi_mtm)
pola_musiman <- komponen |> group_by(bulan_no) |>
  summarise(musiman = mean(seasonal), .groups = "drop") |> mutate(bulan = nama_pendek[bulan_no])

# ---- Angka untuk cerita (semua dari data) ----
yoy_terbaru <- diy_yoy |> filter(!is.na(diy_yoy)) |> slice_max(tanggal, n = 1)
fmt_rp   <- function(x) format(round(x), big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
stat_bulan <- function(d) d |> group_by(bulan_no) |> summarise(med = median(inflasi_mtm), .groups = "drop")
bulan_stat <- stat_bulan(data_bersih)
n_tahun  <- max(table(data_bersih$bulan_no))
d2025    <- filter(data_bersih, tahun == 2025)

# ---- Warna dan tema grafik ----
# Tiga warna: tinta (netral), hangat (naik), dingin (turun). Satu aksen: kuning koin.
tinta <- "#1f2a30"; hangat <- "#b5451b"; dingin <- "#2b6a85"; aksen <- "#d9a21b"; abu <- "#8a928f"
arah <- function(x) ifelse(x > 0, "Naik", ifelse(x < 0, "Turun", "Tetap"))
skala_arah <- function(aes_ = "fill", ...) {
  v <- c(Naik = hangat, Turun = dingin, Tetap = abu)
  if (aes_ == "fill") scale_fill_manual(values = v, name = NULL, ...) else scale_color_manual(values = v, name = NULL, ...)
}
tema <- theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(color = "#00000014"),
        text = element_text(color = tinta), axis.text = element_text(color = "#46535a"),
        legend.position = "bottom", plot.background = element_rect(fill = NA, color = NA),
        plot.margin = margin(8, 14, 4, 4))

# Titik tertinggi dan terendah, dihitung dari data, ditulis langsung di grafik
ekstrem <- function(d, x, y, lab) {
  i <- which.max(d[[y]]); j <- which.min(d[[y]])
  tibble(x = d[[x]][c(i, j)], y = d[[y]][c(i, j)], label = lab[c(i, j)], tinggi = c(TRUE, FALSE))
}
lapis_ekstrem <- function(e) list(
  geom_point(data = e, aes(x, y), inherit.aes = FALSE, size = 3, color = tinta),
  geom_text(data = e, aes(x, y, label = label, vjust = ifelse(tinggi, -0.8, 1.8)),
            inherit.aes = FALSE, hjust = "inward", size = 4.2, color = tinta, fontface = "bold"),
  scale_y_continuous(expand = expansion(mult = c(0.2, 0.2))))

grafik_batang <- function(d) {
  e <- ekstrem(d, "tanggal", "inflasi_mtm", paste0(tgl(d$tanggal), ": ", fmt(d$inflasi_mtm), "%"))
  ggplot(d, aes(tanggal, inflasi_mtm, fill = arah(inflasi_mtm))) +
    geom_hline(yintercept = 0, color = abu) + geom_col(width = 25) + lapis_ekstrem(e) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") + skala_arah("fill") +
    labs(x = NULL, y = "Perubahan dibanding bulan lalu (%)") + tema
}
grafik_tren <- function(d, covid = TRUE) {
  e <- ekstrem(d, "tanggal", "inflasi_mtm", paste0(tgl(d$tanggal), ": ", fmt(d$inflasi_mtm), "%"))
  p <- ggplot(d, aes(tanggal, inflasi_mtm))
  if (covid) p <- p + annotate("rect", xmin = as.Date("2020-03-01"), xmax = as.Date("2021-12-31"),
                               ymin = -Inf, ymax = Inf, alpha = 0.12, fill = abu)
  p + geom_hline(yintercept = 0, linetype = "dashed", color = abu) +
    geom_line(color = tinta, linewidth = 0.5) +
    geom_point(aes(color = arah(inflasi_mtm)), size = 2) + skala_arah("color") + lapis_ekstrem(e) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(x = NULL, y = "Perubahan dibanding bulan lalu (%)") + tema
}
grafik_pola <- function(d) {
  m <- stat_bulan(d)
  e <- ekstrem(m, "bulan_no", "med", paste0(nama_pendek[m$bulan_no], ": ", fmt(m$med), "%"))
  ggplot(m, aes(bulan_no, med, fill = arah(med))) +
    geom_hline(yintercept = 0, color = abu) + geom_col(width = 0.7) + lapis_ekstrem(e) +
    scale_x_continuous(breaks = 1:12, labels = nama_pendek) + skala_arah("fill") +
    labs(x = NULL, y = "Nilai tengah per bulan (%)") + tema
}
grafik_banding <- function(d, ringkas = FALSE) {
  long <- d |> select(tanggal, DIY = diy_yoy, Nasional = nasional_yoy) |>
    pivot_longer(-tanggal, names_to = "seri", values_to = "nilai")
  akhir <- long |> group_by(seri) |> slice_max(tanggal, n = 1) |> ungroup() |>
    mutate(vj = ifelse(nilai == max(nilai), -0.9, 1.9))
  ggplot(long, aes(tanggal, nilai, color = seri)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = abu) +
    geom_line(linewidth = 1) +
    geom_text(data = akhir, aes(label = paste0(seri, " ", fmt(nilai), "%"), vjust = vj),
              hjust = 1, size = 4.2, fontface = "bold", show.legend = FALSE) +
    scale_color_manual(values = c(DIY = tinta, Nasional = aksen), guide = "none") +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_y_continuous(expand = expansion(mult = c(0.1, 0.2))) +
    labs(x = NULL, y = "Dibanding bulan yang sama tahun lalu (%)") + tema
}

# ---- Potongan UI ----
kartu <- function(..., class = "") div(class = paste("kartu", class), ...)
ist <- function(teks, arti) tags$span(class = "ist", tabindex = "0", `data-tip` = arti, teks)
mtm <- function() ist("m-to-m", "Perubahan harga dibanding bulan lalu.")
yoy <- function() ist("y-on-y", "Perubahan harga dibanding bulan yang sama tahun lalu.")
median_ <- function() ist("nilai tengah (median)", "Nilai di tengah setelah semua angka diurutkan. Tidak mudah tertarik angka ekstrem.")
nav <- function(id, label, halaman, aktif = FALSE)
  actionLink(id, label, `data-page` = halaman, class = paste("nav-item", if (aktif) "active"))
lipat <- function(judul, ...) tags$details(class = "lipat", tags$summary(judul), ...)

# Koin: warna rata (tanpa gradasi). Tiap mata dibungkus <g> supaya bisa berkedip
# tanpa mengganggu gerak pupil yang mengikuti kursor.
koin <- HTML('<svg id="koin" viewBox="0 0 120 120" width="100%" height="100%" role="img" aria-label="Maskot koin">
<circle cx="60" cy="60" r="54" fill="#d9a21b" stroke="#8a6410" stroke-width="4"/>
<circle cx="60" cy="60" r="44" fill="none" stroke="#8a6410" stroke-width="2" stroke-dasharray="3 4"/>
<g class="mataG"><circle class="mata" cx="42" cy="54" r="13" fill="#fff"/><circle class="pupil" cx="42" cy="54" r="6.5" fill="#1d2b25"/></g>
<g class="mataG"><circle class="mata" cx="78" cy="54" r="13" fill="#fff"/><circle class="pupil" cx="78" cy="54" r="6.5" fill="#1d2b25"/></g>
<path d="M44 82 Q60 94 76 82" fill="none" stroke="#5c430c" stroke-width="4" stroke-linecap="round"/>
</svg>')

css <- "
:root{--tinta:#1f2a30;--hangat:#b5451b;--dingin:#2b6a85;--aksen:#d9a21b;--krem:#f5f0e6;--garis:#d9d2c3;--redam:#56626a}
*{box-sizing:border-box}
body{margin:0;background:var(--krem);color:var(--tinta);font-family:system-ui,-apple-system,'Segoe UI',Roboto,sans-serif;font-size:17px;line-height:1.55}
.container-fluid{padding:0}
.app{display:flex;min-height:100vh}
.sidebar{width:250px;flex-shrink:0;padding:26px 20px;background:var(--tinta);color:var(--krem);position:sticky;top:0;height:100vh;display:flex;flex-direction:column}
.brand{font-weight:700;font-size:18px;margin-bottom:16px}
.maskot{display:flex;flex-direction:column;align-items:center;margin-bottom:18px}
.koin-wrap{width:96px;height:96px}
.gelembung{margin-top:10px;background:var(--krem);color:var(--tinta);font-size:14px;line-height:1.4;padding:8px 12px;border-radius:6px;position:relative;text-align:center}
.gelembung:before{content:'';position:absolute;top:-6px;left:50%;margin-left:-6px;border:6px solid transparent;border-top:0;border-bottom-color:var(--krem)}
.menu{display:flex;flex-direction:column}
.nav-item{display:block;color:#d8d4c8;padding:11px 12px;border-radius:4px;text-decoration:none!important;font-size:15px;min-height:44px}
.nav-item:hover{color:#fff;background:#ffffff14}
.nav-item.active{background:var(--krem);color:var(--tinta);font-weight:600}
.sumber{margin-top:auto;font-size:12px;color:#aab3b0}
.main{flex:1;min-width:0;padding:36px 44px 64px;max-width:1080px}
h1{font-size:clamp(1.9rem,4.6vw,3.1rem);line-height:1.12;font-weight:700;margin:6px 0 14px;max-width:20ch}
h2{font-size:1.9rem;font-weight:700;margin:0 0 6px}
h3{font-size:1.3rem;font-weight:700;margin:4px 0 8px}
h4{font-size:1.1rem;font-weight:700;margin:0 0 8px}
.sub,.kecil{color:var(--redam)}.kecil{font-size:14px}
.kicker,.label,.no{font-size:13px;font-weight:700;letter-spacing:.06em;text-transform:uppercase;color:var(--redam)}
.lead{font-size:1.15rem;max-width:46ch}
.kartu{background:#fffdf8;border:1px solid var(--garis);border-radius:4px;padding:22px 24px;margin-bottom:22px}
.g-ilus{display:grid;grid-template-columns:3fr 2fr;gap:22px;margin:30px 0 8px}
.ilus{background:var(--tinta);color:var(--krem);border-color:var(--tinta)}
.ilus .label{background:var(--aksen);color:var(--tinta);padding:2px 8px;border-radius:3px}
.ilus .kecil{color:#c9ccc4}
.ilus-teks{font-size:clamp(1.4rem,3.6vw,2.1rem);line-height:1.25;font-weight:700;margin:12px 0}
.hasil-hitung{font-weight:600;margin:0}
.bab{display:grid;grid-template-columns:2fr 3fr;gap:30px;align-items:center;padding:34px 0;border-top:1px solid var(--garis)}
.bab.balik{grid-template-columns:3fr 2fr}.bab.balik .bab-teks{order:2}
.bab p{margin:0 0 14px;max-width:44ch}
.btn-teks{background:none;border:0;border-bottom:2px solid var(--tinta);border-radius:0;padding:6px 0;font-weight:600;color:var(--tinta);min-height:44px}
.btn-teks:hover{color:var(--dingin);border-color:var(--dingin)}
.tebak{background:#f0e6cf;border-color:#e2d3ab;max-width:640px;margin:10px 0 0}
.tebak .btn{background:var(--tinta);color:#fff;border-radius:4px;border:0;min-height:44px;padding:0 18px}
.jawaban{border-left:4px solid var(--aksen);padding-left:14px;margin-top:14px}
.ist{border-bottom:1px dotted var(--redam);cursor:help;position:relative}
.ist:hover:after,.ist:focus:after{content:attr(data-tip);position:absolute;left:0;top:1.6em;z-index:20;width:230px;background:var(--tinta);color:#fff;
 font-size:13px;line-height:1.4;font-weight:400;padding:8px 10px;border-radius:4px;text-transform:none;letter-spacing:0}
.lipat{border-top:1px solid var(--garis);padding:10px 0;margin-top:14px}
.lipat summary{cursor:pointer;font-weight:600;min-height:32px}
.shiny-table{width:100%;font-size:14px}
.shiny-input-container{width:100%!important}
ul{padding-left:20px}li{margin-bottom:6px}
.kedip .mataG{transform:scaleY(.08)}
.mataG{transform-box:fill-box;transform-origin:center;transition:transform .08s}
@media(max-width:800px){
 body{font-size:16px}
 .app{flex-direction:column}
 .sidebar{width:auto;height:auto;position:static;padding:14px 14px 8px;flex-direction:row;flex-wrap:wrap;align-items:center;gap:6px 14px}
 .brand{margin:0;flex:1 1 60%}
 .maskot{flex-direction:row;margin:0;gap:10px;flex:1 1 100%;order:3}
 .koin-wrap{width:52px;height:52px;flex-shrink:0}
 .gelembung{margin:0;text-align:left;font-size:13px}.gelembung:before{display:none}
 .menu{flex-direction:row;overflow-x:auto;flex:1 1 100%;order:4;gap:4px;padding-bottom:6px}
 .nav-item{white-space:nowrap;padding:10px 12px}
 .sumber{display:none}
 .main{padding:22px 16px 48px}
 .g-ilus,.bab,.bab.balik{grid-template-columns:1fr;gap:14px}.bab.balik .bab-teks{order:0}
 .kartu{padding:18px 16px}
 .mataG{transition:none}
}
@media(prefers-reduced-motion:reduce){*{animation:none!important;transition:none!important;scroll-behavior:auto!important}}
"

js <- "
var tenang=function(){return window.matchMedia('(prefers-reduced-motion: reduce), (max-width: 800px)').matches;};
var gelembung={cerita:'Ringkasan dulu. Rinciannya ada di halaman lain.',tren:'Tiap batang atau titik mewakili satu bulan.',
 musiman:'Coba sembunyikan 2025, lalu lihat apa yang berubah.',stl:'Data dipisah jadi tren, musiman, dan sisa.',
 banding:'Dua garis, dua cara menghitung.',info:'Istilah, sumber, dan batas data ada di sini.'};
// Pupil mengikuti kursor (mati jika gerak dikurangi / layar kecil)
document.addEventListener('mousemove',function(e){
 if(tenang())return;
 document.querySelectorAll('.mata').forEach(function(m){
  var r=m.getBoundingClientRect(),cx=r.left+r.width/2,cy=r.top+r.height/2;
  var a=Math.atan2(e.clientY-cy,e.clientX-cx);
  m.nextElementSibling.setAttribute('transform','translate('+(Math.cos(a)*6)+','+(Math.sin(a)*6)+')');
 });
});
// Kedip acak tiap 2,5-6 detik
(function kedip(){
 var s=document.getElementById('koin');
 if(s&&!tenang()){s.classList.add('kedip');setTimeout(function(){s.classList.remove('kedip');},150);}
 setTimeout(kedip,2500+Math.random()*3500);
})();
$(document).on('shiny:connected',function(){
 Shiny.addCustomMessageHandler('halaman',function(x){
  $('.nav-item').removeClass('active').filter('[data-page=\"'+x.p+'\"]').addClass('active');
  $('#gelembung').text(gelembung[x.p]);window.scrollTo(0,0);
 });
});
"

bab <- function(no, judul, teks_id, plot_id, tombol, kelas = "")
  div(class = paste("bab", kelas),
      div(class = "bab-teks", span(class = "no", paste("Babak", no)), h3(judul),
          textOutput(teks_id, container = p), actionButton(tombol, "Lihat detail", class = "btn-teks")),
      div(class = "bab-grafik", plotOutput(plot_id, height = "270px")))

# ---- Antarmuka ----
ui <- fluidPage(
  tags$head(tags$title("Denyut Harga Jogja"),
            tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
            tags$style(HTML(css)), tags$script(HTML(js))),
  div(class = "app",
    div(class = "sidebar",
      div(class = "brand", "Denyut Harga Jogja"),
      div(class = "maskot", div(class = "koin-wrap", koin),
          div(class = "gelembung", id = "gelembung", "Ringkasan dulu. Rinciannya ada di halaman lain.")),
      div(class = "menu",
        nav("nav_cerita", "Cerita", "cerita", TRUE), nav("nav_tren", "Tren", "tren"),
        nav("nav_musiman", "Pola musiman", "musiman"), nav("nav_stl", "Dekomposisi", "stl"),
        nav("nav_banding", "DIY vs nasional", "banding"), nav("nav_info", "Panduan & data", "info")),
      div(class = "sumber", "Sumber: BPS Provinsi DI Yogyakarta (diunduh 29 Nov 2026); tabel inflasi nasional Bank Indonesia.")
    ),
    div(class = "main",
      tabsetPanel(id = "halaman", type = "hidden",

        # ===== 1. Cerita =====
        tabPanelBody("cerita",
          div(class = "kicker", "Inflasi Provinsi DI Yogyakarta"),
          textOutput("judul", container = h1),
          p(class = "lead", textOutput("judul_ket", inline = TRUE)),
          p(class = "kecil", "Dua istilah yang dipakai di sini: ", mtm(), " dan ", yoy(),
            ". Arahkan kursor atau ketuk istilah bergaris titik untuk artinya."),
          div(class = "g-ilus",
            kartu(class = "ilus", span(class = "label", "Ilustrasi"),
                  p(class = "ilus-teks", textOutput("ilus", inline = TRUE)),
                  p(class = "kecil", "Ini rata-rata semua barang dan jasa. Harga satu barang bisa sangat berbeda.")),
            kartu(h4("Hitung dengan angkamu"),
                  numericInput("nominal", "Harga setahun lalu (Rp)", 100000, min = 0, step = 10000),
                  p(class = "hasil-hitung", textOutput("hasil_hitung", inline = TRUE)))),
          bab(1, "Naik-turun tiap bulan", "teks_bab1", "plot_bab1", "go_tren"),
          kartu(class = "tebak", h4("Tebak dulu"),
                p("Menurutmu, bulan apa yang paling sering mencatat kenaikan harga terbesar? Ukurannya: ", median_(),
                  " perubahan dibanding bulan lalu di bulan itu."),
                selectInput("tebak", NULL, c("Pilih bulan" = "", setNames(1:12, nama_bulan))),
                actionButton("cek", "Lihat jawaban"), uiOutput("hasil_tebak")),
          bab(2, "Pola tahunan", "teks_bab2", "plot_bab2", "go_musiman", "balik"),
          bab(3, "DIY dan nasional", "teks_bab3", "plot_bab3", "go_banding")
        ),

        # ===== 2. Detail teknis =====
        tabPanelBody("tren",
          h2("Tren"), p(class = "sub", "Ke arah mana harga bergerak dari bulan ke bulan?"),
          p("Tiap titik satu bulan. Titik oranye-bata: harga naik dibanding bulan lalu. Titik biru: turun. Garis putus-putus adalah nol (tidak berubah)."),
          kartu(sliderInput("rentang", "Rentang tahun", min = min(data_bersih$tahun), max = max(data_bersih$tahun),
                            value = range(data_bersih$tahun), step = 1, sep = ""),
                checkboxInput("tampil_covid", "Tandai Mar 2020 - Des 2021 (penanda kasar masa COVID-19)", TRUE),
                plotOutput("plot_tren", height = "380px"))
        ),
        tabPanelBody("musiman",
          h2("Pola musiman"), p(class = "sub", "Apakah bulan tertentu cenderung lebih tinggi tiap tahun?"),
          kartu(
            checkboxInput("buang_2025", "Uji kepekaan: sembunyikan tahun 2025 (apakah polanya berubah?)", FALSE),
            p(strong(textOutput("ket_musiman", inline = TRUE))),
            radioButtons("jenis_grafik", "Tampilan", c("Nilai tengah per bulan", "Garis antartahun", "Peta warna"), inline = TRUE),
            plotOutput("plot_musiman", height = "420px"),
            p(class = "kecil", "Peta warna: merah = harga naik, biru = turun. Garis antartahun: 2025 diberi warna tersendiri.")),
          lipat("Teknis: tabel per bulan", p(class = "kecil", "Rata-rata mudah tertarik angka ekstrem; ", median_(), " lebih tahan."), tableOutput("tabel_bulan"))
        ),
        tabPanelBody("stl",
          h2("Dekomposisi"), p(class = "sub", "Memisahkan naik-turun harga menjadi tiga lapisan."),
          p(strong("Tren"), ": arah pelan jangka panjang. ", strong("Musiman"), ": pola yang berulang tiap tahun. ",
            strong("Sisa"), ": yang tidak ikut keduanya. Data asli = tren + musiman + sisa. Metodenya disebut STL."),
          kartu(p(strong(textOutput("ket_stl", inline = TRUE))), plotOutput("plot_stl", height = "620px")),
          lipat("Teknis: komponen musiman per bulan (poin persentase)", tableOutput("tabel_stl"))
        ),
        tabPanelBody("banding",
          h2("DIY vs nasional"), p(class = "sub", "Apakah inflasi tahunan DIY mirip angka nasional?"),
          p("Keduanya ", yoy(), ". Angka nasional dari tabel Bank Indonesia. Angka DIY dihitung dari ", mtm(), " BPS."),
          kartu(p(strong(textOutput("ket_banding", inline = TRUE))), plotOutput("plot_banding", height = "330px")),
          kartu(h4("Selisih: DIY dikurangi nasional (poin persentase)"), plotOutput("plot_selisih", height = "270px")),
          kartu(h4("Hal yang perlu diingat"), tags$ul(
            tags$li("y-on-y DIY adalah turunan: hasil kali 12 faktor bulanan, bukan angka terbitan langsung."),
            tags$li("Cakupan wilayah hitungan IHK DIY mungkin berubah antarperiode; belum dipastikan."),
            tags$li("Bobot belanja DIY dan nasional berbeda, jadi selisih tidak otomatis berarti DIY lebih mahal."),
            tags$li("y-on-y menghapus pola musiman, jadi grafik ini tidak cocok untuk membandingkan musiman."))),
          lipat("Teknis: cara menghitung y-on-y DIY",
                p("Tiap bulan m-to-m diubah jadi faktor (1 + persen/100). 12 faktor terakhir dikalikan, dikurangi 1, dikali 100. Bisa berbeda sekitar 0,01-0,02 dari angka BPS karena pembulatan."))
        ),

        # ===== 3. Panduan & Data =====
        tabPanelBody("info",
          h2("Panduan & data"), p(class = "sub", "Istilah, sumber, metode, batasan, dan unduhan."),
          kartu(h4("Istilah"), tags$ul(
            tags$li(strong("Inflasi: "), "kenaikan harga barang dan jasa secara umum. Negatif disebut deflasi."),
            tags$li(strong("m-to-m: "), "perubahan dibanding bulan sebelumnya."),
            tags$li(strong("y-on-y: "), "perubahan dibanding bulan yang sama tahun lalu."),
            tags$li(strong("Median: "), "nilai tengah setelah data diurutkan."),
            tags$li(strong("Poin persentase: "), "selisih dua angka persen; 3,2% dan 3,0% selisihnya 0,2 poin."))),
          div(class = "g-ilus",
            kartu(h4("Sumber dan metode"), tags$ul(
              tags$li("DIY: BPS Provinsi DI Yogyakarta, inflasi bulanan (m-to-m), diunduh 29 November 2026. Kolom IHK tidak dipakai karena tahun dasar berubah."),
              tags$li("Nasional: tabel inflasi y-on-y dari Bank Indonesia (disalin ke file teks). Sumber asli tabel belum diverifikasi."),
              tags$li("Dekomposisi STL aditif dan robust; pola musiman dianggap sama tiap tahun."),
              tags$li("Analisis bersifat deskriptif: tidak menguji penyebab dan tidak meramal."))),
            kartu(h4("Keterbatasan"), tags$ul(
              tags$li("y-on-y DIY adalah turunan dari m-to-m."),
              tags$li("Cakupan wilayah IHK mungkin berubah."),
              tags$li(textOutput("batas_2025", inline = TRUE)),
              tags$li("y-on-y menghapus pola musiman."),
              tags$li("Bobot belanja DIY dan nasional berbeda."),
              tags$li("Hanya 7-8 siklus tahunan; masa COVID-19 ikut terhitung."),
              tags$li("Dua sel IHK di tabel sumber tampak janggal (Jan 2023 dan Mar 2025).")))),
          kartu(downloadButton("unduh", "Unduh data DIY bersih (CSV)"),
                lipat("Lihat tabel data", div(style = "max-height:360px;overflow:auto;", tableOutput("tabel_data"))))
        )
      )
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {

  # Navigasi: sidebar dan tombol "Lihat detail"
  halaman <- c(nav_cerita = "cerita", nav_tren = "tren", nav_musiman = "musiman", nav_stl = "stl",
               nav_banding = "banding", nav_info = "info",
               go_tren = "tren", go_musiman = "musiman", go_banding = "banding")
  lapply(names(halaman), function(id)
    observeEvent(input[[id]], {
      updateTabsetPanel(session, "halaman", selected = halaman[[id]])
      session$sendCustomMessage("halaman", list(p = halaman[[id]]))
    }, ignoreInit = TRUE))

  # Cerita: judul dan ilustrasi dari y-on-y DIY terbaru
  yo <- yoy_terbaru$diy_yoy
  output$judul <- renderText(paste0("Harga-harga di DIY rata-rata ", if (yo >= 0) "naik " else "turun ",
                                    fmt(abs(yo)), "% dibanding setahun lalu"))
  output$judul_ket <- renderText(paste0("Angka per ", tgl(yoy_terbaru$tanggal), ", dibanding bulan yang sama tahun lalu (y-on-y)."))
  output$ilus <- renderText(paste0("Barang Rp100.000 setahun lalu kini rata-rata setara Rp", fmt_rp(100000 * (1 + yo / 100)), "."))
  output$hasil_hitung <- renderText({
    req(is.finite(input$nominal), input$nominal >= 0)
    k <- input$nominal * (1 + yo / 100)
    paste0("Rp", fmt_rp(input$nominal), " setahun lalu kini rata-rata setara Rp", fmt_rp(k),
           " (", if (k >= input$nominal) "naik" else "turun", " Rp", fmt_rp(abs(k - input$nominal)), ").")
  })

  # Babak 1-3
  tinggi <- slice_max(data_bersih, inflasi_mtm, n = 1, with_ties = FALSE)
  rendah <- slice_min(data_bersih, inflasi_mtm, n = 1, with_ties = FALSE)
  output$teks_bab1 <- renderText(paste0("Dari ", nrow(data_bersih), " bulan, harga naik dibanding bulan lalu pada ",
    sum(data_bersih$inflasi_mtm > 0), " bulan dan turun pada ", sum(data_bersih$inflasi_mtm < 0),
    " bulan. Tertinggi ", tgl(tinggi$tanggal), " (", fmt(tinggi$inflasi_mtm), "%), terendah ",
    tgl(rendah$tanggal), " (", fmt(rendah$inflasi_mtm), "%)."))
  output$plot_bab1 <- renderPlot(grafik_batang(data_bersih), bg = "transparent")

  output$teks_bab2 <- renderText({
    m <- bulan_stat
    paste0("Nilai tengah tertinggi jatuh pada ", nama_bulan[m$bulan_no[which.max(m$med)]], " (", fmt(max(m$med)),
           "%), terendah pada ", nama_bulan[m$bulan_no[which.min(m$med)]], " (", fmt(min(m$med)),
           "%). Ini pola dari ", n_tahun, " tahun data, bukan ramalan.")
  })
  output$plot_bab2 <- renderPlot(grafik_pola(data_bersih), bg = "transparent")

  ringkas_banding <- function() {
    paste0("Dari ", nrow(banding), " bulan, y-on-y DIY lebih tinggi dari nasional pada ", sum(banding$selisih > 0),
           " bulan dan lebih rendah pada ", sum(banding$selisih < 0), " bulan. Selisih rata-rata ",
           fmt(mean(banding$selisih)), " poin (positif = DIY lebih tinggi).")
  }
  output$teks_bab3 <- renderText(ringkas_banding())
  output$plot_bab3 <- renderPlot(grafik_banding(banding), bg = "transparent")

  # Tebak dulu: jawaban dihitung dari data
  tebakan <- eventReactive(input$cek, { req(nzchar(input$tebak)); as.integer(input$tebak) })
  output$hasil_tebak <- renderUI({
    b <- tebakan()
    m <- bulan_stat |> mutate(urut = rank(-med, ties.method = "min"))
    g <- m[m$bulan_no == b, ]; w <- m[which.max(m$med), ]
    div(class = "jawaban",
      p(strong(if (g$bulan_no == w$bulan_no) "Tebakanmu tepat." else "Belum tepat.")),
      p(paste0("Nilai tengah tertinggi: ", nama_bulan[w$bulan_no], " (", fmt(w$med), "%). ",
               "Tebakanmu, ", nama_bulan[b], ": ", fmt(g$med), "%, urutan ke-", g$urut, " dari 12 bulan.")),
      p(class = "kecil", "Ini kecenderungan rata-rata. Tiap tahun bisa berbeda."))
  })

  # Tren
  output$plot_tren <- renderPlot({
    d <- filter(data_bersih, tahun >= input$rentang[1], tahun <= input$rentang[2])
    req(nrow(d) > 1)
    grafik_tren(d, input$tampil_covid)
  }, bg = "transparent")

  # Pola musiman (uji kepekaan "sembunyikan 2025" dipertahankan)
  d_musiman <- reactive(if (input$buang_2025) filter(data_bersih, tahun != 2025) else data_bersih)
  output$ket_musiman <- renderText({
    m <- stat_bulan(d_musiman())
    paste0(if (input$buang_2025) "Tanpa 2025: " else "Semua tahun: ", "nilai tengah tertinggi di ",
           nama_bulan[m$bulan_no[which.max(m$med)]], " (", fmt(max(m$med)), "%), terendah di ",
           nama_bulan[m$bulan_no[which.min(m$med)]], " (", fmt(min(m$med)), "%).")
  })
  output$plot_musiman <- renderPlot({
    d <- d_musiman()
    if (input$jenis_grafik == "Nilai tengah per bulan") {
      grafik_pola(d)
    } else if (input$jenis_grafik == "Garis antartahun") {
      ggplot(d, aes(bulan_no, inflasi_mtm, group = tahun)) +
        geom_hline(yintercept = 0, linetype = "dashed", color = abu) +
        geom_line(data = filter(d, tahun != 2025), aes(color = tahun), linewidth = 0.7) +
        geom_line(data = filter(d, tahun == 2025), color = hangat, linewidth = 1.3) +
        scale_x_continuous(breaks = 1:12, labels = nama_pendek) +
        scale_color_gradient(low = "#b7cfd9", high = tinta, name = "Tahun") +
        labs(x = NULL, y = "Perubahan dibanding bulan lalu (%)") + tema
    } else {
      ggplot(d, aes(factor(bulan_no, levels = 1:12, labels = nama_pendek), factor(tahun))) +
        geom_tile(aes(fill = inflasi_mtm), color = "white") +
        geom_text(aes(label = sprintf("%.2f", inflasi_mtm)), size = 3.3) +
        scale_fill_gradient2(low = dingin, mid = "white", high = hangat, midpoint = 0, name = "%") +
        scale_y_discrete(limits = rev) + labs(x = NULL, y = NULL) + tema
    }
  }, bg = "transparent")
  output$tabel_bulan <- renderTable({
    d_musiman() |> group_by(bulan_no) |>
      summarise(`Rata-rata` = mean(inflasi_mtm), Median = median(inflasi_mtm),
                `Jumlah tahun` = n(), .groups = "drop") |>
      mutate(Bulan = nama_pendek[bulan_no]) |> select(Bulan, `Rata-rata`, Median, `Jumlah tahun`)
  }, digits = 3)

  # Dekomposisi
  output$ket_stl <- renderText({
    paste0("Dorongan musiman terbesar: ", pola_musiman$bulan[which.max(pola_musiman$musiman)],
           " (", fmt(max(pola_musiman$musiman)), " poin); terkecil: ",
           pola_musiman$bulan[which.min(pola_musiman$musiman)], " (", fmt(min(pola_musiman$musiman)),
           " poin). Sebaran lapisan musiman ", fmt(sd(komponen$seasonal)), " dan sisa ", fmt(sd(komponen$remainder)), ".")
  })
  output$plot_stl <- renderPlot({
    komponen |>
      pivot_longer(c(amatan, trend, seasonal, remainder), names_to = "k", values_to = "nilai") |>
      mutate(k = factor(k, levels = c("amatan", "trend", "seasonal", "remainder"),
                        labels = c("Data asli", "Tren", "Musiman", "Sisa"))) |>
      ggplot(aes(tanggal, nilai)) + geom_line(color = tinta) +
      facet_wrap(~ k, ncol = 1, scales = "free_y") +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
      labs(x = NULL, y = "Perubahan dibanding bulan lalu (%)") + tema +
      theme(strip.text = element_text(face = "bold", hjust = 0))
  }, bg = "transparent")
  output$tabel_stl <- renderTable(transmute(pola_musiman, Bulan = bulan, Musiman = musiman), digits = 3)

  # DIY vs nasional
  output$ket_banding <- renderText({
    maks <- slice_max(banding, abs(selisih), n = 1, with_ties = FALSE)
    paste0(ringkas_banding(), " Selisih terbesar ", fmt(maks$selisih), " poin pada ", tgl(maks$tanggal), ".")
  })
  output$plot_banding <- renderPlot(grafik_banding(banding), bg = "transparent")
  output$plot_selisih <- renderPlot({
    d <- banding |> mutate(arah_s = ifelse(selisih > 0, "DIY lebih tinggi", "DIY lebih rendah"))
    e <- ekstrem(d, "tanggal", "selisih", paste0(tgl(d$tanggal), ": ", fmt(d$selisih)))
    ggplot(d, aes(tanggal, selisih, fill = arah_s)) + geom_hline(yintercept = 0, color = abu) +
      geom_col(width = 25) + lapis_ekstrem(e) +
      scale_fill_manual(values = c("DIY lebih tinggi" = hangat, "DIY lebih rendah" = dingin), name = NULL) +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
      labs(x = NULL, y = "Poin persentase") + tema
  }, bg = "transparent")

  # Panduan & data
  output$batas_2025 <- renderText(paste0("Tahun 2025 memuat nilai ekstrem (m-to-m ", fmt(min(d2025$inflasi_mtm)),
    "% sampai ", fmt(max(d2025$inflasi_mtm)), "%); tidak dikoreksi dan tidak dibuang. Gunakan uji \"sembunyikan 2025\"."))
  output$tabel_data <- renderTable({
    transmute(data_bersih, Tanggal = format(tanggal, "%Y-%m"), Tahun = as.character(tahun),
              Bulan = bulan, `Inflasi m-to-m (%)` = inflasi_mtm)
  }, digits = 2)
  output$unduh <- downloadHandler(filename = function() "inflasi_diy_bulanan.csv",
                                  content = function(file) write_csv(data_bersih, file))
}

shinyApp(ui, server)
