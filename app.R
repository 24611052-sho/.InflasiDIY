# =====================================================
# Dashboard Shiny v2: Denyut Harga Jogja
# Inflasi Provinsi DIY (BPS) dan perbandingan dengan nasional (BI)
# Cara pakai: jalankan analisis_inflasi_diy.R dulu (membuat data/clean/...),
#             pastikan data/raw/inflasi_nasional_bi_yoy.txt ada,
#             lalu klik "Run App". Semua angka dihitung dari data.
# =====================================================
library(shiny)
library(tidyverse)
library(lubridate)

# ---- Data ------------------------------------------------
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

# Angka ringkasan
terbaru   <- slice_max(data_bersih, tanggal, n = 1)
tertinggi <- slice_max(data_bersih, inflasi_mtm, n = 1, with_ties = FALSE)
terendah  <- slice_min(data_bersih, inflasi_mtm, n = 1, with_ties = FALSE)
terakhir  <- slice_max(banding, tanggal, n = 1)

# ---- Tema grafik ----------------------------------------
tema_terang <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.background = element_rect(fill = NA, color = NA))
tema_gelap <- theme_minimal(base_size = 13) +
  theme(text = element_text(color = "#e8f1ef"), axis.text = element_text(color = "#cfe0dc"),
        panel.grid.major = element_line(color = "#ffffff22"), panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = NA, color = NA),
        panel.background = element_rect(fill = NA, color = NA))

grafik_tren <- function(d, covid = TRUE, gelap = FALSE) {
  warna <- if (gelap) "#c8f03c" else "#245462"
  p <- ggplot(d, aes(tanggal, inflasi_mtm))
  if (covid) p <- p + annotate("rect", xmin = as.Date("2020-03-01"), xmax = as.Date("2021-12-31"),
                               ymin = -Inf, ymax = Inf, alpha = 0.12, fill = if (gelap) "white" else "grey40")
  p + geom_hline(yintercept = 0, linetype = "dashed", color = if (gelap) "#9fb8b3" else "grey50") +
    geom_line(color = warna, linewidth = 0.8) + geom_point(color = warna, size = 1.4) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    coord_cartesian(xlim = range(d$tanggal)) +
    labs(x = NULL, y = "Inflasi m-to-m (%)") + (if (gelap) tema_gelap else tema_terang)
}

# ---- Potongan UI ----------------------------------------
kartu <- function(..., class = "") div(class = paste("kartu", class), ...)
tip <- function(...) div(class = "tip", strong("Cara membaca: "), ...)
nav <- function(id, label, aktif = FALSE)
  actionLink(id, label, class = paste("nav-item", if (aktif) "active"))

koin <- HTML('<svg viewBox="0 0 120 120" width="120" height="120">
<defs><linearGradient id="emas" x1="0" y1="0" x2="1" y2="1">
<stop offset="0" stop-color="#ffe27a"/><stop offset="1" stop-color="#e0a82e"/></linearGradient></defs>
<circle cx="60" cy="60" r="54" fill="url(#emas)" stroke="#b8821a" stroke-width="4"/>
<circle cx="60" cy="60" r="44" fill="none" stroke="#b8821a" stroke-width="2" stroke-dasharray="3 4"/>
<circle class="mata" cx="42" cy="54" r="13" fill="#fff"/><circle class="pupil" cx="42" cy="54" r="6.5" fill="#1d2b25"/>
<circle class="mata" cx="78" cy="54" r="13" fill="#fff"/><circle class="pupil" cx="78" cy="54" r="6.5" fill="#1d2b25"/>
<path d="M44 82 Q60 94 76 82" fill="none" stroke="#7a5410" stroke-width="4" stroke-linecap="round"/>
</svg>')

css <- "
body{margin:0;background:#e6e9e6;font-family:Inter,'Segoe UI',Arial,sans-serif;color:#1c2a26}
.container-fluid{padding:0}
.app{display:flex;min-height:100vh}
.sidebar{width:236px;flex-shrink:0;padding:26px 18px;color:#fff;position:sticky;top:0;height:100vh;box-sizing:border-box;
 background:linear-gradient(180deg,#6f8a22 0%,#1d2b25 38%,#0b1311 100%);display:flex;flex-direction:column}
.brand{font-weight:800;letter-spacing:1px;font-size:15px;margin-bottom:14px}
.maskot{text-align:center;margin-bottom:6px}.maskot small{display:block;color:#d5e3dc;margin-top:4px}
.nav-item{display:block;color:#cfd8d2;padding:10px 12px;border-radius:10px;margin-bottom:4px;text-decoration:none!important;font-size:14px}
.nav-item:hover{background:rgba(255,255,255,.08);color:#fff}
.nav-item.active{background:rgba(200,240,60,.18);color:#c8f03c;font-weight:600}
.sumber{margin-top:auto;font-size:11px;color:#9fb0a8}
.main{flex:1;padding:28px 34px;min-width:0}
.main h2{font-weight:800;margin:0 0 4px}.sub{color:#6a7872;margin-bottom:20px}
.kartu{background:#fff;border-radius:18px;padding:20px 22px;margin-bottom:18px;box-shadow:0 1px 3px rgba(0,0,0,.05)}
.kartu h5{margin:0 0 6px;font-size:13px;color:#6a7872;font-weight:600}
.kartu .angka{font-size:30px;font-weight:800;margin:0}
.kartu-gelap{background:#245462;color:#fff}.kartu-gelap h5{color:#b9d3cd}
.kartu-lime{background:#c8f03c;color:#17221a}.kartu-lime h5{color:#3d4a1a}
.grid{display:grid;gap:18px}.g2{grid-template-columns:2fr 1fr}.g3{grid-template-columns:repeat(3,1fr)}.g11{grid-template-columns:1fr 1fr}
.tip{background:#f3f8e1;border-left:4px solid #c8f03c;padding:12px 16px;border-radius:10px;font-size:14px;color:#33401c;margin-bottom:16px}
.ket{font-size:14px;color:#33413c;margin:8px 0 14px}
.shiny-table{width:100%;font-size:13px}
@media(max-width:900px){.app{flex-direction:column}.sidebar{width:auto;height:auto;position:static}
 .g2,.g3,.g11{grid-template-columns:1fr}.main{padding:18px}}
"

js <- "
$(document).on('click','.nav-item',function(){$('.nav-item').removeClass('active');$(this).addClass('active');});
document.addEventListener('mousemove',function(e){
 document.querySelectorAll('.mata').forEach(function(m){
  var r=m.getBoundingClientRect(),cx=r.left+r.width/2,cy=r.top+r.height/2;
  var a=Math.atan2(e.clientY-cy,e.clientX-cx);
  m.nextElementSibling.setAttribute('transform','translate('+(Math.cos(a)*6)+','+(Math.sin(a)*6)+')');
 });
});
"

# ---- Antarmuka -------------------------------------------
ui <- fluidPage(
  tags$head(tags$title("Denyut Harga Jogja"), tags$style(HTML(css)), tags$script(HTML(js))),
  div(class = "app",
    div(class = "sidebar",
      div(class = "brand", "DENYUT HARGA"),
      div(class = "maskot", koin, tags$small("Si Koin mantau harga (dan kursormu :D)")),
      br(),
      nav("nav_ringkasan", "Ringkasan", TRUE), nav("nav_tren", "Tren"),
      nav("nav_musiman", "Pola Musiman"), nav("nav_stl", "Dekomposisi"),
      nav("nav_banding", "DIY vs Nasional"), nav("nav_info", "Panduan & Data"),
      div(class = "sumber", "Sumber: BPS Provinsi DI Yogyakarta (diunduh 29 Nov 2026); tabel inflasi nasional Bank Indonesia.")
    ),
    div(class = "main",
      tabsetPanel(id = "halaman", type = "hidden",

        tabPanelBody("ringkasan",
          h2("Denyut Harga Jogja"),
          div(class = "sub", "Seberapa cepat harga-harga di DIY naik atau turun, bulan demi bulan."),
          div(class = "grid g2",
            kartu(class = "kartu-gelap", h5("Inflasi bulanan DIY (m-to-m)"),
                  textOutput("hero_judul"), plotOutput("plot_hero", height = "250px")),
            div(kartu(class = "kartu-lime", h5("Bulan terbaru"),
                      p(class = "angka", textOutput("k_terbaru")), textOutput("k_terbaru_ket")),
                kartu(h5("Median seluruh periode"),
                      p(class = "angka", textOutput("k_median")), textOutput("k_median_ket")))
          ),
          div(class = "grid g3",
            kartu(h5("Tertinggi"), p(class = "angka", textOutput("k_tinggi")), textOutput("k_tinggi_ket")),
            kartu(h5("Terendah"), p(class = "angka", textOutput("k_rendah")), textOutput("k_rendah_ket")),
            kartu(h5("Setahun terakhir (y-on-y)"), p(class = "angka", textOutput("k_yoy")), textOutput("k_yoy_ket"))
          ),
          kartu(h4("Apa itu inflasi?"),
            p("Inflasi adalah kenaikan harga barang dan jasa secara umum. Kalau angkanya negatif, namanya deflasi: harga rata-rata turun."),
            p(strong("m-to-m"), " membandingkan bulan ini dengan bulan lalu (langkah kecil). ",
              strong("y-on-y"), " membandingkan bulan ini dengan bulan yang sama tahun lalu (jarak setahun)."))
        ),

        tabPanelBody("tren",
          h2("Tren"), div(class = "sub", "Ke arah mana inflasi bulanan DIY bergerak?"),
          tip("Tiap titik adalah satu bulan. Di atas garis putus-putus (0) berarti harga naik dibanding bulan lalu; di bawahnya berarti turun."),
          kartu(class = "kartu-gelap",
            fluidRow(column(6, sliderInput("rentang", "Rentang tahun:", min = min(data_bersih$tahun),
                      max = max(data_bersih$tahun), value = range(data_bersih$tahun), step = 1, sep = "")),
                     column(6, checkboxInput("tampil_covid", "Tandai Mar 2020 - Des 2021 (penanda kasar masa COVID-19)", TRUE))),
            plotOutput("plot_tren", height = "400px"))
        ),

        tabPanelBody("musiman",
          h2("Pola Musiman"), div(class = "sub", "Apakah bulan tertentu cenderung lebih tinggi atau rendah setiap tahun?"),
          tip("Tiap garis adalah satu tahun. Kalau garis-garis berbagai tahun naik atau turun di bulan yang sama, itu tanda pola musiman. Di heatmap, merah = harga naik, biru = turun."),
          kartu(
            fluidRow(column(4, radioButtons("jenis_grafik", "Tampilan:", c("Garis antartahun", "Heatmap"))),
                     column(8, checkboxInput("buang_2025", "Sembunyikan tahun 2025 (uji kepekaan: apakah polanya berubah?)", FALSE))),
            plotOutput("plot_musiman", height = "420px")),
          kartu(h4("Ringkasan per bulan kalender"),
                p(class = "ket", "Rata-rata mudah tertarik nilai ekstrem; median (nilai tengah) lebih tahan. Bandingkan keduanya."),
                tableOutput("tabel_bulan"))
        ),

        tabPanelBody("stl",
          h2("Dekomposisi"), div(class = "sub", "Memisahkan naik-turun inflasi menjadi tiga lapisan."),
          tip(strong("Tren"), " = arah pelan jangka panjang. ", strong("Musiman"), " = pola yang berulang tiap tahun. ",
              strong("Sisa"), " = kejutan yang tidak ikut pola. Data asli = tren + musiman + sisa."),
          kartu(textOutput("ket_stl"), plotOutput("plot_stl", height = "640px")),
          kartu(h4("Komponen musiman per bulan (poin persentase)"), tableOutput("tabel_stl"))
        ),

        tabPanelBody("banding",
          h2("DIY vs Nasional"), div(class = "sub", "Apakah inflasi tahunan DIY mengikuti angka nasional?"),
          tip("Keduanya y-on-y (dibanding bulan yang sama tahun lalu). Nasional dari tabel Bank Indonesia. DIY dihitung dari m-to-m BPS dengan menggabungkan 12 bulan terakhir, jadi bisa berbeda sekitar 0,01-0,02 dari angka yang BPS terbitkan langsung karena pembulatan."),
          kartu(textOutput("ket_banding"), plotOutput("plot_banding", height = "340px")),
          kartu(h4("Selisih DIY dikurangi Nasional (poin persentase)"), plotOutput("plot_selisih", height = "280px")),
          kartu(h4("Hal yang perlu diingat"),
            tags$ul(
              tags$li("Cakupan wilayah hitungan IHK DIY mungkin berubah antarperiode; belum dipastikan."),
              tags$li("Bobot belanja DIY dan nasional berbeda, jadi selisih tidak otomatis berarti DIY lebih mahal."),
              tags$li("Sumber asli tabel nasional di halaman BI belum diverifikasi; kemungkinan dari BPS."),
              tags$li("y-on-y menghapus pola musiman, jadi tab ini tidak bisa dipakai untuk membandingkan musiman.")))
        ),

        tabPanelBody("info",
          h2("Panduan & Data"), div(class = "sub", "Istilah, sumber, metode, dan keterbatasan."),
          kartu(h4("Istilah"),
            tags$ul(
              tags$li(strong("Inflasi: "), "kenaikan harga barang dan jasa secara umum."),
              tags$li(strong("m-to-m: "), "perubahan dibanding bulan sebelumnya."),
              tags$li(strong("y-on-y: "), "perubahan dibanding bulan yang sama tahun lalu."),
              tags$li(strong("Median: "), "nilai tengah setelah data diurutkan."),
              tags$li(strong("Poin persentase: "), "selisih dua angka persen, misalnya 3,2% dan 3,0% selisihnya 0,2 poin."))),
          kartu(h4("Sumber dan metode"),
            tags$ul(
              tags$li("DIY: BPS Provinsi DI Yogyakarta, inflasi bulanan (m-to-m), diunduh 29 November 2026. Kolom IHK tidak dipakai karena tahun dasar berubah."),
              tags$li("Nasional: tabel inflasi y-on-y dari Bank Indonesia (disalin ke file teks)."),
              tags$li("Dekomposisi STL aditif, robust, pola musiman diasumsikan sama tiap tahun."),
              tags$li("Analisis bersifat deskriptif: tidak menguji penyebab dan tidak meramal."))),
          kartu(h4("Keterbatasan"),
            tags$ul(
              tags$li("Hanya 7-8 siklus tahunan; masa COVID-19 ikut terhitung."),
              tags$li("Tahun 2025 memuat nilai ekstrem Jan-Apr; tidak dikoreksi dan tidak dibuang."),
              tags$li("Dua sel IHK di tabel sumber tampak janggal (Jan 2023 dan Mar 2025)."))),
          kartu(downloadButton("unduh", "Unduh data DIY bersih (CSV)"), br(), br(),
                div(style = "max-height:360px;overflow:auto;", tableOutput("tabel_data")))
        )
      )
    )
  )
)

# ---- Server -----------------------------------------------
server <- function(input, output, session) {

  # Navigasi sidebar
  halaman <- c(nav_ringkasan = "ringkasan", nav_tren = "tren", nav_musiman = "musiman",
               nav_stl = "stl", nav_banding = "banding", nav_info = "info")
  lapply(names(halaman), function(id)
    observeEvent(input[[id]], updateTabsetPanel(session, "halaman", selected = halaman[[id]]),
                 ignoreInit = TRUE))

  # Ringkasan
  output$hero_judul    <- renderText(paste(tgl(min(data_bersih$tanggal)), "-", tgl(max(data_bersih$tanggal))))
  output$plot_hero     <- renderPlot(grafik_tren(data_bersih, TRUE, TRUE), bg = "transparent")
  output$k_terbaru     <- renderText(paste0(fmt(terbaru$inflasi_mtm), "%"))
  output$k_terbaru_ket <- renderText(paste("m-to-m,", tgl(terbaru$tanggal)))
  output$k_median      <- renderText(paste0(fmt(median(data_bersih$inflasi_mtm)), "%"))
  output$k_median_ket  <- renderText(paste(nrow(data_bersih), "bulan"))
  output$k_tinggi      <- renderText(paste0(fmt(tertinggi$inflasi_mtm), "%"))
  output$k_tinggi_ket  <- renderText(paste("m-to-m,", tgl(tertinggi$tanggal)))
  output$k_rendah      <- renderText(paste0(fmt(terendah$inflasi_mtm), "%"))
  output$k_rendah_ket  <- renderText(paste("m-to-m,", tgl(terendah$tanggal)))
  output$k_yoy         <- renderText(paste0("DIY ", fmt(terakhir$diy_yoy), "%"))
  output$k_yoy_ket     <- renderText(paste0("Nasional ", fmt(terakhir$nasional_yoy), "%, ", tgl(terakhir$tanggal)))

  # Tren
  output$plot_tren <- renderPlot({
    d <- filter(data_bersih, tahun >= input$rentang[1], tahun <= input$rentang[2])
    grafik_tren(d, input$tampil_covid, TRUE)
  }, bg = "transparent")

  # Pola musiman
  d_musiman <- reactive({
    if (input$buang_2025) filter(data_bersih, tahun != 2025) else data_bersih
  })
  output$plot_musiman <- renderPlot({
    d <- d_musiman()
    if (input$jenis_grafik == "Garis antartahun") {
      ggplot(d, aes(bulan_no, inflasi_mtm, color = factor(tahun), group = tahun)) +
        geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
        geom_line() + geom_point(size = 1.4) +
        scale_x_continuous(breaks = 1:12, labels = nama_pendek) +
        scale_color_viridis_d(name = "Tahun") +
        labs(x = NULL, y = "Inflasi m-to-m (%)") + tema_terang
    } else {
      ggplot(d, aes(factor(bulan_no, levels = 1:12, labels = nama_pendek), factor(tahun))) +
        geom_tile(aes(fill = inflasi_mtm), color = "white") +
        geom_text(aes(label = sprintf("%.2f", inflasi_mtm)), size = 3.3) +
        scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0, name = "m-to-m (%)") +
        scale_y_discrete(limits = rev) + labs(x = NULL, y = NULL) + tema_terang
    }
  })
  output$tabel_bulan <- renderTable({
    d_musiman() |> group_by(bulan_no) |>
      summarise(`Rata-rata` = mean(inflasi_mtm), Median = median(inflasi_mtm),
                `Jumlah tahun` = n(), .groups = "drop") |>
      mutate(Bulan = nama_pendek[bulan_no]) |> select(Bulan, `Rata-rata`, Median, `Jumlah tahun`)
  }, digits = 3)

  # Dekomposisi
  output$ket_stl <- renderText({
    paste0("Komponen musiman tertinggi: ", pola_musiman$bulan[which.max(pola_musiman$musiman)],
           " (", fmt(max(pola_musiman$musiman)), " poin); terendah: ",
           pola_musiman$bulan[which.min(pola_musiman$musiman)], " (", fmt(min(pola_musiman$musiman)),
           " poin). Simpangan baku musiman ", fmt(sd(komponen$seasonal)),
           " vs sisa ", fmt(sd(komponen$remainder)), ".")
  })
  output$plot_stl <- renderPlot({
    komponen |>
      pivot_longer(c(amatan, trend, seasonal, remainder), names_to = "k", values_to = "nilai") |>
      mutate(k = factor(k, levels = c("amatan", "trend", "seasonal", "remainder"),
                        labels = c("Data asli", "Tren", "Musiman", "Sisa"))) |>
      ggplot(aes(tanggal, nilai)) + geom_line(color = "#245462") +
      facet_wrap(~ k, ncol = 1, scales = "free_y") +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
      labs(x = NULL, y = "Inflasi m-to-m (%)") + tema_terang
  })
  output$tabel_stl <- renderTable(transmute(pola_musiman, Bulan = bulan, Musiman = musiman), digits = 3)

  # DIY vs Nasional
  output$ket_banding <- renderText({
    maks <- slice_max(banding, abs(selisih), n = 1, with_ties = FALSE)
    paste0("Dari ", nrow(banding), " bulan (", tgl(min(banding$tanggal)), " - ", tgl(max(banding$tanggal)),
           "), y-on-y DIY lebih tinggi dari nasional pada ", sum(banding$selisih > 0),
           " bulan dan lebih rendah pada ", sum(banding$selisih < 0), " bulan. Selisih rata-rata ",
           fmt(mean(banding$selisih)), " poin (positif = DIY lebih tinggi). Selisih terbesar: ",
           fmt(maks$selisih), " poin pada ", tgl(maks$tanggal), ".")
  })
  output$plot_banding <- renderPlot({
    banding |> select(tanggal, DIY = diy_yoy, Nasional = nasional_yoy) |>
      pivot_longer(-tanggal, names_to = "seri", values_to = "nilai") |>
      ggplot(aes(tanggal, nilai, color = seri)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
      geom_line(linewidth = 0.9) +
      scale_color_manual(values = c(DIY = "#245462", Nasional = "#a4c81a"), name = NULL) +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
      labs(x = NULL, y = "Inflasi y-on-y (%)") + tema_terang
  })
  output$plot_selisih <- renderPlot({
    banding |> mutate(arah = ifelse(selisih > 0, "DIY lebih tinggi", "DIY lebih rendah")) |>
      ggplot(aes(tanggal, selisih, fill = arah)) + geom_col() +
      scale_fill_manual(values = c("DIY lebih tinggi" = "#245462", "DIY lebih rendah" = "#b9a6ec"), name = NULL) +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
      labs(x = NULL, y = "Poin persentase") + tema_terang
  })

  # Data
  output$tabel_data <- renderTable({
    transmute(data_bersih, Tanggal = format(tanggal, "%Y-%m"), Tahun = as.character(tahun),
              Bulan = bulan, `Inflasi m-to-m (%)` = inflasi_mtm)
  }, digits = 2)
  output$unduh <- downloadHandler(filename = function() "inflasi_diy_bulanan.csv",
                                  content = function(file) write_csv(data_bersih, file))
}

shinyApp(ui, server)
