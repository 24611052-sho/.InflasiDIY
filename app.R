# =====================================================
# Dashboard Shiny: Denyut Harga Jogja
# Inflasi bulanan (m-to-m) Provinsi DIY, Jan 2019 - Okt 2026
# Sumber data : BPS Provinsi DI Yogyakarta (diunduh 29 Nov 2026)
# Cara pakai  : jalankan dulu analisis_inflasi_diy.R (menghasilkan
#               data/clean/inflasi_diy_bulanan.csv), lalu di RStudio
#               klik "Run App" pada file ini.
# Catatan     : semua angka di dashboard dihitung dari data, tidak
#               ada kesimpulan yang ditulis tetap (hard-coded).
# =====================================================

library(shiny)
library(tidyverse)
library(lubridate)

# ---- Data dan konstanta ----------------------------------
data_bersih <- read_csv("data/clean/inflasi_diy_bulanan.csv",
                        show_col_types = FALSE) |>
  arrange(tanggal)

nama_pendek <- c("Jan","Feb","Mar","Apr","Mei","Jun",
                 "Jul","Agu","Sep","Okt","Nov","Des")
sumber <- "Sumber: BPS Provinsi DI Yogyakarta (diunduh 29 Nov 2026)"

fmt <- function(x) format(round(x, 2), nsmall = 2, decimal.mark = ",")
tgl <- function(d) paste(nama_pendek[month(d)], year(d))

# ---- Dekomposisi STL (dihitung sekali, seluruh periode) ---
inflasi_ts <- ts(data_bersih$inflasi_mtm,
                 start = c(data_bersih$tahun[1], data_bersih$bulan_no[1]),
                 frequency = 12)
hasil_stl <- stl(inflasi_ts, s.window = "periodic", robust = TRUE)

komponen <- as_tibble(as.data.frame(hasil_stl$time.series)) |>
  mutate(tanggal = data_bersih$tanggal,
         bulan_no = data_bersih$bulan_no,
         amatan = data_bersih$inflasi_mtm)

pola_musiman <- komponen |>
  group_by(bulan_no) |>
  summarise(musiman = mean(seasonal), .groups = "drop") |>
  mutate(bulan = nama_pendek[bulan_no])

# ---- Antarmuka --------------------------------------------
ui <- fluidPage(
  titlePanel("Denyut Harga Jogja: Inflasi Bulanan Provinsi DIY"),
  p("Inflasi month-to-month, Jan 2019 - Okt 2026. ", sumber),
  tabsetPanel(

    tabPanel("Ringkasan", br(),
      fluidRow(
        column(3, wellPanel(h5("Bulan terbaru"), h3(textOutput("k_terbaru")),
                            textOutput("k_terbaru_ket"))),
        column(3, wellPanel(h5("Median seluruh periode"), h3(textOutput("k_median")),
                            textOutput("k_median_ket"))),
        column(3, wellPanel(h5("Tertinggi"), h3(textOutput("k_tinggi")),
                            textOutput("k_tinggi_ket"))),
        column(3, wellPanel(h5("Terendah"), h3(textOutput("k_rendah")),
                            textOutput("k_rendah_ket")))
      ),
      p("Angka adalah persen perubahan IHK dibanding bulan sebelumnya (m-to-m).")
    ),

    tabPanel("Tren", br(),
      sliderInput("rentang", "Rentang tahun:",
                  min = min(data_bersih$tahun), max = max(data_bersih$tahun),
                  value = c(min(data_bersih$tahun), max(data_bersih$tahun)),
                  step = 1, sep = ""),
      checkboxInput("tampil_covid",
                    "Tandai Mar 2020 - Des 2021 (penanda kasar masa COVID-19)", TRUE),
      plotOutput("plot_tren", height = "420px")
    ),

    tabPanel("Pola Musiman", br(),
      fluidRow(
        column(4, radioButtons("jenis_grafik", "Tampilan:",
                               c("Garis antartahun", "Heatmap"))),
        column(8, checkboxInput("buang_2025",
                 "Sembunyikan tahun 2025 (uji kepekaan)", FALSE))
      ),
      plotOutput("plot_musiman", height = "420px"),
      h4("Ringkasan per bulan kalender"),
      tableOutput("tabel_bulan")
    ),

    tabPanel("Dekomposisi", br(),
      p("STL aditif: data asli = tren + musiman + sisa."),
      textOutput("ket_stl"),
      plotOutput("plot_stl", height = "650px"),
      h4("Komponen musiman per bulan (poin persentase)"),
      tableOutput("tabel_stl")
    ),

    tabPanel("Data & Metode", br(),
      h4("Sumber"),
      p("BPS Provinsi DI Yogyakarta, tabel Indeks Harga Konsumen dan Inflasi Bulanan (Persen), diunduh 29 November 2026."),
      h4("Metode"),
      tags$ul(
        tags$li("Dipakai kolom inflasi m-to-m resmi, bukan dihitung ulang dari IHK, karena tahun dasar IHK berubah."),
        tags$li("Dekomposisi STL: model aditif, robust, pola musiman diasumsikan sama tiap tahun (periodic)."),
        tags$li("Analisis deskriptif: tidak menguji penyebab dan tidak meramal.")
      ),
      h4("Keterbatasan"),
      tags$ul(
        tags$li("Hanya 7-8 siklus tahunan; masa COVID-19 (2020-2021) ikut terhitung."),
        tags$li("Tahun 2025 memuat nilai ekstrem pada Jan-Apr; tidak dikoreksi dan tidak dibuang."),
        tags$li("Dua sel IHK di tabel sumber tampak janggal (Jan 2023 dan Mar 2025); kolom IHK tidak dipakai."),
        tags$li("Cakupan wilayah hitungan IHK mungkin berubah antarperiode; belum dipastikan.")
      ),
      downloadButton("unduh", "Unduh data bersih (CSV)"),
      h4("Data"),
      div(style = "max-height:400px; overflow:auto;", tableOutput("tabel_data"))
    )
  )
)

# ---- Server -----------------------------------------------
server <- function(input, output, session) {

  # Ringkasan
  terbaru  <- data_bersih |> slice_max(tanggal, n = 1)
  tertinggi <- data_bersih |> slice_max(inflasi_mtm, n = 1, with_ties = FALSE)
  terendah  <- data_bersih |> slice_min(inflasi_mtm, n = 1, with_ties = FALSE)

  output$k_terbaru     <- renderText(paste0(fmt(terbaru$inflasi_mtm), "%"))
  output$k_terbaru_ket <- renderText(tgl(terbaru$tanggal))
  output$k_median      <- renderText(paste0(fmt(median(data_bersih$inflasi_mtm)), "%"))
  output$k_median_ket  <- renderText(paste(nrow(data_bersih), "bulan"))
  output$k_tinggi      <- renderText(paste0(fmt(tertinggi$inflasi_mtm), "%"))
  output$k_tinggi_ket  <- renderText(tgl(tertinggi$tanggal))
  output$k_rendah      <- renderText(paste0(fmt(terendah$inflasi_mtm), "%"))
  output$k_rendah_ket  <- renderText(tgl(terendah$tanggal))

  # Tren
  output$plot_tren <- renderPlot({
    d <- data_bersih |>
      filter(tahun >= input$rentang[1], tahun <= input$rentang[2])
    p <- ggplot(d, aes(x = tanggal, y = inflasi_mtm))
    if (input$tampil_covid) {
      p <- p + annotate("rect", xmin = as.Date("2020-03-01"),
                        xmax = as.Date("2021-12-31"),
                        ymin = -Inf, ymax = Inf, alpha = 0.12)
    }
    p +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_line() + geom_point(size = 1.5) +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
      coord_cartesian(xlim = range(d$tanggal)) +
      labs(title = "Inflasi Bulanan (m-to-m) Provinsi DIY",
           x = NULL, y = "Inflasi m-to-m (%)", caption = sumber) +
      theme_minimal(base_size = 14)
  })

  # Pola musiman
  d_musiman <- reactive({
    d <- data_bersih
    if (input$buang_2025) d <- filter(d, tahun != 2025)
    d
  })

  output$plot_musiman <- renderPlot({
    d <- d_musiman()
    if (input$jenis_grafik == "Garis antartahun") {
      ggplot(d, aes(x = bulan_no, y = inflasi_mtm,
                    color = factor(tahun), group = tahun)) +
        geom_hline(yintercept = 0, linetype = "dashed") +
        geom_line() + geom_point(size = 1.5) +
        scale_x_continuous(breaks = 1:12, labels = nama_pendek) +
        scale_color_viridis_d(name = "Tahun") +
        labs(title = "Inflasi m-to-m per Bulan, Dibandingkan Antartahun",
             x = NULL, y = "Inflasi m-to-m (%)", caption = sumber) +
        theme_minimal(base_size = 14)
    } else {
      ggplot(d, aes(x = factor(bulan_no, levels = 1:12, labels = nama_pendek),
                    y = factor(tahun))) +
        geom_tile(aes(fill = inflasi_mtm), color = "white") +
        geom_text(aes(label = sprintf("%.2f", inflasi_mtm)), size = 3.5) +
        scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b",
                             midpoint = 0, name = "m-to-m (%)") +
        scale_y_discrete(limits = rev) +
        labs(title = "Heatmap Inflasi m-to-m: Tahun x Bulan",
             x = NULL, y = NULL, caption = sumber) +
        theme_minimal(base_size = 14)
    }
  })

  output$tabel_bulan <- renderTable({
    d_musiman() |>
      group_by(bulan_no) |>
      summarise(`Rata-rata` = mean(inflasi_mtm),
                Median = median(inflasi_mtm),
                `Jumlah tahun` = n(), .groups = "drop") |>
      mutate(Bulan = nama_pendek[bulan_no]) |>
      select(Bulan, `Rata-rata`, Median, `Jumlah tahun`)
  }, digits = 3)

  # Dekomposisi
  output$ket_stl <- renderText({
    paste0("Komponen musiman tertinggi: ", pola_musiman$bulan[which.max(pola_musiman$musiman)],
           " (", fmt(max(pola_musiman$musiman)), " poin); terendah: ",
           pola_musiman$bulan[which.min(pola_musiman$musiman)],
           " (", fmt(min(pola_musiman$musiman)), " poin). Simpangan baku musiman ",
           fmt(sd(komponen$seasonal)), " vs sisa ", fmt(sd(komponen$remainder)), ".")
  })

  output$plot_stl <- renderPlot({
    komponen |>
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
      theme_minimal(base_size = 13)
  })

  output$tabel_stl <- renderTable({
    pola_musiman |> transmute(Bulan = bulan, Musiman = musiman)
  }, digits = 3)

  # Data
  output$tabel_data <- renderTable({
    data_bersih |>
      transmute(Tanggal = format(tanggal, "%Y-%m"), Tahun = as.character(tahun),
                Bulan = bulan, `Inflasi m-to-m (%)` = inflasi_mtm)
  }, digits = 2)

  output$unduh <- downloadHandler(
    filename = function() "inflasi_diy_bulanan.csv",
    content = function(file) write_csv(data_bersih, file)
  )
}

shinyApp(ui, server)
