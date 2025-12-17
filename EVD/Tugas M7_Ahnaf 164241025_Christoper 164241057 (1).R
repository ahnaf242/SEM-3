library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(dplyr)
library(tidyr)

VAR_X <- "Price"
VAR_Y <- "SquareFeet"

ui <- dashboardPage(
  dashboardHeader(title = "Dashboard Kelompok Ahnaf (25) dan Christoper (57)", titleWidth = 1000),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Data", tabName = "data_tab", icon = icon("database")),
      menuItem("Visualisasi", tabName = "visual_tab", icon = icon("chart-bar")),
      menuItem("Interpretasi", tabName = "interpret_tab", icon = icon("lightbulb"))
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "data_tab",
        fluidRow(
          box(
            title = "Pilih Data", solidHeader = TRUE, status = "primary", width = 12,
            fluidRow(
              column(4, fileInput("file1", "Pilih File CSV (.csv)",
                                  multiple = FALSE,
                                  accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))
              ),
              column(4, checkboxInput("header", "Data Memiliki Header", TRUE)),
              column(4, selectInput("dataset_pilih", "Dataset Contoh:",
                                    choices = c("Iris (contoh)" = "iris", "mtcars (contoh)" = "mtcars", "Tidak Ada" = "none"),
                                    selected = "none") 
              )
            )
          )
        ),
        fluidRow(
          box(
            title = "Status Data", solidHeader = TRUE, status = "success", width = 12,
            uiOutput("dataStatus")
          )
        )
      ),
      tabItem(
        tabName = "visual_tab",
        fluidRow(
          box(
            title = "Statistika Deskriptif (Variabel Tunggal: Harga)", 
            solidHeader = TRUE, status = "warning", width = 6,
            DTOutput("descStatsHarga")
          ),
          box(
            title = "Statistik Hubungan (Harga vs Luas)", 
            solidHeader = TRUE, status = "warning", width = 6,
            DTOutput("descStatsHubungan")
          )
        ),
        fluidRow(
          box(
            title = "Grafik 1: Scatter Plot (Luas vs Harga)", 
            solidHeader = TRUE, status = "info", width = 6,
            sliderInput("num_observasi", "Jumlah Observasi yang Ditampilkan (Max 1000):", 
                        min = 1, max = 1000, value = 1000, step = 10),
            plotlyOutput("scatterPlot")
          ),
          box(
            title = "Grafik 2: Histogram (Variabel Harga)", 
            solidHeader = TRUE, status = "info", width = 6,
            sliderInput("hist_bins", "Jumlah Bins:", min = 5, max = 50, value = 20),
            plotlyOutput("histPlot")
          )
        )
      ),
      tabItem(
        tabName = "interpret_tab",
        h2("💡 Hasil Analisis Statistika Deskriptif dan Visualisasi"),
        fluidRow(
          box(
            title = "1. Analisis Statistika Deskriptif (Harga & Korelasi)", 
            solidHeader = TRUE, status = "warning", width = 12, 
            uiOutput("interpretasi_desc")
          )
        ),
        fluidRow(
          box(
            title = "2. Interpretasi Visual: Scatter Plot (Luas vs Harga)", 
            solidHeader = TRUE, status = "info", width = 6, 
            uiOutput("interpretasi_scatter")
          ),
          box(
            title = "3. Interpretasi Visual: Histogram Harga", 
            solidHeader = TRUE, status = "info", width = 6, 
            uiOutput("interpretasi_hist")
          )
        ),
        fluidRow(
          box(
            title = "4. Kesimpulan Gabungan", 
            solidHeader = TRUE, status = "primary", width = 12,
            uiOutput("interpretasiGabungan") 
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  data_r <- reactive({
    data_final <- NULL
    inFile <- input$file1
    if (!is.null(inFile)) {
      data_final <- read.csv(inFile$datapath, header = input$header)
    } 
    else if (input$dataset_pilih != "none") {
      if (input$dataset_pilih == "mtcars") {
        data_final <- mtcars %>% rename(!!VAR_X := mpg, !!VAR_Y := disp)
      } else if (input$dataset_pilih == "iris") {
        data_final <- iris %>% rename(!!VAR_X := Sepal.Length, !!VAR_Y := Petal.Length)
      }
    }
    if (!is.null(data_final) && nrow(data_final) > 0) {
      if (VAR_X %in% names(data_final) && VAR_Y %in% names(data_final) && 
          is.numeric(data_final[[VAR_X]]) && is.numeric(data_final[[VAR_Y]])) {
        return(data_final)
      } else {
        return(data.frame(Info = paste0("Error: Data harus memiliki kolom numerik '", VAR_X, "' (Harga) dan '", VAR_Y, "' (Luas)")))
      }
    } else {
      return(data.frame(Info = "Silakan Unggah Data atau Pilih Dataset Contoh."))
    }
  })
  
  output$dataStatus <- renderUI({
    data <- data_r()
    if ("Info" %in% names(data)) {
      if (grepl("Error", data$Info[1])) {
        tags$p(strong("Status: "), tags$span(style="color:red;", data$Info[1]))
      } else {
        tags$p(strong("Status: "), data$Info[1])
      }
    } else {
      n_row <- nrow(data)
      n_col <- ncol(data)
      tags$div(
        tags$p(strong("Status: Data Berhasil Dimuat.")),
        tags$ul(
          tags$li(paste0("Jumlah Baris (Observasi): ", n_row)),
          tags$li(paste0("Jumlah Kolom (Variabel): ", n_col)),
          tags$li(paste0("Variabel Harga ('", VAR_X, "') dan Luas ('", VAR_Y, "') ditemukan dan siap divisualisasikan."))
        )
      )
    }
  })
  
  output$descStatsHarga <- renderDT({
    data <- data_r()
    if ("Info" %in% names(data)) {
      return(datatable(data.frame(Statistik = "Pesan", Nilai = data$Info[1]), options = list(dom = 't')))
    }
    kolom_data <- data[[VAR_X]]
    stats_harga <- data.frame(
      Statistik = c(
        "Minimum", "Maksimum", "Range", 
        "Median", "Rata-Rata (Mean)", 
        "Q1 (Kuartil Bawah)", "Q3 (Kuartil Atas)", "IQR (Jangkauan Interkuartil)",
        "Std. Deviasi", "Variansi", 
        "N (Total)", "N (Missing)"
      ),
      Nilai = c(
        min(kolom_data, na.rm = TRUE),
        max(kolom_data, na.rm = TRUE),
        diff(range(kolom_data, na.rm = TRUE)),
        median(kolom_data, na.rm = TRUE),
        mean(kolom_data, na.rm = TRUE),
        quantile(kolom_data, 0.25, na.rm = TRUE),
        quantile(kolom_data, 0.75, na.rm = TRUE),
        IQR(kolom_data, na.rm = TRUE),
        sd(kolom_data, na.rm = TRUE),
        var(kolom_data, na.rm = TRUE),
        length(kolom_data),
        sum(is.na(kolom_data))
      ),
      Variabel = VAR_X
    ) %>%
      mutate(Nilai = format(round(Nilai, 2), nsmall = 2, big.mark = ",", scientific = FALSE)) %>%
      select(Variabel, Statistik, Nilai)
    
    datatable(stats_harga, 
              options = list(dom = 't', columnDefs = list(list(className = 'dt-center', targets = 2))), 
              rownames = FALSE)
  })
  
  output$descStatsHubungan <- renderDT({
    data <- data_r()
    if ("Info" %in% names(data)) {
      return(datatable(data.frame(Statistik = "Pesan", Nilai = data$Info[1]), options = list(dom = 't')))
    }
    kolom_x <- data[[VAR_X]]
    kolom_y <- data[[VAR_Y]]
    cor_xy <- cor(kolom_x, kolom_y, use = "pairwise.complete.obs")
    cov_xy <- cov(kolom_x, kolom_y, use = "pairwise.complete.obs")
    stats_hubungan <- data.frame(
      Statistik = c(
        paste0("Korelasi Pearson (", VAR_X, " & ", VAR_Y, ")"),
        paste0("Kovariansi (", VAR_X, " & ", VAR_Y, ")")
      ),
      Nilai = c(
        cor_xy,
        cov_xy
      ),
      Keterangan = c(
        "Mengukur kekuatan dan arah hubungan linier (Skala -1 hingga 1)",
        "Mengukur arah hubungan linier (Skala tidak standar)"
      )
    ) %>%
      mutate(Nilai = format(round(Nilai, 4), nsmall = 4, big.mark = ",", scientific = FALSE))
    
    datatable(stats_hubungan, 
              options = list(dom = 't'), 
              rownames = FALSE)
  })
  
  output$scatterPlot <- renderPlotly({
    data <- data_r()
    if ("Info" %in% names(data)) {
      return(NULL)
    }
    req(VAR_X %in% names(data) && VAR_Y %in% names(data))
    n_sample <- min(input$num_observasi, nrow(data))
    if (n_sample < nrow(data)) {
      data_sampled <- data %>% sample_n(n_sample)
    } else {
      data_sampled <- data
    }
    plot_ly(data_sampled, x = ~get(VAR_X), y = ~get(VAR_Y), 
            type = 'scatter', mode = 'markers',
            marker = list(size = 8, opacity = 0.6, color = '#20496E'),
            text = paste0("Harga: ", data_sampled[[VAR_X]], "<br>Luas: ", data_sampled[[VAR_Y]]),
            hoverinfo = 'text') %>%
      layout(title = paste0("Scatter Plot: Luas (Y) vs Harga (X)"),
             xaxis = list(title = "Harga"),
             yaxis = list(title = "Luas"))
  })
  
  output$histPlot <- renderPlotly({
    data <- data_r()
    if ("Info" %in% names(data)) {
      return(NULL)
    }
    req(VAR_X %in% names(data))
    plot_ly(data, x = ~get(VAR_X), type = "histogram", 
            nbinsx = input$hist_bins, 
            marker = list(color = 'rgba(255, 165, 0, 0.7)', line = list(color = 'rgba(255, 140, 0, 1.0)', width = 1))) %>%
      layout(title = "Histogram Variabel Harga",
             xaxis = list(title = "Harga"),
             yaxis = list(title = "Frekuensi"))
  })
  
  interpretasi_data <- reactive({
    data <- data_r()
    if ("Info" %in% names(data)) {
      return(list(status = data$Info[1]))
    }
    min_x <- min(data[[VAR_X]], na.rm = TRUE)
    max_x <- max(data[[VAR_X]], na.rm = TRUE)
    mean_x <- mean(data[[VAR_X]], na.rm = TRUE)
    median_x <- median(data[[VAR_X]], na.rm = TRUE)
    sd_x <- sd(data[[VAR_X]], na.rm = TRUE)
    mean_y <- mean(data[[VAR_Y]], na.rm = TRUE)
    kolom_x <- data[[VAR_X]]
    kolom_y <- data[[VAR_Y]]
    cor_xy <- cor(kolom_x, kolom_y, use = "pairwise.complete.obs") 
    
    korelasi_narasi_pendek <- if (is.na(cor_xy)) {
      "belum bisa dihitung."
    } else if (cor_xy > 0.7) {
      "kuat banget dan positif."
    } else if (cor_xy > 0.3) {
      "cukup kuat dan positif."
    } else if (cor_xy > 0.05) {
      "positif tapi lemah."
    } else if (cor_xy < -0.3) {
      "negatif dan cukup kuat (berbanding terbalik)."
    } else if (cor_xy < -0.05) {
      "negatif dan lemah."
    } else {
      "lemah banget atau tidak ada hubungan linier."
    }
    distribusi_narasi <- if (abs(mean_x - median_x) < 0.1 * sd_x) {
      "simetris (rata-rata dan mediannya hampir sama), jadi harganya menyebar rata."
    } else if (mean_x > median_x) {
      "menceng ke kanan (Mean > Median). Ini tandanya ada beberapa rumah yang harganya tinggi banget (outlier positif)."
    } else {
      "menceng ke kiri (Mean < Median)."
    }
    
    return(list(
      status = "OK",
      min_x = min_x, max_x = max_x, mean_x = mean_x, sd_x = sd_x, mean_y = mean_y, cor_xy = cor_xy,
      korelasi_narasi_pendek = korelasi_narasi_pendek,
      distribusi_narasi = distribusi_narasi
    ))
  })
  
  output$interpretasi_desc <- renderUI({
    data_analisis <- interpretasi_data()
    if (data_analisis$status != "OK") {
      return(p(strong("Status Data: ", data_analisis$status)))
    }
    tags$div(
      p(HTML(paste0(
        "Dari statistika deskriptif, kita lihat **Harga Rumah (", VAR_X, ")**: ",
        "Nilai terendah kisaran ", strong(format(round(data_analisis$min_x, 2), nsmall = 2, big.mark = ",")), 
        " dengan nilai maksimum ", strong(format(round(data_analisis$max_x, 2), nsmall = 2, big.mark = ",")), 
        ". Rata-ratanya di angka ", strong(format(round(data_analisis$mean_x, 2), nsmall = 2, big.mark = ",")), 
        " dengan penyebaran (Standar Deviasi) di angka ", strong(round(data_analisis$sd_x, 2)), "."
      ))),
      p(HTML(paste0(
        "Untuk melihat korelasi antara **Harga (", VAR_X, ")** dan **Luas Rumah (", VAR_Y, ")**, kita pakai Korelasi Pearson. ",
        "Hasilnya, hubungan linier antara keduanya ", strong(data_analisis$korelasi_narasi_pendek), 
        " (Nilai Korelasi: ", strong(round(data_analisis$cor_xy, 4)), "). ",
        "Ini artinya, Luas rumah punya pengaruh (walaupun kuat/lemah) terhadap Harga."
      )))
    )
  })
  
  output$interpretasi_scatter <- renderUI({
    data_analisis <- interpretasi_data()
    if (data_analisis$status != "OK") {
      return(p(strong("Status Data: ", data_analisis$status)))
    }
    interpretasi_plot <- if (data_analisis$cor_xy > 0.05) {
      "Titik-titik cenderung membentuk pola **naik miring ke kanan**. Ini visualisasi yang mengonfirmasi bahwa Korelasi kita positif: rumah yang lebih luas, harganya cenderung lebih mahal."
    } else if (data_analisis$cor_xy < -0.05) {
      "Titik-titik cenderung membentuk pola **turun miring ke kiri**, menunjukkan hubungan berbanding terbalik."
    } else {
      "Titik-titik menyebar acak tanpa pola yang jelas, sesuai dengan Korelasi yang sangat lemah."
    }
    tags$div(
      p("Di Scatter Plot, kita bisa lihat visual dari hubungan linier yang barusan kita hitung:"),
      tags$ul(
        tags$li(interpretasi_plot),
        tags$li("Amati apakah ada titik yang jauh dari kelompok utama. Itu bisa jadi outlier yang perlu kita teliti lebih lanjut.")
      )
    )
  })
  
  output$interpretasi_hist <- renderUI({
    data_analisis <- interpretasi_data()
    if (data_analisis$status != "OK") {
      return(p(strong("Status Data: ", data_analisis$status)))
    }
    tags$div(
      p("Histogram Harga menunjukkan sebaran frekuensi data kita:"),
      tags$ul(
        tags$li(HTML(paste0("Secara visual, ", data_analisis$distribusi_narasi, "."))),
        tags$li("Puncak tertinggi (Modus) menunjukkan kisaran harga yang paling sering muncul di dataset ini. Nilai ini penting untuk menentukan harga pasar yang umum.")
      )
    )
  })
  
  output$interpretasiGabungan <- renderUI({
    data_analisis <- interpretasi_data()
    if (data_analisis$status != "OK") {
      return(p(strong("Status Data: ", data_analisis$status)))
    }
    tags$div(
      p(strong("Inti dari seluruh analisis kita:")),
      p(HTML(paste0(
        "Data Harga rumah ini menunjukkan sebaran yang ", data_analisis$distribusi_narasi, ". ",
        "Hal yang paling penting, hubungan linier antara Luas Rumah dan Harga terbukti ", 
        strong(data_analisis$korelasi_narasi_pendek), 
        ". ",
        "Ini menguatkan asumsi awal bahwa Luas adalah salah satu faktor penentu harga, meskipun kekuatan hubungannya tergantung pada data yang kita upload."
      ))),
      p("Selesai! Sekarang kita punya kesimpulan yang lebih terstruktur dari data Harga dan Luas.")
    )
  })
  
}

shinyApp(ui, server)