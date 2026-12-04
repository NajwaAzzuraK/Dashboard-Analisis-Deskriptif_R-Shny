library(shiny)
library(bslib)
library(plotly)
library(dplyr)
library(lubridate)
library(readxl)
library(readr)
library(tools)
library(DT)
library(tidyr)
library(ggplot2)
library(shinyscreenshot)
library(openxlsx)

ui <- page_navbar(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  bg = "rgb(44, 62, 80)",
  title = "Dashboard Analisis Data Deskriptif",

  tags$head(
    tags$style(HTML("
      .navbar-nav .nav-link { color: rgb(189, 195, 199) !important; }
      .navbar-nav .nav-link.active {
        color: rgb(255, 255, 255) !important;
        font-weight: bold !important;
        background-color: transparent !important;
        border-bottom: 3px solid rgb(24, 188, 156);
      }
      .navbar-brand { font-weight: bold !important; }
    "))
  ),

  sidebar = sidebar(
    title = "Pengaturan Data Utama",
    fileInput("file_data", "1. Upload Data (.csv, .xlsx)",
              accept = c(".csv", ".xlsx", ".xls")),
    uiOutput("ui_date_col")
  ),

  nav_panel("Tabel Data",
            layout_sidebar(
              sidebar = sidebar(
                title = "Kontrol Tabel",
                uiOutput("ui_sheet_tabel")
              ),
              card(
                card_header("Dataset"),
                DTOutput("table_raw")
              )
            )
  ),

  nav_panel("Tren Harian",
            layout_sidebar(
              sidebar = sidebar(
                title = "Kontrol Tren Harian",
                p(em("Pilih lebih dari 1 sheet untuk membandingkan variabel.")),
                uiOutput("ui_sheet_harian"),
                uiOutput("ui_var_harian"),
                uiOutput("ui_year_harian"),
                radioButtons("mode_plot_harian", "Tampilan Grafik:",
                             choices = c("Satu Grafik Gabungan", "Grafik Terpisah (Subplot)"),
                             selected = "Satu Grafik Gabungan")
              ),
              card(
                card_header("Analisis Tren Harian"),
                plotlyOutput("plot_line_harian", height = "650px")
              )
            )
  ),

  nav_panel("Persebaran Data Keseluruhan",
            layout_sidebar(
              sidebar = sidebar(
                title = "Kontrol Grafik",
                uiOutput("ui_sheet_dist"),
                uiOutput("ui_var_dist")
              ),
              layout_columns(
                col_widths = c(12, 12),
                card(
                  card_header("Kurva Distribusi (Density & Histogram)"),
                  plotlyOutput("plot_hist_density", height = "350px")
                ),
                card(
                  card_header("Boxplot"),
                  plotlyOutput("plot_boxplot_single", height = "300px")
                )
              )
            )
  ),

  nav_panel("Tren Rata-rata",
            layout_sidebar(
              sidebar = sidebar(
                title = "Kontrol Grafik",
                uiOutput("ui_sheet_line"),
                uiOutput("ui_var_line"),
                radioButtons("mode_plot_line", "Tampilan Grafik:",
                             choices = c("Satu Grafik Gabungan", "Grafik Terpisah (Subplot)"),
                             selected = "Satu Grafik Gabungan"),
                radioButtons("periode_line", "Periode Waktu:", choices = c("Bulanan", "Tahunan", "Musiman"), selected = "Bulanan")
              ),
              card(
                card_header("Analisis Tren Rata-rata"),
                plotlyOutput("plot_line_trend", height = "550px")
              )
            )
  ),

  nav_panel("Persebaran Data",
            layout_sidebar(
              sidebar = sidebar(
                title = "Kontrol Grafik",
                uiOutput("ui_sheet_box"),
                uiOutput("ui_var_box"),
                radioButtons("periode_box", "Periode Waktu:", choices = c("Bulanan", "Tahunan", "Musiman (Tiap Tahun)", "Musiman Overall"), selected = "Bulanan")
              ),
              card(
                card_header("Variasi Data"),
                plotlyOutput("plot_boxplot_monthly", height = "550px")
              )
            )
  ),

  nav_panel("Korelasi Antar Variabel",
            layout_sidebar(
              sidebar = sidebar(
                title = "Kontrol Grafik",
                uiOutput("ui_sheet_scatter"),
                selectInput("kor_x", "Sumbu X (Independen):", choices = NULL),
                selectInput("kor_y", "Sumbu Y (Dependen):", choices = NULL),
                radioButtons("cor_method", "Metode Korelasi:",
                             choices = c("Pearson" = "pearson",
                                         "Spearman" = "spearman")),
                actionButton("run_kor", "Analisis Korelasi", class = "btn-primary w-100"),
                hr(),
                p(tags$small(tags$b("Export Hasil:"))),
                downloadButton("dl_kor_excel", "Download Semua Korelasi (Excel)", class = "btn-outline-success w-100")
              ),
              div(
                card(
                  card_header("Hasil Analisis"),
                  card_body(
                    id = "area_hasil_kor",
                    plotOutput("plot_korelasi", height = "450px"),
                    hr(),
                    uiOutput("teks_kesimpulan_korelasi")
                  )
                ),
                br(),
                actionButton("dl_kor_img", "Download Hasil (Gambar PNG)", icon = icon("camera"), class = "btn-outline-primary w-100")
              )
            )
  )
)

server <- function(input, output, session) {

  file_info <- reactive({
    req(input$file_data)
    ext <- file_ext(input$file_data$name)
    sheets <- NULL
    if (ext %in% c("xlsx", "xls")) {
      sheets <- excel_sheets(input$file_data$datapath)
    } else {
      sheets <- "Default"
    }
    list(path = input$file_data$datapath, ext = ext, sheets = sheets)
  })

  get_season_shapes <- function(start_date, end_date) {
    if (length(start_date) == 0 || is.na(start_date) || is.infinite(start_date)) return(list())

    date_seq <- seq(floor_date(as.Date(start_date), "month"), floor_date(as.Date(end_date), "month"), by = "month")
    shapes <- list()

    for (d in as.list(date_seq)) {
      m <- month(d)
      musim_color <- if (m %in% 5:9) "rgb(255, 250, 205)" else "rgb(135, 206, 235)"

      shapes[[length(shapes) + 1]] <- list(
        type = "rect",
        fillcolor = musim_color,
        line = list(width = 0),
        opacity = 0.25,
        x0 = as.character(d),
        x1 = as.character(d %m+% months(1)),
        xref = "x",
        y0 = 0,
        y1 = 1,
        yref = "paper",
        layer = "below"
      )
    }
    return(shapes)
  }

  get_cat_season_shapes <- function(levels_vec) {
    shapes <- list()
    for (i in seq_along(levels_vec)) {
      is_kemarau <- grepl("Kemarau", levels_vec[i])
      color <- if(is_kemarau) "rgb(255, 250, 205)" else "rgb(135, 206, 235)"
      shapes[[length(shapes) + 1]] <- list(
        type = "rect", fillcolor = color, line = list(width=0), opacity=0.25,
        x0 = i - 1.5, x1 = i - 0.5, xref = "x", y0 = 0, y1 = 1, yref = "paper", layer = "below"
      )
    }
    return(shapes)
  }

  output$ui_sheet_tabel <- renderUI({ req(file_info()$sheets); selectInput("sheet_tabel", "Pilih Sheet:", choices = file_info()$sheets) })
  output$ui_sheet_harian <- renderUI({ req(file_info()$sheets); selectizeInput("sheet_harian", "Pilih Sheet:", choices = file_info()$sheets, multiple = TRUE, selected = file_info()$sheets[1]) })
  output$ui_sheet_dist <- renderUI({ req(file_info()$sheets); selectInput("sheet_dist", "Pilih Sheet:", choices = file_info()$sheets) })
  output$ui_sheet_line <- renderUI({ req(file_info()$sheets); selectizeInput("sheet_line", "Pilih Sheet:", choices = file_info()$sheets, multiple = TRUE, selected = file_info()$sheets[1]) })
  output$ui_sheet_box <- renderUI({ req(file_info()$sheets); selectInput("sheet_box", "Pilih Sheet:", choices = file_info()$sheets) })
  output$ui_sheet_scatter <- renderUI({ req(file_info()$sheets); selectInput("sheet_scatter", "Pilih Sheet:", choices = file_info()$sheets) })

  get_data_from_sheet <- function(sheet_name) {
    req(input$file_data, sheet_name)
    info <- file_info()
    if (info$ext == "csv") {
      read_csv(info$path, show_col_types = FALSE)
    } else {
      read_excel(info$path, sheet = sheet_name)
    }
  }

  output$ui_date_col <- renderUI({
    df <- get_data_from_sheet(file_info()$sheets[1])
    req(df)
    selectInput("date_col", "2. Pilih Kolom Tanggal:", choices = names(df))
  })

  output$ui_year_harian <- renderUI({
    req(input$sheet_harian, input$date_col)
    df <- get_data_from_sheet(input$sheet_harian[1])
    req(df)
    if(input$date_col %in% names(df)) {
      dates <- as.Date(df[[input$date_col]], tryFormats = c("%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y"))
      years <- year(dates[!is.na(dates)])
      if(length(years) > 0) {
        min_y <- min(years, na.rm = TRUE)
        max_y <- max(years, na.rm = TRUE)
        sliderInput("year_harian", "Pilih Rentang Tahun:", min = min_y, max = max_y, value = c(min_y, max_y), sep = "", step = 1)
      }
    }
  })

  get_numeric_cols <- function(df) {
    req(df)
    names(df)[sapply(df, is.numeric)]
  }

  output$ui_var_harian <- renderUI({ selectInput("var_harian", "Pilih Variabel:", choices = get_numeric_cols(get_data_from_sheet(input$sheet_harian[1]))) })
  output$ui_var_dist <- renderUI({ selectInput("var_dist", "Pilih Variabel:", choices = get_numeric_cols(get_data_from_sheet(input$sheet_dist))) })
  output$ui_var_line <- renderUI({ selectInput("var_line", "Pilih Variabel:", choices = get_numeric_cols(get_data_from_sheet(input$sheet_line[1]))) })
  output$ui_var_box <- renderUI({ selectInput("var_box", "Pilih Variabel:", choices = get_numeric_cols(get_data_from_sheet(input$sheet_box))) })

  process_df <- function(df) {
    req(df, input$date_col)
    if(!(input$date_col %in% names(df))) return(NULL)

    if(!inherits(df[[input$date_col]], c("Date", "POSIXt"))) {
      df[[input$date_col]] <- as.Date(df[[input$date_col]], tryFormats = c("%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y"))
    }

    df <- df %>% filter(!is.na(.data[[input$date_col]]))

    df <- df %>%
      mutate(
        Tanggal_Harian = floor_date(.data[[input$date_col]], "day"),
        Bulan_Grouping = floor_date(.data[[input$date_col]], "month"),
        Tahun_Grouping = floor_date(.data[[input$date_col]], "year"),
        Musim_Overall = ifelse(month(.data[[input$date_col]]) %in% 5:9, "Kemarau", "Hujan"),
        Tahun_Str = as.character(year(.data[[input$date_col]])),
        Musim_Tiap_Tahun = paste(Tahun_Str, "-", Musim_Overall)
      )

    df$Musim_Overall <- factor(df$Musim_Overall, levels = c("Hujan", "Kemarau"))
    all_y <- sort(unique(year(df[[input$date_col]])))
    lvls <- unlist(lapply(all_y, function(y) c(paste(y, "- Hujan"), paste(y, "- Kemarau"))))
    df$Musim_Tiap_Tahun <- factor(df$Musim_Tiap_Tahun, levels = lvls)

    return(df)
  }

  output$table_raw <- renderDT({
    df <- process_df(get_data_from_sheet(input$sheet_tabel))
    req(df)

    df_display <- df %>%
      select(-any_of(c("Tanggal_Harian", "Bulan_Grouping", "Tahun_Grouping", "Musim_Overall", "Tahun_Str", "Musim_Tiap_Tahun"))) %>%
      mutate(across(where(is.POSIXt), ~format(., "%Y-%m-%d"))) %>%
      mutate(across(where(is.numeric), ~round(., 2)))

    datatable(df_display, options = list(pageLength = 10, scrollX = TRUE, dom = 'ltip'), rownames = FALSE, class = 'cell-border stripe')
  })

  output$plot_line_harian <- renderPlotly({
    req(input$sheet_harian, input$var_harian, input$date_col, input$mode_plot_harian, input$year_harian)
    v <- input$var_harian

    plot_list <- list()
    all_data <- list()
    global_min_date <- NA
    global_max_date <- NA

    for (s in input$sheet_harian) {
      raw <- get_data_from_sheet(s)
      if(is.null(raw)) next
      df <- process_df(raw)
      if (is.null(df) || !(v %in% names(df))) next

      df_agg <- df %>%
        filter(year(Tanggal_Harian) >= input$year_harian[1] & year(Tanggal_Harian) <= input$year_harian[2]) %>%
        group_by(Tanggal_Harian) %>%
        summarise(Rata = base::mean(.data[[v]], na.rm = TRUE), .groups = 'drop')

      if(nrow(df_agg) == 0) next

      df_agg$Sheet <- s
      all_data[[length(all_data) + 1]] <- df_agg

      s_min <- min(df_agg$Tanggal_Harian, na.rm = TRUE)
      s_max <- max(df_agg$Tanggal_Harian, na.rm = TRUE)
      ov_mean <- base::mean(df_agg$Rata, na.rm = TRUE)

      if(is.na(global_min_date) || s_min < global_min_date) global_min_date <- s_min
      if(is.na(global_max_date) || s_max > global_max_date) global_max_date <- s_max

      p <- plot_ly(df_agg, x = ~Tanggal_Harian) %>%
        add_trace(y = ~Rata, type = 'scatter', mode = 'lines+markers', name = paste(s),
                  marker = list(size = 6), hoverinfo = 'text',
                  text = ~paste("Sheet:", s, "<br>Tanggal:", format(Tanggal_Harian, "%d %B %Y"), "<br>Nilai:", round(Rata, 2))) %>%
        add_trace(y = rep(ov_mean, nrow(df_agg)), type = 'scatter', mode = 'lines', name = paste('Rata Total', s),
                  line = list(dash = 'dash', width = 2), hoverinfo = 'text', text = paste("Rata", s, "=", round(ov_mean, 2))) %>%
        layout(shapes = get_season_shapes(s_min, s_max), yaxis = list(title = paste("Rata-rata", v)))

      plot_list[[length(plot_list) + 1]] <- p
    }

    req(length(all_data) > 0)

    if (input$mode_plot_harian == "Satu Grafik Gabungan") {
      p_gabung <- plot_ly()
      for (i in seq_along(all_data)) {
        d <- all_data[[i]]
        s <- d$Sheet[1]

        ov_mean <- base::mean(d$Rata, na.rm = TRUE)

        p_gabung <- p_gabung %>%
          add_trace(data = d, x = ~Tanggal_Harian, y = ~Rata,
                    type = 'scatter', mode = 'lines+markers', name = paste(s),
                    marker = list(size = 6), hoverinfo = 'text',
                    text = ~paste("Sheet:", s, "<br>Tanggal:", format(Tanggal_Harian, "%d %B %Y"), "<br>Nilai:", round(Rata, 2))) %>%
          add_trace(data = d, x = ~Tanggal_Harian, y = rep(ov_mean, nrow(d)),
                    type = 'scatter', mode = 'lines', name = paste('Rata Total', s),
                    line = list(dash = 'dash', width = 2), hoverinfo = 'text', text = paste("Rata", s, "=", round(ov_mean, 2)))
      }

      p_gabung %>% layout(
        xaxis = list(title = "Tanggal"),
        yaxis = list(title = paste("Rata-rata", v)),
        shapes = get_season_shapes(global_min_date, global_max_date),
        hovermode = "closest"
      )

    } else {
      subplot(plot_list, nrows = length(plot_list), shareX = TRUE, titleY = TRUE) %>%
        layout(xaxis = list(title = "Tanggal"), hovermode = "closest")
    }
  })

  output$plot_hist_density <- renderPlotly({
    df <- process_df(get_data_from_sheet(input$sheet_dist))
    req(df, input$var_dist)
    v <- input$var_dist
    data_clean <- df[[v]][!is.na(df[[v]])]
    req(length(data_clean) > 1)

    dens <- density(data_clean)
    plot_ly() %>%
      add_histogram(x = data_clean, histnorm = "probability density", name = "Histogram",
                    marker = list(color = "rgba(52, 152, 219, 0.6)", line = list(color = "rgb(41, 128, 185)", width = 1))) %>%
      add_lines(x = dens$x, y = dens$y, name = "Density",
                line = list(color = "rgb(231, 76, 60)", width = 3), fill = 'tozeroy', fillcolor = 'rgba(231, 76, 60, 0.2)') %>%
      layout(xaxis = list(title = v), yaxis = list(title = "Density"), barmode = "overlay")
  })

  output$plot_boxplot_single <- renderPlotly({
    df <- process_df(get_data_from_sheet(input$sheet_dist))
    req(df, input$var_dist)
    v <- input$var_dist
    plot_ly(x = df[[v]], type = "box", name = v, marker = list(color = "rgb(44, 62, 80)")) %>%
      layout(xaxis = list(title = v))
  })

  output$plot_line_trend <- renderPlotly({
    req(input$sheet_line, input$var_line, input$periode_line, input$mode_plot_line)
    v <- input$var_line

    per_col <- if(input$periode_line == "Bulanan") "Bulan_Grouping" else if(input$periode_line == "Tahunan") "Tahun_Grouping" else "Musim_Tiap_Tahun"
    fmt <- if(input$periode_line == "Bulanan") "%b %Y" else "%Y"

    plot_list <- list()
    all_data <- list()
    global_min_date <- NA
    global_max_date <- NA

    for (s in input$sheet_line) {
      raw <- get_data_from_sheet(s)
      if(is.null(raw)) next
      df <- process_df(raw)
      if (is.null(df) || !(v %in% names(df))) next

      df_m <- df %>%
        group_by(!!sym(per_col)) %>%
        summarise(Rata = base::mean(.data[[v]], na.rm = TRUE), .groups = 'drop') %>%
        arrange(!!sym(per_col))

      if(nrow(df_m) == 0) next

      ov_mean <- base::mean(df[[v]], na.rm = TRUE)
      ov_k <- base::mean(df[[v]][df$Musim_Overall == "Kemarau"], na.rm = TRUE)
      ov_h <- base::mean(df[[v]][df$Musim_Overall == "Hujan"], na.rm = TRUE)

      df_m$Sheet <- s
      df_m$OvMean <- ov_mean
      df_m$OvKemarau <- ov_k
      df_m$OvHujan <- ov_h
      all_data[[length(all_data) + 1]] <- df_m

      s_min <- if(input$periode_line %in% c("Bulanan", "Tahunan")) min(df_m[[per_col]], na.rm = TRUE) else NA
      s_max <- if(input$periode_line %in% c("Bulanan", "Tahunan")) max(df_m[[per_col]], na.rm = TRUE) else NA

      if(input$periode_line %in% c("Bulanan", "Tahunan")) {
        if(is.na(global_min_date) || s_min < global_min_date) global_min_date <- s_min
        if(is.na(global_max_date) || s_max > global_max_date) global_max_date <- s_max
      }

      p <- plot_ly(df_m, x = as.formula(paste0("~`", per_col, "`"))) %>%
        add_trace(y = ~Rata, type = 'scatter', mode = 'lines+markers', name = paste(s),
                  line = list(width = 3), marker = list(size = 8),
                  hoverinfo = 'text', text = ~paste("Sheet:", s, "<br>Waktu:", if(input$periode_line %in% c("Bulanan", "Tahunan")) format(get(per_col), fmt) else get(per_col), "<br>Nilai:", round(Rata, 2)))

      if(input$periode_line %in% c("Bulanan", "Tahunan")) {
        p <- p %>% add_trace(y = rep(ov_mean, nrow(df_m)), type = 'scatter', mode = 'lines', name = paste('Rata Total', s),
                             line = list(dash = 'dash', color = 'rgb(231, 76, 60)', width = 2), hoverinfo = 'text',
                             text = paste("Rata Total", s, "=", round(ov_mean, 2)))
      } else {
        p <- p %>%
          add_trace(y = rep(ov_k, nrow(df_m)), type = 'scatter', mode = 'lines', name = paste('Rata Kemarau', s),
                    line = list(dash = 'dash', color = 'rgb(243, 156, 18)', width = 2), hoverinfo = 'text', text = paste("Rata Kemarau", s, "=", round(ov_k, 2))) %>%
          add_trace(y = rep(ov_h, nrow(df_m)), type = 'scatter', mode = 'lines', name = paste('Rata Hujan', s),
                    line = list(dash = 'dash', color = 'rgb(41, 128, 185)', width = 2), hoverinfo = 'text', text = paste("Rata Hujan", s, "=", round(ov_h, 2)))
      }

      shp <- list()
      if(input$periode_line == "Bulanan") shp <- get_season_shapes(s_min, s_max)
      if(input$periode_line == "Musiman") shp <- get_cat_season_shapes(levels(df[[per_col]]))

      p <- p %>% layout(
        yaxis = list(title = paste("Rata-rata", v)),
        shapes = shp
      )

      plot_list[[length(plot_list) + 1]] <- p
    }

    req(length(all_data) > 0)

    x_axis_layout <- if(input$periode_line %in% c("Bulanan", "Tahunan")) {
      list(title = "Waktu", tickformat = fmt, dtick = if(input$periode_line == "Bulanan") "M1" else "M12")
    } else {
      y_nums <- sort(unique(as.numeric(substr(unlist(lapply(all_data, function(d) as.character(d[[per_col]]))), 1, 4))))
      g_levels <- unlist(lapply(y_nums, function(y) c(paste(y, "- Hujan"), paste(y, "- Kemarau"))))
      list(title = "Tahun - Musim", categoryorder = "array", categoryarray = g_levels)
    }

    if (input$mode_plot_line == "Satu Grafik Gabungan") {
      p_gabung <- plot_ly()
      for (i in seq_along(all_data)) {
        d <- all_data[[i]]
        s <- d$Sheet[1]

        p_gabung <- p_gabung %>%
          add_trace(data = d, x = as.formula(paste0("~`", per_col, "`")), y = ~Rata,
                    type = 'scatter', mode = 'lines+markers', name = paste(s),
                    line = list(width = 3), marker = list(size = 8),
                    hoverinfo = 'text', text = ~paste("Sheet:", s, "<br>Waktu:", if(input$periode_line %in% c("Bulanan", "Tahunan")) format(get(per_col), fmt) else get(per_col), "<br>Nilai:", round(Rata, 2)))

        if(input$periode_line %in% c("Bulanan", "Tahunan")) {
          p_gabung <- p_gabung %>% add_trace(data = d, x = as.formula(paste0("~`", per_col, "`")), y = rep(d$OvMean[1], nrow(d)),
                                             type = 'scatter', mode = 'lines', name = paste('Rata Total', s),
                                             line = list(dash = 'dash', color = 'rgb(231, 76, 60)', width = 2), hoverinfo = 'text', text = paste("Rata Total", s, "=", round(d$OvMean[1], 2)))
        } else {
          p_gabung <- p_gabung %>%
            add_trace(data = d, x = as.formula(paste0("~`", per_col, "`")), y = rep(d$OvKemarau[1], nrow(d)),
                      type = 'scatter', mode = 'lines', name = paste('Rata Kemarau', s),
                      line = list(dash = 'dash', color = 'rgb(243, 156, 18)', width = 2), hoverinfo = 'text', text = paste("Rata Kemarau", s, "=", round(d$OvKemarau[1], 2))) %>%
            add_trace(data = d, x = as.formula(paste0("~`", per_col, "`")), y = rep(d$OvHujan[1], nrow(d)),
                      type = 'scatter', mode = 'lines', name = paste('Rata Hujan', s),
                      line = list(dash = 'dash', color = 'rgb(41, 128, 185)', width = 2), hoverinfo = 'text', text = paste("Rata Hujan", s, "=", round(d$OvHujan[1], 2)))
        }
      }

      shp_gabung <- list()
      if(input$periode_line == "Bulanan") shp_gabung <- get_season_shapes(global_min_date, global_max_date)
      if(input$periode_line == "Musiman") shp_gabung <- get_cat_season_shapes(x_axis_layout$categoryarray)

      p_gabung %>% layout(
        xaxis = x_axis_layout,
        yaxis = list(title = paste("Rata-rata", v)),
        shapes = shp_gabung,
        hovermode = "closest"
      )
    } else {
      subplot(plot_list, nrows = length(plot_list), shareX = TRUE, titleY = TRUE) %>%
        layout(
          xaxis = x_axis_layout,
          hovermode = "closest"
        )
    }
  })

  output$plot_boxplot_monthly <- renderPlotly({
    df <- process_df(get_data_from_sheet(input$sheet_box))
    req(df, input$var_box, input$periode_box)
    v <- input$var_box

    per_col <- if(input$periode_box == "Bulanan") "Bulan_Grouping" else if(input$periode_box == "Tahunan") "Tahun_Grouping" else if(input$periode_box == "Musiman (Tiap Tahun)") "Musim_Tiap_Tahun" else "Musim_Overall"
    fmt <- if(input$periode_box == "Tahunan") "%Y" else "%b %Y"

    df_clean <- df %>% filter(!is.na(.data[[v]]))
    req(nrow(df_clean) > 0)

    p <- plot_ly(df_clean, x = as.formula(paste0("~`", per_col, "`")), y = as.formula(paste0("~`", v, "`")),
                 type = "box", name = v, marker = list(color = "rgb(52, 152, 219)"), showlegend = FALSE)

    x_axis_layout <- list()
    shp <- list()

    if(input$periode_box %in% c("Bulanan", "Tahunan")) {
      s_min <- min(df_clean[[per_col]], na.rm = TRUE)
      s_max <- max(df_clean[[per_col]], na.rm = TRUE)
      x_axis_layout <- list(title = "Waktu", tickformat = fmt, dtick = if(input$periode_box == "Bulanan") "M1" else "M12")
      if(input$periode_box == "Bulanan") shp <- get_season_shapes(s_min, s_max)
    } else if(input$periode_box == "Musiman (Tiap Tahun)") {
      y_nums <- sort(unique(year(df_clean[[input$date_col]])))
      g_levels <- unlist(lapply(y_nums, function(y) c(paste(y, "- Hujan"), paste(y, "- Kemarau"))))
      x_axis_layout <- list(title = "Tahun - Musim", categoryorder = "array", categoryarray = g_levels)
      shp <- get_cat_season_shapes(g_levels)
    } else {
      x_axis_layout <- list(title = "Kategori Musim", categoryorder = "array", categoryarray = c("Hujan", "Kemarau"))
      shp <- get_cat_season_shapes(c("Hujan", "Kemarau"))
    }

    p %>% layout(
      xaxis = x_axis_layout,
      yaxis = list(title = v),
      shapes = shp
    )
  })

  observe({
    req(input$sheet_scatter)
    df <- process_df(get_data_from_sheet(input$sheet_scatter))
    req(df)
    cols <- get_numeric_cols(df)

    if(length(cols) >= 2) {
      updateSelectInput(session, "kor_x", choices = cols, selected = cols[2])
      updateSelectInput(session, "kor_y", choices = cols, selected = cols[1])
    } else {
      updateSelectInput(session, "kor_x", choices = cols)
      updateSelectInput(session, "kor_y", choices = cols)
    }
  })

  hasil_korelasi <- eventReactive(input$run_kor, {
    req(input$sheet_scatter, input$kor_x, input$kor_y, input$cor_method)

    df <- process_df(get_data_from_sheet(input$sheet_scatter))
    df_clean <- df[, c(input$kor_x, input$kor_y), drop = FALSE]
    df_clean <- na.omit(df_clean)

    x <- df_clean[[input$kor_x]]
    y <- df_clean[[input$kor_y]]

    suppressWarnings(cor.test(x, y, method = input$cor_method, exact = FALSE))
  })

  output$plot_korelasi <- renderPlot({
    req(hasil_korelasi(), input$sheet_scatter)

    df <- process_df(get_data_from_sheet(input$sheet_scatter))
    df_clean <- na.omit(df[, c(input$kor_x, input$kor_y), drop = FALSE])

    ggplot(df_clean, aes(x = .data[[input$kor_x]], y = .data[[input$kor_y]])) +
      geom_point(color = rgb(13, 110, 253, maxColorValue = 255), size = 3, alpha = 0.6) +
      geom_smooth(method = "lm", color = rgb(220, 53, 69, maxColorValue = 255), fill = rgb(248, 215, 218, maxColorValue = 255)) +
      theme_minimal(base_size = 14) +
      labs(title = paste("Scatterplot:", input$kor_x, "vs", input$kor_y),
           subtitle = "Garis merah menunjukkan tren linear")
  })

  output$teks_kesimpulan_korelasi <- renderUI({
    req(hasil_korelasi())
    res <- hasil_korelasi()

    r_val <- res$estimate
    p_val <- res$p.value

    r_txt <- sprintf("%.3f", r_val)
    p_val_txt <- sprintf("%.3f", p_val)

    sig_txt <- if(p_val < 0.05) "ADA KORELASI" else "TIDAK ADA KORELASI"
    sig_color <- if(p_val < 0.05) "text-success" else "text-danger"

    abs_r <- abs(r_val)
    kekuatan <- case_when(
      abs_r < 0.2 ~ "Sangat Lemah",
      abs_r < 0.4 ~ "Lemah",
      abs_r < 0.6 ~ "Sedang",
      abs_r < 0.8 ~ "Kuat",
      TRUE ~ "Sangat Kuat"
    )

    arah <- if(r_val > 0) "Positif (Searah)" else if(r_val < 0) "Negatif (Berlawanan)" else "Tidak Ada Hubungan"
    label_korelasi <- if(input$cor_method == "pearson") "Nilai Korelasi Pearson: " else "Nilai Korelasi Spearman: "

    div(class = "border p-3 rounded bg-light",
        h5("Kesimpulan Statistik:"),
        tags$ul(
          tags$li(tags$b(label_korelasi), r_txt),
          tags$li(tags$b("Arah Hubungan: "), arah),
          tags$li(tags$b("Kekuatan Hubungan: "), kekuatan),
          tags$li(tags$b("P-Value: "), p_val_txt),
          tags$li(tags$b("Status Korelasi: "), span(class=sig_color, tags$b(sig_txt)))
        )
    )
  })

  observeEvent(input$dl_kor_img, {
    screenshot(id = "area_hasil_kor", filename = paste0("Korelasi_", input$kor_x, "_vs_", input$kor_y))
  })

  output$dl_kor_excel <- downloadHandler(
    filename = function() { paste0("Hasil_Korelasi_Lengkap_", Sys.Date(), ".xlsx") },
    content = function(file) {
      req(input$sheet_scatter, input$cor_method)
      df_raw <- process_df(get_data_from_sheet(input$sheet_scatter))
      df <- df_raw[, get_numeric_cols(df_raw), drop = FALSE]

      cols <- names(df)
      res_list <- list()
      method <- input$cor_method

      wb <- createWorkbook()
      addWorksheet(wb, "Hasil Korelasi")

      plot_row_start <- 2
      plot_col <- 10

      for(i in 1:(length(cols)-1)){
        for(j in (i+1):length(cols)){
          x_name <- cols[i]
          y_name <- cols[j]

          df_clean <- na.omit(df[, c(x_name, y_name)])

          if(nrow(df_clean) > 2){
            cor_res <- suppressWarnings(cor.test(df_clean[[1]], df_clean[[2]], method = method, exact = FALSE))

            r_val <- cor_res$estimate
            p_val <- cor_res$p.value
            sig_txt <- if(p_val < 0.05) "ADA KORELASI" else "TIDAK ADA KORELASI"

            abs_r <- abs(r_val)
            kekuatan <- case_when(
              abs_r < 0.2 ~ "Sangat Lemah",
              abs_r < 0.4 ~ "Lemah",
              abs_r < 0.6 ~ "Sedang",
              abs_r < 0.8 ~ "Kuat",
              TRUE ~ "Sangat Kuat"
            )

            arah <- if(r_val > 0) "Positif (Searah)" else if(r_val < 0) "Negatif (Berlawanan)" else "Tidak Ada Hubungan"

            res_list[[length(res_list)+1]] <- data.frame(
              `Variabel 1` = x_name,
              `Variabel 2` = y_name,
              `Metode` = method,
              `Nilai Korelasi` = r_val,
              `Arah Hubungan` = arah,
              `Kekuatan Hubungan` = kekuatan,
              `P-Value` = p_val,
              `Status Korelasi` = sig_txt,
              check.names = FALSE
            )

            p <- ggplot(df_clean, aes(x = .data[[x_name]], y = .data[[y_name]])) +
              geom_point(color = rgb(13, 110, 253, maxColorValue = 255), size = 2, alpha = 0.6) +
              geom_smooth(method = "lm", color = rgb(220, 53, 69, maxColorValue = 255), fill = rgb(248, 215, 218, maxColorValue = 255)) +
              theme_minimal(base_size = 12) +
              labs(title = paste("Scatterplot:", x_name, "vs", y_name),
                   subtitle = paste("r =", round(r_val, 3), "| p-val =", round(p_val, 3)))

            tmp_img <- tempfile(fileext = ".png")
            ggsave(tmp_img, plot = p, width = 6, height = 4, dpi = 300)

            insertImage(wb, "Hasil Korelasi", tmp_img, startRow = plot_row_start, startCol = plot_col, width = 6, height = 4)

            plot_row_start <- plot_row_start + 22
          }
        }
      }

      final_df <- do.call(rbind, res_list)
      if(!is.null(final_df)) writeData(wb, "Hasil Korelasi", final_df, startRow = 1, startCol = 1)

      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

}

shinyApp(ui, server)