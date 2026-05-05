local_lib <- Sys.getenv(
  "LORAWAN_R_LIB",
  unset = normalizePath(file.path(getwd(), "..", "..", ".r-lib"), mustWork = FALSE)
)
dir.create(local_lib, showWarnings = FALSE, recursive = TRUE)
.libPaths(c(local_lib, .libPaths()))

required_packages <- c("shiny", "readr", "dplyr", "tidyr", "lubridate", "ggplot2", "DT", "stringr")
missing_packages <- required_packages[!sapply(required_packages, requireNamespace, quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, lib = local_lib, repos = "https://cran.rstudio.com")
}

library(shiny)
library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(DT)
library(stringr)

DATA_PATH <- file.path("data", "lorawan_hourly_long.csv")
SUMMARY_PATH <- file.path("data", "node_summary.csv")

parse_timestamp_utc <- function(x) {
  if (inherits(x, "POSIXt")) {
    lubridate::with_tz(x, tzone = "UTC")
  } else {
    lubridate::ymd_hms(x, tz = "UTC")
  }
}

lorawan <- read_csv(DATA_PATH, show_col_types = FALSE) %>%
  mutate(
    timestamp_utc = parse_timestamp_utc(timestamp_utc),
    date = as.Date(timestamp_utc),
    node_label = paste0(node_id, " (", distance_m, " m)")
  )

node_summary <- read_csv(SUMMARY_PATH, show_col_types = FALSE)

weather_labels <- c(
  "Температура" = "temp",
  "Влажность" = "hum",
  "Давление" = "bar",
  "Осадки" = "rain"
)

metric_labels <- c("RSSI" = "rssi", "SNR" = "snr")

quality_labels <- c("strong", "stable", "weak", "critical", "missing")

base_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

card <- function(title, value, subtitle = NULL) {
  tags$div(class = "kpi-card",
           tags$div(class = "kpi-title", title),
           tags$div(class = "kpi-value", value),
           if (!is.null(subtitle)) tags$div(class = "kpi-subtitle", subtitle))
}

ui <- fluidPage(
  tags$head(
    tags$title("LoRaWAN RSSI Explorer"),
    tags$style(HTML("\n      body { background: #eef2f7; color: #111827; }\n      .app-header { background: #1f2937; color: white; border-radius: 10px; padding: 18px 24px; margin-bottom: 18px; }\n      .app-header h1 { margin: 0; font-size: 28px; font-weight: 800; }\n      .app-header p { color: #d1d5db; margin: 4px 0 0 0; }\n      .sidebar-box { background: white; border: 1px solid #cbd5e1; border-radius: 10px; padding: 18px; }\n      .main-box { background: white; border: 1px solid #cbd5e1; border-radius: 10px; padding: 16px; margin-bottom: 14px; }\n      .kpi-grid { display: grid; grid-template-columns: repeat(4, 1fr); gap: 14px; margin-bottom: 14px; }\n      .kpi-card { background: white; border: 1px solid #cbd5e1; border-radius: 10px; padding: 16px; min-height: 92px; }\n      .kpi-title { color: #6b7280; font-size: 13px; }\n      .kpi-value { color: #111827; font-size: 24px; font-weight: 800; margin-top: 8px; }\n      .kpi-subtitle { color: #6b7280; font-size: 12px; margin-top: 4px; }\n      .nav-tabs > li > a { color: #111827; }\n    "))
  ),

  div(class = "app-header",
      h1("LoRaWAN RSSI Explorer"),
      p("Интерактивное приложение для анализа влияния погодных условий на качество радиоканала")),

  fluidRow(
    column(
      width = 3,
      div(class = "sidebar-box",
          h3("Параметры анализа"),
          selectInput("nodes", "Узлы LoRaWAN",
                      choices = sort(unique(lorawan$node_id)),
                      selected = c("tinovi-01", "tinovi-06"), multiple = TRUE),
          selectInput("metric", "Метрика", choices = metric_labels, selected = "rssi"),
          selectInput("weather", "Погодный фактор", choices = weather_labels, selected = "temp"),
          dateRangeInput("dates", "Период",
                         start = min(lorawan$date), end = max(lorawan$date),
                         min = min(lorawan$date), max = max(lorawan$date), language = "ru"),
          selectInput("aggregation", "Агрегация", choices = c("Час" = "hour", "День" = "day"), selected = "day"),
          checkboxInput("smooth", "Показывать сглаживание", value = TRUE),
          sliderInput("risk_threshold", "Порог риска RSSI, dBm", min = -100, max = -60, value = -85, step = 1),
          checkboxGroupInput("quality", "Качество RSSI", choices = quality_labels, selected = quality_labels),
          actionButton("refresh", "Обновить отчет", class = "btn-primary")
      )
    ),
    column(
      width = 9,
      uiOutput("kpi_cards"),
      tabsetPanel(
        tabPanel("Динамика", div(class = "main-box", plotOutput("time_plot", height = 420))),
        tabPanel("Scatter", div(class = "main-box", plotOutput("scatter_plot", height = 420))),
        tabPanel("Корреляции", div(class = "main-box", plotOutput("corr_plot", height = 420))),
        tabPanel("Таблица данных", div(class = "main-box", DTOutput("data_table")))
      )
    )
  )
)

server <- function(input, output, session) {
  filtered_data <- reactive({
    req(input$nodes)
    lorawan %>%
      filter(
        node_id %in% input$nodes,
        date >= input$dates[1], date <= input$dates[2],
        quality %in% input$quality
      )
  })

  aggregated_data <- reactive({
    data <- filtered_data()
    metric_col <- input$metric
    weather_col <- input$weather

    if (input$aggregation == "day") {
      data %>%
        group_by(date, node_id) %>%
        summarise(
          metric_value = mean(.data[[metric_col]], na.rm = TRUE),
          weather_value = mean(.data[[weather_col]], na.rm = TRUE),
          temp = mean(temp, na.rm = TRUE),
          hum = mean(hum, na.rm = TRUE),
          bar = mean(bar, na.rm = TRUE),
          rain = sum(rain, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(x_time = as.POSIXct(date, tz = "UTC"))
    } else {
      data %>%
        group_by(timestamp_utc, node_id) %>%
        summarise(
          metric_value = mean(.data[[metric_col]], na.rm = TRUE),
          weather_value = mean(.data[[weather_col]], na.rm = TRUE),
          temp = mean(temp, na.rm = TRUE),
          hum = mean(hum, na.rm = TRUE),
          bar = mean(bar, na.rm = TRUE),
          rain = sum(rain, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(x_time = timestamp_utc)
    }
  })

  output$kpi_cards <- renderUI({
    data <- filtered_data()
    valid_rssi <- data %>% filter(!is.na(rssi))
    corr_value <- suppressWarnings(cor(valid_rssi[[input$weather]], valid_rssi$rssi, use = "complete.obs"))
    risk_share <- mean(valid_rssi$rssi <= input$risk_threshold, na.rm = TRUE) * 100

    div(class = "kpi-grid",
        card("Средний RSSI", sprintf("%.2f dBm", mean(valid_rssi$rssi, na.rm = TRUE))),
        card("Средний SNR", sprintf("%.2f dB", mean(data$snr, na.rm = TRUE))),
        card("Корреляция", sprintf("%.3f", corr_value), paste("RSSI vs", names(weather_labels)[weather_labels == input$weather])),
        card("Риск-зона", sprintf("%.1f%%", risk_share), paste("RSSI <=", input$risk_threshold, "dBm")))
  })

  output$time_plot <- renderPlot({
    plot_data <- aggregated_data()
    metric_name <- names(metric_labels)[metric_labels == input$metric]

    p <- ggplot(plot_data, aes(x = x_time, y = metric_value, color = node_id)) +
      geom_line(linewidth = 0.8, alpha = 0.9) +
      geom_point(size = 1.1, alpha = 0.65) +
      labs(title = paste("Динамика", metric_name, "выбранных узлов"),
           x = "Время", y = metric_name, color = "Узел") +
      base_theme

    if (input$smooth) {
      p <- p + geom_smooth(se = FALSE, linewidth = 0.9, linetype = "dashed")
    }
    p
  })

  output$scatter_plot <- renderPlot({
    data <- filtered_data()
    metric_name <- names(metric_labels)[metric_labels == input$metric]
    weather_name <- names(weather_labels)[weather_labels == input$weather]

    ggplot(data, aes(x = .data[[input$weather]], y = .data[[input$metric]], color = node_id)) +
      geom_point(alpha = 0.45, size = 1.3) +
      geom_smooth(method = "lm", se = FALSE, linewidth = 0.8) +
      labs(title = paste(weather_name, "vs", metric_name),
           x = weather_name, y = metric_name, color = "Узел") +
      base_theme
  })

  output$corr_plot <- renderPlot({
    data <- filtered_data() %>% filter(!is.na(rssi))
    corr_table <- data %>%
      group_by(node_id) %>%
      summarise(
        temp = cor(temp, rssi, use = "complete.obs"),
        hum = cor(hum, rssi, use = "complete.obs"),
        bar = cor(bar, rssi, use = "complete.obs"),
        rain = cor(rain, rssi, use = "complete.obs"),
        .groups = "drop"
      ) %>%
      pivot_longer(cols = c(temp, hum, bar, rain), names_to = "weather", values_to = "correlation") %>%
      mutate(weather = recode(weather, temp = "Температура", hum = "Влажность", bar = "Давление", rain = "Осадки"))

    ggplot(corr_table, aes(x = weather, y = node_id, fill = correlation)) +
      geom_tile(color = "white") +
      geom_text(aes(label = sprintf("%.2f", correlation)), size = 3.5) +
      scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                           midpoint = 0, limits = c(-0.8, 0.8), name = "r") +
      labs(title = "Корреляции погодных факторов и RSSI", x = NULL, y = "Узел") +
      base_theme +
      theme(legend.position = "right")
  })

  output$data_table <- renderDT({
    filtered_data() %>%
      select(timestamp_utc, node_id, distance_m, temp, hum, bar, rain, rssi, snr, quality) %>%
      arrange(timestamp_utc, node_id) %>%
      datatable(options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
}

shinyApp(ui = ui, server = server)
