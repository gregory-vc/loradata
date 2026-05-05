library(grid)

OUTPUT_DIR <- Sys.getenv("LORAWAN_TABLE_OUTPUT_DIR", unset = file.path("output", "tables"))
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

as_text_table <- function(data) {
  data[] <- lapply(data, as.character)
  data
}

wrap_text <- function(value, width) {
  value <- gsub("\\s+", " ", value)
  value <- strwrap(value, width = width, simplify = FALSE)
  if (length(value[[1]]) == 0) {
    ""
  } else {
    paste(value[[1]], collapse = "\n")
  }
}

wrap_table <- function(data, wrap_widths) {
  data <- as_text_table(data)
  for (col_idx in seq_along(data)) {
    data[[col_idx]] <- vapply(data[[col_idx]], wrap_text, character(1), width = wrap_widths[col_idx])
  }
  names(data) <- mapply(wrap_text, names(data), wrap_widths, USE.NAMES = FALSE)
  data
}

line_count <- function(value) {
  if (is.na(value) || nchar(value) == 0) {
    1L
  } else {
    length(strsplit(value, "\n", fixed = TRUE)[[1]])
  }
}

draw_table_png <- function(data, title, file_name, col_widths, wrap_widths,
                           align = NULL, width_px = 2600, base_font = 13) {
  data <- wrap_table(data, wrap_widths)
  n_rows <- nrow(data) + 1L
  n_cols <- ncol(data)
  if (is.null(align)) {
    align <- rep("left", n_cols)
  }

  header_lines <- vapply(names(data), line_count, integer(1))
  body_lines <- apply(data, 1, function(row) max(vapply(row, line_count, integer(1))))
  row_units <- c(max(header_lines) + 0.8, body_lines + 0.75)
  height_px <- max(760, 240 + sum(row_units) * 58)

  png(file.path(OUTPUT_DIR, file_name), width = width_px, height = height_px, res = 180)
  grid.newpage()
  grid.rect(gp = gpar(fill = "white", col = NA))
  grid.text(
    title,
    x = unit(0.5, "npc"), y = unit(0.955, "npc"),
    gp = gpar(fontsize = base_font + 4, fontface = "bold")
  )

  left <- 0.035
  right <- 0.965
  top <- 0.875
  bottom <- 0.055
  table_width <- right - left
  table_height <- top - bottom
  col_widths <- col_widths / sum(col_widths)
  x_edges <- left + c(0, cumsum(col_widths)) * table_width
  y_top <- top
  row_heights <- row_units / sum(row_units) * table_height

  draw_cell <- function(row_idx, col_idx, label, fill, fontface = "plain") {
    x0 <- x_edges[col_idx]
    x1 <- x_edges[col_idx + 1L]
    y1 <- y_top
    y0 <- y_top - row_heights[row_idx]

    grid.rect(
      x = unit((x0 + x1) / 2, "npc"),
      y = unit((y0 + y1) / 2, "npc"),
      width = unit(x1 - x0, "npc"),
      height = unit(y1 - y0, "npc"),
      gp = gpar(fill = fill, col = "#C7CED8", lwd = 1)
    )

    just <- switch(align[col_idx],
                   right = c("right", "centre"),
                   center = c("centre", "centre"),
                   c("left", "centre"))
    text_x <- switch(align[col_idx],
                     right = x1 - 0.012,
                     center = (x0 + x1) / 2,
                     x0 + 0.012)

    grid.text(
      label,
      x = unit(text_x, "npc"),
      y = unit((y0 + y1) / 2, "npc"),
      just = just,
      gp = gpar(fontsize = base_font, fontface = fontface, lineheight = 0.92)
    )
  }

  for (col_idx in seq_len(n_cols)) {
    draw_cell(1L, col_idx, names(data)[col_idx], "#E9EEF5", "bold")
  }
  y_top <- y_top - row_heights[1L]

  for (body_idx in seq_len(nrow(data))) {
    fill <- if (body_idx %% 2 == 1) "#FFFFFF" else "#F8FAFC"
    for (col_idx in seq_len(n_cols)) {
      draw_cell(body_idx + 1L, col_idx, data[body_idx, col_idx], fill)
    }
    y_top <- y_top - row_heights[body_idx + 1L]
  }

  dev.off()
}

table1_1 <- data.frame(
  "Переменная" = c("nodeid", "timestamp", "battery", "frequency", "data_rate", "gtw_rssi", "gtw_snr", "soil_temp", "soil_hum"),
  "Описание" = c(
    "Идентификатор узла (tinovi-01 ... tinovi-08)",
    "Временная метка (Unix epoch)",
    "Уровень заряда батареи",
    "Частота передачи",
    "Параметры модуляции (SF7BW125)",
    "RSSI на шлюзе",
    "SNR на шлюзе",
    "Температура почвы",
    "Влажность почвы"
  ),
  "Единица" = c("---", "секунды", "%", "МГц", "---", "дБм", "дБ", "°C", "%"),
  check.names = FALSE
)

table1_2 <- data.frame(
  "Переменная" = c("Timestamp", "Temp", "Hum", "Bar", "Rain"),
  "Описание" = c(
    "Временная метка (Unix epoch)",
    "Температура воздуха",
    "Относительная влажность",
    "Атмосферное давление",
    "Осадки"
  ),
  "Единица" = c("секунды", "°C", "%", "гПа", "мм"),
  check.names = FALSE
)

DATA_DIR <- Sys.getenv("LORAWAN_PREPARED_DATA_DIR", unset = "data")
wide_data <- read.csv(file.path(DATA_DIR, "lorawan_hourly_wide.csv"),
                      na.strings = c("", "NA"), check.names = FALSE)
long_data <- read.csv(file.path(DATA_DIR, "lorawan_hourly_long.csv"),
                      na.strings = c("", "NA"), check.names = FALSE)
node_summary_data <- read.csv(file.path(DATA_DIR, "node_summary.csv"),
                              na.strings = c("", "NA"), check.names = FALSE)

fmt_int <- function(value) {
  formatC(as.integer(round(value)), format = "d", big.mark = " ")
}

fmt_num <- function(value, digits = 2) {
  formatC(round(value, digits), format = "f", digits = digits)
}

fmt_pct <- function(value) {
  paste0(fmt_num(100 * value, 2), "%")
}

fmt_p <- function(value) {
  ifelse(value < 0.001, "< 0.001", fmt_num(value, 3))
}

table2_1 <- data.frame(
  "Показатель" = c(
    "Число почасовых наблюдений",
    "Число наблюдений в формате «час - узел»",
    "Валидные RSSI-наблюдения",
    "Доля пропусков RSSI",
    "Средний RSSI сети",
    "Средний SNR сети",
    "Средняя температура воздуха",
    "Суммарные осадки за период"
  ),
  "Значение" = c(
    fmt_int(nrow(wide_data)),
    fmt_int(nrow(long_data)),
    fmt_int(sum(!is.na(long_data$rssi))),
    fmt_pct(mean(is.na(long_data$rssi))),
    paste0(fmt_num(mean(wide_data$mean_rssi, na.rm = TRUE), 2), " dBm"),
    paste0(fmt_num(mean(wide_data$mean_snr, na.rm = TRUE), 2), " dB"),
    paste0(fmt_num(mean(wide_data$temp, na.rm = TRUE), 2), " °C"),
    paste0(fmt_num(sum(wide_data$rain, na.rm = TRUE), 1), " мм")
  ),
  check.names = FALSE
)

table2_2 <- data.frame(
  "Блок данных" = c("Временные метки", "RSSI/SNR", "Погодные параметры", "Координаты узлов", "Классы качества"),
  "Контроль" = c(
    "Непрерывность почасового ряда",
    "Диапазоны и пропуски по узлам",
    "Физические диапазоны и выбросы",
    "Сопоставление RSSI_01 ... RSSI_08 с tinovi-01 ... tinovi-08",
    "Единая эксплуатационная шкала"
  ),
  "Решение в проекте" = c(
    "Преобразование Unix timestamp в UTC и расчет даты/часа",
    "Сохранение пропусков, расчет missing_rate, анализ по полным парам",
    "Сохранение наблюдений, интерпретация с учетом возможных аномалий",
    "Добавление расстояния до шлюза и групп расстояния",
    "strong, stable, weak, critical, missing"
  ),
  check.names = FALSE
)

node_summary_data <- node_summary_data[order(node_summary_data$node_id), ]

table2_3 <- data.frame(
  "Узел" = node_summary_data$node_id,
  "Расстояние, м" = fmt_int(node_summary_data$distance_m),
  "Средний RSSI, dBm" = fmt_num(node_summary_data$avg_rssi, 2),
  "Средний SNR, dB" = fmt_num(node_summary_data$avg_snr, 2),
  "Пропуски RSSI" = fmt_pct(node_summary_data$missing_rate),
  "r(Temp, RSSI)" = fmt_num(node_summary_data$cor_temp, 2),
  check.names = FALSE
)

table3_1 <- data.frame(
  "Метод" = c("Корреляция Пирсона", "ANOVA", "Множественная регрессия", "Node-level анализ"),
  "Входные данные" = c(
    "Числовые пары Temp, Hum, Bar, Rain, RSSI",
    "RSSI и группы температуры",
    "RSSI и все погодные признаки",
    "Long-таблица по узлам"
  ),
  "Проверяемый вопрос" = c(
    "Есть ли линейная связь фактора с RSSI",
    "Отличается ли RSSI между температурными режимами",
    "Каков частный вклад каждого фактора",
    "Одинакова ли связь для всех узлов"
  ),
  "Результат для проекта" = c(
    "Быстрая оценка направления и силы связи",
    "Формальная проверка различий между группами",
    "Интерпретируемые коэффициенты и значимость",
    "Выявление локальных отличий и проблемных узлов"
  ),
  check.names = FALSE
)

temp_breaks <- quantile(wide_data$temp, probs = seq(0, 1, 0.25), na.rm = TRUE)
temp_group <- cut(wide_data$temp, breaks = temp_breaks, include.lowest = TRUE, labels = paste0("Q", 1:4))
temp_group_means <- tapply(wide_data$mean_rssi, temp_group, mean, na.rm = TRUE)
temp_group_counts <- as.integer(table(temp_group))
temp_ranges <- paste0(fmt_num(head(temp_breaks, -1), 2), " ... ", fmt_num(tail(temp_breaks, -1), 2))

table3_2 <- data.frame(
  "Группа температуры" = paste0("Q", 1:4),
  "Число часов" = fmt_int(temp_group_counts),
  "Средний RSSI, dBm" = fmt_num(as.numeric(temp_group_means), 1),
  "Диапазон температуры, °C" = temp_ranges,
  check.names = FALSE
)

regression_fit <- lm(mean_rssi ~ temp + hum + bar + rain, data = wide_data)
regression_coef <- summary(regression_fit)$coefficients
regression_terms <- c("(Intercept)", "temp", "hum", "bar", "rain")

table3_3 <- data.frame(
  "Признак" = c("Intercept", "Temp", "Hum", "Bar", "Rain"),
  "Коэффициент" = fmt_num(regression_coef[regression_terms, "Estimate"], 3),
  "Интерпретация" = c(
    "Базовый уровень модели",
    "Рост температуры на 1 °C связан со снижением RSSI",
    "Слабый положительный частный эффект при фиксированных остальных факторах",
    "Слабый положительный частный эффект давления",
    "Положительный коэффициент, требующий осторожной интерпретации"
  ),
  "p-value" = fmt_p(regression_coef[regression_terms, "Pr(>|t|)"]),
  check.names = FALSE
)

draw_table_png(table1_1, "Таблица 1.1 - Структура файла sensors_data.csv",
               "table1_1_sensors_data.png", c(0.22, 0.58, 0.20), c(18, 44, 12),
               width_px = 2400)
draw_table_png(table1_2, "Таблица 1.2 - Структура файла weather_data.csv",
               "table1_2_weather_data.png", c(0.24, 0.56, 0.20), c(18, 42, 12),
               width_px = 2200)
draw_table_png(table2_1, "Таблица 2.1 - Сводные показатели подготовленных данных",
               "table2_1_prepared_summary.png", c(0.68, 0.32), c(48, 18),
               align = c("left", "right"), width_px = 2200)
draw_table_png(table2_2, "Таблица 2.2 - Контроль качества и решения предобработки",
               "table2_2_quality_control.png", c(0.22, 0.30, 0.48), c(20, 31, 44),
               width_px = 3000)
draw_table_png(table2_3, "Таблица 2.3 - Сводка RSSI/SNR и температурной корреляции по узлам",
               "table2_3_node_summary.png", c(0.18, 0.16, 0.20, 0.18, 0.16, 0.12),
               c(14, 12, 15, 14, 13, 12), align = c("left", rep("right", 5)),
               width_px = 2800)
draw_table_png(table3_1, "Таблица 3.1 - Используемые методы анализа и их назначение",
               "table3_1_methods.png", c(0.20, 0.26, 0.27, 0.27), c(22, 30, 31, 31),
               width_px = 3200)
draw_table_png(table3_2, "Таблица 3.2 - Средний RSSI по температурным квартилям",
               "table3_2_temperature_groups.png", c(0.25, 0.18, 0.24, 0.33),
               c(18, 12, 16, 24), align = c("left", "right", "right", "left"),
               width_px = 2400)
draw_table_png(table3_3, "Таблица 3.3 - Коэффициенты множественной регрессионной модели",
               "table3_3_regression_coefficients.png", c(0.18, 0.18, 0.48, 0.16),
               c(14, 12, 40, 12), align = c("left", "right", "left", "right"),
               width_px = 3000)

message("Table screenshots saved to ", normalizePath(OUTPUT_DIR))
