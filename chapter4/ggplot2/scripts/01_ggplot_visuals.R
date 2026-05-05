local_lib <- Sys.getenv(
  "LORAWAN_R_LIB",
  unset = normalizePath(file.path(getwd(), "..", "..", ".r-lib"), mustWork = FALSE)
)
dir.create(local_lib, showWarnings = FALSE, recursive = TRUE)
.libPaths(c(local_lib, .libPaths()))

required_packages <- c("readr", "dplyr", "tidyr", "lubridate", "ggplot2", "stringr")
missing_packages <- required_packages[!sapply(required_packages, requireNamespace, quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, lib = local_lib, repos = "https://cran.rstudio.com")
}

library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(stringr)

OUTPUT_DIR <- Sys.getenv("LORAWAN_OUTPUT_DIR", unset = "output")
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

wide_path <- file.path("data", "lorawan_hourly_wide.csv")
long_path <- file.path("data", "lorawan_hourly_long.csv")
summary_path <- file.path("data", "node_summary.csv")

parse_timestamp_utc <- function(x) {
  if (inherits(x, "POSIXt")) {
    lubridate::with_tz(x, tzone = "UTC")
  } else {
    lubridate::ymd_hms(x, tz = "UTC")
  }
}

hourly_wide <- read_csv(wide_path, show_col_types = FALSE) %>%
  mutate(timestamp_utc = parse_timestamp_utc(timestamp_utc), date = as.Date(timestamp_utc))

hourly_long <- read_csv(long_path, show_col_types = FALSE) %>%
  mutate(timestamp_utc = parse_timestamp_utc(timestamp_utc), date = as.Date(timestamp_utc))

node_summary <- read_csv(summary_path, show_col_types = FALSE)

base_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 10),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

daily <- hourly_wide %>%
  group_by(date) %>%
  summarise(
    mean_rssi = mean(mean_rssi, na.rm = TRUE),
    temp = mean(temp, na.rm = TRUE),
    rain = sum(rain, na.rm = TRUE),
    .groups = "drop"
  )

daily_panel <- daily %>%
  select(date, mean_rssi, temp, rain) %>%
  pivot_longer(cols = c(mean_rssi, temp, rain), names_to = "metric", values_to = "value") %>%
  mutate(metric = recode(metric,
                         mean_rssi = "Средний RSSI, dBm",
                         temp = "Температура, °C",
                         rain = "Осадки, мм"))

fig4_1 <- ggplot(daily_panel, aes(x = date, y = value)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.4) +
  facet_wrap(~ metric, ncol = 1, scales = "free_y") +
  labs(
    title = "Суточная динамика RSSI и погодных условий",
    subtitle = "Агрегация по дням снижает шум отдельных пакетов и показывает сезонную траекторию",
    x = "Дата", y = NULL
  ) +
  base_theme

ggsave(file.path(OUTPUT_DIR, "fig4_1_timeseries.png"), fig4_1, width = 11, height = 7, dpi = 220)

fig2_4 <- ggplot(hourly_wide, aes(x = mean_rssi)) +
  geom_histogram(bins = 32, fill = "#4C78A8", color = "white", linewidth = 0.25) +
  geom_vline(aes(xintercept = mean(mean_rssi, na.rm = TRUE)),
             color = "#B2182B", linetype = "dashed", linewidth = 0.8) +
  labs(
    title = "Распределение среднего RSSI сети",
    subtitle = "Пунктир показывает среднее значение за весь период наблюдений",
    x = "Средний RSSI, dBm", y = "Число часов"
  ) +
  base_theme

temp_breaks <- quantile(hourly_wide$temp, probs = seq(0, 1, 0.25), na.rm = TRUE)
hourly_wide <- hourly_wide %>%
  mutate(temp_group = cut(
    temp,
    breaks = temp_breaks,
    include.lowest = TRUE,
    labels = c("Q1: холодно", "Q2", "Q3", "Q4: тепло")
  ))

fig2_5 <- ggplot(hourly_wide, aes(x = temp_group, y = mean_rssi, fill = temp_group)) +
  geom_boxplot(width = 0.62, alpha = 0.82, outlier.alpha = 0.35) +
  stat_summary(fun = mean, geom = "point", shape = 21, size = 2.6, fill = "white") +
  scale_fill_manual(values = c("#4C78A8", "#72B7B2", "#F2CF5B", "#E45756"), guide = "none") +
  labs(
    title = "Распределение RSSI по температурным квартилям",
    subtitle = "Белая точка показывает среднее значение в группе",
    x = "Группа температуры", y = "Средний RSSI, dBm"
  ) +
  base_theme

png(file.path(OUTPUT_DIR, "fig2_2_distribution_overview.png"), width = 2200, height = 1800, res = 220)
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow = 2, ncol = 1)))
print(fig2_4 + labs(title = "2.2a. Распределение среднего RSSI сети"),
      vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
print(fig2_5 + labs(title = "2.2b. RSSI по температурным квартилям"),
      vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
dev.off()

fig4_2 <- ggplot(hourly_wide, aes(x = temp, y = mean_rssi)) +
  geom_point(alpha = 0.45, size = 1.3) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.9) +
  annotate("label", x = min(hourly_wide$temp), y = min(hourly_wide$mean_rssi), hjust = 0,
           label = paste0("r = ", round(cor(hourly_wide$temp, hourly_wide$mean_rssi, use = "complete.obs"), 3))) +
  labs(
    title = "Связь температуры воздуха и среднего RSSI",
    subtitle = "Линейный тренд используется как интерпретируемая оценка общего направления зависимости",
    x = "Температура воздуха, °C", y = "Средний RSSI, dBm"
  ) +
  base_theme

ggsave(file.path(OUTPUT_DIR, "fig4_2_temp_scatter.png"), fig4_2, width = 10, height = 6.5, dpi = 220)

corr_long <- node_summary %>%
  select(node, cor_temp, cor_hum, cor_bar, cor_rain) %>%
  pivot_longer(cols = starts_with("cor_"), names_to = "weather", values_to = "correlation") %>%
  mutate(weather = recode(weather,
                          cor_temp = "Температура",
                          cor_hum = "Влажность",
                          cor_bar = "Давление",
                          cor_rain = "Осадки"))

fig4_3 <- ggplot(corr_long, aes(x = weather, y = node, fill = correlation)) +
  geom_tile(color = "white", linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.2f", correlation)), size = 3.2) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       midpoint = 0, limits = c(-0.6, 0.6), name = "r Пирсона") +
  labs(
    title = "Корреляции погодных параметров с RSSI по узлам",
    subtitle = "Синий цвет означает отрицательную связь; красный - положительную",
    x = NULL, y = "Узел"
  ) +
  base_theme +
  theme(axis.text.x = element_text(angle = 0), legend.position = "right")

ggsave(file.path(OUTPUT_DIR, "fig4_3_correlation_heatmap.png"), fig4_3, width = 10, height = 6, dpi = 220)

png(file.path(OUTPUT_DIR, "fig4_1_r_visuals_composite.png"), width = 2600, height = 3200, res = 220)
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(
  nrow = 3, ncol = 1,
  heights = grid::unit(c(1.15, 1, 1), "null")
)))
print(fig4_1 + labs(title = "4.1a. Суточная динамика RSSI и погодных условий"),
      vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
print(fig4_2 + labs(title = "4.1b. Связь температуры воздуха и среднего RSSI"),
      vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
print(fig4_3 + labs(title = "4.1c. Корреляции погодных параметров с RSSI по узлам"),
      vp = grid::viewport(layout.pos.row = 3, layout.pos.col = 1))
dev.off()

message("Figures saved to ", normalizePath(OUTPUT_DIR))
