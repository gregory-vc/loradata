local_lib <- Sys.getenv(
  "LORAWAN_R_LIB",
  unset = normalizePath(file.path(getwd(), "..", "..", ".r-lib"), mustWork = FALSE)
)
dir.create(local_lib, showWarnings = FALSE, recursive = TRUE)
.libPaths(c(local_lib, .libPaths()))

required_packages <- c("readr", "dplyr", "tidyr", "lubridate", "stringr")
missing_packages <- required_packages[!sapply(required_packages, requireNamespace, quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, lib = local_lib, repos = "https://cran.rstudio.com")
}

library(readr)
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)

RAW_DIR <- Sys.getenv("LORAWAN_RAW_DIR", unset = file.path("..", "..", "data", "raw"))
SENSORS_PATH <- file.path(RAW_DIR, "sensors_data.csv")
WEATHER_PATH <- file.path(RAW_DIR, "weather_data.csv")
NODES_PATH <- file.path(RAW_DIR, "nodes_coordinates.txt")
OUTPUT_DIR <- Sys.getenv("LORAWAN_OUTPUT_DIR", unset = "output")
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

require_file <- function(path) {
  if (!file.exists(path)) {
    stop("Required raw data file is missing: ", normalizePath(path, mustWork = FALSE), call. = FALSE)
  }
}

require_file(SENSORS_PATH)
require_file(WEATHER_PATH)
require_file(NODES_PATH)

parse_nodes_coordinates <- function(path = NODES_PATH) {
  lines <- readLines(path, warn = FALSE)
  data_lines <- lines[stringr::str_detect(lines, "^(gateway|tinovi)-")]
  split_rows <- stringr::str_split(trimws(data_lines), "\\s{2,}", simplify = FALSE)

  tibble::tibble(
    node_id = vapply(split_rows, `[`, character(1), 1),
    device_model = vapply(split_rows, `[`, character(1), 2),
    latitude = as.numeric(vapply(split_rows, `[`, character(1), 3)),
    longitude = as.numeric(vapply(split_rows, `[`, character(1), 4)),
    distance_m = as.numeric(vapply(split_rows, `[`, character(1), 5))
  ) %>%
    filter(stringr::str_starts(node_id, "tinovi-")) %>%
    mutate(
      node = stringr::str_replace(node_id, "tinovi-", "RSSI_"),
      distance_group = cut(distance_m,
                           breaks = c(0, 80, 180, 260, 400),
                           include.lowest = TRUE,
                           labels = c("0-80 m", "81-180 m", "181-260 m", "261-400 m"))
    ) %>%
    select(node, node_id, latitude, longitude, distance_m, distance_group)
}

make_weather_hourly <- function(path = WEATHER_PATH) {
  readr::read_delim(path, delim = ";", show_col_types = FALSE, trim_ws = TRUE) %>%
    transmute(
      timestamp_raw = Timestamp,
      timestamp_utc = lubridate::floor_date(
        as.POSIXct(Timestamp, origin = "1970-01-01", tz = "UTC"),
        unit = "hour"
      ),
      temp = Temp,
      hum = Hum,
      bar = Bar,
      rain = Rain
    ) %>%
    group_by(timestamp_utc) %>%
    summarise(
      timestamp = as.numeric(first(timestamp_utc)),
      temp = mean(temp, na.rm = TRUE),
      hum = mean(hum, na.rm = TRUE),
      bar = mean(bar, na.rm = TRUE),
      rain = sum(rain, na.rm = TRUE),
      .groups = "drop"
    )
}

make_sensor_hourly <- function(path = SENSORS_PATH) {
  sensor_hourly_long <- readr::read_delim(path, delim = ";", show_col_types = FALSE, trim_ws = TRUE) %>%
    transmute(
      timestamp_utc = lubridate::floor_date(
        as.POSIXct(timestamp, origin = "1970-01-01", tz = "UTC"),
        unit = "hour"
      ),
      timestamp = as.numeric(timestamp_utc),
      node = stringr::str_replace(nodeid, "tinovi-", "RSSI_"),
      rssi = gtw_rssi,
      snr = gtw_snr
    ) %>%
    group_by(timestamp, timestamp_utc, node) %>%
    summarise(
      rssi = mean(rssi, na.rm = TRUE),
      snr = mean(snr, na.rm = TRUE),
      .groups = "drop"
    )

  rssi_wide <- sensor_hourly_long %>%
    select(timestamp, timestamp_utc, node, rssi) %>%
    tidyr::pivot_wider(names_from = node, values_from = rssi)

  snr_wide <- sensor_hourly_long %>%
    mutate(node = stringr::str_replace(node, "RSSI_", "SNR_")) %>%
    select(timestamp, timestamp_utc, node, snr) %>%
    tidyr::pivot_wider(names_from = node, values_from = snr)

  full_join(rssi_wide, snr_wide, by = c("timestamp", "timestamp_utc"))
}

read_lorawan <- function() {
  rssi_cols <- sprintf("RSSI_%02d", 1:8)
  snr_cols <- sprintf("SNR_%02d", 1:8)

  weather_hourly <- make_weather_hourly()
  sensor_hourly <- make_sensor_hourly()

  weather_hourly %>%
    inner_join(sensor_hourly, by = c("timestamp", "timestamp_utc")) %>%
    arrange(timestamp_utc) %>%
    mutate(
      date = as.Date(timestamp_utc),
      hour = lubridate::hour(timestamp_utc),
      mean_rssi = rowMeans(select(., all_of(rssi_cols)), na.rm = TRUE),
      mean_snr = rowMeans(select(., all_of(snr_cols)), na.rm = TRUE),
      rain_flag = if_else(rain > 0, "rain", "no_rain")
    )
}

prepare_long_table <- function(data) {
  rssi_cols <- sprintf("RSSI_%02d", 1:8)
  snr_cols <- sprintf("SNR_%02d", 1:8)

  rssi_long <- data %>%
    select(timestamp, timestamp_utc, date, hour, temp, hum, bar, rain, rain_flag, all_of(rssi_cols)) %>%
    pivot_longer(cols = all_of(rssi_cols), names_to = "node", values_to = "rssi") %>%
    mutate(node_id = str_replace(node, "RSSI_", "tinovi-"))

  snr_long <- data %>%
    select(timestamp, timestamp_utc, all_of(snr_cols)) %>%
    pivot_longer(cols = all_of(snr_cols), names_to = "node_snr", values_to = "snr") %>%
    mutate(node = str_replace(node_snr, "SNR_", "RSSI_")) %>%
    select(timestamp, timestamp_utc, node, snr)

  rssi_long %>%
    left_join(snr_long, by = c("timestamp", "timestamp_utc", "node")) %>%
    left_join(node_coordinates, by = c("node", "node_id")) %>%
    mutate(
      quality = case_when(
        is.na(rssi) ~ "missing",
        rssi <= -85 ~ "critical",
        rssi <= -75 ~ "weak",
        rssi <= -65 ~ "stable",
        TRUE ~ "strong"
      )
    )
}

make_node_summary <- function(long_data) {
  long_data %>%
    group_by(node, node_id, distance_m, distance_group) %>%
    summarise(
      avg_rssi = mean(rssi, na.rm = TRUE),
      avg_snr = mean(snr, na.rm = TRUE),
      min_rssi = min(rssi, na.rm = TRUE),
      max_rssi = max(rssi, na.rm = TRUE),
      missing_rate = mean(is.na(rssi)),
      observations = sum(!is.na(rssi)),
      cor_temp = cor(temp, rssi, use = "complete.obs"),
      cor_hum = cor(hum, rssi, use = "complete.obs"),
      cor_bar = cor(bar, rssi, use = "complete.obs"),
      cor_rain = cor(rain, rssi, use = "complete.obs"),
      .groups = "drop"
    )
}

node_coordinates <- parse_nodes_coordinates()
hourly_wide <- read_lorawan()
hourly_long <- prepare_long_table(hourly_wide)
node_summary <- make_node_summary(hourly_long)

readr::write_csv(hourly_wide, file.path(OUTPUT_DIR, "lorawan_hourly_wide.csv"))
readr::write_csv(hourly_long, file.path(OUTPUT_DIR, "lorawan_hourly_long.csv"))
readr::write_csv(node_coordinates, file.path(OUTPUT_DIR, "node_coordinates.csv"))
readr::write_csv(node_summary, file.path(OUTPUT_DIR, "node_summary.csv"))

message("Prepared rows: wide = ", nrow(hourly_wide), ", long = ", nrow(hourly_long))
message("Output folder: ", normalizePath(OUTPUT_DIR))
