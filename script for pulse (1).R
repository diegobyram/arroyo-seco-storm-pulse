# ============================================================
# ARROYO SECO STORM PULSE SIMULATION
# ============================================================

packages <- c(
  "dplyr", "tidyr", "lubridate", "readr", "readxl",
  "sf", "ggplot2", "patchwork", "scales", "gifski"
)

missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(
    missing_packages,
    repos = "https://cloud.r-project.org",
    dependencies = TRUE
  )
}

library(dplyr)
library(tidyr)
library(lubridate)
library(readr)
library(readxl)
library(sf)
library(ggplot2)
library(patchwork)
library(scales)

options(sf_use_s2 = FALSE)

# ------------------------------------------------------------
# FILES
# ------------------------------------------------------------

data_dir <- "C:/data"
output_dir <- file.path(data_dir, "outputs")
figure_dir <- file.path(data_dir, "figures")

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)

precip_file <- file.path(data_dir, "hourly precip values.xlsx")
discharge_file <- file.path(data_dir, "usgs_11152000_continuous.csv")
network_file <- file.path(
  data_dir,
  "Arroyo_Seco_synthetic_streams_Strahler_28650c.shp"
)
boundary_file <- file.path(
  data_dir,
  "Arroyo_seco_Boundary_exported.shp"
)
gage_file <- file.path(
  data_dir,
  "AS_pour_POINT_ExportFeatures.shp"
)

required_files <- c(
  precip_file,
  discharge_file,
  network_file,
  boundary_file,
  gage_file
)

if (any(!file.exists(required_files))) {
  stop(
    "Missing files:\n",
    paste(
      required_files[!file.exists(required_files)],
      collapse = "\n"
    )
  )
}

# ------------------------------------------------------------
# ASSUMPTIONS
# ------------------------------------------------------------

runoff_coefficient <- 0.1576
mean_watershed_lag_hr <- 14.15
precip_station <- "MRY"
gage_id <- "USGS-11152000"
analysis_year <- 2019L
time_zone <- "UTC"

rolling_window_hours <- 24L
dry_gap_hours <- 6L

# ------------------------------------------------------------
# PRECIPITATION
# ------------------------------------------------------------

precip_raw <- read_excel(
  precip_file,
  sheet = 1
) %>%
  transmute(
    station = as.character(station),
    time = as.POSIXct(Date, tz = time_zone),
    precip_raw = as.character(p01m)
  ) %>%
  filter(station == precip_station) %>%
  mutate(
    precip_mm = case_when(
      precip_raw == "T" ~ 0,
      precip_raw == "M" ~ NA_real_,
      TRUE ~ suppressWarnings(as.numeric(precip_raw))
    ),
    hour = floor_date(time, "hour")
  )

if (nrow(precip_raw) == 0) {
  stop("No MRY precipitation records were found.")
}

# Use the maximum within-hour report to avoid double-counting
# overlapping precipitation accumulation reports.
precip_hourly <- precip_raw %>%
  group_by(hour) %>%
  summarise(
    precip_mm = if (all(is.na(precip_mm))) {
      NA_real_
    } else {
      max(precip_mm, na.rm = TRUE)
    },
    n_source_records = n(),
    .groups = "drop"
  ) %>%
  rename(time = hour) %>%
  arrange(time)

precip_2019 <- precip_hourly %>%
  filter(year(time) == analysis_year) %>%
  complete(
    time = seq(
      floor_date(min(time), "hour"),
      floor_date(max(time), "hour"),
      by = "1 hour"
    ),
    fill = list(
      precip_mm = NA_real_,
      n_source_records = 0L
    )
  ) %>%
  arrange(time)

# ------------------------------------------------------------
# SELECT LARGEST EVENT
# ------------------------------------------------------------

precip_2019 <- precip_2019 %>%
  mutate(
    rolling_24h_mm = {
      x <- precip_mm
      result <- rep(NA_real_, length(x))
      
      for (i in seq_along(x)) {
        if (
          i >= rolling_window_hours &&
          all(!is.na(x[
            (i - rolling_window_hours + 1):i
          ]))
        ) {
          result[i] <- sum(
            x[(i - rolling_window_hours + 1):i]
          )
        }
      }
      
      result
    }
  )

anchor_row <- precip_2019 %>%
  filter(!is.na(rolling_24h_mm)) %>%
  slice_max(
    rolling_24h_mm,
    n = 1,
    with_ties = FALSE
  )

if (nrow(anchor_row) != 1) {
  stop("No complete precipitation event was found.")
}

anchor_time <- anchor_row$time[[1]]
event_index <- which(precip_2019$time == anchor_time)

wet <- !is.na(precip_2019$precip_mm) &
  precip_2019$precip_mm > 0

start_index <- event_index
zero_run <- 0L

if (event_index > 1) {
  for (i in seq(event_index - 1, 1, by = -1)) {
    if (isTRUE(wet[i])) {
      zero_run <- 0L
    } else {
      zero_run <- zero_run + 1L
    }
    
    if (zero_run >= dry_gap_hours) {
      start_index <- i + dry_gap_hours
      break
    }
    
    start_index <- i
    
    if (i == 1) break
  }
}

end_index <- event_index
zero_run <- 0L

if (event_index < nrow(precip_2019)) {
  for (i in seq(event_index + 1, nrow(precip_2019))) {
    if (isTRUE(wet[i])) {
      zero_run <- 0L
    } else {
      zero_run <- zero_run + 1L
    }
    
    if (zero_run >= dry_gap_hours) {
      end_index <- i - dry_gap_hours
      break
    }
    
    end_index <- i
  }
}

event_start <- precip_2019$time[start_index]
event_end <- precip_2019$time[end_index]

plot_start <- event_start - hours(12)
plot_end <- event_end + hours(24)

event_precip <- precip_hourly %>%
  filter(
    time >= plot_start,
    time <= plot_end
  ) %>%
  select(time, precip_mm)

cat("\nSELECTED EVENT\n")
cat("Start:", format(event_start, tz = "UTC"), "\n")
cat("End:", format(event_end, tz = "UTC"), "\n")
cat(
  "Rolling 24-hour precipitation:",
  anchor_row$rolling_24h_mm,
  "mm\n"
)

# ------------------------------------------------------------
# DISCHARGE
# ------------------------------------------------------------

discharge_raw <- read_csv(
  discharge_file,
  show_col_types = FALSE
) %>%
  transmute(
    time = as.POSIXct(time, tz = time_zone),
    discharge_cfs = as.numeric(value)
  ) %>%
  mutate(
    discharge_m3s = discharge_cfs * 0.028316846592,
    hour = floor_date(time, "hour")
  )

discharge_hourly <- discharge_raw %>%
  group_by(hour) %>%
  summarise(
    discharge_m3s = mean(discharge_m3s, na.rm = TRUE),
    n_source_records = n(),
    .groups = "drop"
  ) %>%
  rename(time = hour) %>%
  filter(
    time >= plot_start,
    time <= plot_end
  )

# ------------------------------------------------------------
# EFFECTIVE PRECIPITATION
# ------------------------------------------------------------

event <- full_join(
  event_precip,
  discharge_hourly,
  by = "time"
) %>%
  arrange(time) %>%
  mutate(
    precip_mm = replace_na(precip_mm, 0),
    effective_precipitation_mm =
      runoff_coefficient * precip_mm,
    runoff_coefficient = runoff_coefficient
  )

write_csv(
  event,
  file.path(
    output_dir,
    "arroyo_seco_event_with_effective_precipitation.csv"
  )
)

# ------------------------------------------------------------
# NETWORK
# ------------------------------------------------------------

reaches <- st_read(
  network_file,
  quiet = TRUE
) %>%
  st_transform(26910) %>%
  transmute(
    reach_id = as.character(arcid),
    from_node = as.character(from_node),
    to_node = as.character(to_node),
    strahler_order = as.integer(grid_code),
    length_m = as.numeric(st_length(geometry)),
    geometry = geometry
  ) %>%
  filter(
    !is.na(reach_id),
    !is.na(from_node),
    !is.na(to_node),
    is.finite(length_m),
    length_m > 0
  )

boundary <- st_read(
  boundary_file,
  quiet = TRUE
) %>%
  st_transform(st_crs(reaches)) %>%
  summarise(
    geometry = st_union(geometry)
  )

gage <- st_read(
  gage_file,
  quiet = TRUE
) %>%
  st_transform(st_crs(reaches)) %>%
  slice(1)

stopifnot(
  nrow(reaches) > 0,
  !anyDuplicated(reaches$reach_id),
  all(reaches$strahler_order %in% 1:7),
  st_crs(reaches)$epsg == 26910
)

cat("\nNETWORK VALIDATION\n")
cat("Reaches:", nrow(reaches), "\n")
cat(
  "Strahler order:",
  min(reaches$strahler_order),
  "to",
  max(reaches$strahler_order),
  "\n"
)

# ------------------------------------------------------------
# NETWORK ROUTING
# ------------------------------------------------------------

route_network <- function(
    reaches,
    field_name
) {
  reaches[[field_name]] <- NA_real_
  remaining <- seq_len(nrow(reaches))
  
  while (length(remaining) > 0) {
    progressed <- FALSE
    
    for (i in remaining) {
      all_upstream <- which(
        reaches$to_node == reaches$from_node[i]
      )
      
      upstream <- setdiff(
        all_upstream,
        remaining
      )
      
      if (
        length(all_upstream) == 0 ||
        length(upstream) == length(all_upstream)
      ) {
        upstream_value <- if (length(upstream) == 0) {
          0
        } else {
          max(
            reaches[[field_name]][upstream],
            na.rm = TRUE
          )
        }
        
        reaches[[field_name]][i] <-
          upstream_value + reaches$length_m[i]
        
        remaining <- setdiff(remaining, i)
        progressed <- TRUE
      }
    }
    
    if (!progressed) {
      stop(
        "Network routing failed. Check from_node and to_node."
      )
    }
  }
  
  reaches
}

reaches$headwater <-
  !(reaches$from_node %in% reaches$to_node)

reaches <- route_network(
  reaches,
  "cumulative_length_m"
)

longest_network_path_m <- max(
  reaches$cumulative_length_m,
  na.rm = TRUE
)

alpha_hr_per_m <-
  mean_watershed_lag_hr /
  longest_network_path_m

reaches$travel_time_hr_raw <-
  alpha_hr_per_m * reaches$length_m

reaches$travel_time_hr <-
  pmax(
    1,
    round(reaches$travel_time_hr_raw)
  )

reaches$cumulative_travel_time_hr <- NA_real_
remaining <- seq_len(nrow(reaches))

while (length(remaining) > 0) {
  progressed <- FALSE
  
  for (i in remaining) {
    all_upstream <- which(
      reaches$to_node == reaches$from_node[i]
    )
    
    upstream <- setdiff(
      all_upstream,
      remaining
    )
    
    if (
      length(all_upstream) == 0 ||
      length(upstream) == length(all_upstream)
    ) {
      upstream_time <- if (length(upstream) == 0) {
        0
      } else {
        max(
          reaches$cumulative_travel_time_hr[upstream],
          na.rm = TRUE
        )
      }
      
      reaches$cumulative_travel_time_hr[i] <-
        upstream_time + reaches$travel_time_hr[i]
      
      remaining <- setdiff(remaining, i)
      progressed <- TRUE
    }
  }
  
  if (!progressed) {
    stop("Rounded travel-time routing failed.")
  }
}

max_cumulative_travel_time_hr <- max(
  reaches$cumulative_travel_time_hr,
  na.rm = TRUE
)

gage_reach_index <- which.min(
  as.numeric(st_distance(reaches, gage))
)

gage_reach_id <- reaches$reach_id[gage_reach_index]

write_csv(
  tibble(
    n_reaches = nrow(reaches),
    strahler_min = min(reaches$strahler_order),
    strahler_max = max(reaches$strahler_order),
    length_min_m = min(reaches$length_m),
    length_max_m = max(reaches$length_m),
    longest_network_path_m = longest_network_path_m,
    effective_lag_target_hr = mean_watershed_lag_hr,
    alpha_hr_per_m = alpha_hr_per_m,
    max_cumulative_travel_time_hr =
      max_cumulative_travel_time_hr,
    gage_reach_id = gage_reach_id,
    runoff_coefficient = runoff_coefficient
  ),
  file.path(
    output_dir,
    "arroyo_seco_network_metrics.csv"
  )
)

# ------------------------------------------------------------
# PULSE STATES
# ------------------------------------------------------------

animation_start <- floor_date(
  event_start,
  "hour"
)

# HARD STOP: NO FRAMES AFTER DECEMBER 3 AT 9 PM UTC
animation_end <- as.POSIXct(
  "2019-12-03 21:00:00",
  tz = "UTC"
)

frame_times <- seq(
  animation_start,
  animation_end,
  by = "1 hour"
)

cat(
  "Animation starts:",
  format(min(frame_times), tz = "UTC"),
  "\n"
)

cat(
  "Animation ends:",
  format(max(frame_times), tz = "UTC"),
  "\n"
)

pulse_source <- event %>%
  select(
    time,
    effective_precipitation_mm
  )

pulse_states <- tidyr::crossing(
  time = frame_times,
  reaches %>%
    st_drop_geometry() %>%
    select(
      reach_id,
      strahler_order,
      cumulative_travel_time_hr
    )
) %>%
  mutate(
    source_time =
      time - hours(cumulative_travel_time_hr)
  ) %>%
  left_join(
    pulse_source,
    by = c("source_time" = "time")
  ) %>%
  mutate(
    pulse_value =
      replace_na(
        effective_precipitation_mm,
        0
      ),
    pulse_state = if_else(
      pulse_value > 0,
      "active",
      "inactive"
    )
  ) %>%
  select(
    -effective_precipitation_mm
  )

write_csv(
  pulse_states,
  file.path(
    output_dir,
    "arroyo_seco_network_pulse_states.csv"
  )
)

# ------------------------------------------------------------
# CREATE FRAMES
# ------------------------------------------------------------

order_widths <- c(
  `1` = 0.25,
  `2` = 0.45,
  `3` = 0.65,
  `4` = 0.85,
  `5` = 1.05,
  `6` = 1.25,
  `7` = 1.45
)

make_frame <- function(
    display_time,
    frame_number
) {
  state <- pulse_states %>%
    filter(time == display_time) %>%
    left_join(
      reaches,
      by = c(
        "reach_id",
        "strahler_order",
        "cumulative_travel_time_hr"
      )
    ) %>%
    st_as_sf()
  
  active <- state %>%
    filter(pulse_state == "active")
  
  p_network <- ggplot() +
    geom_sf(
      data = boundary,
      fill = "grey98",
      color = "grey50",
      linewidth = 0.35
    ) +
    geom_sf(
      data = reaches,
      color = "grey82",
      aes(linewidth = factor(strahler_order)),
      show.legend = FALSE
    ) +
    geom_sf(
      data = active,
      aes(
        color = pulse_value,
        linewidth = factor(strahler_order)
      )
    ) +
    geom_sf(
      data = gage,
      color = "#C44E52",
      size = 3
    ) +
    scale_linewidth_manual(
      values = order_widths,
      drop = FALSE
    ) +
    scale_color_gradient(
      low = "#56B4E9",
      high = "#08306B",
      limits = c(
        0,
        max(
          event$effective_precipitation_mm,
          na.rm = TRUE
        )
      ),
      name = "Lagged effective\nprecipitation (mm/hr)"
    ) +
    coord_sf(expand = FALSE) +
    labs(
      title = "1. Modeled network pulse",
      subtitle = "Length-based effective travel-time model"
    ) +
    theme_void(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "bottom"
    )
  
  plot_data <- event %>%
    filter(
      time >= animation_start,
      time <= animation_end
    )
  
  p_hydro <- ggplot(
    plot_data,
    aes(time, discharge_m3s)
  ) +
    geom_line(
      color = "#183B56",
      linewidth = 0.8,
      na.rm = TRUE
    ) +
    geom_vline(
      xintercept = as.numeric(display_time),
      color = "#B22222",
      linewidth = 0.6
    ) +
    labs(
      title = "2. Observed discharge",
      subtitle = paste(
        gage_id,
        "| observed only"
      ),
      x = NULL,
      y = expression(
        "Discharge (m"^3*"/s)"
      )
    ) +
    theme_minimal(base_size = 10)
  
  p_precip <- ggplot(
    plot_data,
    aes(time, precip_mm)
  ) +
    geom_col(
      fill = "#56A6D6",
      width = 0.8 * 60 * 60,
      na.rm = TRUE
    ) +
    geom_vline(
      xintercept = as.numeric(display_time),
      color = "#B22222",
      linewidth = 0.6
    ) +
    labs(
      title = "3. Observed hourly precipitation",
      subtitle = paste(
        precip_station,
        "| UTC | proxy station"
      ),
      x = "Time (UTC)",
      y = "Precipitation (mm/hr)"
    ) +
    theme_minimal(base_size = 10)
  
  composite <- (
    p_network |
      (p_hydro / p_precip)
  ) +
    plot_annotation(
      title = "Storm Pulse Through a Synthetic Stream Network",
      subtitle = paste(
        "Arroyo Seco NR Soledad, California |",
        format(
          display_time,
          "%d %B %Y, %H:%M UTC"
        )
      ),
      caption = paste0(
        "Runoff coefficient C = ",
        percent(
          runoff_coefficient,
          accuracy = 0.01
        ),
        " | effective lag target = ",
        mean_watershed_lag_hr,
        " hours | MRY is approximately 60 km ",
        "from the watershed center\n",
        "Network color represents lagged effective ",
        "precipitation, not physical velocity or ",
        "reach-scale discharge."
      )
    )
  
  frame_file <- file.path(
    figure_dir,
    sprintf(
      "storm_frame_%03d.png",
      frame_number
    )
  )
  
  ggsave(
    frame_file,
    composite,
    width = 14,
    height = 8,
    dpi = 150,
    bg = "white"
  )
  
  frame_file
}

frame_files <- vapply(
  seq_along(frame_times),
  function(i) {
    cat(
      "Creating frame",
      i,
      "of",
      length(frame_times),
      "\n"
    )
    
    make_frame(
      frame_times[i],
      i
    )
  },
  character(1)
)

# ------------------------------------------------------------
# LOOPING GIF
# ------------------------------------------------------------

animation_file <- file.path(
  output_dir,
  "arroyo_seco_storm_pulse.gif"
)

if (file.exists(animation_file)) {
  file.remove(animation_file)
}

gifski::gifski(
  png_files = frame_files,
  gif_file = animation_file,
  width = 2100,
  height = 1200,
  delay = 0.5,
  loop = TRUE
)

cat("\nFINISHED\n")
cat("GIF saved to:\n")
cat(animation_file, "\n")