### Libraries ####
library(tidyverse)
library(readxl)
library(readr)
library(dplyr)
library(purrr)
library(stringr)
library(lubridate)
library(ggplot2)
library(tidyr)


### Load Harner A CSVs ####

#folder_path_H_A <- "C:/Users/Zachtop/OneDrive - The Pennsylvania State University/InsectEye Summer 2025 Pilot Data/Harner A"
folder_path_H_A <- "C:/Users/bunch/OneDrive - The Pennsylvania State University/InsectEye Summer 2025 Pilot Data/Harner A"
files <- list.files(
  path = folder_path_H_A,
  pattern = "\\.csv$",
  full.names = TRUE,
  recursive = TRUE
)

print(files)  # Check that files are now detected

#Combine into dataframe

Harner_A_combined_data <- files %>%
  map_dfr(read_csv, .id = "source_file") %>%
  mutate(
    filename     = files[as.integer(source_file)],
    source_file  = basename(filename),
    date         = str_extract(source_file, "\\d{4}-\\d{2}-\\d{2}")
  )

Harner_A_combined_data <- Harner_A_combined_data %>%
  mutate(
    # Extract time portion from motionEvent
    time_str = str_extract(motionEvent, "(?<=T)\\d{6}"),
    
    # Extract hours, minutes, seconds
    hour = str_sub(time_str, 1, 2) %>% as.integer(),
    minute = str_sub(time_str, 3, 4) %>% as.integer(),
    second = str_sub(time_str, 5, 6) %>% as.integer(),
    
    # Combine with date to make a proper datetime
    datetime = ymd_hms(paste(date, hour, minute, second, sep = " "))
  )


Harner_A_Clean <- Harner_A_combined_data %>%
  mutate(site = "Harner A")

### Load Harner C CSVs ####

#folder_path_H_C <- "C:/Users/Zachary/OneDrive - The Pennsylvania State University/InsectEye Summer 2025 Pilot Data/Harner C"
folder_path_H_C <- "C:/Users/bunch/OneDrive - The Pennsylvania State University/InsectEye Summer 2025 Pilot Data/Harner C"

files_H_C <- list.files(
  path = folder_path_H_C,
  pattern = "\\.csv$",
  full.names = TRUE,
  recursive = TRUE
)

print(files_H_C)  # Check that files are now detected

# Combine into dataframe
Harner_C_combined_data <- files_H_C %>%
  map_dfr(read_csv, .id = "source_file") %>%
  mutate(
    filename     = files_H_C[as.integer(source_file)],
    source_file  = basename(filename),
    date         = str_extract(source_file, "\\d{4}-\\d{2}-\\d{2}")
  )

# Extract time components and create datetime
Harner_C_combined_data <- Harner_C_combined_data %>%
  mutate(
    time_str = str_extract(motionEvent, "(?<=T)\\d{6}"),
    hour = str_sub(time_str, 1, 2) %>% as.integer(),
    minute = str_sub(time_str, 3, 4) %>% as.integer(),
    second = str_sub(time_str, 5, 6) %>% as.integer(),
    datetime = ymd_hms(paste(date, hour, minute, second, sep = " "))
  )

# Add site column
Harner_C_Clean <- Harner_C_combined_data %>%
  mutate(site = "Harner C")


### Load Rock Springs A CSVs ####

#folder_path_RS_A <- "C:/Users/Zachary/OneDrive - The Pennsylvania State University/InsectEye Summer 2025 Pilot Data/Rock Springs A"
folder_path_RS_A <- "C:/Users/bunch/OneDrive - The Pennsylvania State University/InsectEye Summer 2025 Pilot Data/Rock Springs A"

files_RS_A <- list.files(
  path = folder_path_RS_A,
  pattern = "\\.csv$",
  full.names = TRUE,
  recursive = TRUE
)

print(files_RS_A)  # Confirm files detected

# Combine into dataframe
RockSprings_A_combined_data <- files_RS_A %>%
  map_dfr(read_csv, .id = "source_file") %>%
  mutate(
    filename     = files_RS_A[as.integer(source_file)],
    source_file  = basename(filename),
    date         = str_extract(source_file, "\\d{4}-\\d{2}-\\d{2}")
  )

# Extract time components and create datetime
RockSprings_A_combined_data <- RockSprings_A_combined_data %>%
  mutate(
    time_str = str_extract(motionEvent, "(?<=T)\\d{6}"),
    hour = str_sub(time_str, 1, 2) %>% as.integer(),
    minute = str_sub(time_str, 3, 4) %>% as.integer(),
    second = str_sub(time_str, 5, 6) %>% as.integer(),
    datetime = ymd_hms(paste(date, hour, minute, second, sep = " "))
  )

# Add site column
RockSprings_A_Clean <- RockSprings_A_combined_data %>%
  mutate(site = "Rock Springs A")

### Load Rock Springs B CSVs ####

#folder_path_RS_B <- "C:/Users/Zachary/OneDrive - The Pennsylvania State University/InsectEye Summer 2025 Pilot Data/Rock Springs B"
folder_path_RS_B <- "C:/Users/bunch/OneDrive - The Pennsylvania State University/InsectEye Summer 2025 Pilot Data/Rock Springs B"

files_RS_B <- list.files(
  path = folder_path_RS_B,
  pattern = "\\.csv$",
  full.names = TRUE,
  recursive = TRUE
)

print(files_RS_B)  # Confirm files detected

# Combine into dataframe
RockSprings_B_combined_data <- files_RS_B %>%
  map_dfr(read_csv, .id = "source_file") %>%
  mutate(
    filename     = files_RS_B[as.integer(source_file)],
    source_file  = basename(filename),
    date         = str_extract(source_file, "\\d{4}-\\d{2}-\\d{2}")
  )

# Extract time components and create datetime
RockSprings_B_combined_data <- RockSprings_B_combined_data %>%
  mutate(
    time_str = str_extract(motionEvent, "(?<=T)\\d{6}"),
    hour = str_sub(time_str, 1, 2) %>% as.integer(),
    minute = str_sub(time_str, 3, 4) %>% as.integer(),
    second = str_sub(time_str, 5, 6) %>% as.integer(),
    datetime = ymd_hms(paste(date, hour, minute, second, sep = " "))
  )

# Add site column
RockSprings_B_Clean <- RockSprings_B_combined_data %>%
  mutate(site = "Rock Springs B")


### Combine all sites & Data dropping ####
combined_all_sites <- bind_rows(
  Harner_A_Clean,
  Harner_C_Clean,
  RockSprings_A_Clean,
  RockSprings_B_Clean
)

### Combine all sites ####
combined_all_sites <- bind_rows(
  Harner_A_Clean,
  Harner_C_Clean,
  RockSprings_A_Clean,
  RockSprings_B_Clean
)

# Remove any row with >1 insect recorded for any order
combined_all_sites <- combined_all_sites %>%
  filter(
    Diptera     <= 1,
    Hymenoptera <= 1,
    Lepidoptera <= 1,
    Coleoptera  <= 1
  )

# Exclude all Lepidoptera observations on 2025-07-14 for Harner A
combined_all_sites <- combined_all_sites %>%
  filter(!(site == "Harner A" & date == "2025-07-14" & Lepidoptera > 0))

### Total Abundance Real-Time Graph ####
combined_all_sites <- combined_all_sites %>%
  mutate(total_abundance = Diptera + Hymenoptera + Lepidoptera + Coleoptera)

ggplot(combined_all_sites, aes(x = datetime, y = total_abundance, color = site)) +
  geom_line(stat = "summary", fun = sum, size = 1) +
  labs(
    title = "Total Insect Abundance Over Time",
    x = "Time",
    y = "Total Abundance",
    color = "Site"
  ) +
  theme_minimal() +
  scale_x_datetime(date_labels = "%b %d\n%H:%M", date_breaks = "12 hours") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )


### Total Abundance by Day ####
plot_data <- combined_all_sites %>%
  group_by(site, date) %>%
  summarise(total_abundance = sum(total_abundance), .groups = "drop")

ggplot(plot_data, aes(x = ymd(date), y = total_abundance, color = site, shape = site)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +  # increase size if needed for visibility
  labs(
    title = "Daily Total Insect Abundance",
    x = "Date",
    y = "Total Abundance",
    color = "Site",
    shape = "Site"
  ) +
  theme_minimal()


### Graph by Order Real-Time Graph ####
long_data <- combined_all_sites %>%
  pivot_longer(
    cols = c(Diptera, Hymenoptera, Lepidoptera, Coleoptera),
    names_to = "order",
    values_to = "abundance"
  )

ggplot(long_data, aes(x = datetime, y = abundance, color = site)) +
  geom_line(stat = "summary", fun = sum, size = 0.8) +
  facet_wrap(~ order, scales = "free_y") +
  labs(
    title = "Real-Time Abundance by Insect Order",
    x = "Time",
    y = "Abundance",
    color = "Site"
  ) +
  scale_x_datetime(date_labels = "%b %d\n%H:%M", date_breaks = "1 day") +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )


### Graph by Order by Day ####
long_data <- combined_all_sites %>%
  pivot_longer(
    cols = c(Diptera, Hymenoptera, Lepidoptera, Coleoptera),
    names_to = "order",
    values_to = "abundance"
  )

plot_orders <- long_data %>%
  group_by(site, date, order) %>%
  summarise(total_abundance = sum(abundance), .groups = "drop")

ggplot(plot_orders, aes(x = ymd(date), y = total_abundance, color = site, shape = site)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  facet_wrap(~ order, scales = "free_y") +
  labs(
    title = "Daily Abundance by Insect Order",
    x = "Date",
    y = "Total Abundance",
    color = "Site",
    shape = "Site"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


#### Corn Only By Day ####


# Summarize total abundance by date and site
daily_corn_total <- combined_all_sites %>%
  filter(site %in% c("Harner C", "Rock Springs A")) %>%
  mutate(
    date = as.Date(datetime),
    total_abundance = Diptera + Hymenoptera + Lepidoptera + Coleoptera
  ) %>%
  group_by(site, date) %>%
  summarise(total_abundance = sum(total_abundance, na.rm = TRUE), .groups = "drop")

# Plot total abundance by day
ggplot(daily_corn_total, aes(x = date, y = total_abundance, color = site)) +
  geom_line(size = 1) +
  geom_point(aes(shape = site), size = 2) +  # Add points with shape
  labs(
    title = "Daily Total Insect Abundance (Corn-Adjacent Sites)",
    x = "Date",
    y = "Total Abundance",
    color = "Site",
    shape = "Site"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )


# Summarize daily abundance by order
daily_corn_orders <- combined_all_sites %>%
  filter(site %in% c("Harner C", "Rock Springs A")) %>%
  mutate(date = as.Date(datetime)) %>%
  pivot_longer(
    cols = c(Diptera, Hymenoptera, Lepidoptera, Coleoptera),
    names_to = "order",
    values_to = "abundance"
  ) %>%
  group_by(site, date, order) %>%
  summarise(abundance = sum(abundance, na.rm = TRUE), .groups = "drop")

# Plot daily abundance by order
ggplot(daily_corn_orders, aes(x = date, y = abundance, color = site)) +
  geom_line(size = 0.9) +
  geom_point(aes(shape = site), size = 1.8) +  # Add points with shape
  facet_wrap(~ order, scales = "free_y") +
  labs(
    title = "Daily Insect Abundance by Order (Corn-Adjacent Sites)",
    x = "Date",
    y = "Abundance",
    color = "Site",
    shape = "Site"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )



library(dplyr)
library(lubridate)



# define daytime window
daytime_hours <- 1:24

# average and total abundance across all sites, excluding zero counts
avg_total_by_hour_daytime_all_zero <- combined_all_sites %>%
  mutate(date = as.Date(datetime)) %>%
  filter(hour %in% daytime_hours, total_abundance > 0) %>%   # exclude zeros
  group_by(hour) %>%
  summarise(
    mean_total_abundance = mean(total_abundance, na.rm = TRUE),
    total_abundance_hour = sum(total_abundance, na.rm = TRUE),
    .groups = "drop"
  )

avg_total_by_hour_daytime_all_zero

# step 2: overall average of the per-hour means
grand_mean <- avg_total_by_hour_daytime_all_zero %>%
  summarise(avg_of_hourly_means = mean(mean_total_abundance, na.rm = TRUE))


grand_mean

library(writexl)

write_xlsx(avg_total_by_hour_daytime_all_zero,
           path = "avg_total_by_hour_daytime_all_zero.xlsx")

library(dplyr)
library(lubridate)
library(writexl)

daytime_hours <- 1:24

# average and total abundance per site and hour, excluding zeros
avg_total_by_hour_daytime_site_zero <- combined_all_sites %>%
  mutate(date = as.Date(datetime)) %>%
  filter(hour %in% daytime_hours, total_abundance > 0) %>%
  group_by(site, hour) %>%
  summarise(
    mean_total_abundance = mean(total_abundance, na.rm = TRUE),
    total_abundance_hour = sum(total_abundance, na.rm = TRUE),
    .groups = "drop"
  )

# overall average of the per-hour means, per site
grand_mean_site <- avg_total_by_hour_daytime_site_zero %>%
  group_by(site) %>%
  summarise(avg_of_hourly_means = mean(mean_total_abundance, na.rm = TRUE),
            .groups = "drop")

# save both tables into one Excel file with two sheets
write_xlsx(
  list(
    "hourly_by_site" = avg_total_by_hour_daytime_site_zero,
    "grand_mean_by_site" = grand_mean_site
  ),
  path = "avg_total_by_hour_daytime_site_zero.xlsx"
)



### Adding weather data ####
library(lubridate)

# Read weather data
weather_data <- read_csv("weather_data.csv", skip = 2)

# clean up column names
colnames(weather_data) <- c("datetime", "air_temp", "humidity", "rain", "solar")
weather_data <- weather_data[, !sapply(weather_data, function(x) is.logical(x) && all(is.na(x)))]



library(dplyr)
library(lubridate)

# Round timestamps to 1hr without overwriting
combined_all_sites_rounded <- combined_all_sites %>%
  mutate(datetime_rounded = round_date(datetime, unit = "1 hours"))

weather_data_rounded <- weather_data %>%
  mutate(datetime_rounded = round_date(datetime, unit = "1 minutes"))

# Join (site remains intact in combined_all_sites)
combined_with_weather <- combined_all_sites_rounded %>%
  left_join(weather_data_rounded, by = "datetime_rounded")

#### Weather Heat Graphs ####

#Heat map total abundance#

library(dplyr)

heat_data <- combined_with_weather %>%
  mutate(hour = lubridate::hour(datetime_rounded)) %>%
  group_by(site, hour) %>%
  summarise(abundance = mean(total_abundance, na.rm = TRUE), .groups = "drop")

ggplot(heat_data, aes(x = hour, y = site, fill = abundance)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(title = "Mean Abundance by Hour of Day", x = "Hour", y = "Site")



#### Abundance with weather data ####
# Multi-panel time series plot
# Insect abundance (hourly, all sites combined) + Weather
# Aligned exactly by date

library(tidyverse)
library(lubridate)
library(patchwork)
library(scales)

# Parameters:
# BIN        -> the unit of time to bin data (here "hour")
# X_BREAKS   -> spacing of tick marks on the x-axis (here "2 days")
# DATE_LABEL -> formatting for the x-axis labels
# TZ_USED    -> force everything into one consistent timezone
BIN        <- "hour"
X_BREAKS   <- "2 days"
DATE_LABEL <- "%b %d"
TZ_USED    <- "America/New_York"

# Helper function: creates a daily sequence of dates to use as vertical guides
daily_seq <- function(xmin, xmax) {
  seq(floor_date(xmin, "day"), ceiling_date(xmax, "day"), by = "1 day")
}


# Process insect abundance data


abund_hour <- combined_with_weather %>%
  mutate(
    # Use the rounded datetime already created, force into a consistent timezone
    datetime = with_tz(datetime_rounded, TZ_USED),
    # Round each timestamp to the nearest BIN (hour)
    hour     = floor_date(datetime, BIN),
    # Create a total abundance measure by summing across the insect orders
    total_abundance = Diptera + Hymenoptera + Lepidoptera + Coleoptera
  ) %>%
  filter(!is.na(hour)) %>%
  group_by(hour) %>%
  # Collapse down to one row per hour across all sites
  summarise(total_abundance = sum(total_abundance, na.rm = TRUE), .groups = "drop")


# Process weather data

weather_hour <- weather_data_rounded %>%
  transmute(
    # Again use the rounded datetime and force into consistent timezone
    datetime = with_tz(datetime_rounded, TZ_USED),
    # Bin into hours
    hour     = floor_date(datetime, BIN),
    air_temp, humidity, rain, solar
  ) %>%
  filter(!is.na(hour)) %>%
  group_by(hour) %>%
  summarise(
    # Average values for continuous variables
    air_temp = mean(air_temp, na.rm = TRUE),
    humidity = mean(humidity, na.rm = TRUE),
    solar    = mean(solar, na.rm = TRUE),
    # Sum rainfall within each hour (if rain is a rate instead of accumulation, switch to mean)
    rain     = sum(rain, na.rm = TRUE),
    .groups  = "drop"
  )


# Define global x-axis limits
# Ensures both panels use the same time range


x_min <- min(min(abund_hour$hour, na.rm = TRUE), min(weather_hour$hour, na.rm = TRUE))
x_max <- max(max(abund_hour$hour, na.rm = TRUE), max(weather_hour$hour, na.rm = TRUE))
x_limits <- c(x_min, x_max)

# Shared daily lines (vertical lines at midnight)
daily_lines <- tibble(day = daily_seq(x_min, x_max))

# Abundance plot


p_abund <- ggplot(abund_hour, aes(x = hour, y = total_abundance)) +
  # Add vertical guides at midnight
  geom_vline(data = daily_lines, aes(xintercept = day), color = "grey88", linewidth = 0.3) +
  # Show abundance as hourly bars
  geom_col(width = 3600, alpha = 0.9) +   # width = 3600 seconds (1 hour)
  labs(
    title = "Insect abundance (hourly, all sites combined)",
    x = NULL,  # no x-axis label (to avoid duplication)
    y = "Total abundance"
  ) +
  # Force same x-axis range across plots, add 2-day ticks
  scale_x_datetime(
    limits = x_limits,
    breaks = date_breaks(X_BREAKS),
    labels = date_format(DATE_LABEL),
    expand = expansion(mult = 0)   # no padding so both panels line up exactly
  ) +
  # Keep bars anchored at zero
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),   # remove extra grid clutter
    panel.grid.major.x = element_blank()  # hide vertical grid lines (we use vlines instead)
  )

# Weather plot

# Convert to long format for faceting (one column = variable name, one = value)
weather_long <- weather_hour %>%
  pivot_longer(
    cols = c(air_temp, humidity, rain, solar),
    names_to = "variable",
    values_to = "value"
  )

p_weather <- ggplot(weather_long, aes(x = hour, y = value)) +
  # Same daily vertical guides
  geom_vline(data = daily_lines, aes(xintercept = day), color = "grey92", linewidth = 0.25) +
  # Continuous variables as lines
  geom_line(
    data = subset(weather_long, variable %in% c("air_temp", "humidity", "solar")),
    linewidth = 0.5, na.rm = TRUE
  ) +
  # Rainfall as hourly bars
  geom_col(
    data = subset(weather_long, variable == "rain"),
    width = 3600, alpha = 0.85
  ) +
  # Facet into separate panels for each weather variable
  facet_wrap(
    ~ variable, ncol = 1, scales = "free_y",
    labeller = as_labeller(c(
      air_temp = "Air temperature (F)",
      humidity = "Humidity (%)",
      rain     = "Rain (in)",
      solar    = "Solar (W/m^2)"
    ))
  ) +
  labs(
    title = NULL,     # no extra title (to save space)
    x = "Time",       # single x label for the bottom panel
    y = NULL
  ) +
  scale_x_datetime(
    limits = x_limits,
    breaks = date_breaks(X_BREAKS),
    labels = date_format(DATE_LABEL),
    expand = expansion(mult = 0)   # match abundance plot exactly
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.background = element_blank(),      # cleaner facet strips
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.spacing.y = unit(6, "pt")          # reduce vertical space between weather facets
  )

# Combine panels

final_plot <- (p_abund / p_weather) +
  plot_layout(heights = c(1, 1.35)) &   # give weather more space
  theme(plot.margin = margin(t = 5, r = 10, b = 5, l = 5))

# Print final figure
final_plot

#### Diel Activity ####
# Diel activity curves for four focal orders
# Y = number of positive occurrences (Count > 0) per hour

library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)

orders <- c("Diptera","Hymenoptera","Lepidoptera","Coleoptera")

df_hour <- combined_with_weather %>%
  mutate(hour = lubridate::hour(datetime_rounded)) %>%
  pivot_longer(cols = all_of(orders), names_to = "Order", values_to = "Count") %>%
  group_by(Order, hour) %>%
  summarise(
    n_pos = sum(Count > 0, na.rm = TRUE),   # number of positive detections
    .groups = "drop"
  ) %>%
  complete(Order, hour = 0:23, fill = list(n_pos = 0)) %>%
  arrange(Order, hour)

# axis break definitions
x_breaks <- seq(0, 24, by = 3)
x_minor  <- seq(0, 24, by = 1)

# color palette matching image 2
pal <- c(
  "Diptera"     = "#2563EB",
  "Hymenoptera" = "#EA580C",
  "Lepidoptera" = "#16A34A",
  "Coleoptera"  = "#EC4899"
)

# polished theme scaled 50% larger
theme_polished <- theme_minimal(base_size = 21) +
  theme(
    panel.grid.minor  = element_blank(),
    plot.title        = element_text(face = "bold", size = 24),
    plot.subtitle     = element_text(size = 19.5, color = "grey40"),
    axis.title        = element_text(size = 19.5),
    axis.text         = element_text(size = 16.5),
    legend.title      = element_text(size = 19.5),
    legend.text       = element_text(size = 16.5),
    plot.margin       = margin(10, 15, 10, 10),
    plot.background   = element_rect(fill = "white", color = "black", linewidth = 1.2),
    legend.position   = "right"
  )

# reorder factor
df_hour$Order <- factor(df_hour$Order,
                        levels = c("Diptera", "Hymenoptera", "Lepidoptera", "Coleoptera"))

p_diel_single <- ggplot(df_hour, aes(x = hour, y = n_pos, color = Order, group = Order)) +
  annotate("rect", xmin = 7, xmax = 19, ymin = -Inf, ymax = Inf,
           fill = "grey92", alpha = 0.5) +
  geom_line(linewidth = 1) +
  geom_point(aes(shape = Order), alpha = 0.35, size = 2, stroke = 0) +
  scale_color_manual(values = pal) +
  scale_shape_discrete(guide = "none") +
  scale_x_continuous(breaks = x_breaks, minor_breaks = x_minor, limits = c(0, 24)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(
    title    = "Diel activity by insect order",
    subtitle = "Shaded region highlights 7 am to 7 pm",
    x        = "Hour of day",
    y        = "Positive detections per hour"
  ) +
  coord_cartesian(clip = "off") +
  theme_polished

p_diel_single

png("diel_activity_by_order.png", width = 15, height = 10, units = "in", res = 300, bg = "white")
print(p_diel_single)
dev.off()

#### New Diel Activity ####
# reorder legend to: Diptera, Hymenoptera, Lepidoptera, Coleoptera
df_hour$Order <- factor(df_hour$Order,
                        levels = c("Diptera", "Hymenoptera", "Lepidoptera", "Coleoptera"))

p_diel_single <- ggplot(df_hour, aes(x = hour, y = n_pos, color = Order, group = Order)) +
  annotate("rect", xmin = 7, xmax = 19, ymin = -Inf, ymax = Inf,
           fill = "grey92", alpha = 0.5) +
  geom_line(linewidth = 1) +
  geom_point(aes(shape = Order), alpha = 0.35, size = 2, stroke = 0) +
  scale_color_manual(values = pal) +
  scale_shape_discrete(guide = "none") +
  scale_x_continuous(breaks = x_breaks, minor_breaks = x_minor, limits = c(0, 24)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Diel activity by insect order",
    subtitle = "Shaded region highlights 7 am to 7 pm",
    x = "Hour of day",
    y = "Positive detections per hour"
  ) +
  coord_cartesian(clip = "off") +
  theme_polished

p_diel_single

#### Analysis ####
library(MASS)
library(MASS)
library(DHARMa)
library(lme4)
library(glmmTMB)
library(mgcv)


# GAM

combined_with_weather$site <- droplevels(factor(combined_with_weather$site))

# Won't run with rain
gam_pois <- gam(total_abundance ~ 
                  s(air_temp) + 
                  s(humidity) + 
                  s(solar) +
                  s(site, bs = "re"), #site as random effect
                family = poisson,
                data = combined_with_weather)


gam_nb <- gam(
  total_abundance ~ 
    s(air_temp) +
    s(humidity) +
    s(solar) +
    s(site, bs = "re"),
  family = nb(),     # negative binomial with log link
  method  = "REML",
  data    = combined_with_weather,
  na.action = na.omit
)

# Summary of the GAM
summary(gam_pois)



#AIC
AIC(gam_nb, gam_pois)


#### GAMs For Taxa ####
# Packages
library(tidyverse)
library(mgcv)

df <- combined_with_weather


taxa_cols <- c("Diptera", "Hymenoptera", "Lepidoptera", "Coleoptera")
taxa_cols <- intersect(names(df), taxa_cols)  # keep only those that exist
long_df <- df %>%
  pivot_longer(
    cols = all_of(taxa_cols),
    names_to = "taxa",
    values_to = "count"
  ) %>%
  mutate(
    taxa = factor(taxa),
    site = factor(site),
    count = as.integer(count)
  ) %>%
  filter(!is.na(count), count > 0)

library(tidyr)
library(parallel)
library(lubridate)

orders <- c("Diptera","Hymenoptera","Lepidoptera","Coleoptera")

long_hour <- combined_with_weather %>%
  pivot_longer(all_of(orders), names_to = "taxa", values_to = "count") %>%
  mutate(
    taxa = factor(taxa),
    site = factor(site)
  ) %>%
  group_by(site, taxa, datetime_rounded) %>%
  summarise(
    count    = sum(count, na.rm = TRUE),     # now can be 0, 1, 2, ...
    air_temp = mean(air_temp, na.rm = TRUE),
    humidity = mean(humidity, na.rm = TRUE),
    solar    = mean(solar,    na.rm = TRUE),
    rain     = sum(rain,      na.rm = TRUE), # if rain is accumulative per record
    .groups  = "drop"
  ) %>%
  filter(is.finite(air_temp), is.finite(humidity), is.finite(solar)) %>%
  filter(!is.na(count), count > 0)

#july data frame
long_hour_july <- combined_with_weather %>%
  pivot_longer(all_of(orders), names_to = "taxa", values_to = "count") %>%
  mutate(
    taxa = factor(taxa),
    site = factor(site)
  ) %>%
  group_by(site, taxa, datetime_rounded) %>%
  summarise(
    count    = sum(count, na.rm = TRUE),     # now can be 0, 1, 2, ...
    air_temp = mean(air_temp, na.rm = TRUE),
    humidity = mean(humidity, na.rm = TRUE),
    solar    = mean(solar,    na.rm = TRUE),
    rain     = sum(rain,      na.rm = TRUE), # if rain is accumulative per record
    .groups  = "drop"
  ) %>%
  filter(is.finite(air_temp), is.finite(humidity), is.finite(solar)) %>%
  filter(!is.na(count), count > 0) %>% 
  filter(lubridate::month(datetime_rounded) == 7)

#August data frame
long_hour_august <- combined_with_weather %>%
  pivot_longer(all_of(orders), names_to = "taxa", values_to = "count") %>%
  mutate(
    taxa = factor(taxa),
    site = factor(site)
  ) %>%
  group_by(site, taxa, datetime_rounded) %>%
  summarise(
    count    = sum(count, na.rm = TRUE),     # now can be 0, 1, 2, ...
    air_temp = mean(air_temp, na.rm = TRUE),
    humidity = mean(humidity, na.rm = TRUE),
    solar    = mean(solar,    na.rm = TRUE),
    rain     = sum(rain,      na.rm = TRUE), # if rain is accumulative per record
    .groups  = "drop"
  ) %>%
  filter(is.finite(air_temp), is.finite(humidity), is.finite(solar)) %>%
  filter(!is.na(count), count > 0) %>% 
  filter(lubridate::month(datetime_rounded) == 8)
  

# sanity check that we have variation again
table(long_hour$count)


# long_df <- df %>%
#   pivot_longer(
#     cols = all_of(taxa_cols),
#     names_to = "taxa",
#     values_to = "count"
#   ) %>%
#   mutate(
#     taxa = factor(taxa),
#     site = factor(site),
#     count = as.integer(count)
#   ) %>%
#   filter(!is.na(count), count > 0)

# 2) GAM with factor-smooth interactions


#### GLM OVerall ####
# 
# library(MASS)
# library(dplyr)
# 
# # quick Poisson model
# library(MASS)
# 
# m1 <- glm.nb(
#   count ~ taxa:scale(air_temp) + 
#     taxa:scale(humidity) + 
#     taxa:scale(solar) +
#   taxa:scale(rain),
#   data = long_hour
# )



# test overdispersion
overdispersion <- sum(residuals(m1, type = "pearson")^2) / m1$df.residual
overdispersion

#Regression model

library(ggeffects)
# 
# pred_hum <- ggpredict(m1, terms = c("humidity [all]", "taxa"))
# plot(pred_hum)
# 
# pred_rain <- ggpredict(m1, terms = c("rain [all]", "taxa"))
# 
# plot(pred_rain)
# 
# 
# pred_air <- ggpredict(m1, terms = c("air_temp [all]", "taxa"))
# 
# plot(pred_air)
# 


# 
# #### GLM July ####
m_gam_pois <- gam(
  count ~ taxa +
    s(air_temp, by = taxa) +
    s(solar,    by = taxa) +
    s(humidity, by = taxa) +
    #   s(rain, by = taxa),
    s(site, bs = "re"),
  data   = long_hour,
  family = poisson(link = "log"),
  method = "REML",
  select = TRUE
)



summary(m_gam_pois)
gam.check(m_gam_pois)

pred_air <- ggpredict(m_gam_pois, terms = c("air_temp [all]", "taxa"))

plot(pred_air)



pred_humidity <- ggpredict(m_gam_pois, terms = c("humidity [all]", "taxa"))

plot(pred_humidity)

pred_solar <- ggpredict(m_gam_pois, terms = c("solar [all]", "taxa"))
plot(pred_solar)


m_gam_pois_july <- gam(
  count ~ taxa +
    s(air_temp, by = taxa) +
    s(solar,    by = taxa) +
    s(humidity, by = taxa) +
    #   s(rain, by = taxa),
    s(site, bs = "re"),
  data   = long_hour_july,
  family = poisson(link = "log"),
  method = "REML",
  select = TRUE
)


summary(m_gam_pois_july)

pred_air_july <- ggpredict(m_gam_pois_july, terms = c("air_temp [all]", "taxa"))

plot(pred_air_july)

pred_humidity_july <- ggpredict(m_gam_pois, terms = c("humidity [all]", "taxa"))

plot(pred_humidity_july)

library(mgcv)
library(ggeffects)

#### GLM August ####
m_gam_pois_august <- gam(
  count ~ taxa +
    s(air_temp, by = taxa) +
    s(solar,    by = taxa) +
    s(humidity, by = taxa) +
    s(site, bs = "re"),
  data   = long_hour_august,
  family = poisson(link = "log"),
  method = "REML",
  select = TRUE
)

summary(m_gam_pois_august)

# Predictions
pred_air_august <- ggpredict(m_gam_pois_august, terms = c("air_temp [all]", "taxa"))
plot(pred_air_august)

pred_solar_august <- ggpredict(m_gam_pois_august, terms = c("solar [all]", "taxa"))
plot(pred_solar_august)

pred_humidity_august <- ggpredict(m_gam_pois_august, terms = c("humidity [all]", "taxa"))
plot(pred_humidity_august)



#### Count Data ####

library(dplyr)

# Total counts per taxon
total_counts <- long_hour %>%
  group_by(taxa) %>%
  summarise(
    total_count = sum(count, na.rm = TRUE),
  ) %>%
  arrange(desc(total_count))


total_counts


library(dplyr)
library(lubridate)

# Summarize counts per taxon for July and August
counts_july_aug <- long_hour %>%
  mutate(month = month(datetime_rounded, label = TRUE)) %>%  # use the correct column name
  filter(month %in% c("Jul", "Aug")) %>%
  group_by(taxa, month) %>%
  summarise(
    total_count = sum(count, na.rm = TRUE),
  ) %>%
  arrange(desc(total_count))

counts_july_aug


#### Uptime ####

library(dplyr)
library(lubridate)
library(tidyr)
library(stringr)

# INPUTS
# Data frame must have:
#   - machine ID column named `site`  (rename below if needed)
#   - timestamp column named `datetime_rounded` (POSIXct or character parsable to POSIXct)
#   - any other columns are fine
df <- long_hour

# Ensure datetime_rounded is POSIXct
if (!inherits(df$datetime_rounded, "POSIXt")) {
  df <- df %>%
    mutate(datetime_rounded = ymd_hms(as.character(datetime_rounded), quiet = TRUE))
}

# Extract date and year
df_dates <- df %>%
  mutate(
    date = as.Date(datetime_rounded),
    year = year(date),
    month_num = month(date),
    day_num = day(date)
  ) %>%
  filter(month_num %in% c(7, 8, 9)) %>%
  # Keep September only through the 15th
  filter(!(month_num == 9 & day_num > 15))

# Build a complete calendar grid: every site x every date in Jul 1 to Sep 15 for each year present
years_in_scope <- df_dates %>% distinct(year) %>% pull(year)

calendar_grid <- lapply(
  years_in_scope,
  function(y) tibble(date = seq.Date(as.Date(paste0(y, "-07-01")),
                                     as.Date(paste0(y, "-09-15")),
                                     by = "day"),
                     year = y)
) %>%
  bind_rows()

sites <- df %>% distinct(site)

full_grid <- sites %>%
  crossing(calendar_grid)

# Mark presence per site per date
presence <- df_dates %>%
  group_by(site, date, year) %>%
  summarise(present = n() > 0, .groups = "drop")

# Join to the full calendar so missing days become FALSE
uptime_daily <- full_grid %>%
  left_join(presence, by = c("site", "date", "year")) %>%
  mutate(present = if_else(is.na(present), FALSE, present))


# Overall uptime by site across all years combined
uptime_overall_by_site <- uptime_daily %>%
  group_by(site) %>%
  summarise(
    up_days = sum(present),
    total_days = n(),
    uptime_pct = 100 * up_days / total_days,
    .groups = "drop"
  ) %>%
  arrange(desc(uptime_pct))

uptime_overall_by_site


#### JUly, aug, sept uptime ####
library(dplyr)
library(lubridate)
library(tidyr)

# Ensure datetime_rounded is POSIXct
if (!inherits(long_hour$datetime_rounded, "POSIXt")) {
  long_hour <- long_hour %>%
    mutate(datetime_rounded = ymd_hms(as.character(datetime_rounded), quiet = TRUE))
}

# Extract date and month
df_dates <- long_hour %>%
  mutate(
    date = as.Date(datetime_rounded),
    year = year(date),
    month_num = month(date),
    day_num = day(date)
  )

# Filter for July, August, September (1-15)
df_dates <- df_dates %>%
  filter(month_num %in% c(7, 8, 9)) %>%
  filter(!(month_num == 9 & day_num > 15))

# Identify all years and sites
years_in_scope <- unique(df_dates$year)
sites <- df_dates %>% distinct(site)

# Helper function for uptime calculation by month
calc_uptime_month <- function(m) {
  cal_grid <- lapply(
    years_in_scope,
    function(y) tibble(date = seq.Date(
      as.Date(paste0(y, "-", sprintf("%02d", m), "-01")),
      if (m == 9) as.Date(paste0(y, "-", sprintf("%02d", m), "-15")) else as.Date(paste0(y, "-", sprintf("%02d", m), "-", days_in_month(as.Date(paste0(y, "-", m, "-01"))))),
      by = "day"
    ),
    year = y)
  ) %>% bind_rows()
  
  full_grid <- sites %>%
    crossing(cal_grid)
  
  presence <- df_dates %>%
    filter(month_num == m) %>%
    group_by(site, date, year) %>%
    summarise(present = n() > 0, .groups = "drop")
  
  uptime_daily <- full_grid %>%
    left_join(presence, by = c("site", "date", "year")) %>%
    mutate(present = if_else(is.na(present), FALSE, present))
  
  uptime_month <- uptime_daily %>%
    group_by(site, year) %>%
    summarise(
      up_days = sum(present),
      total_days = n(),
      uptime_pct = 100 * up_days / total_days,
      .groups = "drop"
    ) %>%
    mutate(month = month.name[m])
  
  uptime_month
}

# Run for July, August, September
uptime_july <- calc_uptime_month(7)
uptime_august <- calc_uptime_month(8)
uptime_september <- calc_uptime_month(9)

# Combine results
uptime_all <- bind_rows(uptime_july, uptime_august, uptime_september)

uptime_all

#### New weather graph ####


Long_abundance_climate <- combined_with_weather %>% 
  group_by()

library(dplyr)

library(dplyr)

summed_by_time_site_order <- combined_with_weather %>%
  group_by(datetime_rounded, date, site) %>%
  summarise(
    Diptera = sum(Diptera, na.rm = TRUE),
    Hymenoptera = sum(Hymenoptera, na.rm = TRUE),
    Lepidoptera = sum(Lepidoptera, na.rm = TRUE),
    Coleoptera = sum(Coleoptera, na.rm = TRUE),
    total_abundance = sum(total_abundance, na.rm = TRUE),
    air_temp = mean(air_temp, na.rm = TRUE),
    humidity = mean(humidity, na.rm = TRUE),
    solar = mean(solar, na.rm = TRUE),
    rain = sum(rain, na.rm = TRUE)
  ) %>%
  ungroup()

head(summed_by_time_site_order)

library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

# 1) Aggregate to date x hour x site and summarize weather
by_date_hour <- combined_with_weather %>%
  mutate(
    date = as.Date(date),
    hour = hour(datetime_rounded)
  ) %>%
  group_by(site, date, hour) %>%
  summarise(
    total_abundance = sum(total_abundance, na.rm = TRUE),
    air_temp = mean(air_temp, na.rm = TRUE),
    humidity = mean(humidity, na.rm = TRUE),
    solar = mean(solar, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(hour = factor(hour, levels = 0:23))
view(by_date)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

# 1) Aggregate across all sites to date x hour
agg_all <- combined_with_weather %>%
  mutate(
    date = as.Date(date),
    hour = hour(datetime_rounded)
  ) %>%
  group_by(date, hour) %>%
  summarise(
    total_abundance = sum(total_abundance, na.rm = TRUE),
    air_temp  = mean(air_temp,  na.rm = TRUE),
    humidity  = mean(humidity,  na.rm = TRUE),
    solar     = mean(solar,     na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(hour = factor(hour, levels = 0:23))

# 2) Scale weather lines to overlay on the abundance axis
max_abund <- max(agg_all$total_abundance, na.rm = TRUE)

weather_long_all <- agg_all %>%
  dplyr::select(date, hour, air_temp, humidity, solar) %>%
  tidyr::pivot_longer(cols = c(air_temp, humidity, solar),
                      names_to = "variable", values_to = "value") %>%
  group_by(variable) %>%
  mutate(
    v_min = min(value, na.rm = TRUE),
    v_max = max(value, na.rm = TRUE),
    v_scaled01 = ifelse(v_max > v_min, (value - v_min) / (v_max - v_min), 0)
  ) %>%
  ungroup() %>%
  mutate(y_overlay = v_scaled01 * max_abund * 0.95)

# 3) Plot with smoothed weather overlays
ggplot() +
  geom_col(
    data = agg_all,
    aes(x = date, y = total_abundance,fill = hour),
    position = position_dodge(width = 0.4),
    width = 0.4) +
  geom_smooth(
    data = weather_long_all,
    aes(x = date, y = y_overlay, color = variable),
    se = FALSE,
    method = "loess",
    span = 0.3,
    linewidth = 0.9
  )
  labs(
    x = "Date",
    y = "Total abundance (all sites summed)",
    title = "Daily abundance by hour with smoothed weather overlays (all sites combined)",
    subtitle = "Weather lines are scaled within variable to the global max abundance"
  ) +
  scale_x_date(date_breaks = "7 days", date_labels = "%b %d") +
  guides(fill = guide_legend(title = "Hour"), color = guide_legend(title = "Weather")) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )



#### New Weather Graph 2 ####

#### Zachary Weather Graph ####
  # ONE WEEK: hourly insect bars + raw weather lines (no binning, no smoothing)
  # Weather is scaled per day to the insect axis. All sites combined.
  # Adds a vertical line at local noon for each day and removes day shading.
  
  library(tidyverse)
  library(lubridate)
  library(scales)
  
  day_start <- 7
  day_end   <- 19
  
  # Pick any date inside the target week
  week_date  <- as.Date("2025-08-12")   # change as needed
  week_start <- floor_date(week_date, "week", week_start = 1)
  week_end   <- week_start + days(6)
  
  # ============================================
  # Hourly insect bars + weather lines (week)
  # Weather minutes interpolated on a single-week grid,
  # then scaled PER DAY to the insect axis.
  # --------------------------------------------
  # Assumes you already have:
  #   combined_all_sites : data.frame with a POSIXct 'datetime' and insect columns
  #   weather_data       : data.frame with a POSIXct 'datetime' and columns
  #                        air_temp, humidity, solar (numeric/coercible)
  # ============================================
  
  suppressPackageStartupMessages({
    library(tidyverse)
    library(lubridate)
    library(scales)
    library(zoo)
    library(purrr)
  })
  
  # ----------------- params -------------------
  day_start <- 0                         # start hour (inclusive)
  day_end   <- 24                        # end hour (exclusive)
  week_date  <- as.Date("2025-07-14")    # any date inside the target ISO week
  week_start <- floor_date(week_date, "week", week_start = 1) # Monday
  week_end   <- week_start + days(6)
  
  # ----------------- insect counts -----------
  possible_insect_cols <- c("total_abundance","CountOfInsect","insect_count","Count")
  have_insect <- intersect(possible_insect_cols, names(combined_all_sites))
  
  if (length(have_insect) == 1) {
    combined_counts <- combined_all_sites %>%
      mutate(insect_raw = .data[[have_insect]])
  } else {
    exclude_cols <- c("source_file","motionEvent","filename","site","date","time_str",
                      "hour","minute","second","datetime")
    num_cols  <- names(combined_all_sites)[vapply(combined_all_sites, is.numeric, logical(1))]
    taxa_cols <- setdiff(num_cols, intersect(num_cols, exclude_cols))
    stopifnot(length(taxa_cols) > 0)
    combined_counts <- combined_all_sites %>%
      mutate(insect_raw = rowSums(across(all_of(taxa_cols)), na.rm = TRUE))
  }
  
  counts_hr_raw <- combined_counts %>%
    mutate(hour_bin = floor_date(datetime, "hour")) %>%
    group_by(hour_bin) %>%
    summarise(insect_count = sum(insect_raw, na.rm = TRUE), .groups = "drop")
  
  grid_hours <- tibble(
    hour_bin = seq(as_datetime(week_start) + hours(day_start),
                   as_datetime(week_end)   + hours(day_end),
                   by = "1 hour")
  ) %>%
    filter(hour(hour_bin) >= day_start, hour(hour_bin) < day_end)
  
  counts_hr <- grid_hours %>%
    left_join(counts_hr_raw, by = "hour_bin") %>%
    mutate(insect_count = replace_na(insect_count, 0))
  
  # ----------------- weather (continuous week grid + interpolation) -----------
  wx_raw <- weather_data %>%
    filter(datetime >= as_datetime(week_start),
           datetime <  as_datetime(week_end) + days(1)) %>%
    transmute(
      datetime = as_datetime(datetime),
      temp     = readr::parse_number(as.character(air_temp)),
      humidity = readr::parse_number(as.character(humidity)),
      solar    = readr::parse_number(as.character(solar))
    ) %>%
    arrange(datetime)
  
  tz_str <- tz(wx_raw$datetime[1]); if (is.na(tz_str) || tz_str == "") tz_str <- "UTC"
  
  # One continuous minute grid from 00:00 Mon -> 00:00 next Mon (includes 24:00 of Sun)
  grid_all <- tibble(
    datetime = seq(as.POSIXct(week_start, tz = tz_str),
                   as.POSIXct(week_end + days(1), tz = tz_str),
                   by = "1 min")
  )
  
  # Collapse raw to unique minutes (if multiple per minute, average)
  wx_min <- wx_raw %>%
    mutate(datetime = floor_date(datetime, "minute")) %>%
    group_by(datetime) %>%
    summarise(
      temp     = mean(temp, na.rm = TRUE),
      humidity = mean(humidity, na.rm = TRUE),
      solar    = mean(solar, na.rm = TRUE),
      .groups  = "drop"
    )
  
  # Interpolation helper (rule=2 extrapolates edges; tweak max_gap_minutes if you want breaks)
  interp <- function(x, tnum, max_gap_minutes = Inf) {
    mg <- if (is.finite(max_gap_minutes)) as.integer(max_gap_minutes) else .Machine$integer.max
    zoo::na.approx(x, x = tnum, na.rm = FALSE, rule = 2, maxgap = mg)
  }
  
  wx_filled <- grid_all %>%
    left_join(wx_min, by = "datetime") %>%
    arrange(datetime) %>%
    mutate(
      tnum     = as.numeric(datetime),
      temp     = interp(temp,     tnum, max_gap_minutes = Inf),  # set to e.g. 120 to cap bridging
      humidity = interp(humidity, tnum, max_gap_minutes = Inf),
      solar    = interp(solar,    tnum, max_gap_minutes = Inf)
    ) %>%
    mutate(day = as_date(datetime)) %>%
    select(-tnum)
  
  # ----------------- scale weather per day to insect axis ----------------------
  ymax <- max(counts_hr$insect_count, na.rm = TRUE); if (!is.finite(ymax) || ymax == 0) ymax <- 1
  # set different “heights” for each series
  amp <- c(temp = 0.35, humidity = 0.25, solar = 0.20)
  
  per_day_scale <- function(x, target) {
    lo <- suppressWarnings(min(x, na.rm = TRUE))
    hi <- suppressWarnings(max(x, na.rm = TRUE))
    if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(rep(target * 0.5, length(x)))
    target * (x - lo) / (hi - lo)
  }
  
  wx_scaled <- wx_filled %>%
    group_by(day) %>%
    mutate(
      temp_s  = per_day_scale(temp,     ymax * amp["temp"]),
      hum_s   = per_day_scale(humidity, ymax * amp["humidity"]),
      solar_s = per_day_scale(solar,    ymax * amp["solar"])
    ) %>%
    ungroup()
  
  wx_long <- wx_scaled %>%
    select(datetime, day, temp_s, hum_s, solar_s) %>%
    pivot_longer(-c(datetime, day), names_to = "series", values_to = "y") %>%
    mutate(series = recode(series,
                           temp_s  = "Temperature",
                           hum_s   = "Humidity",
                           solar_s = "Solar")) %>%
    arrange(series, datetime) %>%
    filter(is.finite(y))
  
  # ----------------- day labels and noon lines -------------------------------
  days_seq <- seq.Date(week_start, week_end, by = "day")
  days_tbl <- tibble(day = days_seq) %>%
    mutate(label_x = as_datetime(day) + hours(12),
           label   = format(day, "%m-%d"))
  noon_df  <- days_tbl %>% transmute(noon = as_datetime(day) + hours(12))
  
  # ----------------- colors ---------------------------------------------------
  bar_col    <- rgb(211,211,212, maxColorValue = 255)
  temp_col   <- rgb(221,110, 96, maxColorValue = 255)   # red
  hum_col    <- rgb(153,120,190, maxColorValue = 255)   # purple
  solar_col  <- rgb(231,206,143, maxColorValue = 255)   # yellow
  pal <- c("Temperature" = temp_col, "Humidity" = hum_col, "Solar" = solar_col)
  
  # ----------------- plot -----------------------------------------------------
  # ---------- Updated plot: darker abundance bars ----------
  ggplot() +
    geom_vline(data = noon_df,
               aes(xintercept = as.numeric(noon)),
               color = "grey40", linewidth = 0.4) +     # slightly darker noon lines
    geom_col(
      data = counts_hr,
      aes(x = hour_bin, y = insect_count),
      fill = rgb(130,130,135, maxColorValue = 255),     # darker grey fill
      alpha = 0.45,                                     # less transparency (was 0.35)
      width = 3600, colour = NA
    ) +
    geom_text(
      data = days_tbl,
      aes(x = label_x, y = -0.06 * ymax, label = label),
      size = 3, vjust = 1
    ) +
    coord_cartesian(ylim = c(-0.08 * ymax, 1.05 * ymax), clip = "off") +
    scale_x_datetime(expand = expansion(mult = c(0, 0))) +
    scale_color_manual(values = pal, name = "Weather") +
    labs(
      x = NULL, y = "Insect Count",
      title = paste("Hourly insect counts with weather | Week of", format(week_start, "%Y-%m-%d")),
      subtitle = "Full day 00:00 to 24:00. Insect hours filled to zero. Weather lines interpolated on a single-week grid and scaled per day.",
      caption  = "Weather scaled per day to insect axis"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      plot.margin = margin(10, 20, 35, 10),
      legend.position = "top",
      legend.title = element_text(size = 10),
      legend.text  = element_text(size = 9)
    ) +
    # group ONLY by series to avoid breaks at midnight
    geom_path(
      data = wx_long,
      aes(x = datetime, y = y, color = series, group = series),
      linewidth = 0.9,
      lineend = "round",
      linejoin = "round"
    )
  
#### Bunch Weather Graph with extended days ####
  
  suppressPackageStartupMessages({
    library(tidyverse)
    library(lubridate)
    library(zoo)
    library(scales)
    library(purrr)
    # readr is pulled in by tidyverse, but we qualify it below for safety
  })
  
  # ----------------- window -----------------
  day_start  <- 0
  day_end    <- 24
  span_start <- as.Date("2025-07-08")
  span_days  <- 58
  span_end   <- span_start + days(span_days - 1)
  
  # ----------------- insect counts -----------------
  stopifnot(exists("combined_all_sites"), "datetime" %in% names(combined_all_sites))
  
  possible_insect_cols <- c("total_abundance","CountOfInsect","insect_count","Count")
  have_insect <- intersect(possible_insect_cols, names(combined_all_sites))
  
  if (length(have_insect) == 1) {
    combined_counts <- combined_all_sites %>%
      dplyr::mutate(insect_raw = .data[[have_insect]])
  } else {
    exclude_cols <- c("source_file","motionEvent","filename","site","date","time_str",
                      "hour","minute","second","datetime")
    num_cols  <- names(combined_all_sites)[vapply(combined_all_sites, is.numeric, logical(1))]
    taxa_cols <- setdiff(num_cols, intersect(num_cols, exclude_cols))
    stopifnot(length(taxa_cols) > 0)
    combined_counts <- combined_all_sites %>%
      dplyr::mutate(insect_raw = rowSums(dplyr::across(dplyr::all_of(taxa_cols)), na.rm = TRUE))
  }
  
  counts_hr_raw <- combined_counts %>%
    dplyr::filter(!(site == "Rock Springs A" & lubridate::as_date(datetime) == lubridate::ymd("2025-08-16"))) %>%
    dplyr::mutate(hour_bin = lubridate::floor_date(datetime, "hour")) %>%
    dplyr::group_by(hour_bin) %>%
    dplyr::summarise(insect_count = sum(insect_raw, na.rm = TRUE), .groups = "drop")
  
  
  grid_hours <- tibble(
    hour_bin = seq(
      as_datetime(span_start) + hours(day_start),
      as_datetime(span_end)   + days(1) + hours(0),  # include last day to 24:00
      by = "1 hour"
    )
  ) %>%
    dplyr::filter(lubridate::hour(hour_bin) >= day_start, lubridate::hour(hour_bin) < day_end)
  
  counts_hr <- grid_hours %>%
    dplyr::left_join(counts_hr_raw, by = "hour_bin") %>%
    dplyr::mutate(insect_count = replace_na(insect_count, 0))
  
  # ----------------- weather (continuous span grid + interpolation) -----------------
  stopifnot(exists("weather_data"))
  
  wx_raw <- weather_data %>%
    dplyr::filter(
      datetime >= as_datetime(span_start),
      datetime <  as_datetime(span_end) + days(1)
    ) %>%
    dplyr::transmute(
      datetime = as_datetime(datetime),
      temp     = readr::parse_number(as.character(air_temp)),
      humidity = readr::parse_number(as.character(humidity)),
      solar    = readr::parse_number(as.character(solar))
    ) %>%
    dplyr::arrange(datetime)
  
  stopifnot(nrow(wx_raw) > 0)
  tz_str <- lubridate::tz(wx_raw$datetime[1]); if (is.na(tz_str) || tz_str == "") tz_str <- "UTC"
  
  # minute grid: start 00:00 on span_start to 00:00 after span_end
  grid_all <- tibble(
    datetime = seq(
      as.POSIXct(span_start, tz = tz_str),
      as.POSIXct(span_end + days(1), tz = tz_str),
      by = "1 min"
    )
  )
  
  wx_min <- wx_raw %>%
    dplyr::mutate(datetime = lubridate::floor_date(datetime, "minute")) %>%
    dplyr::group_by(datetime) %>%
    dplyr::summarise(
      temp     = mean(temp, na.rm = TRUE),
      humidity = mean(humidity, na.rm = TRUE),
      solar    = mean(solar, na.rm = TRUE),
      .groups  = "drop"
    )
  
  interp <- function(x, tnum, max_gap_minutes = Inf) {
    mg <- if (is.finite(max_gap_minutes)) as.integer(max_gap_minutes) else .Machine$integer.max
    zoo::na.approx(x, x = tnum, na.rm = FALSE, rule = 2, maxgap = mg)
  }
  
  wx_filled <- grid_all %>%
    dplyr::left_join(wx_min, by = "datetime") %>%
    dplyr::arrange(datetime) %>%
    dplyr::mutate(
      tnum     = as.numeric(datetime),
      temp     = interp(temp,     tnum, max_gap_minutes = Inf),
      humidity = interp(humidity, tnum, max_gap_minutes = Inf),
      solar    = interp(solar,    tnum, max_gap_minutes = Inf),
      day      = as_date(datetime)
    ) %>%
    dplyr::select(-tnum)
  

  
  # ----------------- scale weather per day to insect axis -----------------
  ymax <- max(counts_hr$insect_count, na.rm = TRUE); if (!is.finite(ymax) || ymax == 0) ymax <- 1
  
  # per-series dampening
  amp <- c(temp = 0.20, humidity = 0.15, solar = 0.15)
  
  per_day_scale <- function(x, target) {
    lo <- suppressWarnings(min(x, na.rm = TRUE))
    hi <- suppressWarnings(max(x, na.rm = TRUE))
    if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(rep(0, length(x)))
    target * (x - lo) / (hi - lo)
  }
  
  wx_scaled <- wx_filled %>%
    dplyr::group_by(day) %>%
    dplyr::mutate(
      temp_s  = per_day_scale(temp,     ymax * amp["temp"]),
      hum_s   = per_day_scale(humidity, ymax * amp["humidity"]),
      solar_s = per_day_scale(solar,    ymax * amp["solar"])
    ) %>%
    dplyr::ungroup()
  
  wx_long <- wx_scaled %>%
    dplyr::select(datetime, day, temp_s, hum_s, solar_s) %>%
    tidyr::pivot_longer(cols = c(temp_s, hum_s, solar_s),
                        names_to = "series", values_to = "y") %>%
    dplyr::mutate(series = dplyr::recode(series,
                                         temp_s  = "Temperature",
                                         hum_s   = "Humidity",
                                         solar_s = "Solar")) %>%
    dplyr::arrange(series, datetime) %>%
    dplyr::filter(is.finite(y))
  
  # ----------------- day labels & noon lines -----------------
  days_seq <- seq.Date(span_start, span_end, by = "day")
  days_tbl <- tibble(day = days_seq) %>%
    dplyr::mutate(
      label_x = as_datetime(day) + hours(12),
      label   = format(day, "%m-%d")
    )
  noon_df  <- days_tbl %>% dplyr::transmute(noon = as_datetime(day) + hours(12))
  
  # Optional: thin labels to every 2nd day
  label_every <- 2
  days_tbl_lab <- days_tbl %>% dplyr::filter(dplyr::row_number() %% label_every == 1)
  
  # ----------------- colors -----------------
  bar_col    <- rgb(130,130,135, maxColorValue = 255)
  temp_col   <- rgb(221,110, 96, maxColorValue = 255)
  hum_col    <- rgb(153,120,190, maxColorValue = 255)
  solar_col  <- rgb(231,206,143, maxColorValue = 255)
  pal <- c("Temperature" = temp_col, "Humidity" = hum_col, "Solar" = solar_col)
  
  # ----------------- plot -----------------
  library(ggbreak)
  
  p <- ggplot() +
    geom_vline(data = noon_df, aes(xintercept = as.numeric(noon)),
               color = "grey40", linewidth = 0.4) +
    geom_col(data = counts_hr, aes(x = as.numeric(hour_bin), y = insect_count),
             fill = bar_col, alpha = 0.45, width = 3600, colour = NA) +
    geom_text(data = days_tbl_lab,
              aes(x = as.numeric(label_x), y = -0.06 * ymax, label = label),
              size = 5, vjust = 1) +
    geom_path(data = wx_long,
              aes(x = as.numeric(datetime), y = y, color = series, group = series),
              linewidth = 0.9, lineend = "round", linejoin = "round") +
    scale_x_continuous(
      expand = expansion(mult = c(0, 0)),
      breaks = as.numeric(seq(span_start, span_end, by = "2 days")),
      labels = function(x) format(as.POSIXct(x, origin = "1970-01-01"), "%m-%d")
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.08)),
      breaks = c(0, 2.5, 5.0, 7.5, 10, 20, 25),
      labels = c("0", "2.5", "5.0", "7.5", "10", "20", "25")
    ) +
    scale_y_break(c(10, 20), space = 0.02, scales = c(0.15, 1)) +
    scale_color_manual(values = pal, name = "Weather (scaled)") +
    labs(
      x = NULL, y = "Insect Count",
      title = paste0("Hourly insect counts with weather | ",
                     format(span_start, "%Y-%m-%d"), " to ", format(span_end, "%Y-%m-%d")),
      subtitle = "Insect abundance binned hourly as grey bars",
      caption  = "Weather scaled per day to insect axis"
    ) +
    theme_minimal(base_size = 18) +
    theme(
      panel.grid.minor   = element_blank(),
      axis.text.x        = element_text(size = 13),
      axis.text.y        = element_text(size = 15),
      axis.text.y.right  = element_blank(),
      axis.ticks.y.right = element_blank(),
      plot.margin        = margin(10, 20, 35, 10),
      legend.position    = "left",
      legend.justification = "center",
      legend.box.margin  = margin(0, 12, 0, 0),
      legend.title       = element_text(size = 16),
      legend.text        = element_text(size = 14),
      legend.key.height  = unit(0.8, "lines"),
      legend.key.width   = unit(1.2, "lines"),
      plot.title         = element_text(size = 20),
      plot.subtitle      = element_text(size = 16),
      plot.caption       = element_text(size = 13),
      axis.title         = element_text(size = 17)
    )
  
  # ggsave("insects_weather_30d.pdf", p,
  #        width = 55, height = 6, units = "in",      # back down to 6
  #        device = cairo_pdf,                          # cairo_pdf handles large plots more reliably
  #        bg = "white", limitsize = FALSE)
  
  pdf("insects_weather_30d.pdf", width = 80, height = 6, onefile = FALSE)
  print(p)
  dev.off()
  
  png("insects_weather_30d.png", width = 60, height = 6, units = "in", res = 400, bg = "white")
  print(p)
  dev.off()
  

#### Bunch Weather Graph — 2-week stacked rows ####
  
  suppressPackageStartupMessages({
    library(tidyverse)
    library(lubridate)
    library(zoo)
    library(patchwork)
    library(cowplot)
  })
  
  # ----------------- window -----------------
  day_start  <- 0
  day_end    <- 24
  span_start <- as.Date("2025-07-08")
  span_days  <- 58
  span_end   <- span_start + days(span_days - 1)
  
  # ----------------- insect counts -----------------
  stopifnot(exists("combined_all_sites"), "datetime" %in% names(combined_all_sites))
  
  possible_insect_cols <- c("total_abundance","CountOfInsect","insect_count","Count")
  have_insect <- intersect(possible_insect_cols, names(combined_all_sites))
  
  if (length(have_insect) == 1) {
    combined_counts <- combined_all_sites %>%
      dplyr::mutate(insect_raw = .data[[have_insect]])
  } else {
    exclude_cols <- c("source_file","motionEvent","filename","site","date","time_str",
                      "hour","minute","second","datetime")
    num_cols  <- names(combined_all_sites)[vapply(combined_all_sites, is.numeric, logical(1))]
    taxa_cols <- setdiff(num_cols, intersect(num_cols, exclude_cols))
    stopifnot(length(taxa_cols) > 0)
    combined_counts <- combined_all_sites %>%
      dplyr::mutate(insect_raw = rowSums(dplyr::across(dplyr::all_of(taxa_cols)), na.rm = TRUE))
  }
  
  counts_hr_raw <- combined_counts %>%
    dplyr::filter(!(site == "Rock Springs A" & lubridate::as_date(datetime) == lubridate::ymd("2025-08-16"))) %>%
    dplyr::mutate(hour_bin = lubridate::floor_date(datetime, "hour")) %>%
    dplyr::group_by(hour_bin) %>%
    dplyr::summarise(insect_count = sum(insect_raw, na.rm = TRUE), .groups = "drop")
  
  grid_hours <- tibble(
    hour_bin = seq(
      as_datetime(span_start) + hours(day_start),
      as_datetime(span_end) + days(1) + hours(0),
      by = "1 hour"
    )
  ) %>%
    dplyr::filter(lubridate::hour(hour_bin) >= day_start,
                  lubridate::hour(hour_bin) < day_end)
  
  counts_hr <- grid_hours %>%
    dplyr::left_join(counts_hr_raw, by = "hour_bin") %>%
    dplyr::mutate(insect_count = replace_na(insect_count, 0))
  
  # ----------------- weather -----------------
  stopifnot(exists("weather_data"))
  
  wx_raw <- weather_data %>%
    dplyr::filter(
      datetime >= as_datetime(span_start),
      datetime <  as_datetime(span_end) + days(1)
    ) %>%
    dplyr::transmute(
      datetime = as_datetime(datetime),
      temp     = readr::parse_number(as.character(air_temp)),
      humidity = readr::parse_number(as.character(humidity)),
      solar    = readr::parse_number(as.character(solar))
    ) %>%
    dplyr::arrange(datetime)
  
  stopifnot(nrow(wx_raw) > 0)
  tz_str <- lubridate::tz(wx_raw$datetime[1])
  if (is.na(tz_str) || tz_str == "") tz_str <- "UTC"
  
  grid_all <- tibble(
    datetime = seq(
      as.POSIXct(span_start, tz = tz_str),
      as.POSIXct(span_end + days(1), tz = tz_str),
      by = "1 min"
    )
  )
  
  wx_min <- wx_raw %>%
    dplyr::mutate(datetime = lubridate::floor_date(datetime, "minute")) %>%
    dplyr::group_by(datetime) %>%
    dplyr::summarise(
      temp     = mean(temp,     na.rm = TRUE),
      humidity = mean(humidity, na.rm = TRUE),
      solar    = mean(solar,    na.rm = TRUE),
      .groups  = "drop"
    )
  
  interp <- function(x, tnum, max_gap_minutes = Inf) {
    mg <- if (is.finite(max_gap_minutes)) as.integer(max_gap_minutes) else .Machine$integer.max
    zoo::na.approx(x, x = tnum, na.rm = FALSE, rule = 2, maxgap = mg)
  }
  
  wx_filled <- grid_all %>%
    dplyr::left_join(wx_min, by = "datetime") %>%
    dplyr::arrange(datetime) %>%
    dplyr::mutate(
      tnum     = as.numeric(datetime),
      temp     = interp(temp,     tnum),
      humidity = interp(humidity, tnum),
      solar    = interp(solar,    tnum),
      day      = as_date(datetime)
    ) %>%
    dplyr::select(-tnum)
  
  # ----------------- global ymax + scaling -----------------
  ymax <- max(counts_hr$insect_count, na.rm = TRUE)
  if (!is.finite(ymax) || ymax == 0) ymax <- 1
  
  amp <- c(temp = 0.20, humidity = 0.15, solar = 0.15)
  
  per_day_scale <- function(x, target) {
    lo <- suppressWarnings(min(x, na.rm = TRUE))
    hi <- suppressWarnings(max(x, na.rm = TRUE))
    if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(rep(0, length(x)))
    target * (x - lo) / (hi - lo)
  }
  
  wx_scaled <- wx_filled %>%
    dplyr::group_by(day) %>%
    dplyr::mutate(
      temp_s  = per_day_scale(temp,     ymax * amp["temp"]),
      hum_s   = per_day_scale(humidity, ymax * amp["humidity"]),
      solar_s = per_day_scale(solar,    ymax * amp["solar"])
    ) %>%
    dplyr::ungroup()
  
  wx_long <- wx_scaled %>%
    dplyr::select(datetime, day, temp_s, hum_s, solar_s) %>%
    tidyr::pivot_longer(cols = c(temp_s, hum_s, solar_s),
                        names_to = "series", values_to = "y") %>%
    dplyr::mutate(series = dplyr::recode(series,
                                         temp_s  = "Temperature",
                                         hum_s   = "Humidity",
                                         solar_s = "Solar")) %>%
    dplyr::arrange(series, datetime) %>%
    dplyr::filter(is.finite(y))
  
  # ----------------- colors -----------------
  bar_col   <- rgb(130, 130, 135, maxColorValue = 255)
  temp_col  <- rgb(221, 110,  96, maxColorValue = 255)
  hum_col   <- rgb(153, 120, 190, maxColorValue = 255)
  solar_col <- rgb(231, 206, 143, maxColorValue = 255)
  pal <- c("Temperature" = temp_col, "Humidity" = hum_col, "Solar" = solar_col)
  
  # ----------------- chunk definitions -----------------
  chunk_starts <- span_start + days(c(0, 14, 28, 43))
  chunk_ends   <- c(chunk_starts[-1] - days(1), span_end)
  
  # ----------------- row-building function -----------------
  make_row <- function(chunk_s, chunk_e) {
    
    ch_counts <- counts_hr %>%
      dplyr::filter(as_date(hour_bin) >= chunk_s,
                    as_date(hour_bin) <= chunk_e)
    
    ch_wx <- wx_long %>%
      dplyr::filter(as_date(datetime) >= chunk_s,
                    as_date(datetime) <= chunk_e)
    
    days_seq <- seq.Date(chunk_s, chunk_e, by = "day")
    days_tbl <- tibble(day = days_seq) %>%
      dplyr::mutate(
        label_x = as_datetime(day) + hours(12),
        label   = format(day, "%m-%d")
      )
    noon_df <- days_tbl %>%
      dplyr::transmute(noon = as_datetime(day) + hours(12))
    
    ggplot() +
      geom_vline(data = noon_df,
                 aes(xintercept = as.numeric(noon)),
                 color = "grey40", linewidth = 0.35) +
      geom_col(data = ch_counts,
               aes(x = as.numeric(hour_bin), y = insect_count),
               fill = bar_col, alpha = 0.45, width = 3600, colour = NA) +
      geom_text(data = days_tbl,
                aes(x = as.numeric(label_x), y = -0.12 * ymax, label = label),
                size = 3.2, vjust = 1) +
      geom_path(data = ch_wx,
                aes(x = as.numeric(datetime), y = y,
                    color = series, group = series),
                linewidth = 0.8, lineend = "round", linejoin = "round") +
      scale_x_continuous(
        expand = expansion(mult = c(0.005, 0.005)),
        limits = c(as.numeric(as_datetime(chunk_s)),
                   as.numeric(as_datetime(chunk_e + days(1)))),
        breaks = as.numeric(as_datetime(days_seq)),
        labels = NULL
      ) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.08)),
        limits = c(-0.18 * ymax, ymax * 1.08),   # more negative headroom for labels
        breaks = pretty(c(0, ymax), n = 5),
        labels = function(x) ifelse(x < 0, "", x)  # suppress negative tick labels
      ) +
      scale_color_manual(values = pal, name = "Weather\n(scaled)") +
      labs(x = NULL, y = "Insect Count") +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text.x        = element_blank(),
        axis.ticks.x       = element_blank(),
        axis.text.y        = element_text(size = 10),
        axis.title.y       = element_text(size = 11),
        plot.margin        = margin(4, 8, 4, 4),  # tight — date labels live in plot area
        legend.position    = "none"
      )
  }
  
  # ----------------- build all rows -----------------
  rows <- purrr::map2(chunk_starts, chunk_ends, make_row)
  
  # ----------------- extract legend from a dummy plot -----------------
  legend_source <- ggplot(
    data = data.frame(series = names(pal), x = 1, y = 1),
    aes(x = x, y = y, color = series)
  ) +
    geom_line(linewidth = 1.2) +
    scale_color_manual(
      values = pal,
      name   = "Weather\n(scaled)",
      guide  = guide_legend(
        override.aes = list(linewidth = 2),
        keyheight    = unit(1.4, "lines"),
        keywidth     = unit(1.8, "lines")
      )
    ) +
    theme_minimal() +
    theme(
      legend.position = "right",
      legend.title    = element_text(size = 12, face = "bold"),
      legend.text     = element_text(size = 11),
      legend.margin   = margin(0, 0, 0, 0)
    )
  
  legend_grob <- cowplot::get_legend(legend_source)
  
  # ----------------- stack rows with patchwork -----------------
  stacked <- patchwork::wrap_plots(rows, ncol = 1) +
    patchwork::plot_annotation(
      title    = paste0("Hourly insect counts with weather  |  ",
                        format(span_start, "%Y-%m-%d"), " to ",
                        format(span_end, "%Y-%m-%d")),
      subtitle = "Grey bars = hourly insect abundance; coloured lines = daily-scaled weather",
      caption  = "Noon marked by vertical lines; weather scaled per-day to insect axis",
      theme    = theme(
        plot.title    = element_text(size = 15, face = "bold"),
        plot.subtitle = element_text(size = 11),
        plot.caption  = element_text(size = 9)
      )
    )
  
  # ----------------- combine legend + stacked panels -----------------
  final <- cowplot::plot_grid(
    stacked,
    legend_grob,
    ncol       = 2,
    rel_widths = c(0.88, 0.12)   # legend on right, given ample space
  )
  
  # ----------------- save -----------------
  ggsave("insects_weather_stacked.pdf", final,
         width = 9, height = 11, units = "in", bg = "white")
  
  ggsave("insects_weather_stacked.png", final,
         width = 9, height = 11, units = "in", dpi = 300, bg = "white")
  #### Bunch Weather and Order Graph ####
  # --- Libraries ---
  library(tidyverse)
  library(lubridate)
  library(patchwork)
  library(scales)
  library(rlang)
  library(zoo)
  library(purrr)
  
  # --- Parameters ---
  week_start <- ymd_hms("2025-07-24 00:00:00")
  week_end   <- week_start + days(7)
  bar_width_sec <- 0.7 * 3600
  bar_half_sec  <- bar_width_sec / 2
  
  taxa_cols_wanted <- c("Diptera","Hymenoptera","Lepidoptera","Coleoptera")
  taxa_pal <- c(Diptera="#3B82F6", Hymenoptera="#EF4444",
                Lepidoptera="#22C55E", Coleoptera="#E879F9")
  
  # --- Helpers ---
  dt_coalesce <- function(df) {
    cands <- intersect(names(df), c("datetime","datetime_rounded","datetime.x","datetime.y"))
    if (length(cands) == 0) stop("No datetime column found.")
    mutate(df, datetime_any = coalesce(!!!syms(cands)))
  }
  
  hours_grid <- tibble(datetime = seq(week_start, week_end - hours(1), by = "1 hour"))
  
  # ===================== Insects (all sites) =====================
  taxa_cols <- intersect(taxa_cols_wanted, names(combined_all_sites))
  
  counts_all <- combined_all_sites %>%
    dt_coalesce() %>%
    filter(!is.na(datetime_any)) %>%
    mutate(datetime = floor_date(datetime_any, "hour")) %>%
    group_by(datetime) %>%
    summarise(across(all_of(taxa_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    right_join(hours_grid, by = "datetime") %>%
    arrange(datetime) %>%
    mutate(across(all_of(taxa_cols), ~ replace_na(.x, 0L))) %>%
    filter(datetime >= week_start, datetime < week_end)
  
  hour_totals <- counts_all %>%
    transmute(datetime, total = rowSums(across(all_of(taxa_cols)), na.rm = TRUE))
  
  counts_long <- counts_all %>%
    pivot_longer(all_of(taxa_cols), names_to = "taxon", values_to = "count") %>%
    mutate(taxon = factor(taxon, levels = taxa_cols_wanted[taxa_cols_wanted %in% taxa_cols]))
  
  ymax_counts <- max(hour_totals$total, na.rm = TRUE)
  if (!is.finite(ymax_counts) || ymax_counts < 1) ymax_counts <- 1
  
  # ===================== Grey rectangles for gaps (never touch bars or edges) =====================
  r <- rle(hour_totals$total == 0)
  ends   <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  runs <- tibble(start_idx = starts, end_idx = ends, is_zero = r$values)
  
  n_rows <- nrow(hour_totals)
  gap_sec <- 600          # buffer from bars
  edge_pad_sec <- 600     # buffer from plot edges
  
  runs_checked <- runs %>%
    mutate(
      has_left  = start_idx > 1,
      has_right = end_idx   < n_rows,
      left_idx  = if_else(has_left,  start_idx - 1L, 1L),
      right_idx = if_else(has_right, end_idx + 1L, n_rows),
      left_val  = if_else(has_left,  hour_totals$total[left_idx],  NA_real_),
      right_val = if_else(has_right, hour_totals$total[right_idx], NA_real_),
      left_nonzero  = has_left  & replace_na(left_val  > 0, FALSE),
      right_nonzero = has_right & replace_na(right_val > 0, FALSE)
    )
  
  internal <- runs_checked %>%
    filter(is_zero & left_nonzero & right_nonzero) %>%
    transmute(
      prev_center = hour_totals$datetime[start_idx - 1L],
      next_center = hour_totals$datetime[end_idx + 1L],
      xmin = prev_center + seconds(bar_half_sec + gap_sec),
      xmax = next_center - seconds(bar_half_sec + gap_sec)
    )
  
  nz_idx <- which(hour_totals$total > 0)
  first_nz <- if (length(nz_idx)) nz_idx[1] else NA_integer_
  leading <- if (!is.na(first_nz) && first_nz > 1) {
    tibble(
      xmin = week_start + seconds(edge_pad_sec),
      xmax = hour_totals$datetime[first_nz] - seconds(bar_half_sec + gap_sec)
    )
  } else tibble(xmin = as.POSIXct(character()), xmax = as.POSIXct(character()))
  
  last_nz <- if (length(nz_idx)) tail(nz_idx, 1) else NA_integer_
  trailing <- if (!is.na(last_nz) && last_nz < n_rows) {
    tibble(
      xmin = hour_totals$datetime[last_nz] + seconds(bar_half_sec + gap_sec),
      xmax = week_end - seconds(edge_pad_sec)
    )
  } else tibble(xmin = as.POSIXct(character()), xmax = as.POSIXct(character()))
  
  gaps_df <- bind_rows(internal, leading, trailing) %>%
    filter(xmax > xmin) %>%
    mutate(ymin = 0, ymax = 0.10 * ymax_counts)
  
  # ===================== Weather (raw points only, no interpolation, no grid join) =====================
  wx_all <- combined_with_weather %>%
    dt_coalesce() %>%
    filter(!is.na(datetime_any)) %>%
    mutate(datetime = floor_date(datetime_any, "hour")) %>%
    filter(datetime >= week_start, datetime < week_end) %>%
    group_by(datetime) %>%
    summarise(
      air_temp = mean(air_temp, na.rm = TRUE),
      solar    = mean(solar,    na.rm = TRUE),
      humidity = mean(humidity, na.rm = TRUE),
      .groups  = "drop"
    ) %>%
    arrange(datetime)
  
  max_temp <- max(wx_all$air_temp, na.rm = TRUE); if (!is.finite(max_temp)) max_temp <- 1
  smax <- max(wx_all$solar, na.rm = TRUE); solar_scale <- if (is.finite(smax) && smax > 0) max_temp / smax else 1
  hmax <- max(wx_all$humidity, na.rm = TRUE); hum_scale <- if (is.finite(hmax) && hmax > 0) max_temp / hmax else 1
  
  wx_plot <- wx_all %>%
    mutate(
      solar_plot = solar * solar_scale,
      hum_plot   = humidity * hum_scale
    )
  
  # ===================== Plots =====================
  p_top <- ggplot() +
    geom_rect(
      data = gaps_df,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      fill = "grey70", alpha = 0.45, inherit.aes = FALSE
    ) +
    geom_col(
      data = counts_long,
      aes(x = datetime, y = count, fill = taxon),
      width = bar_width_sec, color = NA
    ) +
    scale_fill_manual(values = taxa_pal, breaks = names(taxa_pal), name = NULL) +
    coord_cartesian(ylim = c(0, ymax_counts * 1.05), xlim = c(week_start, week_end), clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.03))) +
    scale_x_datetime(NULL, breaks = pretty_breaks(n = 14), date_labels = "%b %d\n%H:%M",
                     expand = expansion(mult = c(0, 0.02))) +   # small right padding
    labs(
      title = paste0("All sites combined  |  Week starting ", format(week_start, "%Y-%m-%d")),
      y = "Insect Number"
    ) +
    theme_minimal(base_size = 27) +
    theme(
      legend.position  = "left",
      panel.grid.minor = element_blank(),
      plot.title       = element_text(face = "bold", size = 30),
      axis.title       = element_text(size = 27),
      axis.text        = element_text(size = 24),
      legend.title     = element_text(size = 27),
      legend.text      = element_text(size = 24),
      plot.margin      = margin(10, 60, 10, 10)   # large right margin
    )
  
  p_bottom <- ggplot(wx_plot, aes(x = datetime)) +
    geom_line(aes(y = air_temp,   color = "Temperature (°F)"), linewidth = 0.9,  na.rm = TRUE) +
    geom_line(aes(y = solar_plot, color = "Solar (scaled)"),   linewidth = 0.85, na.rm = TRUE) +
    geom_line(aes(y = hum_plot,   color = "Humidity (scaled)"),linewidth = 0.85, na.rm = TRUE) +
    scale_color_manual(
      values = c("Temperature (°F)"  = "#DC2626",
                 "Solar (scaled)"    = "#EAB308",
                 "Humidity (scaled)" = "#22D3EE"),
      name = NULL
    ) +
    scale_y_continuous(name = "Weather Metrics") +
    coord_cartesian(xlim = c(week_start, week_end)) +
    scale_x_datetime(NULL, breaks = pretty_breaks(n = 14), date_labels = "%b %d\n%H:%M",
                     expand = expansion(mult = c(0, 0.02))) +   # match top panel
    theme_minimal(base_size = 27) +
    theme(
      legend.position  = "left",
      panel.grid.minor = element_blank(),
      axis.title       = element_text(size = 27),
      axis.text        = element_text(size = 24),
      legend.title     = element_text(size = 27),
      legend.text      = element_text(size = 24),
      plot.margin      = margin(10, 60, 10, 10)   # match top panel
    )
  
  final_plot <- p_top / p_bottom + plot_layout(heights = c(2, 1))
  
  png(
    filename = paste0("insect_weather_week_", format(week_start, "%Y-%m-%d"), "_ALL.png"),
    width = 36, height = 10, units = "in", res = 150,
    bg = "white"
  )
  print(final_plot)
  dev.off()
  
#### Rain Days ####
  library(tidyverse)
  library(lubridate)
  
  # Summarize to daily rainfall
  rain_days <- weather_data %>%
    mutate(date = as_date(datetime)) %>%
    group_by(date) %>%
    summarise(total_rain = sum(rain, na.rm = TRUE)) %>%
    ungroup()
  
  # Make a bar chart showing rain days
  ggplot(rain_days, aes(x = date, y = total_rain)) +
    geom_col(fill = "#3B82F6") +
    labs(
      title = "Daily Rainfall",
      x = "Date",
      y = "Total Rainfall (mm)"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  library(tidyverse)
  library(lubridate)
  
  daytime_rain_events <- weather_data %>%
    mutate(
      hour = floor_date(datetime, "hour"),
      hour_num = hour(datetime),
      date = as_date(datetime)
    ) %>%
    filter(date > as_date("2025-07-07"),        # only after July 7 2025
           hour_num >= 7, hour_num <= 19) %>%   # daytime hours
    group_by(date, hour) %>%
    summarise(total_rain = sum(rain, na.rm = TRUE), .groups = "drop") %>%
    filter(total_rain > 0) %>%
    arrange(date, hour)
  
  # Insect orders vs rainfall for two windows:
  #   1) Centered on 2025-07-08 (±1 day)
  #   2) Centered on 2025-08-14 (±1 day)
  
  library(tidyverse)
  library(lubridate)
  library(patchwork)
  library(scales)
  
  # Colors for orders
  taxa_cols_wanted <- c("Diptera","Hymenoptera","Lepidoptera","Coleoptera")
  taxa_pal <- c(Diptera="#3B82F6", Hymenoptera="#EF4444",
                Lepidoptera="#22C55E", Coleoptera="#E879F9")
  
  # Helper to coalesce datetime column name
  dt_coalesce <- function(df) {
    cands <- intersect(names(df), c("datetime","datetime_rounded","datetime.x","datetime.y"))
    if (length(cands) == 0) stop("No datetime column found.")
    mutate(df, datetime_any = coalesce(!!!syms(cands)))
  }
  
  # Build combined_with_weather if missing
  if (!exists("combined_with_weather")) {
    combined_all_sites_rounded <- combined_all_sites %>%
      mutate(datetime_rounded = round_date(datetime, unit = "1 hours"))
    weather_data_rounded <- weather_data %>%
      mutate(datetime_rounded = round_date(datetime, unit = "1 minutes"))
    combined_with_weather <- combined_all_sites_rounded %>%
      left_join(weather_data_rounded, by = "datetime_rounded")
  }
  
  taxa_cols <- intersect(taxa_cols_wanted, names(combined_with_weather))
  
  plot_window <- function(center_date, save_file = NULL) {
    # Window: one full day before and after
    center_dt <- as_datetime(paste0(center_date, " 12:00:00"))
    win_start <- floor_date(center_dt - days(1), "day")
    win_end   <- ceiling_date(center_dt + days(1), "day") - seconds(1)
    
    # Aggregate hourly insect orders
    orders_hour <- combined_with_weather %>%
      dt_coalesce() %>%
      filter(datetime_any >= win_start, datetime_any <= win_end) %>%
      mutate(hour = floor_date(datetime_any, "hour")) %>%
      group_by(hour) %>%
      summarise(across(all_of(taxa_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
      pivot_longer(all_of(taxa_cols), names_to = "order", values_to = "count") %>%
      mutate(order = factor(order, levels = taxa_cols_wanted[taxa_cols_wanted %in% taxa_cols]))
    
    # Aggregate hourly rainfall
    rain_hour <- weather_data %>%
      filter(datetime >= win_start, datetime <= win_end) %>%
      mutate(hour = floor_date(datetime, "hour")) %>%
      group_by(hour) %>%
      summarise(rain = sum(rain, na.rm = TRUE), .groups = "drop")
    
    # Top panel
    p_top <- ggplot(orders_hour, aes(x = hour, y = count, fill = order)) +
      geom_col(width = 3600, color = NA) +
      scale_fill_manual(values = taxa_pal, name = NULL) +
      labs(
        title = paste0("Insect orders and rainfall  |  ", format(win_start, "%Y-%m-%d"),
                       " to ", format(win_end, "%Y-%m-%d")),
        x = NULL, y = "Hourly insect counts (stacked)"
      ) +
      scale_x_datetime(
        breaks = pretty_breaks(n = 12),
        labels = function(x) format(x, "%b %d\n%H:%M"),
        expand = expansion(mult = c(0, 0))
      ) +
      theme_minimal(base_size = 15) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            panel.grid.minor = element_blank())
    
    # Bottom panel
    p_bottom <- ggplot(rain_hour, aes(x = hour, y = rain)) +
      geom_col(fill = "#3B82F6", width = 3600) +
      labs(x = "Time", y = "Hourly rainfall") +
      scale_x_datetime(
        breaks = pretty_breaks(n = 12),
        labels = function(x) format(x, "%b %d\n%H:%M"),
        expand = expansion(mult = c(0, 0))
      ) +
      theme_minimal(base_size = 15) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            panel.grid.minor = element_blank())
    
    out <- p_top / p_bottom + plot_layout(heights = c(2, 1))
    
    if (!is.null(save_file)) {
      ggsave(save_file, out, width = 14, height = 8, dpi = 300, bg = "white")
    }
    out
  }
  
  # Plot for 2025-07-08 ±1 day
  plot_0708 <- plot_window("2025-07-08", save_file = "insect_orders_rain_2025-07-08_pm1d.png")
  print(plot_0708)
  
  # Plot for 2025-08-14 ±1 day
  plot_0814 <- plot_window("2025-08-14", save_file = "insect_orders_rain_2025-08-14_pm1d.png")
  print(plot_0814)
  
  # Plot for 2025-07-16 ±1 day
  plot_0716 <- plot_window("2025-07-16", save_file = "insect_orders_rain_2025-07-16_pm1d.png")
  print(plot_0716)
  
  
#### Temp anomaly ####
  #### Total abundance across all sites - month-mean temperature anomaly (Jul and Aug) 
  # Build hourly totals across all sites, compute anomaly relative to the MONTH mean
  # (not site-centered), fit month-specific GAM smooths, and plot on a linear y-scale.
  
  library(tidyverse)
  library(lubridate)
  library(mgcv)
  
  # 0) Ensure total_abundance exists
  if (!"total_abundance" %in% names(combined_with_weather)) {
    insect_cols <- intersect(
      c("Diptera","Hymenoptera","Lepidoptera","Coleoptera"),
      names(combined_with_weather)
    )
    stopifnot(length(insect_cols) > 0)
    combined_with_weather <- combined_with_weather %>%
      mutate(total_abundance = rowSums(across(all_of(insect_cols)), na.rm = TRUE))
  }
  
  # 1) Hourly totals across ALL sites, and month label
  hourly_all <- combined_with_weather %>%
    mutate(
      date  = as_date(datetime_rounded),
      month = month(date, label = TRUE, abbr = TRUE),
      hour  = floor_date(datetime_rounded, "hour")
    ) %>%
    filter(month %in% c("Jul","Aug")) %>%
    group_by(month, hour) %>%
    summarise(
      insects = sum(total_abundance, na.rm = TRUE),
      temp    = mean(air_temp, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(is.finite(insects), is.finite(temp))
  
  # 2) Month-mean anomaly (single reference per month across all sites)
  ref_month <- hourly_all %>%
    group_by(month) %>%
    summarise(tbar = mean(temp, na.rm = TRUE), .groups = "drop")
  
  hourly_anom <- hourly_all %>%
    left_join(ref_month, by = "month") %>%
    mutate(temp_anom = temp - tbar)
  
  # 3) Trim extreme anomalies within each month to reduce leverage of rare spikes
  trimmed <- hourly_anom %>%
    group_by(month) %>%
    mutate(
      lo = quantile(temp_anom, 0.05, na.rm = TRUE),
      hi = quantile(temp_anom, 0.95, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    filter(temp_anom >= lo, temp_anom <= hi) %>%
    select(-lo, -hi)
  
  # 4) Fit month-specific smooth GAM on all sites combined (linear y-scale)
  trimmed$month <- droplevels(trimmed$month)
  gam_total_month <- gam(
    insects ~ month + s(temp_anom, by = month, k = 5),
    data   = trimmed,
    family = quasipoisson(link = "log"),
    method = "REML",
    select = TRUE
  )
  print(summary(gam_total_month))
  
  # 5) Build prediction ribbons per month
  pred_grid <- trimmed %>%
    group_by(month) %>%
    summarise(
      lo = min(temp_anom, na.rm = TRUE),
      hi = max(temp_anom, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    mutate(temp_seq = list(seq(lo, hi, length.out = 150))) %>%
    unnest(temp_seq) %>%
    transmute(month, temp_anom = temp_seq)
  
  pred_link <- predict(gam_total_month, newdata = pred_grid, type = "link", se.fit = TRUE)
  pred_df <- pred_grid %>%
    mutate(
      fit_link = pred_link$fit,
      se_link  = pred_link$se.fit,
      fit      = exp(fit_link),
      lo       = exp(fit_link - 1.96 * se_link),
      hi       = exp(fit_link + 1.96 * se_link)
    )
  
  # 6) Plot (linear y-scale)
  pal <- c(Jul = "#F97316", Aug = "#10B981")
  
  p_total <- ggplot() +
    geom_point(
      data = trimmed,
      aes(x = temp_anom, y = insects, color = month),
      size = 0.8, alpha = 0.35
    ) +
    geom_ribbon(
      data = pred_df,
      aes(x = temp_anom, ymin = lo, ymax = hi, fill = month),
      alpha = 0.25, color = NA
    ) +
    geom_line(
      data = pred_df,
      aes(x = temp_anom, y = fit, color = month),
      linewidth = 1
    ) +
    facet_wrap(~month, scales = "free_y") +
    scale_color_manual(values = pal, guide = guide_legend(title = "Month")) +
    scale_fill_manual(values = pal, guide = "none") +
    labs(
      title = "Hourly insect counts vs temperature anomaly by month",
      subtitle = "All sites combined. Anomaly is temperature minus the month mean across all sites",
      x = "Temperature anomaly (°C)",
      y = "Insects per hour - total across sites"
    ) +
    theme_minimal(base_size = 14) +
    theme(panel.grid.minor = element_blank())
  print(p_total)
  
  # 7) Quick slope check near zero anomaly per month
  check_df <- tibble(
    month = factor(c("Jul","Aug"), levels = levels(trimmed$month))
  ) %>%
    mutate(
      y_dn = predict(gam_total_month,
                     newdata = data.frame(month = month, temp_anom = -0.5),
                     type = "response"),
      y_up = predict(gam_total_month,
                     newdata = data.frame(month = month, temp_anom =  0.5),
                     type = "response"),
      slope_sign = sign(y_up - y_dn)
    )
  print(check_df)
   
  
#### New GAMs ####
  # Giant panel of GAM effects for all orders, months, and predictors
  # Rows = orders (Diptera, Hymenoptera, Lepidoptera, Coleoptera)
  # Columns = Jul: air, solar, humidity | Aug: air, solar, humidity  (6 columns total)
  # Each panel shows predicted count vs one predictor, holding the other two at their medians
  
  library(tidyverse)
  library(lubridate)
  library(mgcv)
  library(patchwork)
  
  # 1) Target orders
  orders <- c("Diptera","Hymenoptera","Lepidoptera","Coleoptera")
  orders <- intersect(orders, names(combined_with_weather))
  stopifnot(length(orders) > 0)
  
  # 2) Prepare hourly base
  cw_hr <- combined_with_weather %>%
    mutate(
      date  = as_date(datetime_rounded),
      month = month(date, label = TRUE, abbr = TRUE),
      hour  = floor_date(datetime_rounded, "hour")
    ) %>%
    filter(month %in% c("Jul","Aug"))
  
  # 3) Helper: assemble hourly per order per month across all sites
  make_data_order_month <- function(ord, month_lab) {
    cw_hr %>%
      filter(month == month_lab) %>%
      group_by(site, hour) %>%
      summarise(
        resp     = sum(.data[[ord]], na.rm = TRUE),
        air_temp = mean(air_temp, na.rm = TRUE),
        solar    = mean(solar,    na.rm = TRUE),
        humidity = mean(humidity, na.rm = TRUE),
        .groups  = "drop"
      ) %>%
      filter(is.finite(resp), is.finite(air_temp), is.finite(solar), is.finite(humidity)) %>%
      mutate(site = factor(site))
  }
  
  # 4) Fit GAM for a given order and month
  fit_gam_order_month <- function(ord, month_lab) {
    df <- make_data_order_month(ord, month_lab)
    if (nrow(df) < 10) warning(paste("Very few rows for", ord, month_lab))
    gam(
      resp ~ s(air_temp, k = 5) + s(solar, k = 5) + s(humidity, k = 5) + s(site, bs = "re"),
      data   = df,
      family = poisson(link = "log"),
      method = "REML",
      select = TRUE
    )
  }
  
  # 5) Plot a single-variable effect while holding the others at medians
  plot_effect <- function(model_obj, df_ref, var, ord, month_lab) {
    stopifnot(var %in% c("air_temp","solar","humidity"))
    med_air <- median(df_ref$air_temp, na.rm = TRUE)
    med_sol <- median(df_ref$solar,    na.rm = TRUE)
    med_hum <- median(df_ref$humidity, na.rm = TRUE)
    ref_site <- levels(df_ref$site)[1]
    
    grid <- tibble(
      air_temp = if (var == "air_temp") seq(min(df_ref$air_temp, na.rm = TRUE),
                                            max(df_ref$air_temp, na.rm = TRUE), length.out = 140) else med_air,
      solar    = if (var == "solar") seq(min(df_ref$solar, na.rm = TRUE),
                                         max(df_ref$solar, na.rm = TRUE), length.out = 140) else med_sol,
      humidity = if (var == "humidity") seq(min(df_ref$humidity, na.rm = TRUE),
                                            max(df_ref$humidity, na.rm = TRUE), length.out = 140) else med_hum,
      site     = factor(ref_site, levels = levels(df_ref$site))
    )
    
    pr <- predict(model_obj, newdata = grid, type = "link", se.fit = TRUE)
    
    df_plot <- grid %>%
      mutate(
        fit = exp(pr$fit),
        lo  = exp(pr$fit - 1.96 * pr$se.fit),
        hi  = exp(pr$fit + 1.96 * pr$se.fit),
        x   = .data[[var]]
      )
    
    pretty_var <- recode(var,
                         air_temp = "Air temperature",
                         solar = "Solar",
                         humidity = "Humidity")
    
    ggplot(df_plot, aes(x = x, y = fit)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18) +
      geom_line(linewidth = 0.9) +
      labs(
        title = ord,
        subtitle = paste(month_lab, pretty_var),
        x = pretty_var,
        y = "Predicted count"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 12),
        plot.subtitle = element_text(size = 10),
        axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10),
        axis.text = element_text(size = 9)
      )
  }
  
  # 6) Fit models and build all panels
  months_vec <- c("Jul","Aug")
  vars_vec   <- c("air_temp","solar","humidity")
  
  # Store plots in row order by order, and column order by month then variable
  plots_all <- list()
  
  for (ord in orders) {
    # Fit once per month
    df_jul <- make_data_order_month(ord, "Jul")
    df_aug <- make_data_order_month(ord, "Aug")
    mod_jul <- fit_gam_order_month(ord, "Jul")
    mod_aug <- fit_gam_order_month(ord, "Aug")
    
    # Jul: air, solar, humidity
    for (v in vars_vec) {
      plots_all[[length(plots_all) + 1]] <- plot_effect(mod_jul, df_jul, v, ord, "July")
    }
    # Aug: air, solar, humidity
    for (v in vars_vec) {
      plots_all[[length(plots_all) + 1]] <- plot_effect(mod_aug, df_aug, v, ord, "August")
    }
  }
  
  # 7) Combine into a big panel: 4 orders x 6 columns (Jul 3 + Aug 3)
  panel <- wrap_plots(plots_all, ncol = 6, guides = "collect") +
    plot_annotation(
      title = "GAM responses of hourly insect counts by order",
      subtitle = "Columns within month: Air temperature, Solar, Humidity. Left block is July, right block is August. Lines are predicted means with 95% ribbons.",
      theme = theme(
        plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(size = 12)
      )
    )
  
  # 8) Show and save
  print(panel)
  
  ggsave(
    filename = "GAM_panel_orders_JulAug_6cols.png",
    plot = panel,
    width = 24, height = 14, units = "in", dpi = 300, bg = "white"
  )
  
#### Daily averages (weather) and total insects (automatic datetime detection) ####
  
  library(tidyverse)
  library(lubridate)
  
  span_start <- as.Date("2025-07-15")
  span_end   <- as.Date("2025-07-17")
  
  # --- Daily weather means ---
  wx_daily <- weather_data %>%
    mutate(date = as_date(datetime)) %>%
    filter(date >= span_start, date <= span_end) %>%
    group_by(date) %>%
    summarise(
      air_temp_mean = mean(air_temp, na.rm = TRUE),
      humidity_mean = mean(humidity, na.rm = TRUE),
 #     solar_mean    = mean(solar, na.rm = TRUE),
      rain_total    = sum(rain, na.rm = TRUE),
      .groups = "drop"
    )
  
  # --- Detect datetime column in insect dataset ---
  dt_col <- intersect(c("datetime", "datetime_rounded", "datetime.x"), names(combined_all_sites))
  if (length(dt_col) == 0) stop("No datetime column found in combined_all_sites")
  dt_col <- dt_col[1]  # use the first found
  
  # --- Daily insect totals ---
  possible_orders <- c("Diptera","Hymenoptera","Lepidoptera","Coleoptera")
  have_orders <- intersect(possible_orders, names(combined_all_sites))
  
  insects_daily <- combined_all_sites %>%
    mutate(date = as_date(.data[[dt_col]])) %>%
    filter(date >= span_start, date <= span_end) %>%
    mutate(total_insects = rowSums(across(all_of(have_orders)), na.rm = TRUE)) %>%
    group_by(date) %>%
    summarise(total_insects = sum(total_insects, na.rm = TRUE), .groups = "drop")
  
  # --- Merge and show ---
  daily_summary <- wx_daily %>%
    left_join(insects_daily, by = "date") %>%
    arrange(date)
  
  print(daily_summary)
  
#### Temp anomaly (Harner A + Harner C, DAYTIME ONLY 7am–7pm) ####
  # Total hourly abundance across Harner A and Harner C, July–Aug (through Aug 20).
  # Temperature anomaly is relative to the MONTH mean (across the two sites together).
  # Linear y-scale; GAM with month-specific smooths. Temperature is in °F.
  
  suppressPackageStartupMessages({
    library(tidyverse)
    library(lubridate)
    library(mgcv)
  })
  
  # --- Helper to find a datetime column ---
  dt_coalesce <- function(df) {
    cands <- intersect(names(df), c("datetime_rounded","datetime","datetime.x","datetime.y"))
    if (!length(cands)) stop("No datetime-like column found.")
    df %>% mutate(datetime_any = coalesce(!!!rlang::syms(cands)))
  }
  
  # 0) Ensure total_abundance exists (sum of focal orders)
  if (!"total_abundance" %in% names(combined_with_weather)) {
    insect_cols <- intersect(
      c("Diptera","Hymenoptera","Lepidoptera","Coleoptera"),
      names(combined_with_weather)
    )
    stopifnot(length(insect_cols) > 0)
    combined_with_weather <- combined_with_weather %>%
      mutate(total_abundance = rowSums(across(all_of(insect_cols)), na.rm = TRUE))
  }
  
  # 1) Filter: sites Harner A & C, Jul/Aug (<= Aug 20), DAYTIME 7:00–18:59, make hourly data
  hourly_harner <- combined_with_weather %>%
    dt_coalesce() %>%
    mutate(
      datetime = as_datetime(datetime_any),
      date     = as_date(datetime),
      month    = month(date, label = TRUE, abbr = TRUE),
      hour     = floor_date(datetime, "hour"),
      hour_num = hour(datetime)
    ) %>%
    filter(site %in% c("Harner A","Harner C")) %>%
    filter(month %in% c("Jul","Aug")) %>%
    filter(!(month == "Aug" & date > ymd("2025-08-20"))) %>%
    filter(hour_num >= 7 & hour_num < 19) %>%                  # daytime only
    group_by(month, hour) %>%                                  # pool Harner A+C per hour
    summarise(
      insects = sum(total_abundance, na.rm = TRUE),
      temp    = mean(air_temp, na.rm = TRUE),                  # °F in your data
      .groups = "drop"
    ) %>%
    filter(is.finite(insects), is.finite(temp))
  
  # 2) Month-mean anomaly (single reference per month across Harner A+C)
  ref_month <- hourly_harner %>%
    group_by(month) %>%
    summarise(tbar = mean(temp, na.rm = TRUE), .groups = "drop")
  
  hourly_anom <- hourly_harner %>%
    left_join(ref_month, by = "month") %>%
    mutate(temp_anom = temp - tbar)
  
  # 3) Trim extreme anomalies within each month (5th–95th percentiles)
  trimmed <- hourly_anom %>%
    group_by(month) %>%
    mutate(
      lo = quantile(temp_anom, 0.05, na.rm = TRUE),
      hi = quantile(temp_anom, 0.95, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    filter(temp_anom >= lo, temp_anom <= hi) %>%
    select(-lo, -hi)
  
  # 4) Fit month-specific smooths on linear scale (log link on mean; plotted on response)
  trimmed$month <- droplevels(trimmed$month)
  gam_total_month <- gam(
    insects ~ month + s(temp_anom, by = month, k = 5),
    data   = trimmed,
    family = quasipoisson(link = "log"),
    method = "REML",
    select = TRUE
  )
  print(summary(gam_total_month))
  
  # 5) Predictions per month across observed anomaly ranges
  pred_grid <- trimmed %>%
    group_by(month) %>%
    summarise(
      lo = min(temp_anom, na.rm = TRUE),
      hi = max(temp_anom, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    mutate(temp_seq = list(seq(lo, hi, length.out = 150))) %>%
    unnest(temp_seq) %>%
    transmute(month, temp_anom = temp_seq)
  
  pred_link <- predict(gam_total_month, newdata = pred_grid, type = "link", se.fit = TRUE)
  pred_df <- pred_grid %>%
    mutate(
      fit_link = pred_link$fit,
      se_link  = pred_link$se.fit,
      fit      = exp(fit_link),
      lo       = exp(fit_link - 1.96 * se_link),
      hi       = exp(fit_link + 1.96 * se_link)
    )
  
  # 6) Plot
  pal <- c(Jul = "#F97316", Aug = "#10B981")
  
  p_total <- ggplot() +
    geom_point(
      data = trimmed,
      aes(x = temp_anom, y = insects, color = month),
      size = 0.8, alpha = 0.35
    ) +
    geom_ribbon(
      data = pred_df,
      aes(x = temp_anom, ymin = lo, ymax = hi, fill = month),
      alpha = 0.25, color = NA
    ) +
    geom_line(
      data = pred_df,
      aes(x = temp_anom, y = fit, color = month),
      linewidth = 1
    ) +
    facet_wrap(~month, scales = "free_y") +
    scale_color_manual(values = pal, guide = guide_legend(title = "Month")) +
    scale_fill_manual(values = pal, guide = "none") +
    labs(
      title = "Hourly insect counts vs temperature anomaly by month (Harner A + C, daytime only)",
      subtitle = "Anomaly = air temperature minus month mean across Harner A & C (7 AM–7 PM; Jul–Aug through Aug 20)",
      x = "Temperature anomaly (°F)",
      y = "Insects per hour (Harner A + C total)"
    ) +
    theme_minimal(base_size = 14) +
    theme(panel.grid.minor = element_blank())
  print(p_total)
  
  # 7) Quick slope check near zero anomaly per month
  check_df <- tibble(
    month = factor(c("Jul","Aug"), levels = levels(trimmed$month))
  ) %>%
    mutate(
      y_dn = predict(gam_total_month,
                     newdata = data.frame(month = month, temp_anom = -0.5),
                     type = "response"),
      y_up = predict(gam_total_month,
                     newdata = data.frame(month = month, temp_anom =  0.5),
                     type = "response"),
      slope_sign = sign(y_up - y_dn)
    )
  print(check_df)
  
#### GAM panel: Air temperature (°F) + Time of Day (Daytime only, All Sites) ####
  # Rows = orders (Diptera, Hymenoptera, Lepidoptera, Coleoptera)
  # Columns = Jul: air temp, time of day | Aug: air temp, time of day
  # Filters: All sites, Jul–Aug (through Aug 20), 7 AM–7 PM only
  
  suppressPackageStartupMessages({
    library(tidyverse)
    library(lubridate)
    library(mgcv)
    library(patchwork)
  })
  
  # ---------- helpers ----------
  dt_coalesce <- function(df) {
    cands <- intersect(names(df), c("datetime","datetime_rounded","datetime.x","datetime.y"))
    if (!length(cands)) stop("No datetime-like column found.")
    df %>% mutate(datetime_any = coalesce(!!!rlang::syms(cands)))
  }
  
  ensure_orders <- function(df) {
    ords <- intersect(c("Diptera","Hymenoptera","Lepidoptera","Coleoptera"), names(df))
    if (!length(ords)) stop("No Diptera, Hymenoptera, Lepidoptera, or Coleoptera columns found.")
    ords
  }
  
  fit_gam_air <- function(df) {
    k_air <- min(7, max(3, n_distinct(df$air_temp) - 1))
    gam(resp ~ s(air_temp, k = k_air) + s(site, bs = "re"),
        data = df, family = nb(), method = "REML", select = TRUE)
  }
  
  fit_gam_tod <- function(df) {
    k_tod <- min(7, max(3, n_distinct(df$hour_of_day) - 1))
    gam(resp ~ s(hour_of_day, k = k_tod) + s(site, bs = "re"),
        data = df, family = nb(), method = "REML", select = TRUE)
  }
  
  plot_effect <- function(model_obj, df_ref, var, ord, month_lab) {
    stopifnot(var %in% c("air_temp","hour_of_day"))
    ref_site <- levels(df_ref$site)[1]
    
    grid <- tibble(
      air_temp    = if (var == "air_temp") seq(min(df_ref$air_temp, na.rm = TRUE),
                                               max(df_ref$air_temp, na.rm = TRUE), length.out = 160)
      else median(df_ref$air_temp, na.rm = TRUE),
      hour_of_day = if (var == "hour_of_day") seq(min(df_ref$hour_of_day, na.rm = TRUE),
                                                  max(df_ref$hour_of_day, na.rm = TRUE), length.out = 160)
      else median(df_ref$hour_of_day, na.rm = TRUE),
      site = factor(ref_site, levels = levels(df_ref$site))
    )
    
    pr <- predict(model_obj, newdata = grid, type = "link", se.fit = TRUE)
    df_plot <- grid %>%
      mutate(fit = exp(pr$fit),
             lo  = exp(pr$fit - 1.96 * pr$se.fit),
             hi  = exp(pr$fit + 1.96 * pr$se.fit),
             x   = .data[[var]])
    
    pretty_var <- recode(var,
                         air_temp = "Air temperature (°F)",
                         hour_of_day = "Hour of day")
    
    ggplot(df_plot, aes(x = x, y = fit)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, fill = "grey70") +
      geom_line(linewidth = 0.9, color = "black") +
      labs(
        title = ord,
        subtitle = paste(month_lab, pretty_var),
        x = pretty_var,
        y = "Predicted count"
      ) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 12),
        plot.subtitle = element_text(size = 10),
        axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10),
        axis.text = element_text(size = 9)
      )
  }
  
  # ---------- data prep ----------
  stopifnot(exists("combined_with_weather"))
  orders <- ensure_orders(combined_with_weather)
  
  cw_hr <- combined_with_weather %>%
    dt_coalesce() %>%
    mutate(
      datetime = as_datetime(datetime_any),
      date     = as_date(datetime),
      month    = month(date, label = TRUE, abbr = TRUE),
      hour_num = hour(datetime),
      hour     = floor_date(datetime, "hour")
    ) %>%
    filter(month %in% c("Jul","Aug")) %>%
    filter(!(month == "Aug" & date > ymd("2025-08-20"))) %>%
    filter(hour_num >= 7 & hour_num < 19)   # daytime only
  
  make_data_order_month <- function(ord, month_lab) {
    cw_hr %>%
      filter(month == month_lab) %>%
      group_by(site, hour) %>%
      summarise(
        resp        = sum(.data[[ord]], na.rm = TRUE),
        air_temp    = mean(air_temp, na.rm = TRUE),
        hour_of_day = unique(hour(hour)),  # 0–23
        .groups     = "drop"
      ) %>%
      filter(is.finite(resp), is.finite(air_temp)) %>%
      mutate(site = factor(site))
  }
  
  # ---------- Build panels ----------
  plots_all <- list()
  vars_vec <- c("air_temp","hour_of_day")
  
  for (ord in orders) {
    for (m in c("Jul","Aug")) {
      df <- make_data_order_month(ord, m)
      if (nrow(df) < 10) next
      
      mod_air <- fit_gam_air(df)
      mod_tod <- fit_gam_tod(df)
      
      for (v in vars_vec) {
        mod <- if (v == "air_temp") mod_air else mod_tod
        plots_all[[length(plots_all) + 1]] <- plot_effect(mod, df, v, ord, ifelse(m=="Jul","July","August"))
      }
    }
  }
  
  # ---------- Combine ----------
  panel <- wrap_plots(plots_all, ncol = 4, guides = "collect") +
    plot_annotation(
      title = "GAM responses of hourly insect counts by order (Daytime only, All Sites)",
      subtitle = "All sites • July–August 2025 (7 AM – 7 PM) • Columns within month: Air temperature (°F), Time of day.",
      theme = theme(
        plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(size = 12)
      )
    )
  
  print(panel)
  
  ggsave(
    filename = "GAM_panel_orders_JulAug_daytime_tempF_tod_allSites.png",
    plot = panel,
    width = 20, height = 12, units = "in", dpi = 300, bg = "white"
  )
  
#### GAM panel: Total insects • Air Temp (°F) + Time of Day ####
# All sites • Jul–Aug 2025 (through Aug 20) • Daytime only (7 AM to 7 PM)
# EXCLUDE entire DAYS whose daytime total (all sites combined) ≤ 2

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(mgcv)
  library(patchwork)
})

# -------- helpers --------
dt_coalesce <- function(df) {
  cands <- intersect(names(df), c("datetime","datetime_rounded","datetime.x","datetime.y"))
  if (!length(cands)) stop("No datetime-like column found.")
  df %>% mutate(datetime_any = coalesce(!!!rlang::syms(cands)))
}

fit_gam_air <- function(df) {
  k_air <- min(7, max(3, n_distinct(df$air_temp) - 1))
  gam(resp ~ s(air_temp, k = k_air) + s(site, bs = "re"),
      data = df, family = nb(), method = "REML", select = TRUE)
}

fit_gam_tod <- function(df) {
  k_tod <- min(7, max(3, n_distinct(df$hour_of_day) - 1))
  gam(resp ~ s(hour_of_day, k = k_tod) + s(site, bs = "re"),
      data = df, family = nb(), method = "REML", select = TRUE)
}

plot_effect <- function(model_obj, df_ref, var, month_lab) {
  stopifnot(var %in% c("air_temp","hour_of_day"))
  ref_site <- levels(df_ref$site)[1]

  grid <- tibble(
    air_temp    = if (var == "air_temp")
      seq(min(df_ref$air_temp, na.rm = TRUE),
          max(df_ref$air_temp, na.rm = TRUE), length.out = 160)
    else median(df_ref$air_temp, na.rm = TRUE),

    hour_of_day = if (var == "hour_of_day")
      seq(min(df_ref$hour_of_day, na.rm = TRUE),
          max(df_ref$hour_of_day, na.rm = TRUE), length.out = 160)
    else median(df_ref$hour_of_day, na.rm = TRUE),

    site = factor(ref_site, levels = levels(df_ref$site))
  )

  pr <- predict(model_obj, newdata = grid, type = "link", se.fit = TRUE)

  df_plot <- grid %>%
    mutate(
      fit = exp(pr$fit),
      lo  = exp(pr$fit - 1.96 * pr$se.fit),
      hi  = exp(pr$fit + 1.96 * pr$se.fit),
      x   = .data[[var]]
    )

  pretty_var <- recode(var,
                       air_temp    = "Air temperature (°F)",
                       hour_of_day = "Hour of day")

  ggplot(df_plot, aes(x = x, y = fit)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, fill = "grey70") +
    geom_line(linewidth = 1, color = "black") +
    labs(
      title = month_lab,
      subtitle = pretty_var,
      x = pretty_var,
      y = "Predicted total insects per hour"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

# -------- data prep --------
stopifnot(exists("combined_with_weather"))

# Ensure total_abundance exists
if (!"total_abundance" %in% names(combined_with_weather)) {
  insect_cols <- intersect(
    c("Diptera","Hymenoptera","Lepidoptera","Coleoptera"),
    names(combined_with_weather)
  )
  stopifnot(length(insect_cols) > 0)
  combined_with_weather <- combined_with_weather %>%
    mutate(total_abundance = rowSums(across(all_of(insect_cols)), na.rm = TRUE))
}

# Build hourly data across all sites
cw_hr0 <- combined_with_weather %>%
  dt_coalesce() %>%
  mutate(
    datetime = as_datetime(datetime_any),
    date     = as_date(datetime),
    month    = month(date, label = TRUE, abbr = TRUE),
    hour_num = hour(datetime),
    hour     = floor_date(datetime, "hour")
  ) %>%
  filter(month %in% c("Jul","Aug")) %>%
  filter(!(month == "Aug" & date > ymd("2025-08-20"))) %>%
  filter(hour_num >= 7 & hour_num < 19) %>%  # daytime only
  group_by(site, date, hour) %>%
  summarise(
    resp        = sum(total_abundance, na.rm = TRUE),
    air_temp    = mean(air_temp, na.rm = TRUE),
    hour_of_day = unique(hour(hour)),
    month       = unique(month),
    .groups = "drop"
  )

# Compute daytime total per DAY across all sites, then drop entire days with total ≤ 2
day_totals <- cw_hr0 %>%
  group_by(date) %>%
  summarise(day_total = sum(resp, na.rm = TRUE), .groups = "drop")

keep_dates <- day_totals %>%
  filter(day_total > 2) %>%
  pull(date)

cw_hr <- cw_hr0 %>%
  filter(date %in% keep_dates) %>%
  filter(is.finite(resp), is.finite(air_temp)) %>%
  mutate(site = factor(site))

# Split by month
df_jul <- cw_hr %>% filter(month == "Jul")
df_aug <- cw_hr %>% filter(month == "Aug")

# -------- fit models --------
mod_air_jul <- fit_gam_air(df_jul)
mod_tod_jul <- fit_gam_tod(df_jul)

mod_air_aug <- fit_gam_air(df_aug)
mod_tod_aug <- fit_gam_tod(df_aug)

# -------- plots --------
plots_all <- list(
  plot_effect(mod_air_jul, df_jul, "air_temp", "July"),
  plot_effect(mod_tod_jul, df_jul, "hour_of_day", "July"),
  plot_effect(mod_air_aug, df_aug, "air_temp", "August"),
  plot_effect(mod_tod_aug, df_aug, "hour_of_day", "August")
)

panel <- wrap_plots(plots_all, ncol = 4) +
  plot_annotation(
    title = "GAM responses of total insect counts (daytime only, days with total > 2 kept)",
    subtitle = "All sites • Jul–Aug 2025 (7 AM to 7 PM) • Entire days with daytime total ≤ 2 are excluded",
    theme = theme(
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 12)
    )
  )

print(panel)

ggsave(
  filename = "GAM_totalInsects_JulAug_daytime_dayFilter_gt2.png",
  plot = panel,
  width = 16, height = 8, units = "in", dpi = 300, bg = "white"
)


#### Diptera GAM panel: Diptera only • Air temperature (°F) + Time of Day ####
# All sites • Jul–Aug 2025 (through Aug 20) • Daytime only (7 AM to 7 PM)
# Panels (2 x 2): Jul Air • Aug Air • Jul Time • Aug Time

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(mgcv)
  library(patchwork)
})

# ---------- helpers ----------
dt_coalesce <- function(df) {
  cands <- intersect(names(df), c("datetime","datetime_rounded","datetime.x","datetime.y"))
  if (!length(cands)) stop("No datetime-like column found.")
  df %>% mutate(datetime_any = coalesce(!!!rlang::syms(cands)))
}

fit_gam_air <- function(df) {
  k_air <- min(7, max(3, n_distinct(df$air_temp) - 1))
  gam(resp ~ s(air_temp, k = k_air) + s(site, bs = "re"),
      data = df, family = nb(), method = "REML", select = TRUE)
}

fit_gam_tod <- function(df) {
  k_tod <- min(7, max(3, n_distinct(df$hour_of_day) - 1))
  gam(resp ~ s(hour_of_day, k = k_tod) + s(site, bs = "re"),
      data = df, family = nb(), method = "REML", select = TRUE)
}

plot_effect <- function(model_obj, df_ref, var, panel_title) {
  stopifnot(var %in% c("air_temp","hour_of_day"))
  ref_site <- levels(df_ref$site)[1]
  
  grid <- tibble(
    air_temp    = if (var == "air_temp")
      seq(min(df_ref$air_temp, na.rm = TRUE),
          max(df_ref$air_temp, na.rm = TRUE), length.out = 160)
    else median(df_ref$air_temp, na.rm = TRUE),
    
    hour_of_day = if (var == "hour_of_day")
      seq(min(df_ref$hour_of_day, na.rm = TRUE),
          max(df_ref$hour_of_day, na.rm = TRUE), length.out = 160)
    else median(df_ref$hour_of_day, na.rm = TRUE),
    
    site = factor(ref_site, levels = levels(df_ref$site))
  )
  
  pr <- predict(model_obj, newdata = grid, type = "link", se.fit = TRUE)
  
  df_plot <- grid %>%
    mutate(
      fit = exp(pr$fit),
      lo  = exp(pr$fit - 1.96 * pr$se.fit),
      hi  = exp(pr$fit + 1.96 * pr$se.fit),
      x   = .data[[var]]
    )
  
  pretty_var <- recode(var,
                       air_temp    = "Air temperature (°F)",
                       hour_of_day = "Hour of day")
  
  ggplot(df_plot, aes(x = x, y = fit)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, fill = "grey75") +
    geom_line(linewidth = 1, color = "black") +
    labs(
      title = panel_title,
      x = pretty_var,
      y = "Predicted Diptera per hour"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

# ---------- data prep ----------
stopifnot(exists("combined_with_weather"))
if (!"Diptera" %in% names(combined_with_weather)) stop("Diptera column not found.")

cw_hr <- combined_with_weather %>%
  dt_coalesce() %>%
  mutate(
    datetime = as_datetime(datetime_any),
    date     = as_date(datetime),
    month    = month(date, label = TRUE, abbr = TRUE),
    hour_num = hour(datetime),
    hour     = floor_date(datetime, "hour")
  ) %>%
  filter(month %in% c("Jul","Aug")) %>%
  filter(!(month == "Aug" & date > ymd("2025-08-20"))) %>%
  filter(hour_num >= 7 & hour_num < 19)   # daytime only

make_data_month <- function(month_lab) {
  cw_hr %>%
    filter(month == month_lab) %>%
    group_by(site, hour) %>%
    summarise(
      resp        = sum(Diptera, na.rm = TRUE),
      air_temp    = mean(air_temp, na.rm = TRUE),
      hour_of_day = unique(hour(hour)),  # 0–23
      .groups     = "drop"
    ) %>%
    filter(is.finite(resp), is.finite(air_temp)) %>%
    mutate(site = factor(site))
}

df_jul <- make_data_month("Jul")
df_aug <- make_data_month("Aug")

# ---------- models ----------
mod_air_jul <- fit_gam_air(df_jul)
mod_tod_jul <- fit_gam_tod(df_jul)
mod_air_aug <- fit_gam_air(df_aug)
mod_tod_aug <- fit_gam_tod(df_aug)

# ---------- panels (2 x 2) ----------
p_jul_air <- plot_effect(mod_air_jul, df_jul, "air_temp", "July • Air temperature")
p_aug_air <- plot_effect(mod_air_aug, df_aug, "air_temp", "August • Air temperature")
p_jul_tod <- plot_effect(mod_tod_jul, df_jul, "hour_of_day", "July • Time of day")
p_aug_tod <- plot_effect(mod_tod_aug, df_aug, "hour_of_day", "August • Time of day")

panel <- (p_jul_air | p_aug_air) /
  (p_jul_tod | p_aug_tod) +
  plot_annotation(
    title = "GAM responses for Diptera (daytime only, all sites)",
    subtitle = "July and August 2025 • 7 AM to 7 PM • Through Aug 20",
    theme = theme(
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 12)
    )
  )

print(panel)

ggsave(
  filename = "GAM_Diptera_JulAug_daytime_air_temp_vs_time.png",
  plot = panel,
  width = 14, height = 10, units = "in", dpi = 300, bg = "white"
)

