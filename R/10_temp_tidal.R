# Load libraries
library(tidyverse)
library(lubridate)
library(hms)
library(ggpubr)
library(car)

# Paths
input_folder <- "D:/Ronny Steinberg/03_PhD/01_Project_1/01_Data/Temperature_Sylt"
output_folder <- "D:/Ronny Steinberg/03_PhD/01_Project_1/01_Data/Temperature_Analysis_Output"

# Create output folder if missing
dir.create(output_folder, showWarnings = FALSE)

# Get all relevant files
file_list <- list.files("data/temp/", pattern = "\\.csv$|\\.txt$", full.names = TRUE)

# Function to process a single file
process_site_file <- function(file_path) {
  site_name <- tools::file_path_sans_ext(basename(file_path))
  cat("Processing:", site_name, "\n")
  
  site_output <- file.path("output/reports/", site_name)
  dir.create(site_output, showWarnings = FALSE, recursive = TRUE)
  
  # Load and preprocess
  # Clean and safely parse time
  temp_data <- read.delim2(file_path, header = TRUE, sep = ",", dec = ".") |>
    mutate(
      # Add seconds if missing (e.g. "14:30" -> "14:30:00")
      time_str = if_else(str_detect(time, "^\\d{1,2}:\\d{2}$"),
                         paste0(time, ":00"),
                         time),
      
      # Mark malformed times as NA
      time_str = if_else(str_detect(time_str, "^\\d{2}:\\d{2}:\\d{2}$"),
                         time_str,
                         NA_character_),
      
      # Convert only valid formats
      time = hms::as_hms(time_str),
      date = dmy(date),
      datetime = as.POSIXct(paste(date, time), format = "%Y-%m-%d %H:%M:%S"),
      year = year(date),
      month = month(date, label = TRUE, abbr = FALSE),
      day = day(date)
    ) |>
    filter(!is.na(temp), !is.na(time)) |>
    group_by(date, year, month) |>
    mutate(
      daily_avg = mean(temp),
      daily_min = min(temp),
      daily_max = max(temp),
      daily_median = median(temp),
      deviation = temp - mean(temp)
    ) |>
    ungroup()
  
  # Summary for flat lines
  summary_long <- temp_data |>
    select(datetime, date, daily_avg, daily_min, daily_max) |>
    distinct() |>
    pivot_longer(
      cols = starts_with("daily_"),
      names_to = "stat",
      values_to = "value"
    ) |>
    mutate(
      stat = dplyr::recode(stat,
                           daily_avg = "Daily Mean",
                           daily_min = "Daily Min",
                           daily_max = "Daily Max")
    )
  
  # Across-day t-tests
  deviation_tests <- temp_data |>
    group_by(time) |>
    group_modify(~ {
      if (nrow(.x) >= 2) {
        test <- t.test(.x$deviation, mu = 0)
        tibble(
          mean_deviation = mean(.x$deviation, na.rm = TRUE),
          p_value = test$p.value
        )
      } else {
        tibble(mean_deviation = NA_real_, p_value = NA_real_)
      }
    }) |>
    ungroup() |>
    mutate(
      p_adj = p.adjust(p_value, method = "BH"),
      significant = p_adj < 0.05
    )
  
  # Within-day z-score logic
  daily_sd <- temp_data |>
    group_by(date) |>
    summarise(daily_sd = sd(temp, na.rm = TRUE), .groups = "drop")
  
  temp_sig <- temp_data |>
    left_join(daily_sd, by = "date") |>
    mutate(
      z_score = deviation / daily_sd,
      significant = abs(z_score) > 2
    ) |>
    select(date, time, temp, daily_avg, deviation, z_score, significant)
  
  # Export significant timepoints table
  write.csv(temp_sig |> filter(significant), 
            file = file.path(site_output, "significant_timepoints_by_day.csv"),
            row.names = FALSE)
  
  # Generate monthly plots with summary lines and red significance dots
  monthly_plots <- temp_data |>
    group_split(month) |>
    purrr::imap(~ {
      this_month <- .x
      this_month_name <- unique(this_month$month)
      
      summary_subset <- summary_long |>
        filter(date %in% unique(this_month$date))
      
      sig_points <- temp_sig |>
        filter(significant == TRUE, date %in% unique(this_month$date)) |>
        left_join(temp_data, by = c("date", "time"), suffix = c("_sig", ""))
      
      plot <- ggplot() +
        geom_line(data = this_month, aes(x = datetime, y = temp), color = "black", linewidth = 0.4) +
        geom_line(data = summary_subset, aes(x = datetime, y = value, color = stat),
                  linewidth = 0.6, alpha = 0.6) +
        geom_point(data = sig_points, aes(x = datetime, y = temp), color = "red", size = 0.8) +
        facet_wrap(~ date, scales = "free_x") +
        scale_color_manual(
          name = "Daily Summary",
          values = c("Daily Mean" = "darkgreen", "Daily Max" = "red", "Daily Min" = "blue")
        ) +
        labs(
          title = paste(site_name, "-", this_month_name),
          x = "Time of Day",
          y = "Temperature (°C)"
        ) +
        scale_x_datetime(date_labels = "%H:%M", date_breaks = "4 hours") +
        theme_minimal() +
        theme(legend.position = "bottom")
      
      # Export plot
      ggsave(
        filename = file.path(site_output, paste0("TempPlot_", this_month_name, ".png")),
        plot = plot,
        width = 10, height = 6, dpi = 300
      )
      
      plot  # return for memory
    })
}

# Run for all files
walk(file_list, process_site_file)

cat("✅ Batch processing complete. Plots and tables saved in:", "output/reports/", "\n")

# Find all per-site result files
result_files <- list.files("output/reports/", pattern = "significant_timepoints_by_day.csv", 
                           recursive = TRUE, full.names = TRUE)

# Read and combine all CSVs with site labels
combined_sig <- result_files |>
  purrr::map_dfr(~ {
    site <- basename(dirname(.x))  # folder name = site
    read_csv(.x, show_col_types = FALSE) |>
      mutate(site = site)
  })

# Ensure time is hms format for analysis
combined_sig <- combined_sig |>
  mutate(time = hms::as_hms(time))

# ✅ Save combined table
write.csv(combined_sig, file.path("output/reports/", "all_sites_significant_times_combined.csv"), row.names = FALSE)

#Summary 1: Count of Significant Timepoints per Site

combined_sig |>
  count(site) |>
  arrange(desc(n)) |>
  ggplot(aes(x = reorder(site, n), y = n, fill = site)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  labs(
    title = "Total Significant Timepoints per Site",
    x = "Site",
    y = "# of Significant Timepoints"
  ) +
  theme_minimal()

#Summary 2: Most Frequently Significant Time of Day (across all sites)

combined_sig |>
  count(time) |>
  ggplot(aes(x = time, y = n)) +
  geom_line(linewidth = 1, color = "darkred") +
  geom_point(size = 2, color = "red") +
  labs(
    title = "Frequency of Significant Deviations by Time of Day",
    x = "Time of Day",
    y = "# of Occurrences Across All Sites"
  ) +
  theme_minimal()

#Summary 3: Heatmap — Time × Site
combined_sig |>
  count(site, time) |>
  ggplot(aes(x = time, y = reorder(site, -as.numeric(site)), fill = n)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(
    title = "Significant Deviations by Time and Site",
    x = "Time of Day",
    y = "Site",
    fill = "# Times Significant"
  ) +
  theme_minimal()
##########################################
# Load and combine significant timepoint files from all sites
result_files <- list.files("output/reports/", pattern = "significant_timepoints_by_day.csv",
                           recursive = TRUE, full.names = TRUE)

# Read and tag site names
combined_sig <- result_files |>
  purrr::map_dfr(~ {
    site <- basename(dirname(.x))
    read_csv(.x, show_col_types = FALSE) |>
      mutate(site = site)
  }) |>
  mutate(
    time = hms::as_hms(time),
    month = month(date, label = TRUE, abbr = FALSE),
    day_of_month = day(date)
  )

#🔁 Step 1: Count how often each (site, month, day, time) is significant

sig_counts <- combined_sig |>
  distinct(site, month, day_of_month, date, time) |>
  count(site, month, day_of_month, time, name = "significant_days")

#📅 Step 2: Total occurrences of each (site, month, day_of_month)

total_days <- combined_sig |>
  distinct(site, month, day_of_month, date) |>
  count(site, month, day_of_month, name = "total_days")

#➗ Step 3: Fraction of significance and filter for consistency

# Join and calculate percentage
sig_frac <- sig_counts |>
  left_join(total_days, by = c("site", "month", "day_of_month")) |>
  mutate(pct_days = significant_days / total_days)

# Set threshold (e.g., 50% of months for that day/time)
threshold <- 0.05

consistent_times <- sig_frac |>
  filter(pct_days >= threshold)

#📊 Step 4: Visualize as a Heatmap (Site × Day × Time)

ggplot(consistent_times, aes(x = time, y = factor(day_of_month), fill = pct_days)) +
  geom_tile() +
  scale_fill_gradient(low = "lightgray", high = "red", limits = c(0, 1)) +
  facet_grid(site ~ month) +
  labs(
    title = paste("Time Points with Consistent Deviations (≥", threshold * 100, "% of Days)"),
    x = "Time of Day",
    y = "Day of Month",
    fill = "% of Days"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.spacing = unit(0.5, "lines")
  )

write.csv(consistent_times, file.path("output/reports/", "consistent_times_site_month_day.csv"), row.names = FALSE)

#This lets you uncover diurnal drift (e.g., peaks moving earlier/later) or seasonal changes in temperature deviation timing.
#✅ Step-by-Step Plan:

#  Load and combine per-site significant timepoint data.

#Convert time to numeric (e.g., seconds since midnight).

#For each site:

#  Fit a linear trend: time ~ date or time ~ month_num.

#Extract slope: positive = shift later, negative = earlier.

#Optionally:

#  Plot trends (scatter with regression line)

#Output slope and p-value per site

#📜 Full Script: trend_detection_time_shift.R
library(broom)
# Load all per-site significant timepoints
result_files <- list.files("output/reports/", pattern = "significant_timepoints_by_day.csv",
                           recursive = TRUE, full.names = TRUE)

# Read and tag site name
combined_sig <- result_files |>
  map_dfr(~ {
    site <- basename(dirname(.x))
    read_csv(.x, show_col_types = FALSE) |>
      mutate(site = site)
  }) |>
  mutate(
    time = hms::as_hms(time),
    seconds = as.numeric(time),
    month = month(date, label = TRUE, abbr = FALSE),
    month_num = month(date),
    day_of_year = yday(date)
  )

#🔁 Step 1: Fit Linear Model of Time vs Date per Site

# Trend: does time of significant deviation shift with date?
site_trends <- combined_sig |>
  group_by(site) |>
  nest() |>
  mutate(
    model = map(data, ~ lm(seconds ~ day_of_year, data = .x)),
    results = map(model, tidy)
  ) |>
  unnest(results) |>
  filter(term == "day_of_year") |>
  select(site, estimate, std.error, statistic, p.value) |>
  mutate(
    direction = case_when(
      p.value < 0.05 & estimate > 0 ~ "Later",
      p.value < 0.05 & estimate < 0 ~ "Earlier",
      TRUE ~ "No trend"
    )
  )

#📊 Step 2: Plot Trend Lines (Optional Visualization)

# Plot trend line for each site
combined_sig |>
  ggplot(aes(x = day_of_year, y = seconds)) +
  geom_point(alpha = 0.3, size = 1) +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  facet_wrap(~ site, scales = "free") +
  labs(
    title = "Trend in Time of Significant Temperature Deviations",
    x = "Day of Year",
    y = "Time of Day (seconds since midnight)"
  ) +
  scale_y_continuous(
    breaks = seq(0, 86400, by = 3600),
    labels = ~ format(hms::as_hms(.x), format = "%H:%M")
  ) +
  theme_minimal()

write.csv(site_trends, file.path("output/reports/", "trend_summary_time_shift_by_site.csv"), row.names = FALSE)

########################

#📊 📈 Plot Non-Linear (LOESS) Trends Per Site

# Plot LOESS trend per site: time of deviation ~ day of year
combined_sig |>
  ggplot(aes(x = day_of_year, y = seconds)) +
  geom_point(alpha = 0.3, size = 1, color = "gray50") +
  geom_smooth(method = "loess", color = "blue", se = TRUE, span = 0.5) +
  facet_wrap(~ site, scales = "free_y") +
  scale_y_continuous(
    breaks = seq(0, 86400, by = 3600),
    labels = ~ format(hms::as_hms(.x), "%H:%M")
  ) +
  labs(
    title = "Non-linear (LOESS) Trends in Time of Significant Deviation",
    x = "Day of Year",
    y = "Time of Day (HH:MM)"
  ) +
  theme_minimal()

#⚙️ Tuning

#span = 0.5: Controls smoothness (lower = more wiggly).

#Try 0.3 for high sensitivity or 0.7 for more smoothing.

#You can color by month or site if desired.

# Optional: Export Fitted Values for Each Site

#If you want to extract and save the LOESS model per site:

# Fit loess and extract fitted values per site
loess_fits <- combined_sig |>
  group_by(site) |>
  arrange(day_of_year) |>
  nest() |>
  mutate(
    loess_model = map(data, ~ loess(seconds ~ day_of_year, data = .x, span = 0.5)),
    fitted = map2(data, loess_model, ~ mutate(.x, fitted_seconds = predict(.y))),
    fitted_time = map(fitted, ~ mutate(.x, fitted_time = hms::as_hms(fitted_seconds)))
  ) |>
  select(site, fitted_time) |>
  unnest(fitted_time)

write.csv(loess_fits, file.path("output/reports/", "loess_fitted_significant_times.csv"), row.names = FALSE)
