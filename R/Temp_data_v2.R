library(tidyverse)
library(lubridate)
library(ggpubr)
library(car)

# Load the CSV file
temp_data <- read.delim2("D:/Ronny Steinberg/03_PhD/01_Project_1/01_Data/Temperature_Sylt/Intertidal_temp_Jun22-May23.csv",
                         header=TRUE, sep=";", dec=",")

# Combine Date and Time into datetime (adjust column names as needed)
temp_data <- temp_data |>
  mutate(
    time_str = if_else(str_detect(Time, "^\\d{1,2}:\\d{2}$"),
                         paste0(Time, ":00"),
                         Time),
    time = hms::as_hms(time_str),
    date = dmy(Date),
    hour = hour(time),
    year = year(date),
    month = month(date, label = TRUE, abbr = TRUE),
    day = day(date),
    datetime = as.POSIXct(paste(date, time), format = "%Y-%m-%d %H:%M:%S")
  )

# Clean and filter out rows with NA temperatures ---------------------------
temp_data <- temp_data |>
  filter(!is.na(Temp)) |>
  mutate(
    year = year(date),
    month = month(date, label = TRUE, abbr = FALSE)
  )

# Compute daily average and join back
temp_data <- temp_data |>
  group_by(date, year, month) |>
  mutate(
    daily_avg = mean(Temp),
    daily_min = min(Temp),
    daily_max = max(Temp),
    daily_median = median(Temp)
    ) |>
  ungroup()

# Prepare long-format summary lines for mean, min, max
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

# STEP 2: Re-split into months after filtering
monthly_data <- temp_data |>
  group_by(year, month) |>
  #filter(n_distinct(date) >= 28) |>  # skip months with < 28 full days
  ungroup() |>
  group_split(month)
# Loop over each month
monthly_plots <- temp_data |>
  group_split(month) |>
  purrr::map(~ {
    this_month <- .
    this_month_name <- unique(this_month$month)
    
    # Summary lines just for current month
    summary_subset <- summary_long |>
      filter(date %in% unique(this_month$date))
    
    ggplot() +
      # Black raw temperature line
      geom_line(data = this_month, aes(x = datetime, y = Temp), color = "black") +
      # Colored flat lines for min, max, mean
      geom_line(data = summary_subset,
                aes(x = datetime, y = value, color = stat),
                linewidth = 0.6, alpha = 0.6) +
      facet_wrap(~ date, scales = "free_x") +
      scale_color_manual(
        name = "Daily Summary",
        values = c(
          "Daily Mean" = "darkgreen",
          "Daily Max" = "red",
          "Daily Min" = "blue"
        )
      ) +
      labs(
        title = paste("Daily Temp —", this_month_name),
        x = "Time of Day",
        y = "Temperature (°C)"
      ) +
      scale_x_datetime(date_labels = "%H:%M", date_breaks = "4 hours") +
      theme_minimal() +
      theme(legend.position = "bottom")
  })

# Display the first plot (e.g., for January)
print(monthly_plots[[7]])

# check Timeperiod where temp differs significantly from mean Temp
# Compute deviation from the daily mean
temp_data <- temp_data |>
  mutate(deviation = Temp - daily_avg)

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
      tibble(
        mean_deviation = NA_real_,
        p_value = NA_real_
      )
    }
  }) |>
  ungroup() |>
  mutate(
    significant = p_value < 0.05
  )

ggplot(deviation_tests, aes(x = hms::as_hms(time), y = mean_deviation, color = significant)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c("TRUE" = "red", "FALSE" = "gray")) +
  labs(
    title = "Time Points Where Temp Deviates From Daily Mean",
    x = "Time of Day",
    y = "Mean(Temp - Daily Mean)"
  ) +
  theme_minimal()


# Calculate SD per day for z-score-style flag
daily_sd <- temp_data |>
  group_by(date) |>
  summarise(
    daily_sd = sd(Temp, na.rm = TRUE),
    .groups = "drop"
  )

# Join daily SD back in and flag significant deviations
temp_sig <- temp_data |>
  left_join(daily_sd, by = "date") |>
  mutate(
    z_score = deviation / daily_sd,
    significant = abs(z_score) > 2  # >2 SD from mean
  ) |>
  select(date, time, Temp, daily_avg, deviation, z_score, significant)

# View table
View(temp_sig)

# Filter only significant cases
sig_only <- temp_sig |>
  filter(significant == TRUE)

# Optional: Save to CSV
write.csv(sig_only, "significant_timepoints_by_day.csv", row.names = FALSE)


