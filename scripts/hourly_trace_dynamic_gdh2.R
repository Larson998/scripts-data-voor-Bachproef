

library(dplyr)
library(zoo)

temperature_hourly_R <- read.csv("data/temperature_hourly.csv")

#==================================================
# 1. DATA INLEZEN EN OPSCHONEN
#==================================================

temperature_hourly_R <- temperature_hourly_R %>%
  mutate(
    Datum = as.POSIXct(Datum, tz = "UTC"),
    Temp = as.numeric(Temp)
  ) %>%
  arrange(Datum) %>%
  mutate(
    Temp = na.approx(Temp, x = Datum, na.rm = FALSE, rule = 2)
  )

if (any(is.na(temperature_hourly_R$Temp))) {
  stop("Er zitten nog NA-waarden in Temp na interpolatie.")
}

#==================================================
# 2. CONTROLEFUNCTIE PER UUR
#==================================================

build_hourly_dynamic_gdh_trace <- function(temperature_hourly, Cr, Hr = NA) {
  
  years <- sort(unique(format(temperature_hourly$Datum, "%Y")))
  years <- as.numeric(years)
  
  all_results <- list()
  
  for (y in years) {
    
    # seizoen loopt van 1 november vorig jaar tot 30 juni huidig jaar
    start_date <- as.POSIXct(paste0(y - 1, "-11-01 00:00:00"), tz = "UTC")
    end_date   <- as.POSIXct(paste0(y, "-06-30 23:00:00"), tz = "UTC")
    
    temp_year <- temperature_hourly %>%
      filter(Datum >= start_date, Datum <= end_date) %>%
      arrange(Datum)
    
    if (nrow(temp_year) == 0) next
    if (any(is.na(temp_year$Temp))) next
    
    cp_hourly  <- Dynamic_Model(HourTemp = temp_year$Temp, summ = FALSE)
    gdh_hourly <- GDH_model(HourTemp = temp_year$Temp, summ = FALSE)
    
    if (length(cp_hourly) != nrow(temp_year)) next
    if (length(gdh_hourly) != nrow(temp_year)) next
    if (any(is.na(cp_hourly)) || any(is.na(gdh_hourly))) next
    
    cp_cumsum <- cumsum(cp_hourly)
    
    # eerste uur waarop CR bereikt is
    start_idx <- which(cp_cumsum >= Cr)[1]
    
    # standaard: GDH telt nog niet mee
    gdh_used <- rep(0, length(gdh_hourly))
    gdh_cumsum <- rep(0, length(gdh_hourly))
    cr_reached <- rep(FALSE, length(gdh_hourly))
    
    if (!is.na(start_idx)) {
      gdh_used[start_idx:length(gdh_hourly)] <- gdh_hourly[start_idx:length(gdh_hourly)]
      gdh_cumsum <- cumsum(gdh_used)
      cr_reached[start_idx:length(gdh_hourly)] <- TRUE
    }
    
    # optioneel: ook aanduiden wanneer HR bereikt is
    hr_reached <- rep(FALSE, length(gdh_hourly))
    bloom_idx <- NA_integer_
    
    if (!is.na(start_idx)) {
      bloom_idx <- which(gdh_cumsum >= Hr)[1]
      if (!is.na(bloom_idx)) {
        hr_reached[bloom_idx:length(gdh_hourly)] <- TRUE
      }
    }
    
    result_year <- data.frame(
      Jaar = y,
      Datum = temp_year$Datum,
      Temp = temp_year$Temp,
      cp_hourly = cp_hourly,
      cp_cumsum = cp_cumsum,
      cr_reached = cr_reached,
      gdh_hourly = gdh_hourly,
      gdh_cumsum = gdh_cumsum,
      hr_reached = hr_reached
    )
    
    all_results[[as.character(y)]] <- result_year
  }
  
  bind_rows(all_results)
}

Cr <- 90
Hr <- 12250

hourly_trace <- build_hourly_dynamic_gdh_trace(
  temperature_hourly = temperature_hourly_R,
  Cr = Cr,
  Hr = Hr
)

#plot

library(ggplot2)
library(lubridate)
library(scales)

# Vertrek van hourly_trace uit build_hourly_dynamic_gdh_trace()

hourly_trace_season <- hourly_trace %>%
  mutate(
    season_start = as.POSIXct(paste0(Jaar - 1, "-11-01 00:00:00"), tz = "UTC"),
    season_day = as.numeric(difftime(Datum, season_start, units = "days"))
  ) %>%
  filter(season_day >= 61, season_day <= 240)

# Per jaar en per dag één waarde nemen
daily_trace <- hourly_trace_season %>%
  mutate(season_day_int = floor(season_day)) %>%
  group_by(Jaar, season_day_int) %>%
  summarise(
    gdh_cumsum = max(gdh_cumsum, na.rm = TRUE),
    cr_reached_day = any(cr_reached),
    .groups = "drop"
  )

# Gemiddelde GDH-curve per dag
mean_curve <- daily_trace %>%
  group_by(season_day_int) %>%
  summarise(
    mean_gdh = mean(gdh_cumsum, na.rm = TRUE),
    .groups = "drop"
  )

# Eerste dag waarop Cr bereikt wordt per jaar
cr_days <- hourly_trace_season %>%
  filter(cr_reached) %>%
  group_by(Jaar) %>%
  summarise(
    cr_day = min(season_day),
    .groups = "drop"
  )

# Gemiddelde dag waarop Cr bereikt wordt
mean_cr_day <- mean(cr_days$cr_day, na.rm = TRUE)
mean_cr_day_round <- round(mean_cr_day)

# Kalenderdatum voor gemiddelde Cr-dag
mean_cr_date <- as.Date("2001-11-01") + mean_cr_day_round

# Maandlabels op de x-as
month_breaks <- c(0, 30, 61, 92, 120, 151, 181, 212)
month_labels <- c("nov", "dec", "jan", "feb", "ma", "apr", "mei", "jun")

# Plot
ggplot() +
  geom_line(
    data = daily_trace,
    aes(x = season_day_int, y = gdh_cumsum, group = Jaar),
    alpha = 0.75,
    color = "grey60"
  ) +
  geom_line(
    data = mean_curve,
    aes(x = season_day_int, y = mean_gdh),
    linewidth = 1.2
  ) +
  geom_vline(
    xintercept = mean_cr_day,
    linetype = "dashed",
    alpha = 0.8
  ) +
  annotate(
    "text",
    x = 70,
    y = max(mean_curve$mean_gdh, na.rm = TRUE) * 0.95,
    label = paste0("Mean Cr date: ", format(mean_cr_date, "%d %b")),
    hjust = 0,
    size = 4
  ) +
  scale_x_continuous(
    breaks = month_breaks,
    labels = month_labels
  ) +
  scale_y_continuous(
    breaks = pretty_breaks(n = 8)
  ) +
  labs(
    title = "Seasonal accumulation of GDH per year",
    subtitle = "Grey lines represent individual years; black line represents the mean",
    x = "Season",
    y = "Cumulative GDH"
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

#_______________________________________________________________________________________________________

p1 <- ggplot() +
  geom_line(
    data = daily_trace,
    aes(x = season_day_int, y = gdh_cumsum, group = Jaar),
    alpha = 0.75,
    color = "grey60"
  ) +
  geom_line(
    data = mean_curve,
    aes(x = season_day_int, y = mean_gdh),
    linewidth = 1.2
  ) +
  geom_vline(
    xintercept = mean_cr_day,
    linetype = "dashed",
    alpha = 0.8
  ) +
  annotate(
    "text",
    x = 74,
    y = max(mean_curve$mean_gdh, na.rm = TRUE) * 0.95,
    label = paste0("Gemiddelde Cr-datum: ", format(mean_cr_date, "%d %b")),
    hjust = 0,
    size = 4
  ) +
  scale_x_continuous(
    breaks = month_breaks,
    labels = month_labels
  ) +
  scale_y_continuous(
    breaks = pretty_breaks(n = 8)
  ) +
  labs(
    x = "Seizoen (november-juni)",
    y = "Cumulatieve GDH"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(color = "black"),
    plot.margin = margin(10, 10, 10, 10)
  )

print(p1)
ggsave(
  filename = "afbeeldingen/seasonal_gdh_curve.png",
  plot = p1,
  width = 16,
  height = 12,
  units = "cm",
  dpi = 600,
  bg = "white"
)

#__________________________________________________________________________________


# 1. Jaren gebruiken waarvoor stadium 15 werkelijk is waargenomen
obs_years <- data_interpolated %>%
  filter(stadium == 15) %>%
  distinct(jaar) %>%
  pull(jaar)

# 2. Laatste waargenomen bloeidatum van stadium 15 bepalen
# Laatste waargenomen bloeidag (observaties)
bloom_days_obs <- data_interpolated %>%
  filter(stadium == 15) %>%
  mutate(
    datum_interp = as.Date(datum_interp),
    season_start = as.Date(paste0(jaar - 1, "-11-01")),
    bloom_day_obs = as.numeric(datum_interp - season_start)
  ) %>%
  pull(bloom_day_obs)

x_max_bloom_obs <- max(bloom_days_obs, na.rm = TRUE)

# 👉 ALLE data afkappen op die dag (globaal, niet per jaar)
daily_trace_plot <- daily_trace %>%
  filter(season_day_int <= x_max_bloom_obs) %>%
  mutate(
    jaar_type = case_when(
      Jaar == 2020 ~ "2020",
      Jaar == 2019 ~ "2019",
      TRUE ~ "Overige jaren"
    )
  )

# Gemiddelde correct opnieuw berekenen (nu met gelijke lengte)
mean_curve_plot <- daily_trace_plot %>%
  group_by(season_day_int) %>%
  summarise(
    mean_gdh = mean(gdh_cumsum, na.rm = TRUE),
    .groups = "drop"
  )

# 5. Plot
p_anomaly1 <- ggplot() +
  geom_line(
    data = subset(daily_trace_plot, jaar_type == "Overige jaren"),
    aes(
      x = season_day_int,
      y = gdh_cumsum,
      group = Jaar,
      color = jaar_type
    ),
    alpha = 0.5,
    linewidth = 0.6
  ) +
  geom_line(
    data = subset(daily_trace_plot, jaar_type == "2019"),
    aes(
      x = season_day_int,
      y = gdh_cumsum,
      group = Jaar,
      color = jaar_type
    ),
    linewidth = 0.7
  ) +
  geom_line(
    data = subset(daily_trace_plot, jaar_type == "2020"),
    aes(
      x = season_day_int,
      y = gdh_cumsum,
      group = Jaar,
      color = jaar_type
    ),
    linewidth = 0.7
  ) +
  geom_line(
    data = mean_curve_plot,
    aes(x = season_day_int, y = mean_gdh),
    linewidth = 1.2,
    color = "black"
  ) +
  geom_vline(
    xintercept = mean_cr_day,
    linetype = "dashed",
    alpha = 0.8
  ) +
  annotate(
    "text",
    x = mean_cr_day + 5,
    y = max(mean_curve_plot$mean_gdh, na.rm = TRUE) * 1.05,
    label = paste0("Gemiddelde Cr-datum: ", format(mean_cr_date, "%d %b")),
    hjust = 0,
    size = 4
  ) +
  scale_color_manual(
    values = c(
      "Overige jaren" = "grey70",
      "2020" = "darkblue",
      "2019" = "darkorange"
    ),
    name = "Jaar"
  ) +
  scale_x_continuous(
    breaks = month_breaks,
    labels = month_labels
  ) +

  labs(
    x = "Seizoen (november–juni, weergegeven vanaf januari)",
    y = "Cumulatieve GDH"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text = element_text(color = "black"),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 9),
    plot.margin = margin(15, 15, 15, 15)
  )

print(p_anomaly1)

ggsave(
  filename = "afbeeldingen/seasonal_gdh_curve_kleur.png",
  plot = p_anomaly1,
  width = 18,
  height = 15,
  units = "cm",
  dpi = 1000,
  bg = "white"
)

#______________________________________________________________________________________

year_summary <- hourly_trace_season %>%
  group_by(Jaar) %>%
  summarise(
    total_gdh = max(gdh_cumsum, na.rm = TRUE),
    cr_day = min(season_day[cr_reached], na.rm = TRUE),
    .groups = "drop"
  )

print(year_summary)

#_________________________________________________
# 1. Jaren gebruiken waarvoor stadium 15 werkelijk is waargenomen
obs_years <- data_interpolated %>%
  filter(stadium == 15) %>%
  distinct(jaar) %>%
  pull(jaar)

# 2. Laatste waargenomen bloeidatum van stadium 15 bepalen
bloom_days_obs <- data_interpolated %>%
  filter(stadium == 15) %>%
  mutate(
    datum_interp = as.Date(datum_interp),
    season_start = as.Date(paste0(jaar - 1, "-11-01")),
    bloom_day_obs = as.numeric(datum_interp - season_start)
  ) %>%
  pull(bloom_day_obs)

x_max_bloom_obs <- max(bloom_days_obs, na.rm = TRUE)

# 3. Data afkappen en 2013 apart aanduiden
daily_trace_plot <- daily_trace %>%
  filter(season_day_int <= x_max_bloom_obs) %>%
  mutate(
    jaar_type = case_when(
      Jaar == 2013 ~ "2013",
      TRUE ~ "Overige jaren"
    )
  )

# 4. Gemiddelde curve berekenen
mean_curve_plot <- daily_trace_plot %>%
  group_by(season_day_int) %>%
  summarise(
    mean_gdh = mean(gdh_cumsum, na.rm = TRUE),
    .groups = "drop"
  )

# 5. Plot
p_anomaly1 <- ggplot() +
  geom_line(
    data = subset(daily_trace_plot, jaar_type == "Overige jaren"),
    aes(
      x = season_day_int,
      y = gdh_cumsum,
      group = Jaar,
      color = jaar_type
    ),
    alpha = 0.5,
    linewidth = 0.6
  ) +
  geom_line(
    data = subset(daily_trace_plot, jaar_type == "2013"),
    aes(
      x = season_day_int,
      y = gdh_cumsum,
      group = Jaar,
      color = jaar_type
    ),
    linewidth = 0.9
  ) +
  geom_line(
    data = mean_curve_plot,
    aes(
      x = season_day_int,
      y = mean_gdh,
      color = "Gemiddelde"
    ),
    linewidth = 1.2
  ) +
  scale_color_manual(
    values = c(
      "Gemiddelde" = "black",
      "2013" = "darkgreen",
      "Overige jaren" = "grey70"
    ),
    breaks = c("Gemiddelde", "2013", "Overige jaren"),
    name = "Jaar"
  ) +
  scale_x_continuous(
    breaks = month_breaks,
    labels = month_labels
  ) +
  labs(
    x = "Seizoen (november–juni, weergegeven vanaf januari)",
    y = "Cumulatieve GDH"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text = element_text(color = "black"),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 9),
    plot.margin = margin(15, 15, 15, 15)
  )

print(p_anomaly1)

ggsave(
  filename = "afbeeldingen/seasonal_gdh_curve_2013_met_gemiddelde.png",
  plot = p_anomaly1,
  width = 18,
  height = 15,
  units = "cm",
  dpi = 1000,
  bg = "white"
)