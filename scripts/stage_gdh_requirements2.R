

library(readxl)
library(dplyr)
library(lubridate)
library(zoo)
library(chillR)
library(tidyr)
library(patchwork)

#==================================================
# 1. FENOLOGIE DATA INLEZEN EN INTERPOLEREN
#==================================================

data <- read_excel("data/fenologie_view.xlsx") %>%
  rename(
    jaar = 1,
    datum = 2,
    stadium = 3
  )

data <- data %>%
  mutate(
    datum = as.Date(datum)
    # Als datum als Excel-getal staat, gebruik dan:
    # datum = as.Date(datum, origin = "1899-12-30")
  )

# Specifieke foute waarnemingen verwijderen
data_clean <- data %>%
  filter(!(jaar == 2020 & stadium %in% c(6, 8)))

# Enkel eerste waarneming per jaar en stadium behouden
data_first <- data_clean %>%
  group_by(jaar, stadium) %>%
  slice_min(datum, with_ties = FALSE) %>%
  ungroup()

# Interpolatie van ontbrekende stadia per jaar
data_interpolated <- data_first %>%
  group_by(jaar) %>%
  do({
    df <- .
    
    stadium_known <- df$stadium
    datum_known <- df$datum
    
    stadium_full <- seq(min(stadium_known), max(stadium_known))
    
    datum_interp <- as.Date(
      approx(
        x = stadium_known,
        y = as.numeric(datum_known),
        xout = stadium_full,
        method = "linear",
        rule = 1
      )$y,
      origin = "1970-01-01"
    )
    
    data.frame(
      jaar = df$jaar[1],
      stadium = stadium_full,
      datum_interp = datum_interp
    )
  }) %>%
  ungroup()

#==================================================
# 2. TEMPERATUURDATA INLEZEN EN OPSCHONEN
#==================================================

# Pas dit bestand aan naar jouw echte bestandsnaam
temperature_hourly_R <- read.csv("data/temperature_hourly.csv")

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
# 3. FUNCTIE: HOURLY TRACE OPBOUWEN
#==================================================

build_hourly_dynamic_gdh_trace <- function(temperature_hourly, Cr) {
  
  years <- temperature_hourly %>%
    mutate(
      jaar = ifelse(month(Datum) >= 11, year(Datum) + 1, year(Datum))
    ) %>%
    pull(jaar) %>%
    unique() %>%
    sort()
  
  all_results <- list()
  
  for (y in years) {
    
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
    start_idx <- which(cp_cumsum >= Cr)[1]
    
    cr_reached <- rep(FALSE, nrow(temp_year))
    gdh_cumsum <- rep(0, nrow(temp_year))
    
    if (!is.na(start_idx)) {
      cr_reached[start_idx:nrow(temp_year)] <- TRUE
      gdh_cumsum[start_idx:nrow(temp_year)] <- cumsum(gdh_hourly[start_idx:nrow(temp_year)])
    }
    
    result_year <- data.frame(
      jaar = y,
      Datum = temp_year$Datum,
      Temp = temp_year$Temp,
      cp_hourly = cp_hourly,
      cp_cumsum = cp_cumsum,
      cr_reached = cr_reached,
      gdh_hourly = gdh_hourly,
      gdh_cumsum = gdh_cumsum
    )
    
    all_results[[as.character(y)]] <- result_year
  }
  
  bind_rows(all_results)
}

#==================================================
# 4. FUNCTIE: GDH PER STADIUM BEREKENEN
#==================================================

calculate_gdh_per_stage <- function(temperature_hourly,
                                    phenology_data,
                                    Cr) {
  
  hourly_trace <- build_hourly_dynamic_gdh_trace(
    temperature_hourly = temperature_hourly,
    Cr = Cr
  )
  
  if (nrow(hourly_trace) == 0) {
    stop("Geen bruikbare hourly trace opgebouwd.")
  }
  
  phenology_data <- phenology_data %>%
    mutate(datum_interp = as.Date(datum_interp)) %>%
    arrange(jaar, stadium, datum_interp)
  
  stage_results <- phenology_data %>%
    rowwise() %>%
    do({
      jaar_i <- .$jaar
      stadium_i <- .$stadium
      datum_i <- .$datum_interp
      
      trace_year <- hourly_trace %>%
        filter(jaar == jaar_i) %>%
        arrange(Datum)
      
      if (nrow(trace_year) == 0) {
        return(data.frame(
          jaar = jaar_i,
          stadium = stadium_i,
          datum_interp = datum_i,
          cp_reached = NA,
          cp_cumsum = NA_real_,
          gdh_required = NA_real_
        ))
      }
      
      target_datetime <- as.POSIXct(
        paste0(as.character(datum_i), " 23:00:00"),
        tz = "UTC"
      )
      
      trace_until_stage <- trace_year %>%
        filter(Datum <= target_datetime)
      
      if (nrow(trace_until_stage) == 0) {
        return(data.frame(
          jaar = jaar_i,
          stadium = stadium_i,
          datum_interp = datum_i,
          cp_reached = NA,
          cp_cumsum = NA_real_,
          gdh_required = NA_real_
        ))
      }
      
      last_row <- trace_until_stage %>%
        slice_tail(n = 1)
      
      data.frame(
        jaar = jaar_i,
        stadium = stadium_i,
        datum_interp = datum_i,
        cp_reached = last_row$cr_reached,
        cp_cumsum = last_row$cp_cumsum,
        gdh_required = last_row$gdh_cumsum
      )
    }) %>%
    ungroup()
  
  stage_results
}

#==================================================
# 5. GEBRUIK
#==================================================

Cr <- 90

# Volledige tabel met alle stadia
gdh_per_stage_all <- calculate_gdh_per_stage(
  temperature_hourly = temperature_hourly_R,
  phenology_data = data_interpolated,
  Cr = Cr
)

# Analyse-tabel beperkt tot stadium 16
gdh_per_stage <- gdh_per_stage_all %>%
  filter(stadium <= 15)

#==================================================
# 6. RESULTATEN BEKIJKEN
#==================================================

gdh_summary <- gdh_per_stage %>%
  group_by(stadium) %>%
  summarise(
    n_jaren = sum(!is.na(gdh_required)),
    mean_gdh_required = mean(gdh_required, na.rm = TRUE),
    sd_gdh_required = sd(gdh_required, na.rm = TRUE),
    .groups = "drop"
  )

#==================================================
# 6A. MAX GDH PER JAAR OP BASIS VAN HOOGST WAARGENOMEN STADIUM
#==================================================

# Hoogste werkelijk waargenomen stadium per jaar bepalen
max_observed_stage <- data_first %>%
  group_by(jaar) %>%
  summarise(
    max_stadium_observed = max(stadium, na.rm = TRUE),
    .groups = "drop"
  )

# GDH op dat hoogste waargenomen stadium ophalen
max_gdh_per_year <- gdh_per_stage_all %>%
  inner_join(max_observed_stage, by = "jaar") %>%
  filter(stadium == max_stadium_observed) %>%
  select(
    jaar,
    max_stadium_observed,
    datum_interp,
    cp_reached,
    cp_cumsum,
    max_gdh_year = gdh_required
  ) %>%
  arrange(jaar)

#==================================================
# 7 tabel voor bootstrap 
#==================================================

gdh_stage_info <- gdh_per_stage %>%
  group_by(stadium) %>%
  summarise(
    n = sum(!is.na(gdh_required)),
    p10 = quantile(gdh_required, 0.10, na.rm = TRUE),
    p25 = quantile(gdh_required, 0.25, na.rm = TRUE),
    p50 = quantile(gdh_required, 0.50, na.rm = TRUE),
    p75 = quantile(gdh_required, 0.75, na.rm = TRUE),
    p90 = quantile(gdh_required, 0.90, na.rm = TRUE),
    gdh_values = list(gdh_required),
    .groups = "drop"
  )

#_______________________________________________________________________________
#plot___________________________________________________________________________
#_______________________________________________________________________________
library(ggplot2)

ggplot(gdh_per_stage, aes(x = factor(stadium), y = gdh_required)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.6) +
  labs(
    title = "Cumulative GDH per phenological stage",
    x = "Phenological stage",
    y = "Cumulative GDH"
  ) +
  theme_minimal()

gdh_stage15 <- gdh_per_stage %>%
  filter(stadium == 15)

p10 <- quantile(gdh_stage15$gdh_required, 0.10, na.rm = TRUE)
p50 <- quantile(gdh_stage15$gdh_required, 0.50, na.rm = TRUE)
p90 <- quantile(gdh_stage15$gdh_required, 0.90, na.rm = TRUE)

#___________________________________________________________________________________________

p1 <- ggplot(gdh_per_stage, aes(x = factor(stadium), y = gdh_required)) +
  
  geom_boxplot(outlier.shape = NA, fill = "grey85") +
  
  geom_jitter(width = 0.15, alpha = 0.6) +
  
  labs(
    x = "Fenologisch stadium",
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
#____________________________________________________________________________________________

gdh_per_stage_plot <- gdh_per_stage %>%
  mutate(
    jaar_type = case_when(
      jaar == 2020 ~ "2020",
      jaar == 2019 ~ "2019",
      TRUE ~ "Overige jaren"
    )
  )

theme_bachproef <- theme_minimal(base_size = 12) +
  theme(
    # ❌ alle rasterlijnen uit
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # ✅ assen zichtbaar maken
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text = element_text(color = "black"),
    
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 9),
    
    plot.margin = margin(15, 15, 15, 15)
  )

p4 <- ggplot(gdh_per_stage_plot, aes(x = factor(stadium), y = gdh_required)) +
  
  geom_boxplot(outlier.shape = NA, fill = "grey85") +
  
  geom_jitter(
    data = subset(gdh_per_stage_plot, jaar_type == "Overige jaren"),
    aes(color = jaar_type),
    width = 0.15,
    alpha = 0.5,
    size = 1.8
  ) +
  
  geom_jitter(
    data = subset(gdh_per_stage_plot, jaar_type == "2019"),
    aes(color = jaar_type),
    width = 0.15,
    alpha = 0.9,
    size = 2.4
  ) +
  
  geom_jitter(
    data = subset(gdh_per_stage_plot, jaar_type == "2020"),
    aes(color = jaar_type),
    width = 0.15,
    alpha = 0.9,
    size = 2.4
  ) +
  
  scale_color_manual(
    values = c(
      "Overige jaren" = "grey40",
      "2020" = "darkblue",
      "2019" = "darkorange"
    ),
    name = "Jaar"
  ) +
  
  labs(
    x = "Fenologisch stadium",
    y = "Cumulatieve GDH"
  ) +
  
  scale_y_continuous(
    breaks = seq(
      0,
      ceiling(max(gdh_per_stage_plot$gdh_required, na.rm = TRUE) / 2500) * 2500,
      by = 2500
    )
  ) +
  
  theme_bachproef +
  theme(
    legend.position = "right",
    legend.direction = "vertical",
    legend.key.width = unit(0.6, "cm")
  )

plot(p4)

ggsave(
  filename = "afbeeldingen/gdh_per_stage_boxplot_kleur.png",
  plot = p4,
  width = 16,
  height = 12,
  units = "cm",
  dpi = 1000,
  bg = "white"
)

#___________________________________________________________________________________________
ggplot(gdh_stage15, aes(x = gdh_required)) +
  geom_histogram(
    bins = 6,
    fill = "grey80",
    color = "black"
  ) +
  geom_jitter(
    aes(y = 0),
    height = 0.2,
    alpha = 0.7
  ) +
  geom_vline(xintercept = p10, linetype = "dashed", alpha = 0.7) +
  geom_vline(xintercept = p50, linewidth = 1) +
  geom_vline(xintercept = p90, linetype = "dashed", alpha = 0.7) +
  labs(
    title = "Distribution of cumulative GDH at stage 15",
    subtitle = "Dashed lines indicate the 10th and 90th percentiles; solid line indicates the median",
    x = "Cumulative GDH at stage 15",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
  panel.grid.major = element_blank(),
  panel.grid.minor = element_blank(),
  axis.line = element_line(color = "black"),
  axis.ticks = element_line(color = "black")
)

#____________________________________________________________________________________________

p2 <- ggplot(gdh_stage15, aes(x = gdh_required)) +
  geom_histogram(
    bins = 6,
    fill = "grey85",
    color = "black"
  ) +
  geom_jitter(
    aes(y = 0),
    height = 0.2,
    alpha = 0.7
  ) +
  geom_vline(xintercept = p10, linetype = "dashed", alpha = 0.7) +
  geom_vline(xintercept = p50, linewidth = 1) +
  geom_vline(xintercept = p90, linetype = "dashed", alpha = 0.7) +
  labs(
    x = "Cumulatieve GDH bij stadium 15",
    y = "Frequentie"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),   # ← hier zat het probleem
    
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text = element_text(color = "black"),
    
    plot.margin = margin(15, 15, 15, 15)
  )

print(p2)

ggsave(
  filename = "afbeeldingen/histogram_stage15.png",
  plot = p2,
  width = 16,
  height = 12,
  units = "cm",
  dpi = 1000,
  bg = "white",
  type = "cairo"
)

#___________________________________________________________________________

gdh_stage_info_export <- gdh_stage_info %>%
  mutate(
    gdh_values = sapply(gdh_values, function(x) {
      paste(round(x, 2), collapse = ";")
    })
  )

# Opslaan
#write.csv(
#  gdh_stage_info_export,
#  "data/gdh_stage_info2.csv",
#  row.names = FALSE)

#write.csv(
#  gdh_per_stage,
#  "data/gdh_per_stage2.csv",
#  row.names = FALSE)

#________________________________________________________________________________

obs_per_year <- data_first %>%
  group_by(jaar) %>%
  summarise(
    n_observaties = n(),
    .groups = "drop"
  )

p_obs <- ggplot(obs_per_year, aes(x = factor(jaar), y = n_observaties)) +
  geom_col(
    fill = "grey85",
    color = "black",
    width = 0.75
  ) +
  geom_text(
    aes(label = n_observaties),
    vjust = -0.3,
    size = 3
  ) +
  labs(
    x = "Jaar",
    y = "Aantal effectieve waarnemingen"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(color = "black"),
    plot.margin = margin(10, 10, 10, 10)
  )

print(p_obs)

#ggsave(
#  filename = "afbeeldingen/aantal_waarnemingen_per_jaar.png",
#  plot = p_obs,
#  width = 16,
#  height = 12,
#  units = "cm",
#  dpi = 600,
#  bg = "white"
#)

#________________________________________________________________
library(dplyr)
library(tidyr)
library(ggplot2)

#--------------------------------------------
# 1. Data voorbereiden
#--------------------------------------------

years  <- sort(unique(data_first$jaar))
stages <- sort(unique(data_first$stadium))

# Aanwezigheid per jaar-stadium
obs_stage_year <- data_first %>%
  transmute(jaar, stadium, status = "Waargenomen") %>%
  distinct() %>%
  complete(
    jaar = years,
    stadium = stages,
    fill = list(status = "Niet waargenomen")
  )

# Totalen per jaar
obs_per_year <- obs_stage_year %>%
  group_by(jaar) %>%
  summarise(
    totaal = sum(status == "Waargenomen"),
    .groups = "drop"
  )

# Totalen per stadium
obs_per_stage <- obs_stage_year %>%
  group_by(stadium) %>%
  summarise(
    totaal = sum(status == "Waargenomen"),
    .groups = "drop"
  )

n_years  <- length(years)
n_stages <- length(stages)

# Hoofdheatmap
heatmap_data <- obs_stage_year %>%
  mutate(
    x = match(jaar, years),
    y = match(stadium, stages)
  )

# Bovenste rij met kolomtotalen
top_total_data <- obs_per_year %>%
  mutate(
    x = match(jaar, years),
    y = n_stages + 1,
    status = "Totalen"
  )

# Rechter kolom met rijtotalen
right_total_data <- obs_per_stage %>%
  mutate(
    x = n_years + 1,
    y = match(stadium, stages),
    status = "Totalen"
  )

# Alles samen voor de tile-laag
tile_data <- bind_rows(
  heatmap_data %>% transmute(x, y, status),
  top_total_data %>% transmute(x, y, status),
  right_total_data %>% transmute(x, y, status)
)

#--------------------------------------------
# 2. Plot
#--------------------------------------------

p_obs_final <- ggplot() +
  
  geom_tile(
    data = tile_data,
    aes(x = x, y = y, fill = status),
    color = "white",
    linewidth = 0.3
  ) +
  
  # Tekst in bovenste totalenrij
  geom_text(
    data = top_total_data,
    aes(x = x, y = y, label = totaal),
    fontface = "bold",
    size = 3.6
  ) +
  
  # Tekst in rechter totalenkolom
  geom_text(
    data = right_total_data,
    aes(x = x, y = y, label = totaal),
    fontface = "bold",
    size = 3.6
  ) +
  
  scale_fill_manual(
    values = c(
      "Niet waargenomen" = "grey88",
      "Waargenomen" = "#31688E",
      "Totalen" = "#E6E0A8"
    ),
    breaks = c("Niet waargenomen", "Waargenomen", "Totalen"),
    name = NULL
  ) +
  
  scale_x_continuous(
    breaks = 1:n_years,
    labels = years,
    expand = expansion(add = c(0.8, 0.8))
  ) +
  
  scale_y_continuous(
    breaks = 1:n_stages,
    labels = stages,
    expand = expansion(add = c(0.8, 0.8))
  ) +
  
  coord_cartesian(clip = "off") +
  
  labs(
    x = "Jaar",
    y = "Fenologisch stadium"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text.x = element_text(color = "black", margin = margin(t = 6)),
    axis.text.y = element_text(color = "black", margin = margin(r = 6)),
    
    legend.position = "bottom",
    legend.text = element_text(size = 9),
    
    plot.margin = margin(15, 15, 15, 15)
  )

print(p_obs_final)

ggsave(
  filename = "afbeeldingen/observaties_per_jaar_stadium.png",
  plot = p_obs_final,
  width = 18,
  height = 18,
  units = "cm",
  dpi = 600,
  bg = "white"
)

#--------------------------

library(dplyr)
library(ggplot2)
library(lubridate)

# Data voorbereiden
feno_plot <- data_interpolated %>%
  mutate(
    jaar_type = case_when(
      jaar == 2020 ~ "2020",
      jaar == 2019 ~ "2019",
      TRUE ~ "Overige jaren"
    ),
    maand = month(datum_interp),
    dag = day(datum_interp),
    datum_seizoen = case_when(
      maand >= 11 ~ as.Date(sprintf("2000-%02d-%02d", maand, dag)),
      TRUE        ~ as.Date(sprintf("2001-%02d-%02d", maand, dag))
    )
  )

obs_points <- data_first %>%
  mutate(
    jaar_type = case_when(
      jaar == 2020 ~ "2020",
      jaar == 2019 ~ "2019",
      TRUE ~ "Overige jaren"
    ),
    maand = month(datum),
    dag = day(datum),
    datum_seizoen = case_when(
      maand >= 11 ~ as.Date(sprintf("2000-%02d-%02d", maand, dag)),
      TRUE        ~ as.Date(sprintf("2001-%02d-%02d", maand, dag))
    )
  )

# X-as laten starten en eindigen op basis van de waarnemingen
x_min <- min(obs_points$datum_seizoen, na.rm = TRUE)
x_max <- max(obs_points$datum_seizoen, na.rm = TRUE)

# Gemiddelde datum per stadium berekenen
mean_feno <- feno_plot %>%
  group_by(stadium) %>%
  summarise(
    mean_date_num = mean(as.numeric(datum_seizoen), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    mean_date = as.Date(mean_date_num, origin = "1970-01-01")
  ) %>%
  arrange(stadium)

# Plot
p_feno_datum <- ggplot() +
  
  # Overige jaren op achtergrond
  geom_line(
    data = subset(feno_plot, jaar_type == "Overige jaren"),
    aes(x = datum_seizoen, y = stadium, group = jaar, color = jaar_type),
    alpha = 0.35,
    linewidth = 0.5
  ) +
  
  # Zwarte gemiddelde lijn op basis van gemiddelde datum per stadium
  geom_line(
    data = mean_feno,
    aes(x = mean_date, y = stadium),
    color = "black",
    linewidth = 1.1
  ) +
  
  # Gemiddelde punten
  geom_point(
    data = mean_feno,
    aes(x = mean_date, y = stadium),
    color = "black",
    size = 1.8
  ) +
  
  # 2017
  geom_line(
    data = subset(feno_plot, jaar_type == "2019"),
    aes(x = datum_seizoen, y = stadium, group = jaar, color = jaar_type),
    linewidth = 0.8
  ) +
  
  # 2020
  geom_line(
    data = subset(feno_plot, jaar_type == "2020"),
    aes(x = datum_seizoen, y = stadium, group = jaar, color = jaar_type),
    linewidth = 0.8
  ) +
  
  # Punten van oorspronkelijke observaties
  geom_point(
    data = subset(obs_points, jaar_type == "Overige jaren"),
    aes(x = datum_seizoen, y = stadium, color = jaar_type),
    alpha = 0.35,
    size = 1.1
  ) +
  geom_point(
    data = subset(obs_points, jaar_type == "2019"),
    aes(x = datum_seizoen, y = stadium, color = jaar_type),
    size = 1.6
  ) +
  geom_point(
    data = subset(obs_points, jaar_type == "2020"),
    aes(x = datum_seizoen, y = stadium, color = jaar_type),
    size = 1.6
  ) +
  
  scale_color_manual(
    values = c(
      "Overige jaren" = "grey70",
      "2019" = "darkorange",
      "2020" = "darkblue"
    ),
    name = "Jaar"
  ) +
  
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%b",
    limits = c(x_min, x_max),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  
  scale_y_continuous(
    breaks = 0:19,
    limits = c(0, 19)
  ) +
  
  labs(
    x = "Datum",
    y = "Fenologisch stadium"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text = element_text(color = "black"),
    
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 9),
    plot.margin = margin(15, 15, 15, 15)
  )

print(p_feno_datum)

ggsave(
  filename = "afbeeldingen/fenologie_stadium_vs_datum.png",
  plot = p_feno_datum,
  width = 15,
  height = 15,
  units = "cm",
  dpi = 1000,
  bg = "white"
)

library(dplyr)
library(ggplot2)
library(lubridate)

# Data voorbereiden
feno_plot <- data_interpolated %>%
  mutate(
    jaar_type = case_when(
      jaar == 2013 ~ "2013",
      TRUE ~ "Overige jaren"
    ),
    maand = month(datum_interp),
    dag = day(datum_interp),
    datum_seizoen = case_when(
      maand >= 11 ~ as.Date(sprintf("2000-%02d-%02d", maand, dag)),
      TRUE        ~ as.Date(sprintf("2001-%02d-%02d", maand, dag))
    )
  )

obs_points <- data_first %>%
  mutate(
    jaar_type = case_when(
      jaar == 2013 ~ "2013",
      TRUE ~ "Overige jaren"
    ),
    maand = month(datum),
    dag = day(datum),
    datum_seizoen = case_when(
      maand >= 11 ~ as.Date(sprintf("2000-%02d-%02d", maand, dag)),
      TRUE        ~ as.Date(sprintf("2001-%02d-%02d", maand, dag))
    )
  )

# X-as limieten
x_min <- min(obs_points$datum_seizoen, na.rm = TRUE)
x_max <- max(obs_points$datum_seizoen, na.rm = TRUE)

# Gemiddelde datum per stadium
mean_feno <- feno_plot %>%
  group_by(stadium) %>%
  summarise(
    mean_date_num = mean(as.numeric(datum_seizoen), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    mean_date = as.Date(mean_date_num, origin = "1970-01-01")
  ) %>%
  arrange(stadium)

# Plot
p_feno_datum <- ggplot() +
  
  # Overige jaren
  geom_line(
    data = subset(feno_plot, jaar_type == "Overige jaren"),
    aes(x = datum_seizoen, y = stadium, group = jaar, color = jaar_type),
    alpha = 0.35,
    linewidth = 0.5
  ) +
  
  # 2013
  geom_line(
    data = subset(feno_plot, jaar_type == "2013"),
    aes(x = datum_seizoen, y = stadium, group = jaar, color = jaar_type),
    linewidth = 0.9
  ) +
  
  # Gemiddelde lijn (in legenda!)
  geom_line(
    data = mean_feno,
    aes(x = mean_date, y = stadium, color = "Gemiddelde"),
    linewidth = 1.2
  ) +
  
  # Gemiddelde punten
  geom_point(
    data = mean_feno,
    aes(x = mean_date, y = stadium, color = "Gemiddelde"),
    size = 2
  ) +
  
  # Observatiepunten
  geom_point(
    data = subset(obs_points, jaar_type == "Overige jaren"),
    aes(x = datum_seizoen, y = stadium, color = jaar_type),
    alpha = 0.35,
    size = 1.1
  ) +
  geom_point(
    data = subset(obs_points, jaar_type == "2013"),
    aes(x = datum_seizoen, y = stadium, color = jaar_type),
    size = 1.6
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
  
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%b",
    limits = c(x_min, x_max),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  
  scale_y_continuous(
    breaks = 0:19,
    limits = c(0, 19)
  ) +
  
  labs(
    x = "Datum",
    y = "Fenologisch stadium"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text = element_text(color = "black"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 9),
    plot.margin = margin(15, 15, 15, 15)
  )

print(p_feno_datum)

ggsave(
  filename = "afbeeldingen/fenologie_stadium_vs_datum_2013.png",
  plot = p_feno_datum,
  width = 15,
  height = 15,
  units = "cm",
  dpi = 1000,
  bg = "white"
)

#PPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPPP
gdh_per_stage_plot <- gdh_per_stage %>%
  mutate(
    jaar_type = case_when(
      jaar == 2013 ~ "2013",
      TRUE ~ "Overige jaren"
    )
  )

theme_bachproef <- theme_minimal(base_size = 12) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text = element_text(color = "black"),
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 9),
    plot.margin = margin(15, 15, 15, 15)
  )

p4 <- ggplot(gdh_per_stage_plot, aes(x = factor(stadium), y = gdh_required)) +
  
  geom_boxplot(outlier.shape = NA, fill = "grey85") +
  
  geom_jitter(
    data = subset(gdh_per_stage_plot, jaar_type == "Overige jaren"),
    aes(color = jaar_type),
    width = 0.15,
    alpha = 0.5,
    size = 1.8
  ) +
  
  geom_jitter(
    data = subset(gdh_per_stage_plot, jaar_type == "2013"),
    aes(color = jaar_type),
    width = 0.15,
    alpha = 0.9,
    size = 2.4
  ) +
  
  scale_color_manual(
    values = c(
      "Overige jaren" = "grey40",
      "2013" = "darkgreen"
    ),
    breaks = c("2013", "Overige jaren"),
    name = "Jaar"
  ) +
  
  labs(
    x = "Fenologisch stadium",
    y = "Cumulatieve GDH"
  ) +
  
  scale_y_continuous(
    breaks = seq(
      0,
      ceiling(max(gdh_per_stage_plot$gdh_required, na.rm = TRUE) / 2500) * 2500,
      by = 2500
    )
  ) +
  
  theme_bachproef +
  theme(
    legend.position = "right",
    legend.direction = "vertical",
    legend.key.width = unit(0.6, "cm")
  )

plot(p4)

ggsave(
  filename = "afbeeldingen/gdh_per_stage_boxplot_2013.png",
  plot = p4,
  width = 16,
  height = 12,
  units = "cm",
  dpi = 1000,
  bg = "white"
)