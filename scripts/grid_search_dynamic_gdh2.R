
library(readxl)
library(dplyr)
library(lubridate)
library(zoo)
library(chillR)

#==================================================
# 1. BESTAAND MODEL-SCRIPT INLADEN
#==================================================

source("scripts/dynamic_gdh_bloom_model2.R")

#==================================================
# 2. DATA INLADEN
#==================================================

temperature_hourly_R <- read.csv("data/temperature_hourly.csv") %>%
  mutate(
    Datum = as.POSIXct(Datum, tz = "UTC"),
    Temp = as.numeric(Temp)
  ) %>%
  arrange(Datum) %>%
  mutate(
    Temp = na.approx(Temp, x = Datum, na.rm = FALSE, rule = 2)
  )

stadium15_dates_R <- read.csv("data/stadium15_dates.csv") %>%
  mutate(
    Datum_stadium15 = as.Date(Datum_stadium15)
  )

# Controle
if (any(is.na(temperature_hourly_R$Temp))) {
  stop("Er zitten nog NA-waarden in Temp na interpolatie.")
}

target_years <- n_distinct(stadium15_dates_R$Jaar)

if (target_years != 13) {
  warning(paste("Aantal jaren in stadium15_dates_R is", target_years, "in plaats van 13."))
}

#==================================================
# 3. GRID DEFINIËREN
#==================================================

Cr_values <- seq(60, 100, by = 2)
Hr_values <- seq(10000, 15000, by = 250)

grid_results <- expand.grid(
  Cr = Cr_values,
  Hr = Hr_values
) %>%
  mutate(
    RMSE = NA_real_,
    n_valid_years = NA_integer_
  )

#==================================================
# 4. GRID SEARCH UITVOEREN
#==================================================

for (i in seq_len(nrow(grid_results))) {
  
  Cr_i <- grid_results$Cr[i]
  Hr_i <- grid_results$Hr[i]
  
  model_output <- predict_bloom_dynamic_gdh(
    temperature_hourly = temperature_hourly_R,
    stadium15_dates = stadium15_dates_R,
    Cr = Cr_i,
    Hr = Hr_i
  )
  
  n_valid <- sum(!is.na(model_output$results$error_days))
  
  grid_results$n_valid_years[i] <- n_valid
  
  # Alleen combinaties behouden die voor alle 13 jaren werken
  if (n_valid == target_years) {
    grid_results$RMSE[i] <- model_output$RMSE
  }
}

#==================================================
# 5. ALLEEN GELDIGE COMBINATIES BEHOUDEN
#==================================================

grid_results_valid <- grid_results %>%
  filter(
    n_valid_years == target_years,
    !is.na(RMSE)
  ) %>%
  arrange(RMSE)

#==================================================
# 6. BESTE MODEL
#==================================================

if (nrow(grid_results_valid) == 0) {
  warning("Geen enkele Cr-Hr combinatie kon alle 13 jaren voorspellen.")
  best_model <- data.frame()
} else {
  best_model <- grid_results_valid %>%
    slice(1)
}

print(best_model)

# Optioneel: top 10 beste combinaties
top_10_models <- grid_results_valid %>%
  slice_head(n = 10)

print(top_10_models)

#==================================================
# 7. OPTIONEEL OPSLAAN
#==================================================

# write.csv(grid_results, "grid_results_all.csv", row.names = FALSE)
# write.csv(grid_results_valid, "grid_results_valid_13years.csv", row.names = FALSE)
# write.csv(best_model, "best_model.csv", row.names = FALSE)
# write.csv(top_10_models, "top_10_models.csv", row.names = FALSE)

library(ggplot2)
# Zorg dat je beste model bestaat
best_model <- grid_results_valid %>%
  slice(1)

# Data voorbereiden
grid_results_plot <- grid_results %>%
  mutate(
    status = ifelse(n_valid_years == target_years, "Valid", "Invalid"),
    RMSE_plot = ifelse(status == "Valid", RMSE, NA_real_)
  )

# Plot 1 
p1 <- ggplot() +
  
  # Ongeldige combinaties (grijs)
  geom_tile(
    data = subset(grid_results_plot, status == "Invalid"),
    aes(x = Cr, y = Hr),
    fill = "grey80"
  ) +
  
  # Geldige combinaties (kleur op basis van RMSE)
  geom_tile(
    data = subset(grid_results_plot, status == "Valid"),
    aes(x = Cr, y = Hr, fill = RMSE_plot)
  ) +
  
  # 🔴 Punt = beste combinatie (minimum RMSE)
  geom_point(
    data = best_model,
    aes(x = Cr, y = Hr),
    color = "red",
    size = 4
  ) +
  
  scale_fill_viridis_c(
    option = "D",
    name = "RMSE"
  ) +
  
  labs(
    title = "Grid search heatmap (Dynamic model + GDH)",
    subtitle = "Grey = combinations not valid for all 13 years\nRed point = minimum RMSE",
    x = "Chilling requirement (Cr)",
    y = "Heat requirement (Hr)"
  ) +
  
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold")
  )

print(p1)

# Plot 2 
p3 <- ggplot() +
  
  # Ongeldige combinaties (grijs)
  geom_tile(
    data = subset(grid_results_plot, status == "Invalid"),
    aes(x = Cr, y = Hr),
    fill = "grey80"
  ) +
  
  # Geldige combinaties (kleur op basis van RMSE)
  geom_tile(
    data = subset(grid_results_plot, status == "Valid"),
    aes(x = Cr, y = Hr, fill = RMSE_plot)
  ) +
  
  # 🔴 Punt = beste combinatie (minimum RMSE)
  geom_point(
    data = best_model,
    aes(x = Cr, y = Hr),
    color = "red",
    size = 4
  ) +
  
  scale_fill_viridis_c(
    option = "D",
    name = "RMSE"
  ) +
  
  labs(
    x = "Chilling requirement (Cr)",
    y = "Heat requirement (Hr)",
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(color = "black"),
    legend.title = element_text(face = "bold"),
    plot.margin = margin(10, 10, 10, 10)
  )

# Plot tonen
print(p3)

#___________________

grid_results_plot <- grid_results %>%
  mutate(
    status = ifelse(
      n_valid_years == target_years & is.finite(RMSE),
      "Valid",
      "Invalid"
    ),
    RMSE_plot = ifelse(status == "Valid", RMSE, NA_real_)
  )

full_grid <- expand.grid(
  Cr = seq(
    min(grid_results_plot$Cr),
    max(grid_results_plot$Cr),
    by = unique(diff(sort(unique(grid_results_plot$Cr))))[1]
  ),
  Hr = seq(
    min(grid_results_plot$Hr),
    max(grid_results_plot$Hr),
    by = unique(diff(sort(unique(grid_results_plot$Hr))))[1]
  )
)

grid_results_plot_full <- merge(
  full_grid,
  grid_results_plot,
  by = c("Cr", "Hr"),
  all.x = TRUE
) %>%
  mutate(
    status = ifelse(
      is.na(status) | !is.finite(RMSE_plot),
      "Invalid",
      status
    )
  )

p5 <- ggplot() +
  geom_tile(
    data = subset(grid_results_plot_full, status == "Invalid"),
    aes(x = Cr, y = Hr),
    fill = "grey85",
    width = 2,
    height = 250
  ) +
  geom_tile(
    data = subset(grid_results_plot_full, status == "Valid"),
    aes(x = Cr, y = Hr, fill = RMSE_plot),
    width = 2,
    height = 250
  ) +
  
  geom_point(
    data = best_model,
    aes(x = Cr, y = Hr),
    shape = 21,
    fill = "red",
    color = "black",
    stroke = 0.7,
    size = 4.2
  ) +
  scale_fill_gradientn(
    colours = c(
      "#443A83",
      "#31688E",
      "#21918C",
      "#FDE725",
      "#FDAE61",
      "#D73027"
    ),
    values = scales::rescale(c(2.72, 3.2, 4.0, 15, 25, 35)),
    name = "RMSE",
    breaks = c(3, 6, 10, 20, 30),
    labels = c("3", "6", "10", "20", "30"),
    na.value = "grey85",
    guide = guide_colorbar(
      ticks = TRUE,
      frame.colour = "black",
      barheight = unit(4.5, "cm"),
      barwidth = unit(0.5, "cm")
    )
  ) +
  labs(
    x = "Chilling requirement (Cr)",
    y = "Heat requirement (Hr)"
  ) +
  coord_cartesian(expand = FALSE) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(face = "bold", margin = margin(r = 15)),
    axis.text = element_text(color = "black"),
    legend.title = element_text(face = "bold"),
    plot.margin = margin(15, 15, 15, 15)
  )

print(p5)

ggsave(
  filename = "afbeeldingen/gridsearch_heatmap6.png",
  plot = p5,
  width = 14,
  height = 10,
  units = "cm",
  dpi = 600,
  bg = "white"
)

a <- read.csv("data/loyo_results_dynamic_gdh.csv")

sum(is.na(grid_results_plot_full$status))
subset(grid_results_plot_full, is.na(status))