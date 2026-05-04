
library(readxl)
library(dplyr)
library(lubridate)
library(zoo)
library(chillR)

stadium15_dates_R <- read.csv("data/stadium15_dates.csv")
temperature_hourly_R <- read.csv("data/temperature_hourly.csv")

#==================================================
# 1. DATA OPSCHONEN
#==================================================

temperature_hourly_R <- temperature_hourly_R %>%
  mutate(
    Datum = as.POSIXct(Datum, tz = "UTC"),
    Temp = as.numeric(Temp)
  ) %>%
  arrange(Datum)

stadium15_dates_R <- stadium15_dates_R %>%
  mutate(
    Datum_stadium15 = as.POSIXct(Datum_stadium15, tz = "UTC")
  )

temperature_hourly_R <- temperature_hourly_R %>%
  mutate(
    Temp = na.approx(Temp, x = Datum, na.rm = FALSE, rule = 2)
  )

if (any(is.na(temperature_hourly_R$Temp))) {
  stop("Er zitten nog NA-waarden in Temp na interpolatie.")
}

#==================================================
# 2. FUNCTIE DEFINIËREN
#==================================================

predict_bloom_dynamic_gdh <- function(temperature_hourly,
                                      stadium15_dates,
                                      Cr,
                                      Hr) {
  
  years <- sort(unique(stadium15_dates$Jaar))
  
  results_model <- data.frame(
    Jaar = years,
    predicted_date = as.POSIXct(rep(NA, length(years)), origin = "1970-01-01", tz = "UTC"),
    real_date = as.POSIXct(rep(NA, length(years)), origin = "1970-01-01", tz = "UTC"),
    error_days = NA_real_
  )
  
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
    
    if (is.na(start_idx)) next
    
    gdh_cumsum <- cumsum(gdh_hourly[start_idx:length(gdh_hourly)])
    forcing_idx_relative <- which(gdh_cumsum >= Hr)[1]
    
    if (is.na(forcing_idx_relative)) next
    
    end_idx <- start_idx + forcing_idx_relative - 1
    predicted_date <- temp_year$Datum[end_idx]
    
    real_date <- stadium15_dates %>%
      filter(Jaar == y) %>%
      pull(Datum_stadium15)
    
    if (length(real_date) == 0) next
    if (is.na(real_date[1])) next
    
    real_date <- real_date[1]
    
    error_days <- as.numeric(difftime(predicted_date, real_date, units = "days"))
    
    results_model[results_model$Jaar == y, "predicted_date"] <- predicted_date
    results_model[results_model$Jaar == y, "real_date"] <- real_date
    results_model[results_model$Jaar == y, "error_days"] <- error_days
  }
  
  valid_results <- results_model %>%
    filter(!is.na(error_days))
  
  rmse <- if (nrow(valid_results) == length(years)) {
    sqrt(mean(valid_results$error_days^2))
  } else {
    NA_real_
  }
  
  return(list(
    results = results_model,
    valid_results = valid_results,
    RMSE = rmse
  ))
}

#==================================================
# 3. MODEL RUNNEN
#==================================================

Cr <- 90
Hr <- 12250

output <- predict_bloom_dynamic_gdh(
  temperature_hourly = temperature_hourly_R,
  stadium15_dates = stadium15_dates_R,
  Cr = Cr,
  Hr = Hr
)

#==================================================
# 4. RESULTATEN
#==================================================

results <- output$results
valid_results <- output$valid_results
RMSE <- output$RMSE

error_summary <- output$valid_results %>%
  summarise(
    n_years = n(),
    
    mean_error = mean(error_days),                # bias --> te vroeg/laat
    mean_abs_error = mean(abs(error_days)),       # MAE  --> grootte van de fout
    rmse = sqrt(mean(error_days^2)),              # check
    
    sd_error = sd(error_days),
    
    min_error = min(error_days),
    max_error = max(error_days),
    
    p10 = quantile(error_days, 0.10),
    p50 = quantile(error_days, 0.50),
    p90 = quantile(error_days, 0.90)
  )