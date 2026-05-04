

library(dplyr)
library(zoo)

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

if (any(is.na(temperature_hourly_R$Temp))) {
  stop("Er zitten nog NA-waarden in Temp na interpolatie.")
}

years <- sort(unique(stadium15_dates_R$Jaar))

if (length(years) != 13) {
  warning(paste("Aantal jaren is", length(years), "in plaats van 13."))
}

#==================================================
# 3. HULPFUNCTIE: ÉÉN JAAR VOORSPELLEN
#==================================================

predict_single_year_dynamic_gdh <- function(temperature_hourly, year, Cr, Hr) {
  
  start_date <- as.POSIXct(paste0(year - 1, "-11-01 00:00:00"), tz = "UTC")
  end_date   <- as.POSIXct(paste0(year, "-06-30 23:00:00"), tz = "UTC")
  
  temp_year <- temperature_hourly %>%
    filter(Datum >= start_date, Datum <= end_date) %>%
    arrange(Datum)
  
  if (nrow(temp_year) == 0) return(NA)
  if (any(is.na(temp_year$Temp))) return(NA)
  
  cp_hourly  <- Dynamic_Model(HourTemp = temp_year$Temp, summ = FALSE)
  gdh_hourly <- GDH_model(HourTemp = temp_year$Temp, summ = FALSE)
  
  if (length(cp_hourly) != nrow(temp_year)) return(NA)
  if (length(gdh_hourly) != nrow(temp_year)) return(NA)
  if (any(is.na(cp_hourly)) || any(is.na(gdh_hourly))) return(NA)
  
  cp_cumsum <- cumsum(cp_hourly)
  start_idx <- which(cp_cumsum >= Cr)[1]
  
  if (is.na(start_idx)) return(NA)
  
  gdh_cumsum_after_cr <- cumsum(gdh_hourly[start_idx:nrow(temp_year)])
  forcing_idx_relative <- which(gdh_cumsum_after_cr >= Hr)[1]
  
  if (is.na(forcing_idx_relative)) return(NA)
  
  end_idx <- start_idx + forcing_idx_relative - 1
  
  temp_year$Datum[end_idx]
}

#==================================================
# 4. GRID DEFINIËREN
#==================================================

Cr_values <- seq(50, 120, by = 2)
Hr_values <- seq(10000, 15000, by = 250)

#==================================================
# 5. LEAVE-ONE-YEAR-OUT VALIDATIE
#==================================================

loyo_results <- data.frame(
  test_year = years,
  best_Cr = NA_real_,
  best_Hr = NA_real_,
  train_RMSE = NA_real_,
  predicted_date = as.POSIXct(rep(NA, length(years)), origin = "1970-01-01", tz = "UTC"),
  real_date = as.POSIXct(rep(NA, length(years)), origin = "1970-01-01", tz = "UTC"),
  error_days = NA_real_
)

for (test_year in years) {
  
  cat("LOYO voor testjaar:", test_year, "\n")
  
  # Trainingsdata = alle jaren behalve testjaar
  training_data <- stadium15_dates_R %>%
    filter(Jaar != test_year)
  
  target_train_years <- n_distinct(training_data$Jaar)
  
  # Grid search op trainingsjaren
  grid_results <- expand.grid(
    Cr = Cr_values,
    Hr = Hr_values
  ) %>%
    mutate(
      RMSE = NA_real_,
      n_valid_years = NA_integer_
    )
  
  for (i in seq_len(nrow(grid_results))) {
    
    Cr_i <- grid_results$Cr[i]
    Hr_i <- grid_results$Hr[i]
    
    model_output <- predict_bloom_dynamic_gdh(
      temperature_hourly = temperature_hourly_R,
      stadium15_dates = training_data,
      Cr = Cr_i,
      Hr = Hr_i
    )
    
    n_valid <- sum(!is.na(model_output$results$error_days))
    
    grid_results$n_valid_years[i] <- n_valid
    
    # Alleen combinaties behouden die voor alle trainingsjaren werken
    if (n_valid == target_train_years) {
      grid_results$RMSE[i] <- model_output$RMSE
    }
  }
  
  grid_results_valid <- grid_results %>%
    filter(
      n_valid_years == target_train_years,
      !is.na(RMSE)
    ) %>%
    arrange(RMSE)
  
  # Als geen geldige combinatie bestaat, volgend jaar
  if (nrow(grid_results_valid) == 0) {
    warning(paste("Geen geldige Cr-Hr combinatie voor testjaar", test_year))
    next
  }
  
  best_model <- grid_results_valid %>%
    slice(1)
  
  best_Cr_i <- best_model$Cr
  best_Hr_i <- best_model$Hr
  best_train_rmse_i <- best_model$RMSE
  
  # Voorspel het weggelaten jaar met de beste trainingscombinatie
  predicted_date_i <- predict_single_year_dynamic_gdh(
    temperature_hourly = temperature_hourly_R,
    year = test_year,
    Cr = best_Cr_i,
    Hr = best_Hr_i
  )
  
  real_date_i <- stadium15_dates_R %>%
    filter(Jaar == test_year) %>%
    pull(Datum_stadium15)
  
  if (length(real_date_i) == 0) next
  real_date_i <- as.POSIXct(real_date_i[1], tz = "UTC")
  
  error_days_i <- if (!is.na(predicted_date_i)) {
    as.numeric(difftime(predicted_date_i, real_date_i, units = "days"))
  } else {
    NA_real_
  }
  
  loyo_results[loyo_results$test_year == test_year, "best_Cr"] <- best_Cr_i
  loyo_results[loyo_results$test_year == test_year, "best_Hr"] <- best_Hr_i
  loyo_results[loyo_results$test_year == test_year, "train_RMSE"] <- best_train_rmse_i
  loyo_results[loyo_results$test_year == test_year, "predicted_date"] <- predicted_date_i
  loyo_results[loyo_results$test_year == test_year, "real_date"] <- real_date_i
  loyo_results[loyo_results$test_year == test_year, "error_days"] <- error_days_i
}

#==================================================
# 6. ALGEMENE LOYO VALIDATIE
#==================================================

valid_loyo <- loyo_results %>%
  filter(!is.na(error_days))

loyo_rmse <- if (nrow(valid_loyo) == length(years)) {
  sqrt(mean(valid_loyo$error_days^2))
} else {
  NA_real_
}

loyo_mae <- if (nrow(valid_loyo) == length(years)) {
  mean(abs(valid_loyo$error_days))
} else {
  NA_real_
}

cat("\n")
cat("Aantal geldige LOYO voorspellingen:", nrow(valid_loyo), "van", length(years), "\n")
cat("LOYO RMSE:", loyo_rmse, "\n")
cat("LOYO MAE:", loyo_mae, "\n")

print(loyo_results)

#==================================================
# 7. OPTIONEEL OPSLAAN
#==================================================

#write.csv(loyo_results, "data/loyo_results_dynamic_gdh.csv", row.names = FALSE)
