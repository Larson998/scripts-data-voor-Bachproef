library(readxl)
library(dplyr)
library(lubridate)
library(zoo)
library(chillR)
library(ggplot2)

#==================================================
# 1. TEMPERATUURDATA 30 jaar INLEZEN EN OPSCHONEN
#==================================================

temperature_hourly30_R <- read.csv("data/temperature_hourly_30jaar.csv")

temperature_hourly30_R <- temperature_hourly30_R %>%
  mutate(
    Datum = as.POSIXct(Datum, tz = "UTC"),
    Temp = as.numeric(Temp)
  ) %>%
  arrange(Datum) %>%
  mutate(
    Temp = na.approx(Temp, x = Datum, na.rm = FALSE, rule = 2)
  ) 

if (any(is.na(temperature_hourly30_R$Temp))) {
  stop("Er zitten nog NA-waarden in Temp na interpolatie.")
}


library(readxl)
library(dplyr)
library(lubridate)
library(zoo)
library(chillR)
library(ggplot2)

#==================================================
# 2. TEMPERATUURDATA huidig jaar INLEZEN EN OPSCHONEN
#==================================================

temperature_hourly_nieuw <- read.csv("data/temperature_hourly_nieuw.csv")

temperature_hourly_nieuw <- temperature_hourly_nieuw %>%
  mutate(
    Datum = as.POSIXct(Datum, tz = "UTC"),
    Temp = as.numeric(Temp)
  ) %>%
  arrange(Datum) %>%
  mutate(
    Temp = na.approx(Temp, x = Datum, na.rm = FALSE, rule = 2)
  ) 

if (any(is.na(temperature_hourly_nieuw$Temp))) {
  stop("Er zitten nog NA-waarden in Temp na interpolatie.")
}

#==================================================
# 3. Uitvoering
#==================================================

groeidata <- data.frame (data = c("2025-11-25 12:00:00","2026-02-13 12:00:00","2026-02-17 12:00:00","2026-02-25 12:00:00","2026-03-03 12:00:00","2026-03-09 12:00:00","2026-03-12 12:00:00",
               "2026-03-18 12:00:00","2026-03-26 12:00:00","2026-03-29 12:00:00","2026-04-06 12:00:00","2026-04-12 12:00:00"), stadium = c(0,0,1,1,2,3,4,4,6,7,8,8))
H_accuraat <- data.frame(goed = character(0))

groeiseizoen26 <- data.frame() 
remaining_GDH <- 1


n <- 100

for (i in groeidata$data) {
  

  datum <- as.POSIXct(i, tz = "UTC")
  print(i)
  startjaar <- ifelse(month(datum) >= 11, year(datum), year(datum) - 1)
  eindjaar <- ifelse(month(datum) >= 11, year(datum) + 1, year(datum))
  
  start_date <- as.POSIXct(paste0(startjaar, "-11-01 00:00:00"), tz = "UTC")
  end_date   <- as.POSIXct(datum, tz = "UTC")
  
  
  temp_year <- temperature_hourly_nieuw %>%   #normaal gezien hier dan werken met nieuwe weerdata ingeladen van dit jaar
    filter(Datum >= start_date, Datum <= datum) %>% #tot huidige datum want dat is welke data beschikbaar is
    arrange(Datum)

  cp_hourly  <- Dynamic_Model(HourTemp = temp_year$Temp, summ = FALSE) #cp per uur van huidig jaar
  gdh_hourly <- GDH_model(HourTemp = temp_year$Temp, summ = FALSE) #gdh per uur van huidig jaar
  cp_cumsum <- cumsum(cp_hourly) 
  start_idx <- which(cp_cumsum >= Cr)[1] #kijken of al aan cp voorwaarde voldaan is -> anders model nog geen predictie
  
  cr_reached <- rep(FALSE, nrow(temp_year))
  gdh_cumsum <- rep(0, nrow(temp_year))
  
  
  if (!is.na(start_idx)) {
    cr_reached[start_idx:nrow(temp_year)] <- TRUE
    gdh_cumsum[start_idx:nrow(temp_year)] <- cumsum(gdh_hourly[start_idx:nrow(temp_year)])
  }else {
    gdh_cumsum[1:length(gdh_cumsum)] <- NA
  }
  current_GDH <- gdh_cumsum[length(gdh_cumsum)] #laatste cummulatieve gdh
  
  stad <- filter(groeidata, data == i)[[2]]
  vereiste <- ifelse(filter(gdh_stage_info, stadium == stad)[7] >= current_GDH & current_GDH >= filter(gdh_stage_info, stadium == stad)[3], "green","red")
  H_accuraat <- rbind(H_accuraat, vereiste)
  

  
  
  remaining_GDH <- gdh_stage_info$gdh_values[[10]] - current_GDH  
  remaining_GDH[which(remaining_GDH < 0 )] <- 0
  
  #==================================================
  # 4.Simulatie
  #==================================================
  
  years <- temperature_hourly30_R %>%
    mutate(
      jaar = ifelse(month(Datum) >= 11, year(Datum) + 1, year(Datum))
    ) %>%
    pull(jaar) %>%
    unique() %>%
    sort()
  
  years <- years[-1] #ik doe dit zodat omdat we altijd kijken voor het huidige seizoen en die van
  # 1994 hebben we slechts de 2 laatste waarden.
  
  set.seed(10)
  
  
  voorspelling <- vector(mode = "list", length = n)
  
  for (i in (1:n)) {
    
    Dgdh <- sample(remaining_GDH,1,TRUE)
    y <- sample(years, 1, TRUE)
    end_date   <- as.POSIXct(paste0(y, "-06-30 23:00:00"), tz = "UTC")
    
    
    datum_sim <- as.POSIXct(format(datum, paste0(ifelse(month(Sys.Date()) >= 11, y-1, y), "-%m-%d %H:00:00")), tz = "UTC")
    
    datum_sim <- as.POSIXct(datum_sim, tz = "UTC")
    
    temp_year_sim <- temperature_hourly30_R %>%   
      filter(Datum >= datum_sim, Datum <= end_date) %>% 
      arrange(Datum)
    
    
    gdh_hourly_sim <- GDH_model(HourTemp = temp_year_sim$Temp, summ = FALSE)
    gdh_cumsum_sim <- cumsum(gdh_hourly_sim[1:nrow(temp_year_sim)])
    
    
    id_gdh <- which(gdh_cumsum_sim >= Dgdh)[1]
    if (is.na(id_gdh)) next
    
    
    dagen_verder <- round(id_gdh/24) #afronden naar dichtsbijzijnde volledige dag
    predictie <- as.Date(datum) + dagen_verder
    #aangepast zodat het dagen toe voegd ipv seconden
    
    absdif <- abs(as.Date("2026-04-20")-predictie)
    
    voorspelling[[i]] <- data.frame(predictie, y, Dgdh, absdif)
    
    
    
    
    
    #==================================================
    # 5.Analyse
    #==================================================
    
    
  }
  voorspelling <- dplyr::bind_rows(voorspelling)
  
  summary_stats <- data.frame(datum = datum,
                              p10  = quantile(voorspelling$predictie, probs = 0.1, type = 1),
                              p25  = quantile(voorspelling$predictie, probs = 0.25, type = 1),
                              mean = mean(voorspelling$predictie),
                              p75  = quantile(voorspelling$predictie, probs = 0.75, type = 1),
                              p90  = quantile(voorspelling$predictie, probs = 0.9, type = 1),
                              MAE = 1/n*(sum(voorspelling$absdif)))
  
  
  row.names(summary_stats) <- c("")
  
  if (is.na(summary_stats$mean)) {
    
  }else{
    groeiseizoen26 <- rbind(groeiseizoen26,summary_stats) 
  }
  
  
  k <- k + 1
  
  
}


H_accuraat <- na.omit(H_accuraat)
colnames(H_accuraat) <- "Goed"
groeiseizoen26 <- mutate(groeiseizoen26, verschil_10_90 = p90 - p10,verschil_25_75 = p75 - p25)
groeiseizoen26 <- cbind(groeiseizoen26,H_accuraat)





p1 <- ggplot(groeiseizoen26, aes(x = datum, y = mean)) +
  geom_ribbon(aes(ymin = p10, ymax = p90), fill = "grey90")+
  geom_ribbon(aes(ymin = p25, ymax = p75), fill = "grey70")+
  geom_line(aes(y = mean), color = "black", size = 1) +
  geom_point(aes(y = mean, color = Goed), size = 4) +
  geom_hline(aes(yintercept = as.POSIXct("2026-04-20 12:00:00", tz = "UTC")), colour ="red") +
  labs(title = paste0(eindjaar)) +
  theme_minimal() +
  scale_color_manual(values = c("red" = "red", "green" = "darkgreen"))+
  labs(title = "2026") +
  theme(plot.title = element_text(size = 22, face = "bold", color = "darkblue", 
                                  hjust = 0.5, vjust = 1.2, family = "serif")) +
  xlab("Datum voorspelling") +
  ylab("Voorspelde datum")


ggsave(
  filename = "data/Groeiseizoen2026.png",
  plot = p1,
  width = 18,
  height = 15,
  units = "cm",
  dpi = 1000,
  bg ="white"
  
)








