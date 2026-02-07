#~~~~~~~~~~~~~~~~~~~~~~~~ README ~~~~~~~~~~~~~~~~~~~~~~~~~~~#
# 
# Title: Get_Daily_Rainfall_Summary.R
# Description: Uses historical rainfall data from API website
# and sunset data to calculate the amount of precipitation
# each day from roughly sunset t0 1.75 hours post sunset
#(closest time to rainfall data, so rough estimate.)
#
# Author: Mike Martinez
# Lab: Graham
# Date created: Saturday February 7th, 2026
#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~# 

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
# LOAD LIBRARIES AND SET PATHS
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
library(httr)
library(jsonlite)
library(lubridate)
library(dplyr)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
# START CODE
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

# Portsmouth, NH coordinates
LATITUDE <- 43.0718
LONGITUDE <- -70.7626

#----- Function to get sunset times
get_sunset_times <- function(lat, lon, year, month) {
  sunset_data <- list()
  days_in_month <- days_in_month(as.Date(paste(year, month, "01", sep="-")))
  
  for (day in 1:days_in_month) {
    date_str <- sprintf("%d-%02d-%02d", year, month, day)
    url <- sprintf("https://api.sunrise-sunset.org/json?lat=%f&lng=%f&date=%s&formatted=0",
                   lat, lon, date_str)
    
    response <- GET(url)
    data <- fromJSON(content(response, "text"))
    
    if (data$status == "OK") {
      sunset_utc <- ymd_hms(data$results$sunset, tz="UTC")
      sunset_local <- with_tz(sunset_utc, "America/New_York")
      sunset_data[[date_str]] <- sunset_local
    }
  }
  
  return(sunset_data)
}

#----- May sunsets
may <- get_sunset_times(LATITUDE, LONGITUDE, 2025, 05)
june <- get_sunset_times(LATITUDE, LONGITUDE, 2025, 06)
july <- get_sunset_times(LATITUDE, LONGITUDE, 2025, 07)
aug <- get_sunset_times(LATITUDE, LONGITUDE, 2025, 08)

#----- Combine all lists
sunsets <- append(append(append(may, june), july), aug)

#----- Flatten list into a dataframe
sunset_df <- do.call(
  rbind,
  lapply(names(sunsets), function(day) {
    data.frame(
      day = as.Date(day),
      sunset_time = sunsets[[day]],
      row.names = NULL
    )
  })
)

#----- Clean sunset time by removing date from this column
sunset_df$sunset_time <- sub("^\\d{4}-\\d{2}-\\d{2}\\s+", "", sunset_df$sunset_time)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
# READ IN THE RAINFALL DATA
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#----- Rainfall data was obtained for the LAT and LON typed above at this for May 1 to Aug 31
# API website: https://open-meteo.com/en/docs/historical-weather-api?hourly=precipitation&start_date=2025-05-01&latitude=43.0718&longitude=-70.7626&end_date=2025-08-31&timezone=auto
#----- Read in the dataframe and clean
rainfall <- read.csv(paste0("/Users/mike/Desktop/Meg/rainfall_data_may_august.csv"))
rainfall <- rainfall[-1,]
rainfall <- rainfall[-1,]
rainfall <- rainfall[,c(1,2)]
colnames(rainfall) <- c("Day_Time", "Precip")

#----- Extract the day and clean
rainfall$Day_Time <- as.character(rainfall$Day_Time)
rainfall$day <- sub("T.*$", "", rainfall$Day_Time)

#----- Extract time and clean
rainfall$time <- sub("^.*T", "", rainfall$Day_Time)
rainfall$time <- paste0(rainfall$time, ":00")
rainfall <- rainfall[,c(2:ncol(rainfall))]
rainfall <- rainfall[,c(2, 3, 1)]

#----- Add in the subset times
rainfall <- rainfall %>%
  mutate(day = as.Date(day)) %>%
  left_join(
    sunset_df %>% select(day, sunset_time),
    by = "day"
  )
rainfall$sunset_time <- as.character(rainfall$sunset_time)
rainfall$day <- as.character(rainfall$day)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
# SPLIT THE DATAFRAME BY DAY INTO A LIST
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

#----- Get unique days
rainfall$day <- as.character(rainfall$day)
rainfall$sunset_time <- as.character(rainfall$sunset_time)
uniqueDays <- unique(rainfall$day)

#----- Split into list, each day as its own element
rainfall_list <- list()
for (i in uniqueDays) {
  sub <- rainfall[rainfall$day == i, ]
  rainfall_list[[i]] <- sub
}

#----- Iterate through the list and select closest time to sunset and closet time to subset + 1.75 hr
rainfall_subset <- list()
for (i in names(rainfall_list)) {
  message(i)
  sub <- rainfall_list[[i]]
  sunset_time <- unique(sub$sunset_time)
  message(paste("Sunset time for", i, "......", sunset_time))
  message("\n")
  
  #== Convert HH:MM:SS to seconds past midnight
  time_to_sec <- function(x) {
    parts <- as.numeric(strsplit(x, ":")[[1]])
    parts[1]*3600 + parts[2]*60 + parts[3]
  }
  
  #== Convert time to secs
  sunset_sec <- time_to_sec(unique(sub$sunset_time))
  sub_sec <- sapply(sub$time, time_to_sec)
  
  #== Row closest to sunset
  idx_start <- which.min(abs(sub_sec - sunset_sec))
  
  #== Row closest to sunset + 1.75 hours (6300 seconds)
  sunset_plus_sec <- sunset_sec + 6300
  idx_end <- which.min(abs(sub_sec - sunset_plus_sec))
  
  #== Subset rows between these indices
  min_idx <- min(idx_start, idx_end)
  max_idx <- max(idx_start, idx_end)
  rainfall_subset[[i]] <- sub[min_idx:max_idx, ]
}

#----- Flatten list to dataframe
rainfall_subset_df <- do.call(rbind, rainfall_subset)
rainfall_subset_df$Precip <- as.numeric(rainfall_subset_df$Precip)

#----- Get summary
precip_summary <- rainfall_subset_df %>%
  group_by(day) %>%
  summarise(
    sunset_time = unique(sunset_time),           # the original sunset time for the day
    start_time = min(time),                      # closest time to sunset (earliest in subset)
    end_time = max(time),                        # closest time to sunset + 1.75 h (latest in subset)
    total_precip = sum(Precip, na.rm = TRUE), # sum of precipitation in the window
    n_hours = n()                                # number of rows included
  ) %>%
  ungroup()

write.csv(precip_summary, "/Users/mike/Desktop/Meg/Sunset_Rainfall_Summary.csv")

