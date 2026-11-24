library(profvis)
library(bench)
library(microbenchmark)


#Warning levels----

## Message----

##Sometimes different packages will have same function names for different functions. For this reason, the colon notation is useful.
library(mgcv)
mgcv::lp()

library(gamlss)
gamlss::lp()


## NO warning----
tmp = as.Date(c("2026-11-23", 35))
tmp

## Warning----
log(-6)
tmp = c(-1, 20)

#Options to proceed
tmplog = log(tmp)
na.omit(tmplog)
tmplog[!is.na(tmplog)]

# ggplot() + geom_point() can sometimes have warnings too when some data cannot be incorporated

## Error----
lm(x~y)

#Tools----

traceback() #can sometimes run automatically

debug() #undebug once finished

debugonce()

browser()

#Exercise----

# Simulated Chesapeake Bay monitoring station water temperatures (°C)
# Note: Station CB_03 contains a corrupted character entry ("13.8")
station_readings <- list(
  CB_01 = c(14.2, 14.8, 15.1, 14.9),
  CB_02 = c(16.0, 16.3, 15.9, 16.5),
  CB_03 = c(13.5, "13.8", 14.0, 13.7),
  CB_04 = c(17.1, 17.4, 17.2, 17.6)
)

# Helper function to compute mean temperature anomaly relative to a baseline
calc_station_anomaly <- function(temps, baseline = 15.0) {
  if (!is.numeric(temps)) { #Browser() 
    stop("Provide numeric input for temps values.", call = FALSE)}
  diffs <- as.numeric(temps - baseline) ##add as.numeric to fix errror
  mean(diffs)
}

# Wrapper function to iterate across all monitoring stations
summarize_bay_temps <- function(readings_list, baseline = 15.0) {
  anomalies <- numeric(length(readings_list))
  names(anomalies) <- names(readings_list)
  
  for (i in seq_along(readings_list)) {
    anomalies[i] <- calc_station_anomaly(readings_list[[i]], baseline = baseline)
  }
  return(anomalies)
}

# Trigger the error:
summarize_bay_temps(station_readings)

##Traceback ran automatically. Error came from calc_station_anomal(readings_list[[i]], baseline = baseline)


debugonce(calc_station_anomaly)
summarize_bay_temps(station_readings)



#Exercise 2----

# Load packages needed for this exercise
library(purrr)
library(tibble)

# Simulated dissolved oxygen (DO) and temperature datasets across 4 stations
station_dfs <- list(
  Station_A = tibble(temp = c(12, 14, 16, 18, 20), do = c(9.8, 9.2, 8.7, 8.1, 7.6)),
  Station_B = tibble(temp = c(11, 13, 15, 17, 19), do = c(10.1, 9.5, 9.0, 8.4, 7.9)),
  Station_C = tibble(temp = c(14, 15, 16, 17, 18), do = rep(NA_real_, 5)), # Sensor outage (all NA)
  Station_D = tibble(temp = c(13, 15, 17, 19, 21), do = c(9.4, 8.9, 8.3, 7.8, 7.2))
)

# Function to extract linear DO-temperature slope
fit_do_slope <- function(df) {
  mod <- lm(do ~ temp, data = df)
  coef(mod)[["temp"]]
}

fit_do_slope(station_dfs)

###Safe wrapper----

safe_fit_slope <- purrr::safely(fit_do_slope)

###iterate with map()----

results = map(station_dfs, safe_fit_slope)
str(results)


map(results, "result") |> compact() |> list_c() #extract successful results
map(results, "error") |> compact()


##Part 2----

safe_log_concentration <- function(values, station_id){
  
  
  
Output =   tryCatch({mean(log(values))},
                     
error = function(e) {message("error: ", conditionMessage(e)) 
  return(NA_real_)},

warning = function(w) {message("warning: ", conditionMessage(w)) 
  return(NA_real_)},

finally = {message("Audit complete for ", station_id)}
  
  )

print(Output)
}

safe_log_concentration(c(2.1, 3.4, 2.8), ("Stn_1"))

safe_log_concentration(c(2.1, -0.5, 2.8), ("Stn_2"))

safe_log_concentration(c("low", "high"), ("Stn_3"))
