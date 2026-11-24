
# Collin Burwell

# fetch recent NOAA function


fetch_recent_noaa <-function(station = "8577330", product = c("water_temperature", "air_temperature", "wind"), days_back = 30, start_date=NULL, end_date = NULL, plot = TRUE, ...) {
  
#Check input validity---- 
  
   if((requireNamespace("httr2", "dplyr", "readr", "ggplot2", "purrr", quietly = TRUE)==FALSE)) {stop("Make sure the packages httr2, dplyr, readr, purrr, and ggplot2 are installed", call. = FALSE)}
  
  product = match.arg(product)
 
  
  if (is.null(end_date)) {end_date <- Sys.Date()}
  if (is.null(start_date)) {
    start_date = as.character(end_date - days_back)}
  if(!is.character(station) | as.numeric(station)==0) {stop("Provide a valid nonzero 7-character string input for station code, e.g. 8577330", call. = FALSE)}
  if(!is.logical(plot) | purrr::is_empty(plot)) {stop("Provide logical TRUE or FALSE for the plot input", call. = FALSE)}
  
  if(!is.character(start_date) &! is.numeric.Date(start_date)) {stop("Make sure start_date is a character string in form YYYY-MM-DD", call. = FALSE)}
  
  if(!is.null(end_date) & !is.character(end_date) &! is.numeric.Date(end_date)) {stop("Make sure end_date is a character string in form YYYY-MM-DD", call. = FALSE)}
  
  if(start_date > end_date) {stop("Make sure the start date is before the end date", call. = FALSE)}
  
  Date_range <- as.Date(end_date)-as.Date(start_date)
  
  if(Date_range>31){stop("Adjust start and end dates or days_back so that date range is no more than 31 days. Current length of date range: ", Date_range, call. = FALSE)}

  if(is.null(product)){product <- "water_temperature"}
  

  req <- httr2::request("https://api.tidesandcurrents.noaa.gov/api/prod/datagetter") |>

    httr2::req_url_query(
    begin_date  = start_date,
    end_date    = end_date,
    station     = station,
    product     = product,
    units       = "metric",
    time_zone   = "gmt",
    application = "BurwellUMCES_MEES702",
    format      = "csv"
  )

# Perform request and parse CSV response----
resp <- httr2::req_perform(req)

if(resp$status_code!=200) {stop("Error, HTTP code:", resp$status_code, call. = FALSE)}
if(length(resp$body) == 0) {stop("No data returned", call. = FALSE)}


NOAAdata <- httr2::resp_body_string(resp) #|>
NOAAdata = read.csv(text = NOAAdata)


NOAAdata$Date.Time = as.POSIXct(NOAAdata$Date.Time, tz = "GMT")




##PLOT----

if(plot==TRUE){
  
  
  
  if(product=="water_temperature") {product = "Water temp in degrees C"}
  if(product=="wind") {product = "Wind speed (in m/s)"}
  if(product == "air_temperature") {product = "Air temp in degrees C"}
  
  Main <- paste(product, "from", start_date, "to", as.Date(end_date), "at station", station)
 
  
  Main <- paste(strwrap(Main, width = 40), collapse = "\n")
  
  Results = ggplot2::ggplot(data = NOAAdata, ggplot2::aes(x = date_time, y = product, group = 1))
  Xlbl = "Date and time"

    
  if(product == "Water temp in degrees C") {
  Results = Results + ggplot2::geom_line(ggplot2::aes(x = Date.Time, y = Water.Temperature), ...)+ggplot2::labs(title = Main, size =0.5, x = Xlbl, y = product)}
  
  if(product == "Wind speed (in m/s)") {
    Results = Results + ggplot2::geom_line(ggplot2::aes(x = Date.Time, y = Wind), ...)+ggplot2::labs(title = Main, x = Xlbl, y = product)}
  
  if(product == "Air temp in degrees C") {
    Results = Results + ggplot2::geom_line(ggplot2::aes(x = Date.Time, y = Air.Temperature), ...)+ggplot2::labs(title = Main, x = Xlbl, y = product)}
  
  print(Results)}


head(NOAAdata)

  }


