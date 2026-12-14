library(foreign)
library(lubridate)
library(data.table)
library(ggplot2)


factonum = function(x) as.numeric(as.character(x))
agecuts = c(seq(0,120,by=5))
tohour = function(x) hours(factonum(x))
tominute = function(x) minutes(factonum(x))
hourtosec = function(x) as.numeric(seconds(tohour(x)))
mintosec = function(x) as.numeric(seconds(tominute(x)))

clock_minutes <- function(hour, minute) {
  hour   <- as.numeric(as.character(hour))
  minute <- as.numeric(as.character(minute))
  
  valid <- !is.na(hour) & !is.na(minute) &
    hour >= 0 & hour <= 23 &
    minute >= 0 & minute <= 59
  
  out <- rep(NA_real_, length(hour))
  out[valid] <- 60 * hour[valid] + minute[valid]
  out
}
