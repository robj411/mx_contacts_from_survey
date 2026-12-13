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

