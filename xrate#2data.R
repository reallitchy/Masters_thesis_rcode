###masters thesis analysis

library(readxl)
xrate <- read_excel("Export.xlsx")
View(xrate)

newrate <- xrate[xrate$Currency == "US DOLLAR", ]
library(dplyr)

View(newrate)
library(tidyverse)

str(newrate)
## using only the central rate for time series analysis
nrate <- newrate[, c("Currency", "Date", "Central Rate")]
view(nrate)
                 
str(nrate)

###checking if date is stored as a date and if not converting it to Date
head(nrate$Date)
nrate$Date <- as.Date(nrate$Date)

str(nrate$Date)

## checking if the currency is stored as a number
class(nrate$`Central Rate`)

##converting the rate to a number
nrate$`Central Rate` <- as.numeric(nrate$`Central Rate`)

class(nrate$`Central Rate`)
mnthlyrate <- nrate %>%
  mutate(month = floor_date(Date, "month")) %>%
  group_by(month) %>%
  summarise(`Central Rate` = mean(`Central Rate`, na.rm = TRUE))

view(mnthlyrate)
