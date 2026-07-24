###masters thesis
library(tidyverse)
library(readxl)
library(tseries)
library(urca)

xrates <- read_excel("TableD.3.1.xls", skip = 5)
summary(xrates)
View(xrates)

myxrates <- xrates[1:50, 1:13]
View(myxrates)

xrate <- myxrates %>%
  pivot_longer(
    cols = January:December,
    names_to = "Month",
    values_to = "Central Rate"
  ) %>%
  mutate(month = as.Date(paste(Year, Month, "01"), format = "%Y %B %d"))
view(xrate)

act_xrate <- xrate[, 3:4]
view(act_xrate)


install.packages("clipr")
library(clipr)
clipr::write_clip(combined_rates)



##combining the two data frames
combined_rates <- bind_rows(mnthlyrate, act_xrate) %>%
  arrange(month) %>%
  distinct(month, .keep_all = TRUE)
view(combined_rates)

summary(combined_rates)

#now plotting the data
ggplot(combined_rates, aes(x = month, y = 'Central Rate')) +
  geom_line(color = "blue") +
  geom_point() +
  labs(
    title = "Time Series Plot",
    x = "Month",
    y = "Rate"
  ) +
  theme_minimal()

#first plot was flat because of extreme values so made another plot using log
plot(combined_rates$month,
     combined_rates$`Central Rate`,
     type = "l",
     log = "y",
     xlab = "Month",
     ylab = "Central Rate",
     main = "Central Rate Over Time")

library(scales)
#renaming the rate column
combined_rates <- combined_rates %>%
  rename(central_rate = `Central Rate`)

ggplot(combined_rates, aes(x = month, y = central_rate)) +
  geom_line(
    colour = "#1f77b4",
    linewidth = 1
  ) +
  scale_y_log10(
    labels = comma
  ) +
  labs(
    title = "Central Rate Over Time",
    subtitle = "Monthly observations, 1960–present",
    x = "Year",
    y = "Central Rate (log scale)",
    caption = "Source: combined rates dataset"
  ) +
  theme_minimal(base_size = 14)

str(combined_rates)
summary(combined_rates$central_rate)

##aggregating the years
year_xrates <- combined_rates %>%
  mutate(Year = year(month)) %>%
  group_by(Year) %>%
  summarise(Rate = mean(central_rate, na.rm = TRUE))

view(year_xrates)

#choosing core years for analysis
core_rates <- year_xrates[45:65, ]
view(core_rates)
summary(core_rates)

##now doing unit root test
rate <- c("Rate")
view(rate)

##log the rate to allow better comparison when interpreting result of analysis
log_rate <- log(core_rates[rate])


##was checking if my data is non stationary I(2) but it is not (I concluded), I had to change the log values first
#after all my incessant testing

adf_rates <- lapply(core_rates[rate], adf.test)
adf_rates

rrate <- core_rates$Rate
drate <- diff(rrate)
ddrate <- diff(drate)

summary(ur.df(ddrate, type = "drift", selectlags = "AIC"))
plot(rrate, type = "o",
     main = "Exchange Rate Trend",
     ylab = "Exchange Rate",
     xlab = "Year")


pp_rates <- lapply(core_rates[rate], pp.test)
pp_rates

kpss_rates <- lapply(core_rates[rate], kpss.test)
kpss_rates

##also definitely non stationary


#plot for yearly data
ggplot(core_rates, aes(Year, Rate)) +
  geom_line(
    colour = "#2C7FB8",
    linewidth = 1.2
  ) +
  geom_point(
    colour = "#41B6C4",
    size = 2
  ) +
  labs(
    title = "Annual Central Rate (1960-2025)",
    x = "Year",
    y = "Rate"
  ) +
  theme_classic(base_size = 14)


##apparently viridis is good for visual academic figures so installing and loading it
install.packages("viridis")
library(viridis)

##trying it out
ggplot(core_rates, aes(x = Year, y = Rate, colour = Rate)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_colour_viridis_c(option = "plasma") +
  labs(
    title = "Annual Central Rate (1960–2025)",
    x = "Year",
    y = "Central Rate (log scale)",
    colour = "Rate"
  ) +
  theme_minimal(base_size = 14)

















