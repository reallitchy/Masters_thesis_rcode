###masters analysis

library(tidyverse)
library(readxl)
library(tseries)

daily_inflation <- read_excel("Inflation_Data_in_Excel.xlsx")
view(inflation)

##checking the character of these columns
str(daily_inflation[c("tyear", "tmonth", "period")])

###make into one date column
daily_inflation <- daily_inflation %>%
  mutate(date = make_date(tyear, tmonth, 1))

##changing the class of date to Date and columns to numeric
daily_inflation$period <- as.Date(daily_inflation$period, format = "%d/%m/%Y")

dayinf_cols <- c(
  "allItemsYearOn",
  "allItemsAverage",
  "foodYearOn",
  "foodAverage",
  "allItemsLessFrmProdYearOn",
  "allItemsLessFrmProdAverage",
  "allItemsLessFrmProdAndEnergyYearOn",
  "allItemsLessFrmProdAndEnergyAvg"
  
)
##change to numeric
daily_inflation[dayinf_cols] <- lapply(daily_inflation[dayinf_cols], as.numeric)
view(daily_inflation)

##aggregate daily to year
yearly_inflation <- daily_inflation %>%
  group_by(tyear) %>%
  summarise(across(where(is.numeric) & !tmonth, mean, na.rm = TRUE))
   

view(yearly_inflation)
view(core_yr)
core_yr <- yearly_inflation[2:22, ]
core_yr <- core_yr[, c(1,2,4,6,8)]

names(core_yr)[1:5] <- c(
  "Year",
  "Total inflation",
  "Food inflation",
  "Inflation excl farm produce",
  "Inflation excl farm produce & energy"
)

new_inflcols <- c(
  "Total inflation",
  "Food inflation",
  "Inflation excl farm produce",
  "Inflation excl farm produce & energy"
)
view(new_inflcols)




###unit root test now I guess; using adf, pp and kpss test
adf_inf <- lapply(core_yr[new_inflcols], adf.test)
adf_inf

pp_inf <- lapply(core_yr[new_inflcols], pp.test)
pp_inf

kpss_inf <- lapply(core_yr[new_inflcols], kpss.test)
kpss_inf

##Also concluding once more that the data is non stationary;slight difference in KPSS test

##now plotting the monthly data for inflation
monthly_inflation <- daily_inflation %>%
  mutate(date = ymd(paste(tyear, tmonth, "01", sep = "-")))
view(monthly_inflation)



monthly_inflation <- daily_inflation[, c(5,6,8,10,12)]
names(monthly_inflation)[c(1,2,3,4)] <- c(
  "Total_inflation",
  "Food_inflation",
  "Inflation_excl_farm_produce",
  "Inflation_excl_farm_produce&energy"
)

###plotting monthly data for inflation
#pivoting and then plotting
month_infl <- monthly_inflation %>%
  select(date, Total_inflation, Food_inflation, Inflation_excl_farm_produce, 'Inflation_excl_farm_produce&energy') %>%
  pivot_longer(
    cols = -date,
    names_to = "series",
    values_to = "value"
  )


view(month_infl)
clipr::write_clip(month_infl)

ggplot(month_infl, aes(x = date, y = value, colour = series)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Inflation (%)",
    colour = "Series",
    title = "Monthly Inflation Measures"
  ) +
  theme_minimal()

##plotting the averages now
month_avginfl <- daily_inflation[, c(6,7,9,11,12)]
names(month_avginfl)[c(1,2,3,4)] <- c(
  "Total_inflationAvg",
  "Food_inflationAvg",
  "Inflation_excl_farm_produceAvg",
  "Inflation_excl_farm_produce&energyAvg"
)

###plotting monthly data for inflation
#pivoting and then plotting
monthavg_infl <- month_avginfl %>%
  select(date, Total_inflationAvg, Food_inflationAvg, Inflation_excl_farm_produceAvg, 'Inflation_excl_farm_produce&energyAvg') %>%
  pivot_longer(
    cols = -date,
    names_to = "series",
    values_to = "average_value"
  )

ggplot(monthavg_infl, aes(x = date, y = average_value, colour = series)) +
  geom_line() +
  labs(
    x = "Year",
    y = "Average Inflation (%)",
    colour = "Series",
    title = "Monthly Avg Inflation Measures"
  ) +
  theme_minimal()


##some interesting comparison between year on and averages
#now plotting the yearly inflation
year_long <- core_yr %>%
  select(Year, all_of(new_inflcols)) %>%
  pivot_longer(
    cols = all_of(new_inflcols),
    names_to = "Inflation_sector",
    values_to = "Value"
  )

ggplot(year_long, aes(x = Year, y = Value, colour = Inflation_sector)) +
  geom_line() +
  geom_point() +
  labs(
    x = "Year",
    y = "Inflation (%)",
    colour = "Inflation Sector",
    title = "Yearly Inflation Measures"
  ) +
  theme_minimal()

##now lookimg at the relationships between them; using Spearman or Kendall because data is small and not normally distributed
cor(core_rates$Rate, ncoregdp$Agriculture, method = "spearman")
cor.test(core_rates$Rate, ncoregdp$Agriculture)


cor(core_rates$Rate, ncoregdp$Agriculture, method = "kendall")

cor(ncoregdp$Agriculture, core_yr$`Food inflation`, method = "spearman")
cor(core_rates$Rate, core_yr$`Food inflation`, method = "kendall")

#to correlate data all at once
##first loop through every variable when correlating 
infl_corr <- lapply(new_inflcols, function(x) {
  cor.test(core_rates$Rate, core_yr[[x]], method = "spearman")
})

names(infl_corr) <- new_inflcols

infl_corr$`Total inflation`

infl_corr <- data.frame(
  Variable = new_inflcols,
  Rho = sapply(new_inflcols, function(x)
    cor(core_rates$Rate, core_yr[[x]], method = "spearman", use = "complete.obs")),
  P_value = sapply(new_inflcols, function(x)
    cor.test(core_rates$Rate, core_yr[[x]], method = "spearman")$p.value))


view(infl_corr)


main_infl <- core_yr$`Total inflation`


view(main_infl)


##seeing the correlation for 3 different variables at a time
agri_corr <- data.frame(
  rate = core_rates$Rate,
  inflation = core_yr$`Food inflation`,
  gdp = ncoregdp$Agriculture
)
view(agri_corr)

cor(agri_corr, use = "complete.obs")

##extracting data for Tableau 
month_infl <- monthly_inflation %>%
  select(date, Total_inflation, Food_inflation, Inflation_excl_farm_produce, 'Inflation_excl_farm_produce&energy') %>%
  pivot_longer(
    cols = -date,
    names_to = "series",
    values_to = "value"
  )











































