###masters thesis analysis

library(tidyverse)
library(readxl)
library(urca)
library(vars)
library(tseries)

gdp <- read_excel("Real_GDP_in_Excel (1).xlsx")
view(gdp)

###filter for only annual data
angdp <- gdp %>%
  filter(period == "Annual")

view(angdp)
###select only years 2004-2024 for core analysis
angdp <- angdp %>%
  filter(tyear >= 2004 & tyear <= 2024)

###choose core sectors for analysis
coregdp <- angdp[, c(1,2,3,9,28,29,30,34,41,54)]
view(coregdp)

###make the columns numeric
gdp_sectors <- c("miningAndQuarrying",
    "agriculture",
    "electricityGasSteamAndAirCon",
    "waterSupplySewageWaste",
    "construction",
    "education",
    "transportationAndStorage",
    "informationAndCommunication"
    )

view(gdp_sectors)

coregdp[gdp_sectors] <- lapply(coregdp[gdp_sectors], as.numeric)

class(coregdp$agriculture)

coregdp$Utilities <- 
  coregdp$electricityGasSteamAndAirCon +
  coregdp$waterSupplySewageWaste
   
ncoregdp <- coregdp[, c(-2,-5,-6)]

####rename columns
names(ncoregdp)[c(1,2,3,4,5,6,7)] <- c(
  "Year",
  "Agriculture",
  "Mining",
  "Construction",
  "Transportation",
  "Telecom",
  "Education"
)

coint_gdp <- ncoregdp[c(1,2,4,6)]
view(coint_gdp)
view(ncoregdp)
###creating the sector column list again
gdp_sect <- c(
  "Agriculture",
  "Mining",
  "Construction",
  "Transportation",
  "Telecom",
  "Education",
  "Utilities"
)

ncoregdp$Year <- as.Date(paste0(ncoregdp$Year, "-01-01"))
coint_gdp$Year <- as.Date(paste0(coint_gdp$Year, "-01-01"))

###plotting the data on a chart; first change to long format (as opposed to wide format)
gdp_long <- ncoregdp %>%
  pivot_longer(
    cols = c(Agriculture, Mining, Construction, Transportation, Telecom, Education,Utilities),
    names_to = "Sector",
    values_to = "GDP"
  )
view(gdp_long)

cointgdp_long <- coint_gdp %>%
  pivot_longer(
    cols = c(Agriculture, Construction, Telecom),
    names_to = "Sector",
    values_to = "GDP"
  )

view(cointgdp_long)
##now copying for Tableau
clipr::write_clip(cointgdp_long)



ggplot(gdp_long, aes(x = Year, y = GDP, colour = Sector)) +
  geom_point(size = 3) +
  labs(
    title = "GDP by Sector",
    x = "Year",
    y = "GDP",
    fill = "Sector"
  ) +
  theme_minimal()



###now doing the unit root test; adf,pp and kpss
adf_gdp <- lapply(ncoregdp[gdp_sect], adf.test)
view(gdp_sect)


agric <- ncoregdp$Agriculture
agricd <- diff(agric)
summary(ur.df(agricd, type = "none", selectlags = "AIC"))

adf_gdp

pp_gdp <- lapply(ncoregdp[gdp_sect], pp.test)

pp_gdp

kpss_gdp <- lapply(ncoregdp[gdp_sect], kpss.test)
kpss_gdp

###result shows that GDP is definitely non stationary.


##now looking at correlation; creating a summary table to make it easy to read
##first loop through every variable when correlating 
gdp_corr <- lapply(gdp_sect, function(x) {
  cor.test(core_rates$Rate, ncoregdp[[x]], method = "spearman")
})

names(gdp_corr) <- gdp_sect

gdp_corr$Agriculture
gdp_corr$Mining


gdp_corr <- data.frame(
  Variable = gdp_sect,
  Rho = sapply(gdp_sect, function(x)
    cor(core_rates$Rate, ncoregdp[[x]], method = "spearman", use = "complete.obs")),
  P_value = sapply(gdp_sect, function(x)
    cor.test(core_rates$Rate, ncoregdp[[x]], method = "spearman")$p.value))

view(gdp_corr)



##log the amount of gdp sectors to allow better comparison when interpreting result of analysis
log_gdp <- log(ncoregdp[gdp_sect])
view(log_gdp)

##now running ARDL model test
install.packages("ARDL")
library(ARDL)

##merging into one dataframe to do the ardl test
#creating with original core dataframe for each
merged <- merge(ncoregdp, core_rates, by = "Year")
merge_data <- merge(merged, core_yr, by = "Year")
view(merge_data)

str(merge_data)

#now logging the rate and gdp columns in the dataframe 
gdp_vars <- names(ncoregdp)[-1]  # all GDP sectors

merge_data[gdp_vars] <- log(merge_data[gdp_vars])

merge_data$Rate <- log(merge_data$Rate)

view(merge_data) ##successfully log(ged)
nrow(merge_data)
summary(merge_data)
colSums(is.na(merge_data))
names(merge_data)

##renaming to make it easy for my model
names(merge_data)[names(merge_data) == "Total inflation"] <- "Inflation"
names(merge_data)[names(merge_data) == "Food inflation"] <- "FoodInflation"
names(merge_data)[names(merge_data) == "Inflation excl farm produce"] <- "CoreInflation"
names(merge_data)[names(merge_data) == "Inflation excl farm produce & energy"] <- "CoreEnergyInflation"


#ARDL models
ardl_models <- lapply(gdp_vars, function(x) {
  
  formula <- as.formula(
    paste(x, "~ Rate + Inflation")
  )
  
  auto_ardl(
    formula,
    data = merge_data,
    max_order = 2,
    selection = "BIC"
  )
  
})

bounds_f_test(ardl_models$Agriculture$best_model, case = 3)


names(ardl_models) <- gdp_vars

summary(ardl_models$Agriculture$best_model)
#concluded that only agriculture, construction and Telecom have evidence of cointegration, ie long run and ECM

##you need to specify a case for bounds test because of the version of ARDL package being used and type of trend in data
##the Agriculture bounds result show that there is cointegration (YAY!), so now long-run ARDL intepretation and ECM

 
multipliers(ardl_models$Agriculture$best_model)#long run multiplier relationship test
summary(uecm(ardl_models$Agriculture$best_model, case = 3)) #UECM test
summary(recm(ardl_models$Agriculture$best_model, case = 3)) #ECM test
bptest(ardl_models$Agriculture$best_model)      #heteroskedasticity test
shapiro.test(residuals(ardl_models$Agriculture$best_model)) #residual normality test
lmtest::bgtest(ardl_models$Agriculture$best_model, order = 2) #serial correlation test
lmtest::resettest(ardl_models$Agriculture$best_model) #RESET test
plot(efp(agri_model, type = "Rec-CUSUM"))

names(ardl_models)
agri_model <- ardl_models$Agriculture$best_model
agri_model
formula(agri_model)
model.frame(agri_model)
class(agri_model)
test <- efp(formula(agri_model), data = model.frame(agri_model), type = "Rec-CUSUM")
plot(test)

test <- efp(agri_model, type = "Rec-CUSUM")

ardl_models$Agriculture$best_order
#same thing for construction
multipliers(ardl_models$Construction$best_model)#long run multiplier relationship test
summary(uecm(ardl_models$Construction$best_model, case = 3)) #UECM test
summary(recm(ardl_models$Construction$best_model, case = 3)) #ECM test
bptest(ardl_models$Construction$best_model)      #heteroskedasticity test
shapiro.test(residuals(ardl_models$Construction$best_model)) #residual normality test
lmtest::bgtest(ardl_models$Construction$best_model, order = 2) #serial correlation test
lmtest::resettest(ardl_models$Construction$best_model) #RESET test
plot(efp(ardl_models$Construction$best_model, type = "Rec-CUSUM"))

#same thing for telecom
multipliers(ardl_models$Telecom$best_model)#long run multiplier relationship test
summary(uecm(ardl_models$Telecom$best_model, case = 3)) #UECM test
summary(recm(ardl_models$Telecom$best_model, case = 3)) #ECM test
bptest(ardl_models$Telecom$best_model)      #heteroskedasticity test
shapiro.test(residuals(ardl_models$Telecom$best_model)) #residual normality test
lmtest::bgtest(ardl_models$Telecom$best_model, order = 2) #serial correlation test
lmtest::resettest(ardl_models$Telecom$best_model) #RESET test
plot(efp(ardl_models$Telecom$best_model, type = "Rec-CUSUM"))



packageVersion("ARDL")
install.packages("strucchange")
library(strucchange)


?recm





##run diagnostics
library(lmtest)

bgtest(ardl_models$Agriculture$best_model)





##issue with serial correlation so retrying ardl model
#ARDL models
ardl_modell <- lapply(gdp_vars, function(x) {
  
  formula <- as.formula(
    paste(x, "~ Rate + Inflation")
  )
  
  auto_ardl(
    formula,
    data = merge_data,
    order = c(1,0,0)
  )
  
})

names(ardl_modell) <- gdp_vars
print(ardl_modell)
class(ardl_modell)
class(ardl_modell$Agriculture)

library(lmtest)

bg_results <- lapply(ardl_modell, bgtest)

bg_results

ardl_bounds <- lapply(ardl_modell, bounds_f_test, case = 3)
print(ardl_bounds)



Summary(ard)

bgtest(ardl_modell)






##recursive plot test


merge_data$Construction_lag1 <- dplyr::lag(merge_data$Construction, 1)
constr_data <- na.omit(merge_data[, c("Construction", "Construction_lag1", "Rate", "Inflation")])
constr_lm <- lm(
  Construction ~ Construction_lag1 + Rate + Inflation,
  data = constr_data
)

library(strucchange)

tect <- efp(
  Construction ~ Construction_lag1 + Rate + Inflation,
  data = constr_data,
  type = "Rec-CUSUM"
)

plot(tect)


##same thing for agriculture
merge_data$Agriculture_lag1 <- dplyr::lag(merge_data$Agriculture, 1)
agri_data <- na.omit(merge_data[, c("Agriculture", "Agriculture_lag1", "Rate", "Inflation")])
agri_lm <- lm(
  Agriculture ~ Agriculture_lag1 + Rate + Inflation,
  data = agri_data
)

library(strucchange)

test <- efp(
  Agriculture ~ Agriculture_lag1 + Rate + Inflation,
  data = agri_data,
  type = "Rec-CUSUM"
)

plot(test)

##same thing for Telecom
merge_data$Telecom_lag1 <- dplyr::lag(merge_data$Telecom, 1)
tel_data <- na.omit(merge_data[, c("Telecom", "Telecom_lag1", "Rate", "Inflation")])
tel_lm <- lm(
  Telecom ~ Telecom_lag1 + Rate + Inflation,
  data = tel_data
)

library(strucchange)

tet <- efp(
  Telecom ~ Telecom_lag1 + Rate + Inflation,
  data = tel_data,
  type = "Rec-CUSUM"
)
plot(tet)






