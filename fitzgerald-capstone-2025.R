# Install packages and implement libraries #
#################################################################
if (!require(tidyverse)) install.packages("tidyverse")
if (!require(caret)) install.packages("caret", dependencies = TRUE)
if (!require(ggplot2)) install.packages("ggplot2")
if (!require(zoo)) install.packages("zoo")
if (!require(ranger)) install.packages("ranger")
library(tidyverse)
library(caret)
library(ggplot2)
library(zoo)
library(ranger)


# 1. Get Dataset IMPORTANT: This is an active dataset so may be added to by Ember energy #
#################################################################
# "'This dataset contains yearly electricity generation, capacity, emissions, 
# import and demand data for over 200 geographies. Data is collected from 
# multi-country datasets (EIA, Eurostat, BP, UN) as well as national sources 
# (e.g China data from the National Bureau of Statistics). Our yearly electricity 
# data is kept up to date throughout the year and is regularly amended with 
# the latest available data. The data is updated twice a month with an update 
# in the first week of the month followed by a second update in the third week 
# of the month.' Ember, 'Yearly electricity data — Summary.' [Online]. 
# Available: https://ember-energy.org/data/yearly-electricity-data/#summary."
##
##
## Run the next 3 lines of code to get dataset (or resource it in my github project submission location)
# URL of the CSV from the website
url <- "https://storage.googleapis.com/emb-prod-bkt-publicdata/public-downloads/yearly_full_release_long_format.csv"
# Local filename where you want to save it
destfile <- "yearly_full_release_long_format.csv"
# Download the file automatically
download.file(url, destfile, mode = "wb")
# Load the CSV into R
globalEnergyUse <- read.csv(destfile)
#################################################################





# 2. Data Exploration 
#################################################################
head(globalEnergyUse)
nrow(globalEnergyUse) # 345627 rows 

# Years observed 
#------------------------------------------#
yearDistinct <- globalEnergyUse %>% distinct(Year)
yearDistinct  # 2000 - 2024
nrow(yearDistinct) ## 25 years of observations

areaDistinct <- globalEnergyUse %>% distinct(Area) 
areaDistinct ## notice non countries (ASEAN, G7,G20, OECD.. associations/economies)
nrow(areaDistinct) 

# Countries/Regions observed
#------------------------------------------#
isoCountryCodeDistinct <- globalEnergyUse %>% distinct(ISO.3.code) ## 3 letter code that identifies the country 
isoCountryCodeDistinct ##
nrow(isoCountryCodeDistinct) ## 

continentDistinct <- globalEnergyUse %>% distinct(Continent)
continentDistinct ## (6 continents observed: Asia, Europe, Africa, Oceania, North America, South America)
nrow(continentDistinct ) ## 7 rows - 1 empty 

regionDistinct <- globalEnergyUse %>% distinct(Ember.region)
regionDistinct ## (7 regions observed: Asia, Europe, Africa, Oceania, Latin America and Caribbean, Middle East, North America)
nrow(regionDistinct ) ## 8 rows - 1 empty 

areaTypeDistinct <- globalEnergyUse %>% distinct(Area.type)
areaTypeDistinct # Country or economy, Region
nrow(areaTypeDistinct) # 2

# Energy Types and Units observed 
#------------------------------------------#
unitDistinct <- globalEnergyUse %>% distinct(Unit)
unitDistinct  #  GW, TWh, MWh, %, mtCO2, gCO2/kWh
nrow(unitDistinct) ##

unitCatDistinct <- globalEnergyUse %>% distinct(Category,Unit)
unitCatDistinct  #  
nrow(unitCatDistinct) ## 

# 1               Capacity       GW
# 2     Electricity demand      TWh
# 3     Electricity demand      MWh
# 4 Electricity generation        %
# 5 Electricity generation      TWh
# 6    Electricity imports      TWh
# 7 Power sector emissions    mtCO2
# 8 Power sector emissions gCO2/kWh

categoryDistinct <- globalEnergyUse %>% distinct(Category)
categoryDistinct  #  Capacity,Electricity demand, Electricity generation, Electricity imports, Power sector emissions
nrow(categoryDistinct) ## 

subCategoryDistinct <- globalEnergyUse %>% distinct(Subcategory)
subCategoryDistinct  #  Aggregate fuel,Fuel,Demand,Demand per capita,Total,Electricity imports,CO2 intensity
nrow(subCategoryDistinct) ## 

catSubCatVarDistinct <- globalEnergyUse %>% distinct(Category,Subcategory,Variable)
catSubCatVarDistinct  #  
nrow(catSubCatVarDistinct) ## 

unitCatSubcatDistinct <- globalEnergyUse %>% distinct(Category,Subcategory,Unit)
unitCatSubcatDistinct  #  
nrow(unitCatSubcatDistinct) ## 
## These are of interest to start, idea is to predict demand/generation first consider TWh 

## Interest for predicting:
## Electricity generation, TWh


# 3. Data Exploration of potential Train Set 
#################################################################
potentialTrainSet <- globalEnergyUse %>% 
  filter(Year <= 2019 & 
           !is.na(ISO.3.code) & trimws(ISO.3.code) != "" & 
           Area.type == "Country or economy" & 
           Category %in% c("Electricity generation","Electricity demand") &
           Subcategory %in% c("Fuel","Demand") &
           Unit %in% c("TWh")
  ) %>% 
  arrange(Year) %>%
  select(Year,Category,Subcategory,Variable,Unit,Value,ISO.3.code,Continent)
nrow(potentialTrainSet) 
head(potentialTrainSet)

# Electricity demand (TWh) by Continent 2000 - 2019
demandByContinent <- potentialTrainSet %>% 
  filter(Category == "Electricity demand" & Unit == "TWh") %>%
  group_by(Continent,Year) %>% 
  summarise(Value = sum(Value,na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = Year, y = Value, color = Continent)) +
  geom_line(linewidth = 0.6,show.legend = TRUE) +
  labs(
    x = "Year",
    y = "Electricity demand (TWh)",
    title = "Electricity demand (TWh) by Continent (2000 - 2019)"
  ) +
  theme_minimal()
demandByContinent

# Electricity generation (TWh) by energy type and Continent 2000 - 2019
elecGeneration <- potentialTrainSet %>%
  filter(Category == "Electricity generation", Unit == "TWh") %>%
  group_by(Variable, Continent, Year) %>%
  summarise(Value = sum(Value, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = Year, y = Value, color=Continent, linetype = Continent, group = Continent)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ Variable, ncol = 2, scales = "free_y") +
  labs(
    x = "Year",
    y = "Electricity Generation (TWh)",
    title = "Electricity generation (TWh) by Energy Type and Continent (2000 - 2019)"
  ) +
  theme_minimal()
elecGeneration

## Demand (TWh) vs Generation (TWh) by Continent (2000 - 2019) 
demandVsGeneration <- potentialTrainSet %>%
  filter((Category == "Electricity demand" & Unit == "TWh") | 
           (Category == "Electricity generation" & Unit == "TWh")) %>%
  mutate( Metric = case_when(
    Category == "Electricity demand" ~ "Demand (TWh)",
    Category == "Electricity generation" ~ "Generation (TWh)" )) %>%
  group_by(Continent, Year, Metric) %>%
  summarise(Value = sum(Value, na.rm = TRUE), .groups = "drop") 

ggplot(demandVsGeneration, aes(x = Year, y = Value, fill = Metric)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  facet_wrap(~ Continent, ncol = 3, scales = "free_y") +
  labs(
    x = "Year",
    y = "TWh",
    title = "Demand (TWh) vs Generation (TWh) by Continent (2000 - 2019)"
  ) +
  theme_minimal()




# 4. Data prep - trainSet, validationSet, and testSet 
# Sets are in chronological order and are filtered for Electricity generation stats.
#
# The train set holds years 2000 - 2013 (inclusive)
# The validation set holds years 2014 - 2019 (inclusive)
# The test set holds years 2020 - 2024 (inclusive)
# For each set ensured reporting on Electricity generation of TWh.
# 
#
# To help the model understand electricity generation over time there is a
# lag column lagTWh. The lag (T-1) of TWh which is the TWh from the prior year added in a new 
# column. In addition there is a growthTWh column that is the ratio of change between the 
# prior year observation of TWh and the year in hand. 
# There are also rolling average and rolling standard deviation columns of TWh, 
# which are computed from 3, 5, or 7 prior observations of the TWh of a given 
# fuel type (note this is only particular to the set of interest - trainSet, 
# validationSet, and testSet - there is no leakage between the trainSet, validationSet, 
# and testSet. After validation the trainSet and validationSet are combined to 
# create the finalTrainSet).
#################################################################


## TRAIN SET, YEAR 2000 - 2013 (inclusive) ## 
trainSet <- globalEnergyUse %>% 
  filter(Year < 2014 & 
           !is.na(ISO.3.code) & trimws(ISO.3.code) != "" & 
           Area.type == "Country or economy" & Category == "Electricity generation" & 
           Subcategory == "Fuel" & Unit == "TWh" ) %>%
  group_by(ISO.3.code, Variable) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    TWh = Value, ## The amount of energy for a given variable, say 'Solar' for 
    
    lagTWh = lag(TWh, 1L), ## The lag T-1 of the TWh for this given variable
    diffActualTWhAndLag = TWh - lagTWh, ## The difference between the actual total TWh for this 
    ## variable minus the lag 
    
    growthTWh = (TWh - lagTWh) / pmax(lagTWh, 1e-6), # ratio of TWh absolute change divided by previous lag, 
    # if lag is zero/small use 0.000001
    
    # The rolling observations here are 'right aligned' which means it uses the values
    # up to and including the observation in hand. 
    rollMean3 = rollapply(TWh, 3, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 3 previous fuel type observations, say solar 
    rollMean5 = rollapply(TWh, 5, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 5 previous fuel type observations, say solar 
    rollMean7 = rollapply(TWh, 7, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 7 previous fuel type observations, say solar
  
    rollSD3  = rollapply(TWh, 3, sd, align = "right", fill = NA), ## This 
    # creates the standard deviation from the mean of the 3 previous fuel type observations, say solar. 
    rollSD5  = rollapply(TWh, 5, sd,   align = "right", fill = NA) ## This 
    # creates the standard deviation from the mean of the 5 previous fuel type observations, say solar. 
  ) %>%
  ungroup() %>%
  arrange(Year) %>% 
  filter(!is.na(lagTWh)) %>%
  select(Year,Category,Variable,TWh,lagTWh,diffActualTWhAndLag,
         growthTWh,rollMean3,rollMean5,rollMean7,rollSD3,rollSD5,ISO.3.code,Continent)

## Ensure no missing values for these lag and rolling features
  trainSet <- trainSet %>% mutate(
    rollMean3 = ifelse(is.na(rollMean3), ifelse(!is.na(lagTWh), lagTWh, TWh), rollMean3),
    rollMean5 = ifelse(is.na(rollMean5), rollMean3, rollMean5),
    rollMean7 = ifelse(is.na(rollMean7), rollMean5, rollMean7),
    rollSD3   = ifelse(is.na(rollSD3), 0, rollSD3),
    rollSD5   = ifelse(is.na(rollSD5), 0, rollSD5)
  )

## VALIDATION SET, YEAR 2014 - 2019 (inclusive) ## 
validationSet <- globalEnergyUse %>% 
  filter(Year >= 2014 & Year < 2020 & 
           !is.na(ISO.3.code) & trimws(ISO.3.code) != "" & 
           Area.type == "Country or economy" & Category == "Electricity generation" & 
           Subcategory == "Fuel" & Unit == "TWh" ) %>%
  group_by(ISO.3.code, Variable) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    TWh = Value, ## The amount of energy for a given variable, say 'Solar' for 
    
    lagTWh = lag(TWh, 1L), ## The lag T-1 of the TWh for this given variable
    diffActualTWhAndLag = TWh - lagTWh, ## The difference between the actual total TWh for this 
    ## variable minus the lag 
    
    growthTWh = (TWh - lagTWh) / pmax(lagTWh, 1e-6), # ratio of TWh absolute change divided by previous lag, 
    # if lag is zero/small use 0.000001
    
    # The rolling observations here are 'right aligned' which means it uses the values
    # up to and including the observation in hand. 
    rollMean3 = rollapply(TWh, 3, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 3 previous fuel type observations, say solar 
    rollMean5 = rollapply(TWh, 5, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 5 previous fuel type observations, say solar 
    rollMean7 = rollapply(TWh, 7, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 7 previous fuel type observations, say solar
    
    rollSD3  = rollapply(TWh, 3, sd, align = "right", fill = NA), ## This 
    # creates the standard deviation from the mean of the 3 previous fuel type observations, say solar. 
    rollSD5  = rollapply(TWh, 5, sd,   align = "right", fill = NA) ## This 
    # creates the standard deviation from the mean of the 5 previous fuel type observations, say solar. 
  ) %>%
  ungroup() %>%
  arrange(Year) %>% 
  filter(!is.na(lagTWh)) %>%
  select(Year,Category,Variable,TWh,lagTWh,diffActualTWhAndLag,
         growthTWh,rollMean3,rollMean5,rollMean7,rollSD3,rollSD5,ISO.3.code,Continent)

  ## Ensure no missing values for these lag and rolling features
  validationSet <- validationSet %>% mutate(
    rollMean3 = ifelse(is.na(rollMean3), ifelse(!is.na(lagTWh), lagTWh, TWh), rollMean3),
    rollMean5 = ifelse(is.na(rollMean5), rollMean3, rollMean5),
    rollMean7 = ifelse(is.na(rollMean7), rollMean5, rollMean7),
    rollSD3   = ifelse(is.na(rollSD3), 0, rollSD3),
    rollSD5   = ifelse(is.na(rollSD5), 0, rollSD5)
  )


## TEST SET, YEAR 2020 - 2024 (inclusive) ## 
testSet <- globalEnergyUse %>% 
  filter(Year >= 2020 & 
           !is.na(ISO.3.code) & trimws(ISO.3.code) != "" & 
           Area.type == "Country or economy" & Category == "Electricity generation" & 
           Subcategory == "Fuel" & Unit == "TWh" ) %>%
  group_by(ISO.3.code, Variable) %>%
  arrange(Year, .by_group = TRUE) %>%
  mutate(
    TWh = Value, ## The amount of energy for a given variable, say 'Solar' for 
    
    lagTWh = lag(TWh, 1L), ## The lag T-1 of the TWh for this given variable
    diffActualTWhAndLag = TWh - lagTWh, ## The difference between the actual total TWh for this 
    ## variable minus the lag 
    
    growthTWh = (TWh - lagTWh) / pmax(lagTWh, 1e-6), # ratio of TWh absolute change divided by previous lag, 
    # if lag is zero/small use 0.000001
    
    # The rolling observations here are 'right aligned' which means it uses the values
    # up to and including the observation in hand. 
    rollMean3 = rollapply(TWh, 3, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 3 previous fuel type observations, say solar 
    rollMean5 = rollapply(TWh, 5, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 5 previous fuel type observations, say solar 
    rollMean7 = rollapply(TWh, 7, mean, align = "right", fill = NA), ## This 
    # creates a mean of the 7 previous fuel type observations, say solar
    
    rollSD3  = rollapply(TWh, 3, sd, align = "right", fill = NA), ## This 
    # creates the standard deviation from the mean of the 3 previous fuel type observations, say solar. 
    rollSD5  = rollapply(TWh, 5, sd,   align = "right", fill = NA) ## This 
    # creates the standard deviation from the mean of the 5 previous fuel type observations, say solar. 
  ) %>%
  ungroup() %>%
  arrange(Year) %>% 
  filter(!is.na(lagTWh)) %>%
  select(Year,Category,Variable,TWh,lagTWh,diffActualTWhAndLag,
         growthTWh,rollMean3,rollMean5,rollMean7,rollSD3,rollSD5,ISO.3.code,Continent)
  
## Ensure no missing values for these lag and rolling features
  testSet <- testSet %>% mutate(
    rollMean3 = ifelse(is.na(rollMean3), ifelse(!is.na(lagTWh), lagTWh, TWh), rollMean3),
    rollMean5 = ifelse(is.na(rollMean5), rollMean3, rollMean5),
    rollMean7 = ifelse(is.na(rollMean7), rollMean5, rollMean7),
    rollSD3   = ifelse(is.na(rollSD3), 0, rollSD3),
    rollSD5   = ifelse(is.na(rollSD5), 0, rollSD5)
  )

## STATS ON DATASETS AND ENSURE CONTAIN THE SAME COUNTRIES ## 
trainCountryCodeDistinct <- trainSet %>% distinct(ISO.3.code) 
nrow(trainCountryCodeDistinct) ##

valCountryCodeDistinct <- validationSet %>% distinct(ISO.3.code) 
nrow(valCountryCodeDistinct) ## 

testCountryCodeDistinct <- testSet %>% distinct(ISO.3.code) 
nrow(testCountryCodeDistinct) ## 

setdiff(valCountryCodeDistinct,trainCountryCodeDistinct ) #
setdiff( testCountryCodeDistinct,trainCountryCodeDistinct  ) # 
setdiff(trainCountryCodeDistinct,valCountryCodeDistinct) # 
setdiff(trainCountryCodeDistinct, testCountryCodeDistinct  ) # 

## Ensure the same countries are in each dataset
trainSet <- trainSet %>% 
  filter( ISO.3.code != "VNM") 
trainCountryCodeDistinct <- trainSet %>% distinct(ISO.3.code) 
nrow(trainCountryCodeDistinct) 

validationSet <- validationSet %>% 
  filter( ISO.3.code != "ESH") 
valCountryCodeDistinct <- validationSet %>% distinct(ISO.3.code) 
nrow(trainCountryCodeDistinct) 

testSet <- testSet %>% 
  filter( ISO.3.code != "ESH") 
testCountryCodeDistinct <- testSet %>% distinct(ISO.3.code) 
nrow(trainCountryCodeDistinct) 

nrow(trainSet) ## 23923
nrow(validationSet) ## 9371
nrow(testSet) ## 6055



##########################################################################################
# 5. Validation Model Training and Testing using ranger Random Forest 
# https://cran.r-project.org/web/packages/ranger/refman/ranger.html#ranger
# Goal predict Energy generation by utilizing the country code, fuel variable type, 
# year of observation, lag year of observation, and rolling mean & sds.
##########################################################################################
## Random Forest Model 1 
## Fit Train Model ( may take 1-2 minutes to run, but should be under a minute)
modelFit1 <- ranger( TWh ~  
                      ISO.3.code + 
                      Variable + 
                      Year + 
                      lagTWh + 
                      diffActualTWhAndLag + 
                      growthTWh + 
                      rollMean3 + 
                      rollMean5 + 
                      rollMean7 + 
                      rollSD3 +
                      rollSD5,
                    data = trainSet, 
                    num.trees = 800, 
                    min.node.size = 10, 
                    importance = "permutation", 
                    seed = 42)

## Observe Model stats
modelFit1

## Make predictions for validationSet
predict1 <- predict(modelFit, data=validationSet)

## Validate the results and get error stats between actual and predicted 
validationResults <- validationSet %>% 
  mutate(TWh_pred = predict1$predictions,
         residual = TWh - TWh_pred,
         abs_err = abs(residual)) ## returns magnitude of error

## Calculate Root Mean Square Error 
rmse <- sqrt(mean((validationResults$residual)^2, na.rm = TRUE))
mae  <- mean(validationResults$abs_err, na.rm = TRUE)
sse <- sum((validationResults$residual)^2, na.rm = TRUE) ## sum of squared errors 
sst <- sum((validationResults$TWh - mean(validationResults$TWh, na.rm = TRUE))^2, na.rm = TRUE) ## total sum of squares
r2 <- 1- sse/sst
cat(sprintf("Validation Results Model 1— RMSE: %.4f\n", rmse))
cat(sprintf("Validation Results Model 1— MAE: %.4f\n", mae))
cat(sprintf("Validation Results Model 1— R^2: %.4f\n", r2))


top_errors <- validationResults %>%
  arrange(desc(abs_err)) %>%
  select(Year, ISO.3.code, Continent, TWh_actual = TWh, TWh_pred, abs_err) %>%
  head(20)
top_errors

####################################
## Random Forest with Randomized Splits (Extra Trees-like) Split Model 2 
modelFit2 <- ranger( TWh ~  
                      ISO.3.code + 
                      Variable + 
                      Year + 
                      lagTWh + 
                      diffActualTWhAndLag + 
                      growthTWh + 
                      rollMean3 + 
                      rollMean5 + 
                      rollMean7 + 
                      rollSD3 +
                      rollSD5,
                    data = trainSet, 
                    num.trees = 800, 
                    min.node.size = 10, 
                    num.random.splits = 5,  
                    splitrule = "extratrees",
                    respect.unordered.factors = "order",
                    importance = "permutation", 
                    seed = 42)
## Observe Model stats
modelFit2

## Make predictions for validationSet
predict2 <- predict(modelFit2, data=validationSet)

## Validate the results and get error stats between actual and predicted 
validationResults <- validationSet %>% 
  mutate(TWh_pred = predict2$predictions,
         residual = TWh - TWh_pred,
         abs_err = abs(residual)) ## returns magnitude of error

## Calculate Root Mean Square Error 
rmse <- sqrt(mean((validationResults$residual)^2, na.rm = TRUE))
mae  <- mean(validationResults$abs_err, na.rm = TRUE)
sse <- sum((validationResults$residual)^2, na.rm = TRUE) ## sum of squared errors 
sst <- sum((validationResults$TWh - mean(validationResults$TWh, na.rm = TRUE))^2, na.rm = TRUE) ## total sum of squares
r2 <- 1- sse/sst
cat(sprintf("Validation Results Model 2— RMSE: %.4f\n", rmse))
cat(sprintf("Validation Results Model 2— MAE: %.4f\n", mae))
cat(sprintf("Validation Results Model 2— R^2: %.4f\n", r2))



top_errors <- validationResults %>%
  arrange(desc(abs_err)) %>%
  select(Year, ISO.3.code, Continent, TWh_actual = TWh, TWh_pred, abs_err) %>%
  head(20)



##########################################################################################
# 6. finalTrainSet Model Training and Testing using ranger Random Forest 
# https://cran.r-project.org/web/packages/ranger/refman/ranger.html#ranger
# Goal predict Energy generation by utilizing the country code, fuel variable type, 
# year of observation, lag year of observation, and rolling mean & sds.
##########################################################################################

## Final Train Set: combined trainSet and validationSet
## ( may take a couple minutes to run, but should be under 3 minutes)
finalTrain <- rbind(trainSet, validationSet)

## Fit finalTrain model
modelFitFinal <- ranger( TWh ~  
                      ISO.3.code + 
                      Variable + 
                      Year + 
                      lagTWh + 
                      diffActualTWhAndLag + 
                      growthTWh + 
                      rollMean3 + 
                      rollMean5 + 
                      rollMean7 + 
                      rollSD3 +
                      rollSD5,
                    data = finalTrain, 
                    num.trees = 800, 
                    min.node.size = 10, 
                    importance = "permutation", 
                    seed = 42)

## Observe Model stats
modelFitFinal


## Make predictions for testSet
predict <- predict(modelFitFinal, data=testSet)


## Validate the results and get error stats between actual and predicted 
testResults <- testSet %>% 
  mutate(TWh_pred = predict$predictions,
         residual = TWh - TWh_pred,
         abs_err = abs(residual)) ## returns magnitude of error

## Calculate Root Mean Square Error 
rmse <- sqrt(mean((testResults$residual)^2, na.rm = TRUE))
mae  <- mean(testResults$abs_err, na.rm = TRUE)
sse <- sum((testResults$residual)^2, na.rm = TRUE) ## sum of squared errors 
sst <- sum((testResults$TWh - mean(testResults$TWh, na.rm = TRUE))^2, na.rm = TRUE) ## total sum of squares
r2 <- 1- sse/sst
cat(sprintf("Test Results — RMSE: %.4f\n", rmse))
cat(sprintf("Test Results — MAE: %.4f\n", mae))
cat(sprintf("Test Results — R^2: %.4f\n", r2))


top_errors <- testResults %>%
  arrange(desc(abs_err)) %>%
  select(Year, ISO.3.code, Continent, TWh_actual = TWh, TWh_pred, abs_err) %>%
  head(20)
top_errors


## many small values close to 0 (countries with very low electricity generation)
## so using log1p to not lose the detailed TWh actual and predicted
ggplot(testResults, aes(x = log1p(TWh_pred), y = log1p(TWh))) +
  geom_point(alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  scale_x_continuous(
    breaks = seq(0, ceiling(max(log1p(testResults$TWh_pred), na.rm = TRUE)), by = 2),
    labels = function(b) prettyNum(expm1(b), big.mark = ","),
    name = "Predicted TWh"
  ) +
  scale_y_continuous(
    breaks = seq(0, ceiling(max(log1p(testResults$TWh), na.rm = TRUE)), by = 2),
    labels = function(b) prettyNum(expm1(b), big.mark = ","),
    name = "Actual TWh"
  ) +
  labs(title = "Predicted vs Actual TWh (log1p-transformed)") +
  theme_minimal()

totals <- testResults %>%
  group_by(Year) %>%
  summarise(
    TWh_actual = sum(TWh, na.rm = TRUE),
    TWh_pred_total = sum(TWh_pred, na.rm = TRUE)
  )

ggplot(totals, aes(x = Year)) +
  geom_col(aes(y = TWh_actual, fill = "Actual"), alpha = 0.5) +
  geom_line(aes(y = TWh_pred_total, color = "Predicted"), linewidth = 1.1) +
  geom_point(aes(y = TWh_pred_total, color = "Predicted"), size = 1.8) +
  scale_fill_manual(values = c(Actual = "#4C78A8")) +
  scale_color_manual(values = c(Predicted = "#E45756")) +
  labs(title = "Total Actual vs Predicted TWh by Year",
       x = "Year", y = "TWh", fill = NULL, color = NULL) +
  theme_minimal()







