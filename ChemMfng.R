library(readxl)
library(dplyr)
library(ggplot2)
library(car)
options(scipen = 999)

#================
# Setup
#================

# Read/select data
data <- read_excel("data.xlsx") %>%
  select("YEAR", "US325000", "USUE", "GDPPCH", "USALL", "NUS",
         "OH325000", "OHPOP", "OHPOPU", "OHUR", "OH0000U", "OHINCU", "OHINC00") %>%
  rename("US_ChmMfg" = "US325000", "US_UnEmpRate" = "USUE", "US_GDPChnge" = "GDPPCH", "US_TotEmp" = "USALL", "US_Pop" = "NUS",
         "OH_ChmMfg" = "OH325000", "OH_Pop" = "OHPOP", "OH_PopShare" = "OHPOPU", "OH_UnEmpRate" = "OHUR", "OH_EmpShare" = "OH0000U", "OH_IncomeShare" = "OHINCU", "OH_Income" = "OHINC00")

# Creating time and lag
data$YEAR <- as.numeric(data$YEAR)
data$Time <- data$YEAR - 1971
data$Time[data$YEAR == 2032] <- NA
View(data)
str(data)
data$TimeLag <- dplyr::lag(data$Time, n = 1)


# df to house forecasts
predictions <- data.frame(
  Year = data$YEAR,
  OH_ChmMfg = data$OH_ChmMfg)
View(predictions)



#=================
# Employment Plot
#=================

ggplot(data, aes(x = YEAR, y = OH_ChmMfg)) +
  geom_point(color = "blue", size = 2) +
  geom_line(color = "blue") +
  labs(title = "325 Employment in Ohio",
       subtitle = "1972-2022",
       x = "Year",
       y = "Ohio Total Employment (thousands)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))


#=============================
# First iteration regressions
#=============================

# A1. US Industry Employment & Ohio Share of US Population  

model_A1 <- lm(OH_ChmMfg ~ US_ChmMfg + OH_PopShare, data = data)
summary(model_A1) 

vif(model_A1)
durbinWatsonTest(model_A1)

predictions$A1 <- predict(model_A1, newdata = data)
predictions[52, 3] # 2032 Employment estimate



#A2. US Industry Employment & Ohio Share of Total US Employment

model_A2 <- lm(OH_ChmMfg ~ US_ChmMfg + OH_EmpShare, data = data)
summary(model_A2) 
vif(model_A2)
durbinWatsonTest(model_A2)

predictions$A2 <- predict(model_A2, newdata = data)
predictions[52, 4] # 2032 Employment estimate


#A3. US Industry Employment & Ohio Share of US Total Personal Income

model_A3 <- lm(OH_ChmMfg ~ US_ChmMfg + OH_IncomeShare, data = data)
summary(model_A3) 
vif(model_A3)
durbinWatsonTest(model_A3)

predictions$A3 <- predict(model_A3, newdata = data)
predictions[52, 5] # 2032 Employment estimate


#A4. US Industry Employment & Time

model_A4 <- lm(OH_ChmMfg ~ US_ChmMfg + TimeLag, data = data)
summary(model_A4) 
vif(model_A4)
durbinWatsonTest(model_A4)

predictions$A4 <- predict(model_A4, newdata = data)
predictions[52, 6] # 2032 Employment estimate


#=============================
# Second iteration regressions
#=============================

# Selected model = Model A4

#B1. Add Ohio Employment Rate

model_A4_B1 <- lm(OH_ChmMfg ~ US_ChmMfg + TimeLag + OH_UnEmpRate, data = data)
summary(model_A4_B1) 
vif(model_A4_B1)
durbinWatsonTest(model_A4_B1)

predictions$A4B1 <- predict(model_A4_B1, newdata = data)
predictions[52, 7] # 2032 Employment estimate


#B2. Add US Employment Rate

model_A4_B2 <- lm(OH_ChmMfg ~ US_ChmMfg + TimeLag + US_UnEmpRate, data = data)
summary(model_A4_B2) 
vif(model_A4_B2)
durbinWatsonTest(model_A4_B2)

predictions$A4B2 <- predict(model_A4_B2, newdata = data)
predictions[52, 8] # 2032 Employment estimate


#B3. Add Lagged US Employment Rate

data$US_UnEmpLag <- dplyr::lag(data$US_UnEmpRate, n = 1) # Creating lag of US unemployment rate

model_A4_B3 <- lm(OH_ChmMfg ~ US_ChmMfg + TimeLag + US_UnEmpLag, data = data)
summary(model_A4_B3) 
vif(model_A4_B3)
durbinWatsonTest(model_A4_B3)

predictions$A4B3 <- predict(model_A4_B3, newdata = data)
predictions[52, 9] # 2032 Employment estimate



#B4. Add US Annual Percent Change in GDP

model_A4_B4 <- lm(OH_ChmMfg ~ US_ChmMfg + TimeLag + US_GDPChnge, data = data)
summary(model_A4_B4) 
vif(model_A4_B4)
durbinWatsonTest(model_A4_B4)

predictions$A4B4 <- predict(model_A4_B4, newdata = data)
predictions[52, 10] # 2032 Employment estimate


#B5. Add Lagged US Annual Percent Change in GDP

data$US_GDPLag <- dplyr::lag(data$US_GDPChnge, n = 1) # Creating lag of US unemployment rate

model_A4_B5 <- lm(OH_ChmMfg ~ US_ChmMfg + TimeL
                  ag + US_GDPLag, data = data)
summary(model_A4_B5) 
vif(model_A4_B5)
durbinWatsonTest(model_A4_B5)

predictions$A4B5 <- predict(model_A4_B5, newdata = data)
predictions[52, 11] # 2032 Employment estimate



#=============================
# Third iteration regressions
#=============================

# Selected model = Model A4-B1

#C1. Remove time variable

model_A4_B1_C1 <- lm(OH_ChmMfg ~ US_ChmMfg + OH_UnEmpRate, data = data)
summary(model_A4_B1_C1) 
vif(model_A4_B1_C1)
durbinWatsonTest(model_A4_B1_C1)

predictions$A4B1C1 <- predict(model_A4_B1_C1, newdata = data)
predictions[52, 12] # 2032 Employment estimate


#C2. Add OH personal income

model_A4_B1_C2 <- lm(OH_ChmMfg ~ US_ChmMfg + OH_UnEmpRate + OH_Income, data = data)
summary(model_A4_B1_C2) 
vif(model_A4_B1_C2)
durbinWatsonTest(model_A4_B1_C2)

predictions$A4B1C2 <- predict(model_A4_B1_C2, newdata = data)
predictions[52, 13] # 2032 Employment estimate

#C3. Add time back

model_A4_B1_C3 <- lm(OH_ChmMfg ~ US_ChmMfg + OH_UnEmpRate + OH_Income + TimeLag, data = data)
summary(model_A4_B1_C3) 
vif(model_A4_B1_C3)
durbinWatsonTest(model_A4_B1_C3)

predictions$A4B1C3 <- predict(model_A4_B1_C3, newdata = data)
predictions[52, 14] # 2032 Employment estimate

