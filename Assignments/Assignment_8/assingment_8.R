# Loading packages
library(modelr)
library(easystats)
library(broom)
library(tidyverse)
library(fitdistrplus)
# Loading mushroom growth data
mushrooms <- read_csv("../../Data/mushroom_growth.csv")

# Examinng the data by creating several plots exploring relationships between 
#the response and predictors
glimpse(mushrooms)
# Light and GrowthRate
ggplot(mushrooms, aes(x = Light, y = GrowthRate)) +
  geom_point()
# Nitrogen and GrowthRate
ggplot(mushrooms, aes(x = Nitrogen, y = GrowthRate)) +
  geom_point()
# Temperature and GrowthRate
ggplot(mushrooms, aes(x = Temperature, y = GrowthRate)) +
  geom_point()

# Creating 4 linear models that explain the dependent variable “GrowthRate”
mod1 <- lm(GrowthRate ~ Light, data = mushrooms)
mod2 <- lm(GrowthRate ~ Nitrogen, data = mushrooms)
mod3 <- lm(GrowthRate ~ Temperature, data = mushrooms)
mod4 <- lm(GrowthRate ~ Light + Nitrogen + Temperature +
             Species + Humidity, data = mushrooms)

# Calculating the mean sq. error of each model
mean(mod1$residuals^2)
mean(mod2$residuals^2)
mean(mod3$residuals^2)
mean(mod4$residuals^2)

# Model 4 is the best model because it has the lowest MSE
summary(mod4)

# Creating hypothetical values
newdf <- data.frame(
  Light = c(0, 20, 40),
  Nitrogen = c(0, 20, 40),
  Temperature = c(20, 30, 40),
  Species = "P.ostreotus",
  Humidity = "Low"
)

# Makeing predictions using the best model
pred <- predict(mod4, newdata = newdf)
pred
# Adds predictions to the hypothetical data
newdf$GrowthRate <- pred

# Plotting real data alongside hypothetical predictions
ggplot(mushrooms, aes(x = Light, y = GrowthRate)) +
  geom_point() +
  geom_point(data = newdf, color = "red", size = 3) +
  theme_minimal()

#----------------------------------------------------------------
#Question 1 : No none of the predicted response values are scientifically 
#meaningless since  all my predicted growth rates are positive. Although the 
#predictions outside the original data range could be  a bit unreliable 

#question 2 : Yes Nitrogen has a nonlinear relationship with Growth Rate. 
#the Growth appears to increase at moderate nitrogen levels and decreases at higher levels.
#Polynomial regression can be used to model this type of relationship
# https://www.statology.org/plot-polynomial-regression-in-r/

#question 3 :
nonlinear <- read_csv("../../Data/non_linear_relationship.csv")

mod <- lm(response ~ exp(predictor), data = nonlinear)
