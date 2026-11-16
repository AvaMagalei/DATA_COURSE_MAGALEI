
#assignment 8
#statistical modeling and predictions

#load packages
library(tidyverse)

#load the mushroom data
mushrooms <- read_csv("mushroom_growth.csv")

#take a look at the data
glimpse(mushrooms)
summary(mushrooms)


#make some plots to see how the variables relate to growth

#growth rate and light
ggplot(mushrooms, aes(x = Light, y = GrowthRate)) +
  geom_point() +
  geom_smooth(method = "lm") +
  theme_minimal() +
  labs(title = "Growth Rate vs Light",
       x = "Light",
       y = "Growth Rate")

#growth rate and nitrogen
ggplot(mushrooms, aes(x = Nitrogen, y = GrowthRate)) +
  geom_point() +
  geom_smooth(method = "loess") +
  theme_minimal() +
  labs(title = "Growth Rate vs Nitrogen",
       x = "Nitrogen",
       y = "Growth Rate")

#growth rate and temperature
ggplot(mushrooms, aes(x = factor(Temperature),
                      y = GrowthRate)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Growth Rate vs Temperature",
       x = "Temperature",
       y = "Growth Rate")

#growth rate and humidity
ggplot(mushrooms, aes(x = Humidity, y = GrowthRate)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Growth Rate vs Humidity",
       x = "Humidity",
       y = "Growth Rate")

#compare growth rates between species
ggplot(mushrooms, aes(x = Species, y = GrowthRate)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Growth Rate by Species",
       x = "Species",
       y = "Growth Rate")


#try four different models

#model 1: growth rate based on light
model1 <- lm(GrowthRate ~ Light,
             data = mushrooms)

#model 2: growth rate based on light and nitrogen
model2 <- lm(GrowthRate ~ Light + Nitrogen,
             data = mushrooms)

#model 3: include species, humidity, and temperature
model3 <- lm(GrowthRate ~ Species + Light +
               Nitrogen + Humidity + Temperature,
             data = mushrooms)

#model 4: include a curved nitrogen relationship
model4 <- lm(GrowthRate ~ Species + Light +
               Nitrogen + I(Nitrogen^2) +
               Humidity + Temperature,
             data = mushrooms)


#look at the results from each model
summary(model1)
summary(model2)
summary(model3)
summary(model4)


#compare how well the models fit the data

mse1 <- mean(model1$residuals^2)
mse2 <- mean(model2$residuals^2)
mse3 <- mean(model3$residuals^2)
mse4 <- mean(model4$residuals^2)

#put the errors together so they are easier to compare
model_comparison <- tibble(
  Model = c("Model 1", "Model 2", "Model 3", "Model 4"),
  MSE = c(mse1, mse2, mse3, mse4)
)

print(model_comparison)


#find the model with the lowest error
models <- list(model1, model2, model3, model4)

best_model_number <- which.min(model_comparison$MSE)

best_model <- models[[best_model_number]]

print(best_model)

cat("The best model is Model", best_model_number, "\n")

#compare the last two models using ANOVA
anova(model3, model4)


#try some new values and see what the model predicts

new_data <- tibble(
  Species = factor(
    c("P.ostreotus", "P.ostreotus",
      "P.cornucopiae", "P.cornucopiae",
      "P.ostreotus", "P.cornucopiae"),
    levels = levels(factor(mushrooms$Species))
  ),
  Light = c(0, 10, 20, 20, 10, 0),
  Nitrogen = c(10, 20, 25, 30, 40, 35),
  Humidity = factor(
    c("Low", "High", "High",
      "Low", "High", "Low"),
    levels = levels(factor(mushrooms$Humidity))
  ),
  Temperature = c(20, 25, 25, 20, 25, 20)
)

#make predictions with the best model
predictions <- predict(best_model,
                       newdata = new_data)

#put the predictions next to the values used
hypothetical_predictions <- new_data %>%
  mutate(PredictedGrowth = predictions)

print(hypothetical_predictions)


#plot the predictions with the actual data
ggplot() +
  geom_point(data = mushrooms,
             aes(x = Nitrogen,
                 y = GrowthRate,
                 color = Species),
             alpha = 0.5) +
  geom_point(data = hypothetical_predictions,
             aes(x = Nitrogen,
                 y = PredictedGrowth,
                 color = Species),
             shape = 17,
             size = 4) +
  theme_minimal() +
  labs(title = "Actual and Predicted Mushroom Growth",
       x = "Nitrogen",
       y = "Growth Rate",
       color = "Species")


#load the second dataset
nonlinear <- read_csv("non_linear_relationship.csv")

#take a look at the data
glimpse(nonlinear)
summary(nonlinear)


#see what the nonlinear relationship looks like
ggplot(nonlinear, aes(x = predictor, y = response)) +
  geom_point() +
  geom_smooth(method = "lm",
              formula = y ~ x) +
  geom_smooth(method = "loess",
              color = "red") +
  theme_minimal() +
  labs(title = "Nonlinear Relationship",
       x = "Predictor",
       y = "Response")


#try a regular linear model
linear_model <- lm(response ~ predictor,
                   data = nonlinear)

#try a polynomial model to account for the curve
polynomial_model <- lm(response ~ predictor +
                         I(predictor^2),
                       data = nonlinear)

#look at both model summaries
summary(linear_model)
summary(polynomial_model)


#compare the errors from both models
linear_mse <- mean(linear_model$residuals^2)

polynomial_mse <- mean(polynomial_model$residuals^2)

nonlinear_comparison <- tibble(
  Model = c("Linear", "Polynomial"),
  MSE = c(linear_mse, polynomial_mse)
)

print(nonlinear_comparison)


#plot the polynomial model
ggplot(nonlinear, aes(x = predictor, y = response)) +
  geom_point() +
  geom_smooth(method = "lm",
              formula = y ~ x + I(x^2),
              color = "red") +
  theme_minimal() +
  labs(title = "Polynomial Model",
       x = "Predictor",
       y = "Response")
