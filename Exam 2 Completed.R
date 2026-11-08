
# load packages
library(tidyverse)


# 1. read in the data

unicef <- read_csv("unicef-u5mr.csv")


# 2. make the data tidy

# put all the years into one column
unicef_tidy <- unicef %>%
  pivot_longer(
    cols = starts_with("U5MR."),
    names_to = "Year",
    names_prefix = "U5MR.",
    values_to = "U5MR"
  ) %>%
  mutate(Year = as.numeric(Year)) %>%
  drop_na(U5MR)

# check the new data
glimpse(unicef_tidy)


# 3. plot each country's mortality rate over time

# give each country its own line
plot1 <- ggplot(unicef_tidy, 
                aes(x = Year, y = U5MR, group = CountryName)) +
  geom_line() +
  facet_wrap(~Continent) +
  labs(
    title = "Under-5 Mortality Rates Over Time",
    x = "Year",
    y = "Deaths per 1,000 Live Births"
  ) +
  theme_minimal()

# display plot 1
print(plot1)


# 4. save plot 1

ggsave("LASTNAME_Plot_1.png", plot = plot1, width = 10, height = 7)


# 5. calculate the mean mortality rate by continent

# find the average for each continent in each year
unicef_mean <- unicef_tidy %>%
  group_by(Continent, Year) %>%
  summarize(mean_U5MR = mean(U5MR), .groups = "drop")


# 6. plot the mean mortality rate by continent

# give each continent its own colored line
plot2 <- ggplot(unicef_mean, 
                aes(x = Year, y = mean_U5MR, color = Continent)) +
  geom_line() +
  labs(
    title = "Mean Under-5 Mortality Rate by Continent",
    x = "Year",
    y = "Mean Deaths per 1,000 Live Births",
    color = "Continent"
  ) +
  theme_minimal()

# display plot 2
print(plot2)


# 7. save plot 2

ggsave("LASTNAME_Plot_2.png", plot = plot2, width = 10, height = 7)


# 8. create the three models

# model 1: year only
mod1 <- lm(U5MR ~ Year, data = unicef_tidy)

# model 2: year and continent
mod2 <- lm(U5MR ~ Year + Continent, data = unicef_tidy)

# model 3: year, continent, and their interaction
mod3 <- lm(U5MR ~ Year * Continent, data = unicef_tidy)


# 9. compare the three models

# compare the models using anova
anova(mod1, mod2, mod3)

# compare the aic values (lower is better)
AIC(mod1, mod2, mod3)

# compare the r-squared values
summary(mod1)$r.squared
summary(mod2)$r.squared
summary(mod3)$r.squared

# i think mod3 is the best because it accounts for differences
# between continents and allows them to have different slopes


# 10. create predictions using all three models

# make a list of every continent and year
prediction_data <- expand_grid(
  Continent = unique(unicef_tidy$Continent),
  Year = seq(min(unicef_tidy$Year), max(unicef_tidy$Year))
)

# get predictions from each model
predictions <- prediction_data %>%
  mutate(
    mod1 = predict(mod1, newdata = prediction_data),
    mod2 = predict(mod2, newdata = prediction_data),
    mod3 = predict(mod3, newdata = prediction_data)
  ) %>%
  pivot_longer(
    cols = starts_with("mod"),
    names_to = "Model",
    values_to = "pred"
  )

# look at the predictions
head(predictions)


# 11. plot the three models' predictions

ggplot(predictions, aes(x = Year, y = pred, color = Continent)) +
  geom_line() +
  facet_wrap(~Model) +
  labs(
    title = "Predicted Under-5 Mortality Rates",
    x = "Year",
    y = "Predicted Deaths per 1,000 Live Births",
    color = "Continent"
  ) +
  theme_minimal()


# 12. predict Ecuador's mortality rate in 2020 using mod3

# Ecuador is in the Americas
ecuador_2020 <- data.frame(
  Continent = "Americas",
  Year = 2020
)

# get the prediction
ecuador_prediction <- predict(mod3, newdata = ecuador_2020)

# compare the prediction with the real value
ecuador_comparison <- data.frame(
  Model = "mod3",
  Prediction = ecuador_prediction,
  Reality = 13,
  Difference = ecuador_prediction - 13
)

# display the results
ecuador_comparison


# 13. create a fourth model using a log transformation

# use log to model the changing mortality rate
mod4 <- lm(log(U5MR) ~ Year * Continent, data = unicef_tidy)

# predict Ecuador's mortality rate
mod4_prediction <- exp(predict(mod4, newdata = ecuador_2020))

# compare the prediction with reality
mod4_comparison <- data.frame(
  Model = "mod4",
  Prediction = mod4_prediction,
  Reality = 13,
  Difference = mod4_prediction - 13
)

# display the results
mod4_comparison

# mod4 is my preferred model because it gives a prediction
# much closer to the actual mortality rate
