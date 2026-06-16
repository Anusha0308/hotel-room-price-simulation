# ================================
# Load Required Libraries
# ================================
# Loading all the necessary libraries for data manipulation, visualization, 
# model building, and regression techniques.
library(tidyverse)
library(readxl)
library(janitor)
library(car)
library(MASS)
library(broom)
library(glmnet)
library(corrplot)





# ================================
# Load and Clean Data
# ================================
# Reading the dataset and cleaning the column names for easier handling.
file_path <- "XLS917-XLS-ENG.xlsx"
hotel_data <- read_excel(file_path, sheet = "DATA") %>%
  clean_names()

# Checking if column names are properly cleaned.
print("Cleaned Column Names:")
print(names(hotel_data))

# ================================
# Convert Binary Columns to Factors
# ================================
# Converting binary variables into factors so that they are treated correctly in models.
binary_cols <- c("high_season", "zermatt", "verbier", "saas_fee", "satellite_resorts",
                 "minibar", "city_center_location", "recently_renovated",
                 "modern_scandinavian", "traditional_chalet", "signature_restaurant",
                 "free_wi_fi", "breakfast_included_in_base_rent", "gym_fitness_room",
                 "pool", "wet_zone", "body_treatments", "outdoor_jacuzzi_pool",
                 "extra_wellness_activities")

hotel_data[binary_cols] <- lapply(hotel_data[binary_cols], as.factor)

# ================================
# Rename Target Variable
# ================================
# Renaming 'bar' and 'log_bar' columns to more understandable names for modeling.
hotel_data <- hotel_data %>%
  rename(
    room_rate = bar,
    log_room_rate = log_bar
  )

# ================================
# MLR Model
# ================================
# Building a basic multiple linear regression model using all predictors except hotel_id and log_room_rate.
model_data <- dplyr::select(hotel_data, -hotel_id, -log_room_rate)
model <- lm(room_rate ~ ., data = model_data)

# Checking model summary and multicollinearity through VIF.
summary(model)
vif(model)

# ================================
# Stepwise Regression
# ================================
# Performing stepwise selection (both directions) to improve model performance.
step_model <- stepAIC(model, direction = "both")
summary(step_model)

# ================================
# Log-Transformed Model (Optional)
# ================================
# Building another model using log-transformed room rates to check if model performance improves.
log_model <- lm(log_room_rate ~ ., data = dplyr::select(hotel_data, -hotel_id, -room_rate))
summary(log_model)

# ================================
# Ridge & Lasso Regression
# ================================
# Preparing data for Ridge and Lasso by creating model matrix to check the overfitting and to improve the model process.
x <- model.matrix(room_rate ~ ., model_data)[,-1]
y <- model_data$room_rate

# Applying Ridge (alpha = 0) and Lasso (alpha = 1) regressions.
ridge <- cv.glmnet(x, y, alpha = 0)
lasso <- cv.glmnet(x, y, alpha = 1)

# Plotting Ridge and Lasso results to visualize cross-validation errors.
plot(ridge, main = "Ridge Regression")
plot(lasso, main = "Lasso Regression")

# ================================
# Predict for New Hotel
# ================================
# Creating a sample input for a new hotel and predicting its room rate using the stepwise model.
new_hotel <- tibble(
  high_season = factor(1, levels = c(0, 1)),
  zermatt = factor(0, levels = c(0, 1)),
  verbier = factor(0, levels = c(0, 1)),
  saas_fee = factor(0, levels = c(0, 1)),
  satellite_resorts = factor(0, levels = c(0, 1)),
  booking_com_stars = 4,
  booking_com_guests_rating = 8,
  km_distance_ski_lifts = 0.5,
  km_distance_train_station = 10,
  minibar = factor(0, levels = c(0, 1)),
  no_of_floors = 4,
  city_center_location = factor(1, levels = c(0, 1)),
  room_size = 24,
  recently_renovated = factor(1, levels = c(0, 1)),
  modern_scandinavian = factor(1, levels = c(0, 1)),
  traditional_chalet = factor(0, levels = c(0, 1)),
  signature_restaurant = factor(1, levels = c(0, 1)),
  free_wi_fi = factor(0, levels = c(0, 1)),
  breakfast_included_in_base_rent = factor(0, levels = c(0, 1)),
  gym_fitness_room = factor(1, levels = c(0, 1)),
  pool = factor(0, levels = c(0, 1)),
  wet_zone = factor(1, levels = c(0, 1)),
  body_treatments = factor(1, levels = c(0, 1)),
  outdoor_jacuzzi_pool = factor(0, levels = c(0, 1)),
  extra_wellness_activities = factor(1, levels = c(0, 1))
)

# Predicting room price and showing confidence intervals.
predicted_price <- predict(step_model, newdata = new_hotel, interval = "confidence")
print("Predicted Room Price for Chateau de Montana:")
print(predicted_price)

# ================================
# Visualizations
# ================================

# Correlation Plot
# Checking correlations between numeric variables to spot multicollinearity or strong relationships.
num_vars <- hotel_data %>%
  select_if(is.numeric)
corrplot(cor(num_vars), method = "color", type = "upper", tl.cex = 0.7)

# Residual Plot
# Checking residuals to validate assumptions of linear regression.
plot(model, which = 1)

# Histogram of Residuals
# Plotting histogram to check if residuals are approximately normally distributed.
residuals_df <- data.frame(residuals = resid(model))
ggplot(residuals_df, aes(x = residuals)) +
  geom_histogram(bins = 30, fill = "skyblue", color = "black") +
  labs(title = "Histogram of Residuals")

# Actual vs Predicted Plot
# Plotting actual vs predicted values to check model fit visually.
predictions <- predict(model)
ggplot(data = model_data, aes(x = predictions, y = room_rate)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Actual vs Predicted Room Rates", x = "Predicted", y = "Actual")

# Boxplot - Room Rate vs City Center Location
# Comparing room rates based on whether hotel is in city center or not.
ggplot(hotel_data, aes(x = city_center_location, y = room_rate)) +
  geom_boxplot(fill = "orange") +
  labs(title = "Room Rate vs City Center Location", x = "City Center", y = "Room Rate")
