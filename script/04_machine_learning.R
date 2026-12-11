library(tidyverse)
library(rpart)
library(rpart.plot)

#Load data
cta_crimes <- readRDS("data/cleaned/cta_crimes_clean.rds")

# explore distribution of arrest outcomes
cta_crimes %>%
  count(arrest_binary) %>%
  mutate(percentage = n / sum(n) * 100)

# select variables for ML
ml_data <- cta_crimes %>%
  select(
    arrest_binary,
    transit_location,
    community_area,
    time_of_day,
    day_of_week,
    year,
    primary_type
  ) %>%
  mutate(
    arrest_binary = factor(arrest_binary),
    time_of_day = factor(time_of_day),
    day_of_week = factor(day_of_week, ordered = FALSE)
  )

#check for missing values within selected variables
colSums(is.na(ml_data))
# remove observations with missing community area values
ml_data <- ml_data %>%
  filter(!is.na(community_area)) %>%
  droplevels()

# set seed for reproducibility
set.seed(123)

# randomly select 80% of observations for training
train_index <- sample(
  1:nrow(ml_data),
  size = 0.8 * nrow(ml_data)
)

# create training and testing datasets
train_data <- ml_data[train_index, ]
test_data <- ml_data[-train_index, ]

# Train first decision tree using geographic and temporal predictors
model1 <- rpart(
  arrest_binary ~ transit_location + community_area +
    time_of_day + day_of_week + year,
  data = train_data,
  method = "class",
  control = rpart.control(maxdepth = 4, cp = 0.01)
)
# Visualize first decision tree
rpart.plot(
  model1,
  fallen.leaves = FALSE,
  faclen = 0,
  split.cex = 1,
  cex = 0.7
)

# generate predictions using testing data
model1_predictions <- predict(
  model1,
  newdata = test_data,
  type = "class"
)

# create confusion matrix
model1_cm <- table(
  Actual = test_data$arrest_binary,
  Predicted = model1_predictions
)

model1_cm

# calculate testing accuracy
model1_accuracy <- sum(diag(model1_cm)) / sum(model1_cm)

# calculate sensitivity
model1_sensitivity <- model1_cm[2, 2] / sum(model1_cm[2, ])

# calculate specificity
model1_specificity <- model1_cm[1, 1] / sum(model1_cm[1, ])

# display evaluation metrics
model1_accuracy
model1_sensitivity
model1_specificity

# generate predictions using training data
model1_train_predictions <- predict(
  model1,
  newdata = train_data,
  type = "class"
)

# calculate training accuracy
model1_train_accuracy <- mean(
  model1_train_predictions == train_data$arrest_binary
)
model1_train_accuracy

# compare training and testing accuracy
model1_train_accuracy - model1_accuracy

# train second decision tree including crime type
model2 <- rpart(
  arrest_binary ~ transit_location + community_area +
    time_of_day + day_of_week + year + primary_type,
  data = train_data,
  method = "class",
  control = rpart.control(maxdepth = 4, cp = 0.01)
)
# visualize second decision tree
rpart.plot(model2)

# generate predictions using testing data
model2_predictions <- predict(
  model2,
  newdata = test_data,
  type = "class"
)

# Create confusion matrix
model2_cm <- table(
  Actual = test_data$arrest_binary,
  Predicted = model2_predictions
)

model2_cm

# calculate testing accuracy
model2_accuracy <- sum(diag(model2_cm)) / sum(model2_cm)

# calculate sensitivity
model2_sensitivity <- model2_cm[2, 2] / sum(model2_cm[2, ])

# calculate specificity
model2_specificity <- model2_cm[1, 1] / sum(model2_cm[1, ])

# display evaluation metrics
model2_accuracy
model2_sensitivity
model2_specificity

# generate predictions using training data
model2_train_predictions <- predict(
  model2,
  newdata = train_data,
  type = "class"
)

# calculate training accuracy
model2_train_accuracy <- mean(
  model2_train_predictions == train_data$arrest_binary
)
# compare training and testing accuracy
model2_train_accuracy - model2_accuracy

# compare decision tree performance
model_comparison <- tibble(
  model = c("Model 1", "Model 2"),
  training_accuracy = c(model1_train_accuracy, model2_train_accuracy),
  testing_accuracy = c(model1_accuracy, model2_accuracy),
  sensitivity = c(model1_sensitivity, model2_sensitivity),
  specificity = c(model1_specificity, model2_specificity)
)

model_comparison

# export first decision tree
png("figures/decision_tree_model1.png",
    width = 3600, height = 2400, res = 300)

rpart.plot(model1, fallen.leaves = FALSE)
dev.off()

# export second decision tree
png("figures/decision_tree_model2.png",
    width = 3600, height = 2400, res = 300)

rpart.plot(model2, fallen.leaves = FALSE)
dev.off()

