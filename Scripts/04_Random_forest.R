# install.packages("randomForest")
library(randomForest)
set.seed(4)
rf_model <- randomForest(
  as.factor(cancelled) ~ pickup_eta_min + trip_km + rain +
    prior_cancellations + zone + vehicle + surge +
    hour + weekday,
  data = train_data,
  ntree = 500,
  importance = TRUE
)
print(rf_model)
importance(rf_model)

# Predict validation data
validation_data$rf_probability <- predict(
  rf_model,
  newdata = validation_data,
  type = "prob"
)[, "1"]
summary(validation_data$rf_probability)

validation_data$rf_class <- ifelse(
  validation_data$rf_probability >= 0.15,
  1, 0
)

table(
  Actual = validation_data$cancelled,
  Predicted = validation_data$rf_class
)

# New model, different parameterers
set.seed(4)
rf_tuned <- randomForest(
  as.factor(cancelled) ~ pickup_eta_min + trip_km + rain +
    prior_cancellations + zone + vehicle + surge +
    hour + weekday,
  data = train_data,
  ntree = 500,
  mtry = 2,
  nodesize = 10,
  importance = TRUE
)

print(rf_tuned)

# Validation probabilities
validation_data$rf_tuned_probability <- predict(
  rf_tuned,
  newdata = validation_data,
  type = "prob"
)[, "1"]
summary(validation_data$rf_tuned_probability)

validation_data$rf_tuned_class <- ifelse(
  validation_data$rf_tuned_probability >= 0.15,
  1, 0
)
table(
  Actual = validation_data$cancelled,
  Predicted = validation_data$rf_tuned_class
)
rf_tuned_roc <- roc(
  response = validation_data$cancelled,
  predictor = validation_data$rf_tuned_probability
)

auc(rf_tuned_roc)
rf_tuned_pr_curve <- pr.curve(
  scores.class0 = validation_data$rf_tuned_probability[
    validation_data$cancelled == 1
  ],
  scores.class1 = validation_data$rf_tuned_probability[
    validation_data$cancelled == 0
  ],
  curve = TRUE
)

rf_tuned_pr_curve$auc.integral
