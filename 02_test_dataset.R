test_data <- data %>%
  filter(split == "test")

nrow(test_data)
table(test_data$cancelled)
prop.table(table(test_data$cancelled))

# Calculate Prediction Probabilities for these bookings
test_data$predicted_probability <- predict(
  logit_model,
  newdata = test_data,
  type = "response"
)
summary(test_data$predicted_probability)

# Classify bookings
test_data$predicted_class <- ifelse(
  test_data$predicted_probability >= 0.15,
  1,
  0
)
table(
  Actual = test_data$cancelled,
  Predicted = test_data$predicted_class
)

# ROC-AUC on the test set
roc_test <- roc(
  response = test_data$cancelled,
  predictor = test_data$predicted_probability
)
auc(roc_test)
# Test PR-AUC
pr_test <- pr.curve(
  scores.class0 = test_data$predicted_probability[
    test_data$cancelled == 1
  ],
  scores.class1 = test_data$predicted_probability[
    test_data$cancelled == 0
  ],
  curve = TRUE
)
pr_test$auc.integral
