# First attempt to model the dataset. Binary Logistic Regression
logit_model <- glm(
  cancelled ~ pickup_eta_min + trip_km + rain +
    prior_cancellations + zone + vehicle + surge +
    hour + weekday,
  data = train_data,
  family = binomial(link = "logit")
)
# Summary
summary(logit_model)
# Calculat oddds ratio
exp(coef(logit_model))

# Check multicollinearity
vif(logit_model)    # Around 1 is best, 1-5 acceptable too 
# Diagnostics
diagnostic_data <- data.frame(
  observation = seq_len(nrow(train_data)),
  residuals = rstandard(logit_model),
  leverage = hatvalues(logit_model)
)
summary(diagnostic_data$residuals)
sum(abs(diagnostic_data$residuals) > 2)


# Identify largest residuals
diagnostic_data$actual <- train_data$cancelled
diagnostic_data$predicted <- fitted(logit_model)
diagnostic_data$absolute_residual <- abs(
  diagnostic_data$residuals
)
head(
  diagnostic_data[order(-diagnostic_data$absolute_residual), ],
  10
)
problematic <- c(10066, 10764, 293, 11939, 11169,
                 5158, 4957, 11284, 6517, 9969)
train_data[problematic, ]


# Continue with diagnostics, check for nonlinearity
car::boxTidwell(
  cancelled ~ pickup_eta_min + trip_km + surge,
  data = train_data
)

# Fit a model with splines
spline_model <- glm(
  cancelled ~ ns(pickup_eta_min, df = 3) +
    trip_km + rain + prior_cancellations +
    zone + vehicle +
    ns(surge, df = 3) +
    hour + weekday,
  data = train_data,
  family = binomial(link = "logit")
)
summary(spline_model)

# Compare models
anova(logit_model, spline_model, test = "Chisq")  # Spline does not improve
AIC(logit_model, spline_model)

# Evaluate predictive performance
validation_data <- data %>%
  filter(split == "validation")
# Calculate Cancelation Probabilities
validation_data$predicted_probability <- predict(
  logit_model,
  newdata = validation_data,
  type = "response"
)
summary(validation_data$predicted_probability)

# Create predicted classifications. We start with 0.5 threshold
validation_data$predicted_class <- ifelse(
  validation_data$predicted_probability >= 0.15,
  1, 0
)
# Confusion Matrix
table(
  Actual = validation_data$cancelled,
  Predicted = validation_data$predicted_class
)
# After testing different thersholds, i choose 0.15 as best. It depends on what are we interested in
roc_model <- roc(
  response = validation_data$cancelled,
  predictor = validation_data$predicted_probability
)
auc(roc_model)   # >70% is acceptable. Preferably over 80% 

pr_curve <- pr.curve(
  scores.class0 = validation_data$predicted_probability[
    validation_data$cancelled == 1
  ],
  scores.class1 = validation_data$predicted_probability[
    validation_data$cancelled == 0
  ],
  curve = TRUE
)

pr_curve$auc.integral
