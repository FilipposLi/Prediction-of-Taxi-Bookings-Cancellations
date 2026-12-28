# install.packages("rpart")
library(rpart)
tree_model <- rpart(
  cancelled ~ pickup_eta_min + trip_km + rain +
    prior_cancellations + zone + vehicle + surge +
    hour + weekday,
  data = train_data,
  method = "class",
  control = rpart.control(
    minsplit = 20,
    cp = 0.002510460 # not randomly chosen but from pruning the tree with cp=0
  )
)
print(tree_model)
printcp(tree_model)

# Evaluate the tree for validation data
validation_data$tree_probability <- predict(
  tree_model,
  newdata = validation_data,
  type = "prob"
)[, "1"]
summary(validation_data$tree_probability)
# Evaluate predictions
validation_data$tree_class <- ifelse(
  validation_data$tree_probability >= 0.15,
  1, 0
)
table(
  Actual = validation_data$cancelled,
  Predicted = validation_data$tree_class
)
