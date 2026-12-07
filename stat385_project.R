# QSAR Biodegradation Project

# Group Members:
# - Elizabeth Ng
# - Pihu Patel

# Questions:
# 1. Can the 41 molecular descriptors be used to accurately classify a chemical as ready biodegradable (RB) or not ready biodegradable (NRB), and which statistical or machine-learning method gives the best classification performance? (assigned to Elizabeth)
# 2. Which molecular descriptors are most important for predicting biodegradability? (assigned to Pihu)

# Contributions:
# Initial set-up - Elizabeth
# EDA - Elizabeth
# Data preparation - Elizabeth
# Logistic Regression - Elizabeth
# LDA - Elizabeth
# KNN - Elizabeth
# Classification Tree - Elizabeth
# Random Forest - Pihu



# Load data
biodeg <- read.csv("data/biodeg.csv", sep = ";", header = FALSE)



# Data overview
str(biodeg)
dim(biodeg)
summary(biodeg)



# Rename the variables
colnames(biodeg) <- c(
  "SpMax_L",
  "J_Dz_e",
  "nHM",
  "F01_NN",
  "F04_CN",
  "NssssC",
  "nCb_minus",
  "C_percent",
  "nCp",
  "nO",
  "F03_CN",
  "SdssC",
  "HyWi_B_m",
  "LOC",
  "SM6_L",
  "F03_CO",
  "Me",
  "Mi",
  "nN_N",
  "nArNO2",
  "nCRX3",
  "SpPosA_B_p",
  "nCIR",
  "B01_CBr",
  "B03_CCl",
  "N_073",
  "SpMax_A",
  "Psi_i_1d",
  "B04_CBr",
  "SdO",
  "TI2_L",
  "nCrt",
  "C_026",
  "F02_CN",
  "nHDon",
  "SpMax_B_m",
  "Psi_i_A",
  "nN",
  "SM6_B_m",
  "nArCOOR",
  "nX",
  "Biodegradable"
)
names(biodeg)



# Inspect 
biodeg$Biodegradable <- factor(biodeg$Biodegradable)

str(biodeg$Biodegradable)
table(biodeg$Biodegradable)
# NRB  RB
# 699 356
prop.table(table(biodeg$Biodegradable))
# NRB = 66.3%
# RB = 33.7%

# The dataset contains 1,055 chemicals, of which 699 (66.3%) are classified as not ready biodegradable
# and 356 (33.7%) are classified as ready biodegradable. This reveals that the classes are somewhat
# imbalanced and accuracy alone may be misleading. Therefore, we need other metrics besides only accuracy
# to evaluate different models.



# Check for missing values
sum(is.na(biodeg))



# Class distribution plot
library(ggplot2)

ggplot(biodeg, aes(x = Biodegradable)) +
  geom_bar(fill = "steelblue") +
  geom_text(
    stat = "count",
    aes(label = paste0(
      after_stat(count),
      " (",
      round(after_stat(count / sum(count) * 100), 1),
      "%)"
    )),
    vjust = -0.5
  ) +
  labs(
    title = "Distribution of Biodegradability Classes",
    x = "Class",
    y = "Count"
  ) +
  expand_limits(y = max(table(biodeg$Biodegradable)) * 1.12)



# Boxplots to show how predictors vary widely in scale
ranges <- data.frame(
  Variable = names(biodeg)[1:41],
  Min = sapply(biodeg[,1:41], min),
  Max = sapply(biodeg[,1:41], max)
)

ranges$Range <- ranges$Max - ranges$Min

ranges[order(ranges$Range, decreasing = TRUE), ]

library(tidyr)
library(ggplot2)

scale_plot <- biodeg[, c(
  "Me",
  "LOC",
  "F03_CN",
  "SdO",
  "nCIR"
)]

scale_long <- pivot_longer(
  scale_plot,
  cols = everything(),
  names_to = "Variable",
  values_to = "Value"
)

ggplot(scale_long,
       aes(x = Variable,
           y = Value)) +
  geom_boxplot(fill = "steelblue") +
  facet_wrap(~ Variable,
             scales = "free_y") +
  theme_minimal() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  ) +
  labs(
    title = "Selected Predictors Vary Widely in Scale",
    x = "",
    y = "Value"
  )



# Histogram to show the distribution of sparse predictors
zero_pct <- sapply(
  biodeg[, 1:41],
  function(x) mean(x == 0) * 100
)

zero_df <- data.frame(
  PercentZero = zero_pct
)

ggplot(
  zero_df,
  aes(x = PercentZero)
) +
  geom_histogram(
    bins = 10,
    fill = "steelblue",
    color = "black"
  ) +
  scale_y_continuous(
    breaks = seq(0, 15, by = 1)
  ) +
  labs(
    title = "Distribution of Sparsity Across Molecular Descriptors",
    x = "Percent of Zero Values",
    y = "Number of Descriptors"
  ) +
  theme_minimal()

# Print out the most sparse predictors
sort(zero_pct, decreasing = TRUE)



# Histograms of representative skewed predictors
par(mfrow = c(1, 3))

hist(biodeg$nArNO2,
     main = "nArNO2",
     xlab = "Value",
     ylab = "Frequency",
     col = "steelblue",
     breaks = 10)

hist(biodeg$nX,
     main = "nX",
     xlab = "Value",
     ylab = "Frequency",
     col = "steelblue",
     breaks = 10)

hist(biodeg$nArCOOR,
     main = "nArCOOR",
     xlab = "Value",
     ylab = "Frequency",
     col = "steelblue",
     breaks = 10)

par(mfrow = c(1, 1))



# Split data into training and test sets
set.seed(123)

library(caret)

train_index <- createDataPartition(
  biodeg$Biodegradable,
  p = 0.8,
  list = FALSE
)

train_data <- biodeg[train_index, ]
test_data  <- biodeg[-train_index, ]

# Majority-class baseline accuracy
baseline_accuracy <- max(
  prop.table(table(test_data$Biodegradable))
)

baseline_accuracy

dim(train_data)
dim(test_data)

prop.table(table(train_data$Biodegradable))
prop.table(table(test_data$Biodegradable))

table(train_data$Biodegradable)
table(test_data$Biodegradable)



## Logistic Regression
# Set the seed
set.seed(123)

# Fit logistic regression using the training data
logit_model <- glm(
  Biodegradable ~ .,
  data = train_data,
  family = binomial
)

# Perform stepwise variable selection using AIC
logit_step <- step(
  logit_model,
  direction = "both",
  trace = FALSE
)

# Remove a predictor with almost no variation or extreme sparsity and unstable coefficient estimate
logit_step2 <- update(
  logit_step,
  . ~ . - nN_N
)

# Examine the final model
summary(logit_step2)
formula(logit_step2)

# Calculate predicted probabilities for the test data
logit_probs2 <- predict(
  logit_step2,
  newdata = test_data,
  type = "response"
)

# Classify probabilities above 0.5 as RB, otherwise NRB
logit_pred2 <- ifelse(
  logit_probs2 > 0.5,
  "RB",
  "NRB"
)

# Ensure predictions have the same factor levels as the actual classes
logit_pred2 <- factor(
  logit_pred2,
  levels = levels(test_data$Biodegradable)
)

# Evaluate classification performance
logit_cm2 <- confusionMatrix(
  logit_pred2,
  test_data$Biodegradable,
  positive = "RB"
)

logit_cm2

# Performance metrics
logit_accuracy <- logit_cm2$overall["Accuracy"]
logit_accuracy
logit_precision <- logit_cm2$byClass["Precision"]
logit_precision
logit_recall <- logit_cm2$byClass["Recall"]
logit_recall
logit_f1 <- logit_cm2$byClass["F1"]
logit_f1





## LDA
# Load the package containing LDA
library(MASS)

# Set the seed
set.seed(123)

# Fit the LDA model using the training data
lda_model <- lda(
  Biodegradable ~ .,
  data = train_data
)

# Display LDA model results
lda_model

# Predict the classes of the test observations
lda_pred <- predict(
  lda_model,
  newdata = test_data
)

# Evaluate predictions against the actual test classes
lda_cm <- confusionMatrix(
  lda_pred$class,
  test_data$Biodegradable,
  positive = "RB"
)

lda_cm

# Save performance metrics
lda_accuracy <- lda_cm$overall["Accuracy"]
lda_accuracy
lda_precision <- lda_cm$byClass["Precision"]
lda_precision
lda_recall <- lda_cm$byClass["Recall"]
lda_recall
lda_f1 <- lda_cm$byClass["F1"]
lda_f1



## KNN
# Set the seed
set.seed(123)

# Fit the KNN model using the training data
knn_fit <- train(
  x = train_data[, names(train_data) != "Biodegradable"],
  y = train_data$Biodegradable,
  method = "knn",
  preProcess = c("center", "scale"),
  tuneGrid = data.frame(
    k = c(3, 5, 7, 9, 11, 15)
  ),
  trControl = trainControl(
    method = "cv",
    number = 10
  )
)

# Display cross-validation results and selected k = 9
knn_fit

# Predict test observations
knn_pred <- predict(
  knn_fit,
  newdata = test_data[, names(test_data) != "Biodegradable"]
)

# Evaluate model
knn_cm <- confusionMatrix(
  knn_pred,
  test_data$Biodegradable,
  positive = "RB"
)

knn_cm

# Save performance metrics
knn_accuracy <- knn_cm$overall["Accuracy"]
knn_accuracy
knn_precision <- knn_cm$byClass["Precision"]
knn_precision
knn_recall <- knn_cm$byClass["Recall"]
knn_recall
knn_f1 <- knn_cm$byClass["F1"]
knn_f1

# Plot for KNN Tuning
knn_results <- knn_fit$results

ggplot(knn_results, aes(x = k, y = Accuracy)) +
  geom_line() +
  geom_point(size = 3) +
  geom_point(
    data = subset(knn_results, k == 9),
    color = "red",
    size = 4
  ) +
  labs(
    title = "KNN Tuning Results",
    x = "Number of Neighbors (k)",
    y = "Cross-Validation Accuracy"
  ) +
  theme_minimal()



## Classification Tree
library(rpart)

set.seed(123)

# Fit classification tree
tree_model <- rpart(
  Biodegradable ~ .,
  data = train_data,
  method = "class",
  control = rpart.control(
    cp = 0,
    xval = 10
  )
)

# Examine complexity parameter table
printcp(tree_model)

# Select CP with the lowest cross-validation error
best_cp <- tree_model$cptable[
  which.min(tree_model$cptable[, "xerror"]),
  "CP"
]

# Prune the tree
tree_pruned <- prune(
  tree_model,
  cp = best_cp
)

# Predict test observations
tree_pred <- predict(
  tree_pruned,
  newdata = test_data,
  type = "class"
)

# Evaluate model
tree_cm <- confusionMatrix(
  tree_pred,
  test_data$Biodegradable,
  positive = "RB"
)

tree_cm

# Save performance metrics
tree_accuracy <- tree_cm$overall["Accuracy"]
tree_accuracy
tree_precision <- tree_cm$byClass["Precision"]
tree_precision
tree_recall <- tree_cm$byClass["Recall"]
tree_recall
tree_f1 <- tree_cm$byClass["F1"]
tree_f1

# Classification tree plot
library(rpart.plot)

rpart.plot(
  tree_pruned,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE
)



## Random Forest
library(randomForest)

set.seed(123)

# Fit random forest model
rf_model <- randomForest(
  Biodegradable ~ .,
  data = train_data,
  ntree = 500,
  importance = TRUE
)

rf_model$mtry

# Predict test observations
rf_pred <- predict(
  rf_model,
  newdata = test_data
)

# Evaluate model
rf_cm <- confusionMatrix(
  rf_pred,
  test_data$Biodegradable,
  positive = "RB"
)

rf_cm

# Save performance metrics
rf_accuracy <- rf_cm$overall["Accuracy"]
rf_accuracy
rf_precision <- rf_cm$byClass["Precision"]
rf_precision
rf_recall <- rf_cm$byClass["Recall"]
rf_recall
rf_f1 <- rf_cm$byClass["F1"]
rf_f1

# Examine variable importance
importance(rf_model)

# Plot variable importance
varImpPlot(rf_model)



# Compare model performance
performance_table <- data.frame(
  Model = c(
    "Logistic Regression",
    "LDA",
    "KNN",
    "Classification Tree",
    "Random Forest"
  ),
  Accuracy = c(
    logit_accuracy,
    lda_accuracy,
    knn_accuracy,
    tree_accuracy,
    rf_accuracy
  ),
  Precision = c(
    logit_precision,
    lda_precision,
    knn_precision,
    tree_precision,
    rf_precision
  ),
  Recall = c(
    logit_recall,
    lda_recall,
    knn_recall,
    tree_recall,
    rf_recall
  ),
  F1 = c(
    logit_f1,
    lda_f1,
    knn_f1,
    tree_f1,
    rf_f1
  )
)

performance_table