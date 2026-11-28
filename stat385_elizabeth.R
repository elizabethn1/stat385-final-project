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

ggplot(biodeg,
       aes(x = Biodegradable)) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Distribution of Biodegradability Classes",
    x = "Class",
    y = "Count"
  )



# Data preparation AKA split into training and test sets
set.seed(123)

library(caret)

train_index <- createDataPartition(
  biodeg$Biodegradable,
  p = 0.8,
  list = FALSE
)

train_data <- biodeg[train_index, ]
test_data  <- biodeg[-train_index, ]

dim(train_data)
dim(test_data)

prop.table(table(train_data$Biodegradable))
prop.table(table(test_data$Biodegradable))

table(train_data$Biodegradable)
table(test_data$Biodegradable)



# Methods that Elizabeth will do for Question 1:
# Logistic Regression
# LDA
# KNN
# Classification Tree
# Random Forest



## Q1 - Logistic Regression
logit_model <- glm(
  Biodegradable ~ .,
  data = train_data,
  family = binomial
)

logit_step <- step(
  logit_model,
  direction = "both",
  trace = FALSE
)

logit_probs <- predict(
  logit_step,
  newdata = test_data,
  type = "response"
)

logit_pred <- ifelse(
  logit_probs > 0.5,
  "RB",
  "NRB"
)

logit_pred <- factor(
  logit_pred,
  levels = levels(test_data$Biodegradable)
)

logit_cm <- confusionMatrix(
  logit_pred,
  test_data$Biodegradable,
  positive = "RB"
)

logit_cm

logit_accuracy <- logit_cm$overall["Accuracy"]
logit_precision <- logit_cm$byClass["Precision"]
logit_recall <- logit_cm$byClass["Recall"]
logit_f1 <- logit_cm$byClass["F1"]



# Q1 - LDA
library(MASS)

lda_model <- lda(
  Biodegradable ~ .,
  data = train_data
)

lda_pred <- predict(
  lda_model,
  newdata = test_data
)

lda_cm <- confusionMatrix(
  lda_pred$class,
  test_data$Biodegradable,
  positive = "RB"
)

lda_cm

lda_accuracy <- lda_cm$overall["Accuracy"]
lda_precision <- lda_cm$byClass["Precision"]
lda_recall <- lda_cm$byClass["Recall"]
lda_f1 <- lda_cm$byClass["F1"]



## Q1 - KNN
preProc <- preProcess(
  train_data[, -42],
  method = c("center", "scale")
)

train_scaled <- predict(
  preProc,
  train_data[, -42]
)

test_scaled <- predict(
  preProc,
  test_data[, -42]
)

set.seed(123)

knn_fit <- train(
  x = train_scaled,
  y = train_data$Biodegradable,
  method = "knn",
  tuneGrid = data.frame(
    k = c(3, 5, 7, 9, 11, 15)
  ),
  trControl = trainControl(
    method = "cv",
    number = 10
  )
)

knn_fit # chose k=9

knn_pred <- predict(
  knn_fit,
  newdata = test_scaled
)

knn_cm <- confusionMatrix(
  knn_pred,
  test_data$Biodegradable,
  positive = "RB"
)

knn_cm

knn_accuracy <- knn_cm$overall["Accuracy"]
knn_precision <- knn_cm$byClass["Precision"]
knn_recall <- knn_cm$byClass["Recall"]
knn_f1 <- knn_cm$byClass["F1"]



## Q1 - Classification Tree
library(rpart)

# Fit tree
tree_model <- rpart(
  Biodegradable ~ .,
  data = train_data,
  method = "class"
)

# Examine cp table
printcp(tree_model) # Smallest error is CP = 0.01, xerror = 0.48772

tree_pruned <- prune(
  tree_model,
  cp = 0.010000
)

tree_pred <- predict(
  tree_pruned,
  test_data,
  type = "class"
)

tree_cm <- confusionMatrix(
  tree_pred,
  test_data$Biodegradable,
  positive = "RB"
)

tree_cm

tree_accuracy <- tree_cm$overall["Accuracy"]
tree_precision <- tree_cm$byClass["Precision"]
tree_recall <- tree_cm$byClass["Recall"]
tree_f1 <- tree_cm$byClass["F1"]



# Q1 - Random Forest
library(randomForest)

set.seed(123)

rf_model <- randomForest(
  Biodegradable ~ .,
  data = train_data,
  ntree = 500,
  importance = TRUE
)

rf_pred <- predict(
  rf_model,
  newdata = test_data
)

rf_cm <- confusionMatrix(
  rf_pred,
  test_data$Biodegradable,
  positive = "RB"
)

rf_cm

rf_accuracy <- rf_cm$overall["Accuracy"]
rf_precision <- rf_cm$byClass["Precision"]
rf_recall <- rf_cm$byClass["Recall"]
rf_f1 <- rf_cm$byClass["F1"]














