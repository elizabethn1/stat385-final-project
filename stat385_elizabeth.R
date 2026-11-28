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



# Q1 - Logistic Regression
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

summary(logit_step)

head(logit_probs)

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

confusionMatrix(
  logit_pred,
  test_data$Biodegradable
)



## Q1 - LDA
library(MASS)

lda_model <- lda(
  Biodegradable ~ .,
  data = train_data
)

lda_pred <- predict(
  lda_model,
  newdata = test_data
)

confusionMatrix(
  lda_pred$class,
  test_data$Biodegradable,
  positive = "RB"
)










