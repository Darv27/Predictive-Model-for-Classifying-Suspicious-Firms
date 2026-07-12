#https://cran.r-project.org/web/packages/available_packages_by_date.html

setwd("YourPath")
getwd()

library(naivebayes)
library(caret)
library(dplyr)
library(caTools)
library(class)
library(kknn)
library(e1071)

# ============================================
# Naive Bayes 
# ============================================

# 1. Load data
df <- read.csv("Final_Audit_Dataset.csv")

# 2. Convert target
df$risk <- factor(df$risk)

# 3. Remove leakage variables
df <- df[, !(names(df) %in% c("audit_risk", "inherent_risk", "control_risk", "location_id", "total", "score", "district_loss"))]

# 4. Convert categorical variables
df$history       <- factor(df$history)

df <- df %>%
  mutate(across(where(is.character), as.factor))

# ============================================
# Remove constant columns
# ============================================
df <- df[, sapply(df, function(x) length(unique(x)) > 1)]

# ============================================
# 5. Split data
# ============================================
set.seed(123)
split <- sample.split(df$risk, SplitRatio = 0.7)

train <- df[split, ]
test  <- df[!split, ]

# ============================================
# 6. Align structure
# ============================================
test <- test[, colnames(train)]

for(col in names(train)){
  if(is.factor(train[[col]])){
    test[[col]] <- factor(test[[col]], levels = levels(train[[col]]))
  }
}

# ============================================
# 7. Train model
# ============================================
model.nb <- naive_bayes(risk ~ ., data = train, laplace = 1)

# ============================================
# 8. Predict
# ============================================
pred.nb <- predict(model.nb, newdata = test[, names(model.nb$tables)])

# ============================================
# 9. Evaluate
# ============================================
conf_mat <- confusionMatrix(pred.nb, test$risk)
print(conf_mat)

#----------------------------------------------------------------------

# ============================================
# Logistic Regression
# ============================================

# 1. Load data
df <- read.csv("Final_Audit_Dataset.csv")

# 2. Convert target
df$risk <- factor(df$risk)

# 3. Remove leakage variables
df <- df[, !(names(df) %in% c("audit_risk", "inherent_risk", "control_risk", "location_id", "total", "score"))]

# 4. Convert categorical variables
df$district_loss <- factor(df$district_loss)
df$history       <- factor(df$history)

df <- df %>%
  mutate(across(where(is.character), as.factor))

# ============================================
# Remove constant columns and near-zero variance
# ============================================

df <- df[, sapply(df, function(x) length(unique(x)) > 1)]

nzv <- nearZeroVar(df)
if(length(nzv) > 0){
  df <- df[, -nzv]
}

# ============================================
# 5. Split data
# ============================================

set.seed(123)
split <- sample.split(df$risk, SplitRatio = 0.7)

trainData <- df[split, ]
testData  <- df[!split, ]

# ============================================
# 6. Scale numeric variables
# ============================================

numeric_cols <- sapply(trainData, is.numeric)

preProc <- preProcess(trainData[, numeric_cols], method = c("center", "scale"))

trainData[, numeric_cols] <- predict(preProc, trainData[, numeric_cols])
testData[, numeric_cols]  <- predict(preProc, testData[, numeric_cols])

# ============================================
# 7. Remove high correlation
# ============================================

numeric_cols <- sapply(trainData, is.numeric)

cor_matrix <- cor(trainData[, numeric_cols])

high_corr <- findCorrelation(cor_matrix, cutoff = 0.8)  # stricter than 0.9

if(length(high_corr) > 0){
  trainData <- trainData[, -high_corr]
  testData  <- testData[, -high_corr]
}

# ============================================
# 8. Align columns
# ============================================

testData <- testData[, colnames(trainData)]

# ============================================
# 9. Fix factor levels
# ============================================

levels(trainData$risk) <- make.names(levels(trainData$risk))
levels(testData$risk) <- make.names(levels(testData$risk))

# ============================================
# 10. Use glmnet
# ============================================

control <- trainControl(
  method = "cv",
  number = 10,
  classProbs = TRUE,
  summaryFunction = twoClassSummary
)

model <- train(
  risk ~ .,
  data = trainData,
  method = "glmnet",   
  family = "binomial",
  trControl = control,
  metric = "ROC",
  tuneLength = 10
)

summary(model)
print(model)

# ============================================
# 11. Final Evaluation
# ============================================

# Predictions
pred_class <- predict(model, testData)
pred_prob  <- predict(model, testData, type = "prob")

# Confusion Matrix (caret style)
cm <- confusionMatrix(pred_class, testData$risk)

cm

#----------------------------------------------------------------------------------

# ============================================
# kNN & Weighted kNN
# ============================================

# 2. Read dataset
df <- read.csv("Final_Audit_Dataset.csv", header = TRUE)

# 3. Inspect data
str(df)
summary(df)

# 4. Convert target variable to factor
df$risk <- factor(df$risk)

# 5. Remove leakage variables
df <- df[, !(names(df) %in% c("audit_risk", "inherent_risk", "control_risk", "location_id", "total", "score", "district_loss"))]

# 6. Convert character columns to factors (if any)
df <- df %>%
  mutate(across(where(is.character), as.factor))

# 7. Split data
set.seed(123)
trainIndex <- createDataPartition(df$risk, p = 0.7, list = FALSE)

trainData <- df[trainIndex, ]
testData  <- df[-trainIndex, ]

# ============================================
# 8. Preprocessing 
# ============================================

# Convert factors to dummy variables (only predictors)
dummies <- dummyVars(~ ., data = trainData[, names(trainData) != "risk"])

train_x <- predict(dummies, newdata = trainData)
test_x  <- predict(dummies, newdata = testData)

# Keep target separately
train_y <- factor(trainData$risk)
test_y  <- factor(testData$risk)

# Standardize (z-score)
preProc <- preProcess(train_x, method = c("center", "scale"))
train_x <- predict(preProc, train_x)
test_x  <- predict(preProc, test_x)

# ============================================
# 9. Find best k using cross-validation
# ============================================

set.seed(123)
model.knn <- train(
  x = train_x,
  y = train_y,
  method = "knn",
  trControl = trainControl(method = "cv", number = 10),
  tuneLength = 20
)

print(model.knn)

best_k <- model.knn$bestTune$k

# ============================================
# 10. Standard kNN
# ============================================

pred.knn <- knn(train = train_x,
                test  = test_x,
                cl    = train_y,
                k     = best_k)

# Confusion Matrix
conf_knn <- confusionMatrix(pred.knn, test_y)
print(conf_knn)

# ============================================
# 11. Weighted kNN (kknn)
# ============================================

set.seed(123)
model.kknn <- train(
  risk ~ .,
  data = trainData,
  method = "kknn",
  trControl = trainControl(method = "cv", number = 10)
)

print(model.kknn)

# Extract best parameters
best_k_kknn   <- model.kknn$bestTune$kmax
best_dist     <- model.kknn$bestTune$distance
best_kernel   <- model.kknn$bestTune$kernel

# Train weighted kNN model
weighted_knn <- kknn(
  risk ~ .,
  train = trainData,
  test  = testData,
  k = best_k_kknn,
  distance = best_dist,
  kernel = best_kernel
)

pred_wknn <- fitted(weighted_knn)

# Confusion Matrix
conf_wknn <- confusionMatrix(pred_wknn, testData$risk)
print(conf_wknn)

#-------------------------------------------------------------------------------

# ============================================
# Support Vector Machine (SVM)
# ============================================

# 2. Read dataset
df <- read.csv("Final_Audit_Dataset.csv")

# 3. Inspect data
str(df)
summary(df)

# ============================================
# 4. Data Preprocessing
# ============================================

# Convert target variable to factor
df$risk <- factor(df$risk)

# Remove leakage variables
df <- df[, !(names(df) %in% c("audit_risk", "inherent_risk", "control_risk", "location_id", "total", "score"))]

# Convert character columns to factors
df <- df %>%
  mutate(across(where(is.character), as.factor))

# ============================================
# 5. Train-Test Split
# ============================================

set.seed(123)
trainIndex <- createDataPartition(df$risk, p = 0.7, list = FALSE)

trainData <- df[trainIndex, ]
testData  <- df[-trainIndex, ]

# ============================================
# 6. Separate Features and Target
# ============================================

features <- setdiff(names(trainData), "risk")

train_x_raw <- trainData[, features]
test_x_raw  <- testData[, features]

train_y <- trainData$risk
test_y  <- testData$risk

# ============================================
# 7. Dummy Encoding
# ============================================

dummies <- dummyVars(~ ., data = train_x_raw)

train_x <- predict(dummies, newdata = train_x_raw)
test_x  <- predict(dummies, newdata = test_x_raw)

# ============================================
# 8. Feature Scaling
# ============================================

preProc <- preProcess(train_x, method = c("center", "scale"))

train_x <- predict(preProc, train_x)
test_x  <- predict(preProc, test_x)

# ============================================
# 9. Train SVM Model (Radial Kernel)
# ============================================

set.seed(123)
model.svm <- train(
  x = train_x,
  y = train_y,
  method = "svmRadial",
  trControl = trainControl(method = "cv", number = 10),
  tuneLength = 10
)

# Model summary
print(model.svm)

# ============================================
# 10. Prediction
# ============================================

pred.svm <- predict(model.svm, newdata = test_x)

# ============================================
# 11. Evaluation
# ============================================

confu_mat <- confusionMatrix(pred.svm, test_y)
print(confu_mat)