library(caret)
library(randomForest)

# Load data, treating empty strings as NA
train_raw <- read.csv("pml-training.csv", na.strings=c("NA", "#DIV/0!", ""))
test_final <- read.csv("pml-testing.csv", na.strings=c("NA", "#DIV/0!", ""))

# 1. Remove columns that are 100% NA
train_clean <- train_raw[, colSums(is.na(train_raw)) == 0]

# 2. Remove identification variables (first 7 columns like user_name, timestamps, etc.)
# These aren't physical measurements and will cause overfitting.
train_clean <- train_clean[, -c(1:7)]


#cross validation strategy

set.seed(1234)
inTrain <- createDataPartition(train_clean$classe, p=0.7, list=FALSE)
training <- train_clean[inTrain, ]
validation <- train_clean[-inTrain, ]

#Model Building

# Using Random Forest with 3-fold CV for speed
controlRF <- trainControl(method="cv", number=3, verboseIter=FALSE)
modFit <- train(classe ~ ., data=training, method="rf", trControl=controlRF)

#Estimating Out-of-Sample Error
predictVal <- predict(modFit, validation)
confMat <- confusionMatrix(predictVal, factor(validation$classe))
print(confMat)

# Out-of-sample error is 1 - Accuracy
outOfSampleError <- 1 - confMat$overall['Accuracy']


