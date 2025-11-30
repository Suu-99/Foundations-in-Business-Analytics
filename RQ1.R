#remove variables using rm
rm(list=ls())


library(readr)
#download bank-full.csv which is separated by semicolon
bank_full <- read_csv2("~/Desktop/Master/Foundations of Business Analytics/bank+marketing/bank/bank-full.csv")


#we will work with bank_full
#check the structure of the data
str(bank_full)

#check the summary of the data
summary(bank_full)

#check null values
colSums(is.na(bank_full))
#there are no null values

# The classification goal is to predict if the client will subscribe (yes/no) a term deposit (variable y).

#check the distribution of the target variable 
table(bank_full$y)
#39922 no and 5289 yes


#convert the target variable to factor
bank_full$y <- as.factor(bank_full$y)
#check the structure of the data again
str(bank_full)

#check null values
colSums(is.na(bank_full))

#check distribution of poutcome
table(bank_full$poutcome)


#check distribution of pdays
table(bank_full$pdays)

#countwhere pdays is between 1 and 90
sum(bank_full$pdays > -1 & bank_full$pdays <= 90)
# count where pdays is >90
sum(bank_full$pdays > 90)

#do an histogram of pdays (dont consider -1) of first 400 days
hist(bank_full$pdays[bank_full$pdays != -1 & bank_full$pdays <= 400], breaks = 40, main = "Histogram of pdays", xlab = "pdays", ylab = "Frequency")
#do a line at x=30,x=180,x=360
abline(v=c(30,180,360), col=c("red","blue","green"), lty=2)


#we will create a new column called pdays_grouped. if pdays = -1 then "not contacted", if pdays between 0 and 90 then "recently", if pdays more than 90 then "long_ago"
bank_full$pdays_grouped <- cut(bank_full$pdays, breaks = c(-2, -1, 90, Inf), labels = c("not_contacted", "recently", "long_ago"))
#check the distribution of the new variable
table(bank_full$pdays_grouped)
#delete the pdays column
bank_full$pdays <- NULL


#check for correlations between numerical variables
numeric_vars <- sapply(bank_full, is.numeric)
cor_matrix <- cor(bank_full[, numeric_vars])
cor_matrix

#check correlation between 
# we will make a logistic regression model to predict if the client will subscribe (yes/no) a term deposit (variable y).
#we will use all the variables except duration because it is not known before the call is performed

#split the data into training and testing set
set.seed(123)
train_index <- sample(1:nrow(bank_full), 0.7*nrow(bank_full))
train_data <- bank_full[train_index, ]
test_data <- bank_full[-train_index, ]
#check the distribution of the target variable in both sets
table(train_data$y)
table(test_data$y)

#check distribution of default
table(train_data$default)

#fit the logistic regression model
logistic_model <- glm(y ~ . - duration, data = train_data, family = binomial)
summary(logistic_model)

#remove variables with high p-value (>0.05)
# remove age, previous, default,day
logistic_model2 <- glm(y ~ job + marital + education + balance + housing + loan + contact + month + campaign + pdays_grouped + poutcome, data = train_data, family = binomial)
summary(logistic_model2)
#make predictions on the test set
test_data$predicted_prob <- predict(logistic_model2, newdata = test_data, type = "response")
#convert probabilities to class labels
test_data$predicted_classes <- ifelse(test_data$predicted_prob > 0.5, "yes", "no")
#check the accuracy of the model
confusion_matrix <- table(test_data$y, test_data$predicted_classes)
confusion_matrix
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
accuracy
#sensitivity and specificity
sensitivity <- confusion_matrix[2,2] / sum(confusion_matrix[2,])
specificity <- confusion_matrix[1,1] / sum(confusion_matrix[1,])
sensitivity
specificity
#auc
library(pROC)
roc_curve <- roc(test_data$y, test_data$predicted_prob, levels = c("no", "yes"))
auc(roc_curve)
#plot the ROC curve
plot(roc_curve, main = "ROC Curve", col = "blue", lwd = 2)


#lets do upsampling to balance the classes and see how it affects the model
library(ROSE)
#upsample the training data
train_data_upsampled <- ovun.sample(y ~ ., data = train_data, method = "over", N = 2*table(train_data$y)[1])$data
#check the distribution of the target variable in the balanced training set
table(train_data_upsampled$y)
#fit the logistic regression model on the balanced training set
logistic_model_upsampled <- glm(y ~ . - duration, data = train_data_upsampled, family = binomial)
summary(logistic_model_upsampled)
#make predictions on the test set
test_data$predicted_prob_upsampled <- predict(logistic_model_upsampled, newdata = test_data, type = "response")
#convert probabilities to class labels
test_data$predicted_classes_upsampled <- ifelse(test_data$predicted_prob_upsampled > 0.5, "yes", "no")
#check the accuracy of the model
confusion_matrix_upsampled <- table(test_data$y, test_data$predicted_classes_upsampled)
confusion_matrix_upsampled
accuracy_upsampled <- sum(diag(confusion_matrix_upsampled)) / sum(confusion_matrix_upsampled)
accuracy_upsampled
#sensitivity and specificity
sensitivity_upsampled <- confusion_matrix_upsampled[2,2] / sum(confusion_matrix_upsampled[2,])
specificity_upsampled <- confusion_matrix_upsampled[1,1] / sum(confusion_matrix_upsampled[1,])
sensitivity_upsampled
specificity_upsampled
#auc
roc_curve_upsampled <- roc(test_data$y, test_data$predicted_prob_upsampled, levels = c("no", "yes"))
auc(roc_curve_upsampled)
#plot the ROC curve
plot(roc_curve_upsampled, main = "ROC Curve Upsampled", col = "red", lwd = 2)
#compare the two models
results <- data.frame(
  Model = c("Original", "Upsampled"),
  Accuracy = c(accuracy, accuracy_upsampled),
  Sensitivity = c(sensitivity, sensitivity_upsampled),
  Specificity = c(specificity, specificity_upsampled),
  AUROC = c(auc(roc_curve), auc(roc_curve_upsampled))
)
print(results)



#lets try decision trees model on both original and upsampled data
#install rpart package
install.packages("rpart")
library(rpart)
#fit decision tree model on original data
tree_model <- rpart(y ~ . - duration, data = train_data, method = "class")
#make predictions on the test set
tree_predictions <- predict(tree_model, newdata = test_data, type = "prob")[,2]
#convert probabilities to class labels
tree_predicted_classes <- ifelse(tree_predictions > 0.5, "yes", "no")
#check the accuracy of the model
tree_confusion_matrix <- table(test_data$y, tree_predicted_classes)
tree_confusion_matrix
tree_accuracy <- sum(diag(tree_confusion_matrix)) / sum(tree_confusion_matrix)
tree_accuracy
#sensitivity and specificity
tree_sensitivity <- tree_confusion_matrix[2,2] / sum(tree_confusion_matrix[2,])
tree_specificity <- tree_confusion_matrix[1,1] / sum(tree_confusion_matrix[1,])
tree_sensitivity
tree_specificity
#auc
roc_curve_tree <- roc(test_data$y, tree_predictions, levels = c("no", "yes"))
auc(roc_curve_tree)
#plot the ROC curve
plot(roc_curve_tree, main = "ROC Curve Decision Tree", col = "green", lwd = 2)


#fit decision tree model on upsampled data
tree_model_upsampled <- rpart(y ~ . - duration, data = train_data_upsampled, method = "class")
#make predictions on the test set
tree_predictions_upsampled <- predict(tree_model_upsampled, newdata = test_data, type = "prob")[,2]
#convert probabilities to class labels
tree_predicted_classes_upsampled <- ifelse(tree_predictions_upsampled > 0.5, "yes", "no")
#check the accuracy of the model
tree_confusion_matrix_upsampled <- table(test_data$y, tree_predicted_classes_upsampled)
tree_confusion_matrix_upsampled
tree_accuracy_upsampled <- sum(diag(tree_confusion_matrix_upsampled)) / sum(tree_confusion_matrix_upsampled)
tree_accuracy_upsampled
#sensitivity and specificity
tree_sensitivity_upsampled <- tree_confusion_matrix_upsampled[2,2] / sum(tree_confusion_matrix_upsampled[2,])
tree_specificity_upsampled <- tree_confusion_matrix_upsampled[1,1] / sum(tree_confusion_matrix_upsampled[1,])
tree_sensitivity_upsampled
tree_specificity_upsampled
#auc
roc_curve_tree_upsampled <- roc(test_data$y, tree_predictions_upsampled, levels = c("no", "yes"))
auc(roc_curve_tree_upsampled)
#plot the ROC curve
plot(roc_curve_tree_upsampled, main = "ROC Curve Decision Tree Upsampled", col = "purple", lwd = 2)

#compare the 4 models
results_tree <- data.frame(
  Model = c("Original Logistic", "Upsampled Logistic", "Original Tree", "Upsampled Tree"),
  Accuracy = c(accuracy, accuracy_upsampled, tree_accuracy, tree_accuracy_upsampled),
  Sensitivity = c(sensitivity, sensitivity_upsampled, tree_sensitivity, tree_sensitivity_upsampled),
  Specificity = c(specificity, specificity_upsampled, tree_specificity, tree_specificity_upsampled),
  AUROC = c(auc(roc_curve), auc(roc_curve_upsampled), auc(roc_curve_tree), auc(roc_curve_tree_upsampled))
)
print(results_tree)


#show confusion matrices of logistic models
print("Confusion Matrix Original Logistic")
print(confusion_matrix)
print("Confusion Matrix Upsampled Logistic")
print(confusion_matrix_upsampled)


#plot all ROC of logistic models in one plot, and mark the point where threshold = 0.5
plot(roc_curve, main = "ROC Curves Logistic Models", col = "blue", lwd = 2)
points(roc_curve$specificities[which.min(abs(roc_curve$thresholds - 0.5))], roc_curve$sensitivities[which.min(abs(roc_curve$thresholds - 0.5))], col = "blue", pch = 19)
lines(roc_curve_upsampled, col = "red", lwd = 2)
points(roc_curve_upsampled$specificities[which.min(abs(roc_curve_upsampled$thresholds - 0.5))], roc_curve_upsampled$sensitivities[which.min(abs(roc_curve_upsampled$thresholds - 0.5))], col = "red", pch = 19)
legend("bottomright", legend = c("Original Logistic", "Upsampled Logistic"), col = c("blue", "red"), lwd = 2)   

#make the points larger
points(roc_curve$specificities[which.min(abs(roc_curve$thresholds - 0.5))], roc_curve$sensitivities[which.min(abs(roc_curve$thresholds - 0.5))], col = "blue", pch = 19, cex = 1.5)
points(roc_curve_upsampled$specificities[which.min(abs(roc_curve_upsampled$thresholds - 0.5))], roc_curve_upsampled$sensitivities[which.min(abs(roc_curve_upsampled$thresholds - 0.5))], col = "red", pch = 19, cex = 1.5)
#add text to the points
text(roc_curve$specificities[which.min(abs(roc_curve$thresholds - 0.5))], roc_curve$sensitivities[which.min(abs(roc_curve$thresholds - 0.5))], labels = "Threshold=0.5", pos = 4, col = "blue")
text(roc_curve_upsampled$specificities[which.min(abs(roc_curve_upsampled$thresholds - 0.5))], roc_curve_upsampled$sensitivities[which.min(abs(roc_curve_upsampled$thresholds - 0.5))], labels = "Threshold=0.5", pos = 4, col = "red")


#compare the 2 decision trees model accuracy,sensitivity,specificity and AUROC in a table
results_tree_only <- data.frame(
  Model = c("Original Tree", "Upsampled Tree"),
  Accuracy = c(tree_accuracy, tree_accuracy_upsampled),
  Sensitivity = c(tree_sensitivity, tree_sensitivity_upsampled),
  Specificity = c(tree_specificity, tree_specificity_upsampled),
  AUROC = c(auc(roc_curve_tree), auc(roc_curve_tree_upsampled))
)
print(results_tree_only)

#summary of upsampled logistic model
summary(logistic_model_upsampled)

#lets take out insignificant variables from the upsampled logistic model
#remove day, default
logistic_model_upsampled2 <- glm(y ~ age + job + marital + education + balance + housing + loan + contact + month + campaign + previous + pdays_grouped + poutcome, data = train_data_upsampled, family = binomial)
summary(logistic_model_upsampled2)
#make predictions on the test set
test_data$predicted_prob_upsampled2 <- predict(logistic_model_upsampled2, newdata = test_data, type = "response")
#convert probabilities to class labels
test_data$predicted_classes_upsampled2 <- ifelse(test_data$predicted_prob_upsampled2 > 0.5, "yes", "no")
#check the accuracy of the model
confusion_matrix_upsampled2 <- table(test_data$y, test_data$predicted_classes_upsampled2)
confusion_matrix_upsampled2
accuracy_upsampled2 <- sum(diag(confusion_matrix_upsampled2)) / sum(confusion_matrix_upsampled2)
accuracy_upsampled2
#sensitivity and specificity
sensitivity_upsampled2 <- confusion_matrix_upsampled2[2,2] / sum(confusion_matrix_upsampled2[2,])
specificity_upsampled2 <- confusion_matrix_upsampled2[1,1] / sum(confusion_matrix_upsampled2[1,])
sensitivity_upsampled2
specificity_upsampled2
#auc
roc_curve_upsampled2 <- roc(test_data$y, test_data$predicted_prob_upsampled2, levels = c("no", "yes"))
auc(roc_curve_upsampled2)
#plot the ROC curve
plot(roc_curve_upsampled2, main = "ROC Curve Upsampled 2", col = "orange", lwd = 2)


