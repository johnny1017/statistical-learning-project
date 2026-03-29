library(readxl)
library(ggplot2)
library(GGally)
library(gapminder)
library(magrittr)
library(e1071)
library(glmnet)
library(tree)
library(MASS)
library(ISLR)
library(ISLR2)
library(rpart)
library(randomForest)
library(caret)
library(class)
library(vcd)
library(lsr)
pkgs<-c("readxl")
filep_path <-"C:/Users/cmh/Desktop/Depression Professional Dataset.xlsx"
data<-read_excel(filep_path)

data$Depression<-as.factor(data$Depression)

# 分割數據集
set.seed(1)
train_indices <- sample(1:nrow(data), size = 0.7 * nrow(data))
train <- data[train_indices, ]
test <- data[-train_indices, ]
#LDA 
train_scaled <- as.data.frame(scale(train[, -11]))  # 去掉目標變數，進行標準化
train_scaled$Depression <- train$Depression        # 加回目標變數

test_scaled <- as.data.frame(scale(test[, -11]))    # 對測試集進行標準化
test_scaled$Depression <- test$Depression # 加回目標變數

lda.fit <- lda(Depression ~ gender+financial+pressure+satisfaction +suicidal+workhours+sleep+age+habits+family_history , data = train_scaled ) #建立LDA MODEL
lda.fit
lda.pred <- predict(lda.fit, test_scaled, type = "response")
confusion_matrix<-table(lda.pred$class ,test_scaled$Depression)
confusion_matrix
mean(lda.pred$class == test$Depression) #計算準確率

TP <- confusion_matrix[2, 2] # True Positive
FP <- confusion_matrix[2, 1] # False Positive
FN <- confusion_matrix[1, 2] # False Negative

precision <- TP / (TP + FP)
recall <- TP / (TP + FN)
f1=2*(precision*recall)/(precision+recall)
cat("Precision: ", precision, "\n")
cat("Recall: ", recall, "\n")
f1

lda.fit2.5 <- lda(Depression ~pressure +satisfaction+suicidal+age+workhours+financial , data = train_scaled) #建立LDA MODEL
lda.fit2.5
lda.pred2.5 <- predict(lda.fit2.5,  test_scaled, type = "response")
confusion_matrix2.5<-table(lda.pred2.5$class , test$Depression)
confusion_matrix2.5
mean(lda.pred2.5$class == test$Depression) #計算準確率
TP2.5 <- confusion_matrix2.5[2, 2] # True Positive
FP2.5 <- confusion_matrix2.5[2, 1] # False Positive
FN2.5 <- confusion_matrix2.5[1, 2] # False Negative

precision2.5 <- TP2.5 / (TP2.5 + FP2.5)
recall2.5 <- TP2.5 / (TP2.5 + FN2.5)
f12.5=2*(precision2.5*recall2.5)/(precision2.5+recall2.5)
cat("Precision: ", precision2.5, "\n")
cat("Recall: ", recall2.5, "\n")
f12.5

#QDA___________________________________________________________________
qda.fit <- qda(Depression ~. , data = train_scaled ) #建立LDA MODEL
qda.fit

qda.pred <- predict(qda.fit, test_scaled, type = "response")

confusion_matrix1<-table(qda.pred$class , test$Depression)
confusion_matrix1
mean(qda.pred$class == test_scaled$Depression) #計算準確率
TP1 <- confusion_matrix1[2, 2] # True Positive
FP1 <- confusion_matrix1[2, 1] # False Positive
FN1 <- confusion_matrix1[1, 2] # False Negative

precision1 <- TP1 / (TP1 + FP1)
recall1 <- TP1 / (TP1 + FN1)

f1=2*(precision1*recall1)/(precision1+recall1)
cat("Precision: ", precision1, "\n")
cat("Recall: ", recall1, "\n")
f1

#QDA改
qda.fit1.5 <- qda(Depression ~pressure +satisfaction+suicidal+age+workhours+financial , data = train_scaled ) #建立LDA MODEL
qda.pred1.5 <- predict(qda.fit1.5, test_scaled, type = "response")
confusion_matrix1.5<-table(qda.pred1.5$class , test$Depression)
mean(qda.pred1.5$class == test_scaled$Depression) #計算準確率
TP1.5 <- confusion_matrix1.5[2, 2] # True Positive
FP1.5 <- confusion_matrix1.5[2, 1] # False Positive
FN1.5 <- confusion_matrix1.5[1, 2] # False Negative

precision1.5 <- TP1.5 / (TP1.5 + FP1.5)
recall1.5 <- TP1.5 / (TP1.5 + FN1.5)

f1.5=2*(precision1.5*recall1.5)/(precision1.5+recall1.5)
cat("Precision: ", precision1.5, "\n")
cat("Recall: ", recall1.5, "\n")
f1.5


#NB__________________________________________________________________
nb_fit <- naiveBayes(Depression ~ . , data=train_scaled) #建立NB MODEL
summary(nb_fit)

#NB__________________________________________________________________
nb_fit2 <- naiveBayes(Depression ~pressure+satisfaction+suicidal+workhours+sleep+age+habits ,data=train_scaled) #建立NB MODEL
summary(nb_fit2)
# 預測
predictions <- predict(nb_fit, newdata = test_scaled,type = "class")
predictions1 <- predict(nb_fit2, newdata = test_scaled,type = "class")
# 準確率
accuracy <- mean(predictions == test$Depression)
print(paste("Accuracy:", accuracy))

hist(train$satisfaction, main="Age Distribution", xlab="Age", col="lightblue", border="black")
confusion_matrix2<-table(predictions , test$Depression)
confusion_matrix2
confusion_matrix22<-table(predictions1 , test$Depression)
confusion_matrix22
TP2 <- confusion_matrix2[2, 2] # True Positive
FP2 <- confusion_matrix2[2, 1] # False Positive
FN2 <- confusion_matrix2[1, 2] # False Negative

precision2 <- TP2 / (TP2 + FP2)
recall2 <- TP2 / (TP2 + FN2)

f2=2*(precision2*recall2)/(precision2+recall2)
cat("Precision: ", precision2, "\n")
cat("Recall: ", recall2, "\n")
f2

TP22 <- confusion_matrix22[2, 2] # True Positive
FP22 <- confusion_matrix22[2, 1] # False Positive
FN22 <- confusion_matrix22[1, 2] # False Negative

precision22 <- TP22 / (TP22 + FP22)
recall22 <- TP22 / (TP22 + FN22)

f22=2*(precision22*recall22)/(precision22+recall22)
cat("Precision: ", precision22, "\n")
cat("Recall: ", recall22, "\n")
f22

# 設定目標變數
train_labels <- train$Depression
test_labels <- test$Depression
set.seed(1)
knn_cv <- function(k, train_x, train_y, test_x, test_y) {
  knn_pred <- knn(train = train_x, test = test_x, cl = train_y, k = k)
  accuracy <- mean(knn_pred == test_y)
  return(accuracy)
}
k_values <- 1:50 # 設定 k 的範圍
accuracy_values <- sapply(k_values, function(k) knn_cv(k,train_scaled , train_labels, test_scaled, test_labels))
results <- data.frame(k = k_values, accuracy = accuracy_values)
ggplot(results, aes(x = k, y = accuracy)) +
  geom_line() +
  geom_point() +
  labs(title = "KNN Cross Validation Accuracy", x = "Number of Nearest Neighbors (k)", y = "Accuracy") +
  theme_minimal()

knn_pred <- knn(train = train_scaled, test = test_scaled, cl = train_labels, k = 3)

# 計算混淆矩陣
confusion_matrix3 <- table(knn_pred, test_labels)
print(confusion_matrix)

# 計算準確率
accuracy <- mean(knn_pred == test_labels)
cat("Accuracy:", accuracy, "\n")

TP3 <- confusion_matrix3[2, 2] # True Positive
FP3 <- confusion_matrix3[2, 1] # False Positive
FN3 <- confusion_matrix3[1, 2] # False Negative

precision3 <- TP3 / (TP3 + FP3)
recall3 <- TP3 / (TP3 + FN3)
precision3
recall3
f3=2*(precision3*recall3)/(precision3+recall3)
f3

#knn
set.seed(1)
train_scaled2 <- scale(train[, !names(train) %in% c("Depression", "habits", "gender","family_history","sleep")]) # 去除目標變數並標準化
test_scaled2 <- scale(test[, !names(train) %in% c("Depression", "habits", "gender","family_history","sleep")], center = attr(train_scaled2, "scaled:center"), scale = attr(train_scaled2, "scaled:scale"))
knn_cv <- function(k, train_x, train_y, test_x, test_y) {
  knn_pred <- knn(train = train_x, test = test_x, cl = train_y, k = k)
  accuracy <- mean(knn_pred == test_y)
  return(accuracy)
}
k_values <- 1:50 # 設定 k 的範圍
accuracy_values2 <- sapply(k_values, function(k) knn_cv(k,train_scaled2 , train_labels, test_scaled2, test_labels))
results2 <- data.frame(k = k_values, accuracy = accuracy_values2)
ggplot(results2, aes(x = k, y = accuracy)) +
  geom_line() +
  geom_point() +
  labs(title = "KNN Cross Validation Accuracy", x = "Number of Nearest Neighbors (k)", y = "Accuracy") +
  theme_minimal()

knn_pred2 <- knn(train = train_scaled2, test = test_scaled2, cl = train_labels, k = 6)

# 計算混淆矩陣
confusion_matrix3.5 <- table(knn_pred2, test_labels)
print(confusion_matrix3.5)

# 計算準確率
accuracy3.5 <- mean(knn_pred2 == test_labels)
cat("Accuracy:", accuracy3.5, "\n")

TP3.5 <- confusion_matrix3.5[2, 2] # True Positive
FP3.5 <- confusion_matrix3.5[2, 1] # False Positive
FN3.5 <- confusion_matrix3.5[1, 2] # False Negative

precision3.5 <- TP3.5 / (TP3.5 + FP3.5)
recall3.5 <- TP3.5 / (TP3.5 + FN3.5)
precision3.5
recall3.5
f3.5=2*(precision3.5*recall3.5)/(precision3.5+recall3.5)
f3.5

