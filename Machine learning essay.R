ecommerce_dataset <- read.csv("ecommerce_dataset.csv")

dim(ecommerce_dataset)
head(ecommerce_dataset)
str(ecommerce_dataset)
summary(ecommerce_dataset)
colSums(is.na(ecommerce_dataset))
table(ecommerce_dataset$Churn)
prop.table(table(ecommerce_dataset$Churn))

library(tidyverse)
library(janitor)
library(caret)

# 1.Clean up column names
ecommerce_dataset <- clean_names(ecommerce_dataset)

# 2.Change the category of variables
ecommerce_dataset <- ecommerce_dataset %>%
  mutate(
    churn = as.factor(churn),
    preferred_login_device = as.factor(preferred_login_device),
    city_tier = as.factor(city_tier),
    preferred_payment_mode = as.factor(preferred_payment_mode),
    gender = as.factor(gender),
    prefered_order_cat = as.factor(prefered_order_cat),
    marital_status = as.factor(marital_status),
    complain = as.factor(complain)
  )

# 3.Remove customer_id
ecommerce_dataset_model <- ecommerce_dataset %>%
  select(-customer_id)

# 4.Check structure
str(ecommerce_dataset_model)

# 5.Look at the missing values again
colSums(is.na(ecommerce_dataset_model))

#missing value check
for (col in names(ecommerce_dataset_model)) {
  if (is.numeric(ecommerce_dataset_model[[col]])) {
    ecommerce_dataset_model[[col]][is.na(ecommerce_dataset_model[[col]])] <- 
      median(ecommerce_dataset_model[[col]], na.rm = TRUE)
  }
}
colSums(is.na(ecommerce_dataset_model))

#plot 1
ggplot(ecommerce_dataset_model, aes(x = churn)) +
  geom_bar() +
  labs(
    title = "Distribution of Customer Churn",
    x = "Churn",
    y = "Count"
  )

#plot 2
ggplot(ecommerce_dataset_model, aes(x = churn, y = day_since_last_order)) +
  geom_boxplot() +
  labs(
    title = "Days Since Last Order by Churn Status",
    x = "Churn",
    y = "Days Since Last Order"
  )

#plot3
ggplot(ecommerce_dataset_model, aes(x = churn, y = satisfaction_score)) +
  geom_boxplot() +
  labs(
    title = "Satisfaction Score by Churn Status",
    x = "Churn",
    y = "Satisfaction Score"
  )

#plot 4
ggplot(ecommerce_dataset_model, aes(x = complain, fill = churn)) +
  geom_bar(position = "fill") +
  labs(
    title = "Churn Proportion by Complaint Status",
    x = "Complaint",
    y = "Proportion"
  )
#plot 5 
ecommerce_dataset_model %>%
  group_by(churn) %>%
  summarise(
    mean_tenure = mean(tenure, na.rm = TRUE),
    mean_days_since_last_order = mean(day_since_last_order, na.rm = TRUE),
    mean_satisfaction = mean(satisfaction_score, na.rm = TRUE),
    mean_order_count = mean(order_count, na.rm = TRUE),
    mean_cashback = mean(cashback_amount, na.rm = TRUE)
  )

#Split the dataset
set.seed(123)

train_index <- createDataPartition(
  ecommerce_dataset_model$churn,
  p = 0.7,
  list = FALSE
)

train_data <- ecommerce_dataset_model[train_index, ]
test_data  <- ecommerce_dataset_model[-train_index, ]

dim(train_data)
dim(test_data)

prop.table(table(train_data$churn))
prop.table(table(test_data$churn))

#logistics model 1
logit_model <- glm(
  churn ~ .,
  data = train_data,
  family = binomial
)

summary(logit_model)

logit_prob <- predict(logit_model, newdata = test_data, type = "response")
logit_pred <- ifelse(logit_prob > 0.5, 1, 0)
logit_pred <- factor(logit_pred, levels = c(0, 1))
test_data$churn <- factor(test_data$churn, levels = c(0, 1))

library(caret)
confusionMatrix(logit_pred, test_data$churn, positive = "1")

library(pROC)
roc_logit <- roc(response = test_data$churn, predictor = logit_prob)
auc(roc_logit)


#Decision Tree model 2
library(rpart)
library(rpart.plot)
library(caret)
library(pROC)

tree_model <- rpart(
  churn ~ .,
  data = train_data,
  method = "class"
)

rpart.plot(tree_model)

tree_prob <- predict(tree_model, newdata = test_data, type = "prob")[, 2]
tree_pred <- predict(tree_model, newdata = test_data, type = "class")

tree_pred <- factor(tree_pred, levels = c(0, 1))
test_data$churn <- factor(test_data$churn, levels = c(0, 1))

confusionMatrix(tree_pred, test_data$churn, positive = "1")

roc_tree <- roc(response = test_data$churn, predictor = tree_prob)
auc(roc_tree)

#Model 3 Random Forest
library(randomForest)

set.seed(123)

rf_model <- randomForest(
  churn ~ .,
  data = train_data,
  ntree = 200,
  importance = TRUE
)

print(rf_model)
varImpPlot(rf_model)
rf_prob <- predict(rf_model, newdata = test_data, type = "prob")[, 2]
rf_pred <- predict(rf_model, newdata = test_data, type = "response")

rf_pred <- factor(rf_pred, levels = c(0, 1))
test_data$churn <- factor(test_data$churn, levels = c(0, 1))

confusionMatrix(rf_pred, test_data$churn, positive = "1")

roc_rf <- roc(response = test_data$churn, predictor = rf_prob)
auc(roc_rf)



#boxplot（Churn and tenure）
ggplot(ecommerce_dataset_model, aes(x = churn, y = tenure)) +
  geom_boxplot() +
  labs(
    title = "Tenure by Churn Status",
    x = "Churn",
    y = "Tenure"
  )

#boxplot（churn and cashback amount）
ggplot(ecommerce_dataset_model, aes(x = churn, y = cashback_amount)) +
  geom_boxplot() +
  labs(
    title = "Cashback Amount by Churn Status",
    x = "Churn",
    y = "Cashback Amount"
  )

    
    
#Missing Value
library(ggplot2)

missing_count <- colSums(is.na(ecommerce_dataset))

missing_df <- data.frame(
  Variable = names(missing_count),
  MissingCount = as.numeric(missing_count)
)

missing_df <- missing_df[missing_df$MissingCount > 0, ]
missing_df <- missing_df[order(missing_df$MissingCount, decreasing = TRUE), ]
missing_df$Variable <- factor(missing_df$Variable, levels = missing_df$Variable)

ggplot(missing_df, aes(x = Variable, y = MissingCount)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Missing Values Across Variables",
    x = "Variables",
    y = "Number of Missing Values"
  ) +
  theme_minimal()
  
    

# Correlation Heatmap of Numerical Variables

# 1. 
install.packages("corrplot")
library(corrplot)

numeric_data <- ecommerce_dataset_model[sapply(ecommerce_dataset_model, is.numeric)]

if ("customer_id" %in% names(numeric_data)) {
  numeric_data$customer_id <- NULL
}

cor_matrix <- cor(numeric_data)

corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  diag = FALSE,
  tl.col = "black",
  tl.srt = 45,
  tl.cex = 0.8,
  cl.cex = 0.8,
  title = "Correlation Heatmap of Numerical Variables",
  mar = c(0, 0, 2, 0)
)


# Section 3
# ROC Curves
roc_logit
roc_rf
roc_tree

library(pROC)

plot(roc_logit, main = "ROC Curves for Model Comparison", lwd = 2)
plot(roc_tree, add = TRUE, lty = 2, lwd = 2)
plot(roc_rf, add = TRUE, lty = 3, lwd = 2)

legend(
  "bottomright",
  legend = c("Logistic Regression", "Decision Tree", "Random Forest"),
  lty = c(1, 2, 3),
  lwd = c(2, 2, 2),
  bty = "n"
)


# confusion matrix
table(test_data$churn)
str(test_data$churn)


library(caret)

# Actual value
test_actual <- factor(test_data$churn, levels = c(0, 1))

# Logistic Regression
cm_logit <- confusionMatrix(logit_pred, test_actual)
cm_logit

# Decision Tree
cm_tree <- confusionMatrix(tree_pred, test_actual)
cm_tree

# Random Forest
cm_rf <- confusionMatrix(rf_pred, test_actual)
cm_rf


# 3-3
# Section 3: Random Forest Variable Importance Plot

library(randomForest)
library(ggplot2)

rf_imp <- importance(rf_model)

if ("MeanDecreaseGini" %in% colnames(rf_imp)) {
  importance_values <- rf_imp[, "MeanDecreaseGini"]
  y_label <- "Mean Decrease in Gini"
} else {
  importance_values <- rf_imp[, ncol(rf_imp)]
  y_label <- colnames(rf_imp)[ncol(rf_imp)]
}

rf_imp_df <- data.frame(
  Variable = rownames(rf_imp),
  Importance = as.numeric(importance_values)
)

rf_imp_df <- rf_imp_df[order(rf_imp_df$Importance, decreasing = TRUE), ]
rf_imp_df <- head(rf_imp_df, 10)
rf_imp_df$Variable <- factor(rf_imp_df$Variable, levels = rev(rf_imp_df$Variable))

ggplot(rf_imp_df, aes(x = Variable, y = Importance)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Top 10 Variable Importance in the Random Forest Model",
    x = "Variables",
    y = y_label
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    axis.text.y = element_text(size = 11),
    axis.text.x = element_text(size = 10),
    axis.title = element_text(size = 12)
  )



write.csv(ecommerce_dataset_model, "ecommerce_dataset_cleaned.csv", row.names = FALSE)
getwd()
list.files()

