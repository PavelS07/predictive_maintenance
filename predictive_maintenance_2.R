library(corrplot)
library(randomForest)
library(ROSE)
library(caret)

# Загрузка обработанных данных
df_clean <- readRDS("/home/pavel/RStudio/df_clean.rds")

# Подготовка данных для моделирования
# Кодирование категориальных переменных
df_model <- df_clean %>%
  mutate(
    Type_L = ifelse(Type == "L", 1, 0),
    Type_M = ifelse(Type == "M", 1, 0),
    Type_H = ifelse(Type == "H", 1, 0)
  ) %>%
  select(-c(Type, Failure_type))

# КРИТЕРИЙ ХИ-КВАДРАТ
# Таблица сопряженности
contingency_table <- table(df_clean$Type, df_clean$Target)
print(contingency_table)

# тест
chisq_test <- chisq.test(contingency_table)
print(paste("Хи-квадрат =", round(chisq_test$statistic, 2)))
print(paste("p-value =", format(chisq_test$p.value, scientific = TRUE)))

# U-КРИТЕРИЙ МАННА–УИТНИ
# Для каждого количественного признака
variables <- c("Tool_wear", "Power", "Rot_speed", "Torque", "Temp_diff")

for (var in variables) {
  test_result <- wilcox.test(as.formula(paste(var, "~ Target")), data = df_clean)
  print(paste(var, ": U =", round(test_result$statistic, 0), 
              ", p-value =", format(test_result$p.value, scientific = TRUE)))
}

# ПОДГОТОВКА ДАННЫХ ДЛЯ МОДЕЛИРОВАНИЯ
set.seed(123)
train_index <- createDataPartition(df_model$Target, p = 0.8, list = FALSE)
train <- df_model[train_index, ]
test <- df_model[-train_index, ]

# Балансировка классов методом ROSE
balanced <- ROSE(Target ~ ., data = train, seed = 123)$data
table(balanced$Target)

# ЛОГИСТИЧЕСКАЯ РЕГРЕССИЯ
log_model <- glm(Target ~ . - Temp_diff - Power, 
                 data = balanced, 
                 family = binomial)

# Предсказания
pred_prob <- predict(log_model, newdata = test, type = "response")
pred_class <- ifelse(pred_prob > 0.5, "1", "0") %>% as.factor()

# Оценка
cm_log <- confusionMatrix(pred_class, test$Target, positive = "1")
print(cm_log)

# СЛУЧАЙНЫЙ ЛЕС
rf_model <- randomForest(Target ~ . - Temp_diff - Power, 
                         data = balanced,
                         ntree = 100,
                         mtry = 3,
                         importance = TRUE)

# Предсказания
rf_pred <- predict(rf_model, newdata = test)

# Оценка
cm_rf <- confusionMatrix(rf_pred, test$Target, positive = "1")
print(cm_rf)

# ВАЖНОСТЬ ПРИЗНАКОВ
importance_df <- as.data.frame(importance(rf_model))
importance_df$Feature <- rownames(importance_df)
importance_df <- importance_df[order(-importance_df$MeanDecreaseGini), ]
print(importance_df)

# Визуализация важности признаков
barplot(importance_df$MeanDecreaseGini[1:7], 
        names.arg = importance_df$Feature[1:7],
        col = "steelblue",
        main = "Важность признаков (Random Forest)",
        xlab = "Признаки", ylab = "Mean Decrease Gini",
        las = 2)

# КРОСС-ВАЛИДАЦИЯ (5-кратная)
ctrl <- trainControl(method = "cv", number = 5, classProbs = TRUE)
rf_cv <- train(Target ~ . - Temp_diff - Power, 
               data = balanced,
               method = "rf",
               trControl = ctrl,
               ntree = 100)
print(rf_cv)

# Сохранение модели
saveRDS(rf_model, "rf_model.rds")