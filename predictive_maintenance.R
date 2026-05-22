library(tidyverse)
library(corrplot)
library(ggplot2)
library(dplyr)

# Загрузка данных
df <- read.csv("/home/pavel/Downloads/predictive_maintenance.csv")

# Первичный осмотр
glimpse(df)
summary(df)
colSums(is.na(df))  # проверка пропусков
sum(duplicated(df)) # проверка дубликатов

# Предобработка
df_clean <- df %>%
  select(-c(UDI, Product.ID)) %>%
  rename(
    Air_temp = Air.temperature..K.,
    Process_temp = Process.temperature..K.,
    Rot_speed = Rotational.speed..rpm.,
    Torque = Torque..Nm.,
    Tool_wear = Tool.wear..min.,
    Failure_type = Failure.Type,
    Target = Target
  ) %>%
  mutate(
    Temp_diff = Process_temp - Air_temp,
    Power = Rot_speed * Torque,
    Type = as.factor(Type),
    Target = as.factor(Target)
  )

# Проверка результата
glimpse(df_clean)

# Описательная статистика
summary(df_clean)

# Статистика по целевой переменной
table(df_clean$Target)
prop.table(table(df_clean$Target))

# Статистика по типам отказов
table(df_clean$Failure_type)

# Гистограмма износа инструмента
p1 <- ggplot(df_clean, aes(x = Tool_wear, fill = Target)) +
  geom_histogram(alpha = 0.7, bins = 30, position = "identity") +
  scale_fill_manual(values = c("steelblue", "red"), 
                    labels = c("Исправно", "Отказ")) +
  labs(title = "Рисунок 2.1 - Распределение износа инструмента",
       x = "Износ инструмента (мин)", y = "Количество") +
  theme_minimal()
print(p1)
ggsave("figure_2.1_tool_wear_distribution.png", p1, width = 8, height = 6)

# Boxplot мощности
p2 <- ggplot(df_clean, aes(x = Target, y = Power, fill = Target)) +
  geom_boxplot() +
  scale_fill_manual(values = c("steelblue", "red")) +
  labs(title = "Рисунок 2.2 - Распределение мощности при отказах",
       x = "Состояние оборудования", y = "Мощность (об/мин × Нм)") +
  theme_minimal()
print(p2)
ggsave("figure_2.2_power_boxplot.png", p2, width = 8, height = 6)

# Доля отказов по типам оборудования
p3 <- ggplot(df_clean, aes(x = Type, fill = Target)) +
  geom_bar(position = "fill") +
  scale_fill_manual(values = c("steelblue", "red"), 
                    labels = c("Исправно", "Отказ")) +
  labs(title = "Рисунок 2.3 - Доля отказов по типам оборудования",
       y = "Доля", x = "Тип оборудования") +
  theme_minimal() +
  coord_flip()
print(p3)
ggsave("figure_2.3_failures_by_type.png", p3, width = 6, height = 4)

# Матрица корреляций
numeric_cols <- df_clean %>% 
  select(where(is.numeric)) %>%
  select(-c(Temp_diff, Power))  # убираем производные для чистоты

cor_matrix <- cor(numeric_cols)

png("figure_2.4_correlation_matrix.png", width = 800, height = 800)
corrplot(cor_matrix, method = "color", type = "upper", 
         tl.cex = 0.8, tl.col = "black",
         title = "Рисунок 2.4 - Корреляционная матрица признаков",
         mar = c(0,0,2,0))
dev.off()

# Диаграмма рассеяния: скорость vs момент
p5 <- ggplot(df_clean, aes(x = Rot_speed, y = Torque, color = Target)) +
  geom_point(alpha = 0.5, size = 1) +
  scale_color_manual(values = c("steelblue", "red"), 
                     labels = c("Исправно", "Отказ")) +
  labs(title = "Рисунок 2.5 - Зависимость скорости от крутящего момента",
       x = "Скорость вращения (об/мин)", 
       y = "Крутящий момент (Нм)") +
  theme_minimal()
print(p5)
ggsave("figure_2.5_speed_vs_torque.png", p5, width = 10, height = 6)

# Дополнительная визуализация для выявления аномалий
# Boxplot скорости вращения по типам отказов
p6 <- ggplot(df_clean %>% filter(Target == 1), 
             aes(x = Failure_type, y = Rot_speed, fill = Failure_type)) +
  geom_boxplot() +
  labs(title = "Распределение скорости вращения по типам отказов",
       x = "Тип отказа", y = "Скорость вращения (об/мин)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p6)
ggsave("figure_2.6_speed_by_failure_type.png", p6, width = 10, height = 6)

# Сохранение обработанных данных для дальнейшего использования
saveRDS(df_clean, "df_clean.rds")
write.csv(df_clean, "df_clean.csv", row.names = FALSE)