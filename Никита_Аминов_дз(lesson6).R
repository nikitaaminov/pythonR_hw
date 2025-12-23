# Анализ данных пациентов

# Загрузка необходимых библиотек
library(readxl)
library(dplyr)
library(ggplot2)

# 1. Чтение данных
patients_copy <- read_excel("patients_copy.xlsx")

# 2. Определение типов данных в столбцах Возраст и глюкоза
cat("Тип данных в столбце Возраст:", class(patients_copy$Возраст), "\n")
cat("Тип данных в столбце глюкоза:", class(patients_copy$глюкоза), "\n\n")

# 3. Преобразование переменной Пол в фактор
patients_copy$Пол <- factor(patients_copy$Пол, levels = c("м", "ж"), ordered = TRUE)
cat("Уровни фактора 'Пол':", levels(patients_copy$Пол), "\n\n")

# 4. Создание переменной возраст_группа_2
patients_copy$возраст_группа_2 <- ifelse(patients_copy$Возраст <= 60, "Молодые", "Старшие")
cat("Создана переменная возраст_группа_2\n")

# 5. Вывод данных для пациентов старше 75 лет
cat("Пациенты старше 75 лет:\n")
patients_starshe_75 <- patients_copy %>% filter(Возраст > 75)
print(patients_starshe_75)
cat("\n")

# 6. Общее представление о переменных лейкоциты и глюкоза
cat("Первые 6 строк лейкоциты и глюкоза:\n")
print(head(patients_copy[c("лейкоциты", "глюкоза")]))
cat("\nСводка по лейкоциты и глюкоза:\n")
print(summary(patients_copy[c("лейкоциты", "глюкоза")]))
cat("\n")

# 7. Вычисление среднего уровня глюкозы для мужчин и женщин
cat("Средний уровень глюкозы для мужчин и женщин:\n")
glucose_by_gender <- patients_copy %>%
  group_by(Пол) %>%
  summarise(Средняя_глюкоза = mean(глюкоза, na.rm = TRUE))
print(glucose_by_gender)
cat("\n")

# 8. Среднее значение лейкоцитов по полу и возрастным группам
cat("Среднее значение лейкоцитов по полу и возрастным группам:\n")
leukocytes_by_group <- patients_copy %>%
  group_by(возраст_группа_2, Пол) %>%
  summarise(Средние_лейкоциты = mean(лейкоциты, na.rm = TRUE))
print(leukocytes_by_group)
cat("\n")

# 9. Несколько статистик для глюкозы по группам Пол
cat("Статистики глюкоза по группам Пол:\n")
glucose_stats <- patients_copy %>%
  group_by(Пол) %>%
  summarise(
    Среднее = mean(глюкоза, na.rm = TRUE),
    Стандартное_отклонение = sd(глюкоза, na.rm = TRUE),
    Количество = n()
  )
print(glucose_stats)
cat("\n")

# 10. Боксплоты распределения глюкозы по полу
ggplot(patients_copy, aes(x = Пол, y = глюкоза)) +
  geom_boxplot() +
  labs(title = "Распределение уровня глюкозы у мужчин и женщин",
       x = "Пол", y = "Уровень глюкозы") +
  theme_minimal()

# 11. T-тест для сравнения средних уровней лейкоцитов
cat("T-тест: сравнение средних уровней лейкоцитов между мужчинами и женщинами\n")
leukocytes_male <- patients_copy$лейкоциты[patients_copy$Пол == "м"]
leukocytes_female <- patients_copy$лейкоциты[patients_copy$Пол == "ж"]
t_test_result <- t.test(leukocytes_male, leukocytes_female)
print(t_test_result)
cat("\n")

# 12. Симуляция пропусков в данных
patients_task <- patients_copy
patients_task$глюкоза[c(3, 15, 45)] <- NA
cat("Создана копия patients_task с пропусками в глюкоза\n")

# 13. Подсчет общего количества пропущенных значений
cat("Общее количество пропущенных значений в patients_task:\n")
total_na <- sum(is.na(patients_task))
print(total_na)
cat("\n")

# 14. Поиск строк с пропущенными значениями глюкоза
cat("Номера строк с пропущенными значениями глюкоза:\n")
na_glucose_rows <- which(is.na(patients_task$глюкоза))
print(na_glucose_rows)
cat("\n")

# 15. Создание датафрейма без пропусков
patients_no_na <- na.omit(patients_task)
cat("Размерность исходного датафрейма:", dim(patients_task), "\n")
cat("Размерность датафрейма без NA:", dim(patients_no_na), "\n\n")

# 16. Замена пропусков в глюкоза на медиану
glucose_median <- median(patients_task$глюкоза, na.rm = TRUE)
patients_task$глюкоза[is.na(patients_task$глюкоза)] <- glucose_median
cat("Пропуски в глюкоза заменены на медиану:", glucose_median, "\n\n")

# 17. Сравнение средних лейкоцитов по полу в двух датафреймах
cat("Средние лейкоциты по полу в patients_task (с NA):\n")
leukocytes_task <- patients_task %>%
  group_by(Пол) %>%
  summarise(Средние_лейкоциты = mean(лейкоциты, na.rm = TRUE))
print(leukocytes_task)

cat("\nСредние лейкоциты по полу в patients_no_na (без NA):\n")
leukocytes_no_na <- patients_no_na %>%
  group_by(Пол) %>%
  summarise(Средние_лейкоциты = mean(лейкоциты, na.rm = TRUE))
print(leukocytes_no_na)
cat("\n")

# 18. Расчет среднего и стандартного отклонения гемоглобина по возрастным группам
final_result <- patients_copy %>%
  group_by(возраст_группа_2) %>%
  summarise(
    Средний_гемоглобин = mean(гемоглобин, na.rm = TRUE),
    Стандартное_отклонение = sd(гемоглобин, na.rm = TRUE)
  )
cat("Среднее и стандартное отклонение гемоглобина по возрастным группам:\n")
print(final_result)
cat("\n")

# 19. Сохранение результатов в CSV файл
write.csv(final_result, "анализ_гемоглобина.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("Результаты сохранены в файл 'анализ_гемоглобина.csv'\n")

# 20. Итоговая информация
cat("\n=== АНАЛИЗ ЗАВЕРШЕН ===\n")
cat("Обработано пациентов:", nrow(patients_copy), "\n")
cat("Созданы файлы: анализ_гемоглобина.csv\n")
