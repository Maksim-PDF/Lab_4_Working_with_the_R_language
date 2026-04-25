# Задача 1
N <- 20  # количество записей

# 1. Создаём пустой фрейм данных
df <- data.frame(
  Nrow = 1:N,
  Name = character(N),
  BirthYear = integer(N),
  EmployYear = integer(N),
  Salary = numeric(N),
  stringsAsFactors = FALSE
)

# 2. Заполняем поля
# Произвольные имена (повторяем 20 разных имён)
names_list <- c("Иван", "Петр", "Маским", "Мария", "Анна", "Елена", "Дмитрий", 
                "Ольга", "Сергей", "Татьяна", "Алексей", "Наталья", "Владимир", 
                "Ирина", "Михаил", "Екатерина", "Андрей", "Юлия", "Николай", "Ксения")
df$Name <- names_list[1:N]  # берём первые N имён

# Год рождения – случайное целое от 1960 до 1985
df$BirthYear <- sample(1960:1985, N, replace = TRUE)

# Год приёма – случайное целое от (BirthYear+18) до 2006
for (i in 1:N) {
  low <- df$BirthYear[i] + 18
  high <- 2006
  df$EmployYear[i] <- sample(low:high, 1)
}

# 3. Зарплата по формулам
for (i in 1:N) {
  if (df$BirthYear[i] < 1975) {
    # младше 1975 года рождения (ln)
    df$Salary[i] <- (log(2007 - df$EmployYear[i]) + 1) * 8000
  } else {
    # остальные (log2)
    df$Salary[i] <- (log2(2007 - df$EmployYear[i]) + 1) * 8000
  }
}

# 4. Подсчёт сотрудников с зарплатой > 15000
count_high_salary <- sum(df$Salary > 15000)
cat("Количество сотрудников с зарплатой больше 15000:", count_high_salary, "\n")

# 5. Добавляем поле суммарного подоходного налога (13%) за все годы работы
df$TotalTax <- numeric(N)  # создаём столбец

for (i in 1:N) {
  # Годы работы сотрудника (от приёма до 2006 включительно)
  years_worked <- df$EmployYear[i]:2006
  total_tax <- 0
  for (y in years_worked) {
    # Зарплата за конкретный год y (аналогично формулам Salary)
    if (df$BirthYear[i] < 1975) {
      salary_y <- (log(2007 - y) + 1) * 8000
    } else {
      salary_y <- (log2(2007 - y) + 1) * 8000
    }
    total_tax <- total_tax + 0.13 * salary_y  # налог 13% за год
  }
  df$TotalTax[i] <- total_tax
}

# Вывод готовой таблицы
print(df)