# Задаем параметры
N <- 1000
mu <- 1          # математическое ожидание
sigma <- 0.3     # стандартное отклонение

set.seed(123)

# Функция для генерации одного нормального значения
generate_normal <- function(mu, sigma) {
  # Сумма 12 равномерных на [0,1] дает стандартное нормальное приближение
  u <- runif(12)
  z <- sum(u) - 6
  return(mu + sigma * z)
}

# Создаем вектор длины N
x <- numeric(N)
for (i in 1:N) {
  x[i] <- generate_normal(mu, sigma)
}

# 1. Считаем статистическое мат.ожидание (среднее арифметическое)
stat_mean <- sum(x) / N
cat("Статистическое мат.ожидание:", stat_mean, "\n")

# 2. Считаем стандартную ошибку (sqrt(дисперсия/N))
variance <- sum((x - stat_mean)^2) / (N - 1)  # Считаем дисперсию. Делим на N-1 для несмещенной оценки
std_error <- sqrt(variance / N) # Считаем стандартную ошибку
cat("Стандартная ошибка среднего:", std_error, "\n")

# Выводим рез.
cat("\nРезультат:\n")
cat("Дисперсия", variance, "\n")
cat("Среднее:", stat_mean, "\n")
cat("Станд.ошибка:", std_error, "\n")

# Сортируем вектор
x_sorted <- sort(x)

# Функция для вычисления квантиля
quantile_custom <- function(data, p) {
  n <- length(data)
  position <- p * (n - 1) + 1
  index <- floor(position)
  if (index >= n) {
    return(data[n])
  } else if (index < 1) {
    return(data[1])
  } else {
    frac <- position - index
    return(data[index] + frac * (data[index + 1] - data[index]))
  }
}

q95 <- quantile_custom(x_sorted, 0.95)
q99 <- quantile_custom(x_sorted, 0.99)

cat("\nКвантили:\n")
cat("0.95-квантиль:", q95, "\n")
cat("0.99-квантиль:", q99, "\n")


cat("\nИсследование при разных N:\n")

# Вектор с разными N
n_values <- c(1000, 2000, 4000, 8000)

# Сохраняем результаты
deviations <- numeric(length(n_values))

for (j in 1:length(n_values)) {
  n_current <- n_values[j]
  
  # Генерируем новый вектор для каждого N
  x_current <- numeric(n_current)
  for (i in 1:n_current) {
    x_current[i] <- generate_normal(mu, sigma)
  }

  # Считаем среднее
  current_mean <- sum(x_current) / n_current
  
  # Отклонение от истинного значения 1
  deviation <- abs(current_mean - mu)
  deviations[j] <- deviation
  
  cat("N =", n_current, 
      "| Среднее =", round(current_mean, 5),
      "| Отклонение =", round(deviation, 5), 
      "| Относит.ошибка =", round(deviation / mu * 100, 3), "%\n")
}