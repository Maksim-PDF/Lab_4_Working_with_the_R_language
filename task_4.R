least_squares <- function(x, y) {
  if (length(x) != length(y)) {
    stop("Векторы x и y должны иметь одинаковую длину")
  }
  
  n <- length(x)
  
  # Средние значения
  mean_x <- sum(x) / n
  mean_y <- sum(y) / n
  
  # числитель и знаменатель для b
  numerator <- 0
  denominator <- 0
  for (i in 1:n) {
    numerator <- numerator + (x[i] - mean_x) * (y[i] - mean_y)
    denominator <- denominator + (x[i] - mean_x)^2
  }
  
  # Коэффициент наклона b и свободный член a
  b <- numerator / denominator
  a <- mean_y - b * mean_x
  
  # результат в виде списка
  return(list(a = a, b = b))
}

# Функция для предсказания по модели
predict_ls <- function(x, coefs) {
  return(coefs$a + coefs$b * x)
}

# Функция для расчёта R-squared (коэффициент детерминации)
r_squared <- function(y_true, y_pred) {
  mean_y <- mean(y_true)
  ss_res <- sum((y_true - y_pred)^2)          # остаточная сумма квадратов
  ss_tot <- sum((y_true - mean_y)^2)          # общая сумма квадратов
  return(1 - ss_res / ss_tot)
}

# Тестирование
set.seed(123)
x_test <- seq(0, 10, length.out = 50)
y_true <- 2 + 1.5 * x_test
y_test <- y_true + rnorm(50, mean = 0, sd = 1)

# Обучаем модель МНК
model <- least_squares(x_test, y_test)
cat("Полученные коэффициенты:\n")
cat("a (свободный член) =", model$a, "\n")
cat("b (наклон) =", model$b, "\n")

# Предсказания по модели
y_pred <- predict_ls(x_test, model)

# Оценка качества
rsq <- r_squared(y_test, y_pred)
cat("R-squared =", round(rsq, 4), "\n")


plot(x_test, y_test, 
     col = "blue", 
     pch = 16, 
     xlab = "x", 
     ylab = "y",
     main = "Метод наименьших квадратов: регрессия на данных")

# линия регрессии (красная)
lines(x_test, y_pred, 
      col = "red", 
      lwd = 2) 

# Легенда
legend("topleft", 
       legend = c("Исходные данные", "Линия регрессии МНК"),
       col = c("blue", "red"),
       pch = c(16, NA),
       lty = c(NA, 1),
       lwd = c(NA, 2))