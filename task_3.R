my_hist <- function(x, k = length(x) / 10) {
  
  xmin <- min(x)
  xmax <- max(x)
  
  # 2. Ширина каждого интервала
  width <- (xmax - xmin) / k
  
  breaks <- seq(xmin, xmax, by = width) # 3. Границы интервалов
  
  # 4. Подсчитываем количество элементов в каждом интервале
  counts <- numeric(k)
  for (i in 1:k) {
    # Исключаем правую, кроме последнего
    left <- breaks[i]
    right <- breaks[i+1]
    if (i == k) {
      # В последний интервал включаем правую границу
      counts[i] <- sum(x >= left & x <= right)
    } else {
      counts[i] <- sum(x >= left & x < right)
    }
  }
  
  # 5. Относительная частота (плотность)
  relative_freq <- counts / length(x)
  
  # 6. Середины интервалов
  midpoints <- (breaks[1:k] + breaks[2:(k + 1)]) / 2
  
  plot(midpoints, relative_freq,
       type = "h",
       lwd = 2,
       col = "blue",
       xlab = "Середина интервала",
       ylab = "Относительная частота",
       main = "Гистограмма относительных частот")
  points(midpoints, relative_freq, col = "red", pch = 16, cex = 0.6)
  
  # Возвращаем таблицу с результатами
  result <- data.frame( 
    Интервал = paste0("[", round(breaks[1:k], 2), ";", round(breaks[2:(k+1)], 2), "]"),
    Середина = round(midpoints, 2),
    Частота = counts,
    Относительная_частота = round(relative_freq, 4)
  )
  return(result)
}

# Эксперимент
set.seed(123)
x_exp <- rexp(5000, rate = 1)

result_table <- my_hist(x_exp, k = 500)

head(result_table)
print(head(result_table))