# Скрипт для генерации графиков для лабораторной работы 4

# Установка рабочей директории
setwd("lab4")

# Установка необходимых пакетов
if (!require("moments")) install.packages("moments")
if (!require("goftest")) install.packages("goftest")

library(moments)
library(goftest)

# Генерация данных
set.seed(42)
n <- 200
lambda <- 1.5
sample_data <- rexp(n, rate = lambda)

# 1. Boxplot
png("boxplot.png", width = 800, height = 600, res = 100)
boxplot(sample_data, main = "Boxplot выборки",
        ylab = "Значения", col = "lightblue", border = "darkblue")
dev.off()

# 2. Эмпирическая функция распределения
png("ecdf.png", width = 800, height = 600, res = 100)
plot(ecdf(sample_data), main = "Эмпирическая функция распределения",
     xlab = "x", ylab = "F(x)", col = "blue", lwd = 2)

x_theor <- seq(0, max(sample_data), length.out = 1000)
F_theor <- 1 - exp(-lambda * x_theor)
lines(x_theor, F_theor, col = "red", lwd = 2, lty = 2)

legend("bottomright", legend = c("Эмпирическая", "Теоретическая"),
       col = c("blue", "red"), lty = c(1, 2), lwd = 2)
dev.off()

# 3. Гистограмма с теоретической плотностью
png("histogram.png", width = 800, height = 600, res = 100)
hist(sample_data, breaks = 30, freq = FALSE,
     main = "Гистограмма выборки с теоретической плотностью",
     xlab = "x", ylab = "Плотность", col = "lightblue", border = "darkblue")

x_dens <- seq(0, max(sample_data), length.out = 1000)
y_dens <- dexp(x_dens, rate = lambda)
lines(x_dens, y_dens, col = "red", lwd = 2, lty = 1)

legend("topright", legend = c("Гистограмма", "Теоретическая плотность"),
       col = c("lightblue", "red"), lty = c(NA, 1),
       fill = c("lightblue", NA), border = c("darkblue", NA), lwd = 2)
dev.off()

# 4. Гистограмма p-values
set.seed(42)
n_samples <- 1000
sample_size <- 200
p_values <- numeric(n_samples)

for (i in 1:n_samples) {
  sample_i <- rexp(sample_size, rate = lambda)
  ks_test_i <- ks.test(sample_i, "pexp", rate = lambda)
  p_values[i] <- ks_test_i$p.value
}

png("p_values_hist.png", width = 800, height = 600, res = 100)
hist(p_values, breaks = 20, main = "Распределение p-values",
     xlab = "p-value", ylab = "Частота", col = "lightgreen", border = "darkgreen")
abline(v = 0.05, col = "red", lwd = 2, lty = 2)
legend("topright", legend = "Уровень значимости α = 0.05",
       col = "red", lty = 2, lwd = 2)
dev.off()

# Вычисление статистик для HTML
cat("Первые 10 значений:", head(sample_data, 10), "\n")
cat("Последние 20 значений:", tail(sample_data, 20), "\n")

# Выборочные статистики
sample_mean <- mean(sample_data)
sample_var <- var(sample_data)
sample_median <- median(sample_data)
sample_min <- min(sample_data)
sample_max <- max(sample_data)
sample_q25 <- quantile(sample_data, 0.25)
sample_q75 <- quantile(sample_data, 0.75)
sample_q95 <- quantile(sample_data, 0.95)
sample_skewness <- skewness(sample_data)
sample_kurtosis <- kurtosis(sample_data)

cat("Статистики вычислены\n")

# Тесты
ks_result <- ks.test(sample_data, "pexp", rate = lambda)
cat("KS test p-value:", ks_result$p.value, "\n")

ad_result <- ad.test(sample_data, "pexp", rate = lambda)
cat("AD test p-value:", ad_result$p.value, "\n")

# Хи-квадрат тест
breaks <- seq(0, max(sample_data), length.out = 10)
observed <- table(cut(sample_data, breaks = breaks, include.lowest = TRUE))
expected_probs <- diff(pexp(breaks, rate = lambda))
chisq_result <- chisq.test(observed, p = expected_probs)
cat("Chi-squared test p-value:", chisq_result$p.value, "\n")

# Монте-Карло
rejected_count <- sum(p_values < 0.05)
cat("Rejected count:", rejected_count, "out of", n_samples, "\n")

cat("Все графики и расчеты завершены!\n")
