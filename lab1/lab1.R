# Лабораторная работа 1 — вариант 5

# --- Настройки (заполните своими данными) ---
list_number <- 5
name <- "Danila"
surname <- "Eliseev"

len_name <- nchar(name, type = "chars")
len_surname <- nchar(surname, type = "chars")

cat("Список: ", list_number, " | Имя: ", name, " | Фамилия: ", surname, "\n", sep = "")

# --- Задание 1 ---
cat("\nЗадание 1:\n")

# Вектор v1: арифметическая прогрессия
v1 <- seq(from = list_number, to = 6.5, length.out = len_surname)

# Вектор v2: геометрическая прогрессия
b1 <- abs(13 - list_number) + 2
b_last <- 100
if (len_name > 1) {
  r <- (b_last / b1)^(1 / (len_name - 1))
  v2 <- b1 * r^(0:(len_name - 1))
} else {
  v2 <- b1
}

set.seed(123)
v3 <- sample(c(v1, v2), size = 3)

cat("v1:\n")
print(v1)
cat("v2:\n")
print(v2)
cat("v3:\n")
print(v3)

# --- Задание 2 (вариант 5) ---
cat("\nЗадание 2 (вариант 5):\n")

replace_russian <- function(s) {
  alf <- unlist(strsplit("абвгдеёжзийклмнопрстуфхцчшщъыьэюя", ""))
  n <- length(alf)
  letters <- unlist(strsplit(s, ""))

  replaced <- sapply(letters, function(ch) {
    pos <- match(ch, alf)
    if (is.na(pos)) return(ch)
    new_pos <- n - pos + 1
    alf[new_pos]
  })

  paste(replaced, collapse = "")
}

s <- "приветмир"
cat("Исходная строка: ", s, "\n", sep = "")
cat("Результат: ", replace_russian(s), "\n", sep = "")

# --- Задание 3 ---
cat("\nЗадание 3:\n")

n_month <- ((list_number - 1) %% 12) + 1
months_ordered <- rep(month.name, length.out = 24)
months_ordered <- months_ordered[n_month:(n_month + 12)]

m_values <- rep(v1, length.out = 13 * 13)

if (v3[1] > 10) {
  m <- matrix(m_values, nrow = 13, ncol = 13, byrow = TRUE)
} else {
  m <- matrix(m_values, nrow = 13, ncol = 13, byrow = FALSE)
}

colnames(m) <- months_ordered
rownames(m) <- months_ordered

mask <- !grepl("^[A-F]", colnames(m))
m1 <- m[mask, mask]

cat("Матрица m (13x13):\n")
print(m)

cat("\nМатрица m1 (без строк/столбцов A–F):\n")
print(m1)

cat("\nОпределитель m1:\n")
print(det(m1))

eig <- eigen(m1)
cat("\nСобственные значения:\n")
print(eig$values)

cat("\nСобственные векторы (первые 5x5):\n")
print(round(eig$vectors[1:5, 1:5], 3))

cat("\nДиагональные элементы m1:\n")
print(diag(m1))

m1_squared <- m1 %*% m1
cat("\nМатрица m1^2 (матричное произведение):\n")
print(m1_squared)

m2 <- m1^2
cat("\nМатрица m2 = (m1[i,j])^2:\n")
print(m2)

# --- Задание 4 ---
cat("\nЗадание 4:\n")

set.seed(42)
df4 <- data.frame(
  id = 1:10,
  score = sample(1:100, 10),
  name = c("Angular", "React", "Laravel", "Vue", "Django", "ASP", "Svelte", "Qwik", "Astro", "Solid"),
  passed = sample(c(TRUE, FALSE), 10, replace = TRUE),
  group = factor(sample(c("A", "B", "C"), 10, replace = TRUE))
)

print(df4)

target_factor <- "B"
threshold <- 50

selected_rows <- subset(df4, group == target_factor & score > threshold)
cat("Текстовые значения при factor = ", target_factor, " и score > ", threshold, ":\n", sep = "")
print(selected_rows$name)

# --- Задание 5 (вариант 5) ---
cat("\nЗадание 5 (вариант 5):\n")

set.seed(7)
n <- 12

df5 <- data.frame(
  x1 = runif(n, 1, 10),
  x2 = runif(n, 1, 10),
  x3 = runif(n, 1, 10)
)

# Без циклов / apply / пользовательских функций
row_min <- pmin(df5$x1, df5$x2, df5$x3)
term1 <- (df5$x1 <= row_min) * df5$x2
term2 <- (df5$x2 <= row_min) * df5$x3
term3 <- (df5$x3 <= row_min) * df5$x1

res_vectorized <- sum(term1 + term2 + term3)

# С циклами
res_loop <- 0
for (j in 1:3) {
  for (i in 1:n) {
    xj <- df5[i, j]
    if (xj <= df5$x1[i] && xj <= df5$x2[i] && xj <= df5$x3[i]) {
      next_col <- (j %% 3) + 1
      res_loop <- res_loop + df5[i, next_col]
    }
  }
}

cat("Результат без циклов: ", res_vectorized, "\n", sep = "")
cat("Результат с циклами: ", res_loop, "\n", sep = "")
cat("Совпали ли результаты? ", all.equal(res_vectorized, res_loop), "\n", sep = "")
