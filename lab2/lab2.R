# Лабораторная работа №2
### Вариант 5
#### Написать рекурсивную функцию для вычисления площади выпуклого многоугольника, 
#### используя функцию для вычисления площади треугольника.

# Установка необходимых пакетов
if (!require("Rcpp")) install.packages("Rcpp")
if (!require("tictoc")) install.packages("tictoc")

library(Rcpp)
library(tictoc)

# Функция для вычисления площади треугольника по координатам трех вершин
# Используем формулу: S = 0.5 * |(x1*(y2-y3) + x2*(y3-y1) + x3*(y1-y2))|
triangle_area <- function(x1, y1, x2, y2, x3, y3) {
  0.5 * abs(x1 * (y2 - y3) + x2 * (y3 - y1) + x3 * (y1 - y2))
}

# Рекурсивная функция для вычисления площади выпуклого многоугольника
# Многоугольник задается матрицей с двумя столбцами (x, y)
# Алгоритм: если 3 вершины - вычисляем площадь треугольника
#           если больше - берем первые 3 вершины, вычисляем площадь треугольника,
#           затем рекурсивно вычисляем площадь оставшегося многоугольника
polygon_area_R <- function(poly) {
  n <- nrow(poly)
  
  # Базовый случай: треугольник
  if (n == 3) {
    return(triangle_area(poly[1, 1], poly[1, 2],
                         poly[2, 1], poly[2, 2],
                         poly[3, 1], poly[3, 2]))
  }
  
  # Рекурсивный случай: вычисляем площадь треугольника из первых трех вершин
  # и добавляем площадь оставшегося многоугольника
  if (n > 3) {
    # Площадь треугольника из вершин 1, 2, 3
    tri_area <- triangle_area(poly[1, 1], poly[1, 2],
                              poly[2, 1], poly[2, 2],
                              poly[3, 1], poly[3, 2])
    
    # Рекурсивно вычисляем площадь многоугольника без второй вершины
    # (вершины 1, 3, 4, ..., n)
    remaining_poly <- rbind(poly[1, ], poly[3:n, ])
    remaining_area <- polygon_area_R(remaining_poly)
    
    return(tri_area + remaining_area)
  }
  
  # Если меньше 3 вершин, площадь равна 0
  return(0)
}

# Демонстрация работы функции на R
cat("\n--- Демонстрация работы функции на R ---\n")

# Простой квадрат (площадь должна быть 1)
square <- matrix(c(
  0, 0,
  1, 0,
  1, 1,
  0, 1
), ncol = 2, byrow = TRUE)

cat("Квадрат со стороной 1:\n")
print(square)
cat("Площадь (R):", polygon_area_R(square), "\n")
cat("Ожидаемая площадь: 1.0\n\n")

# Прямоугольный треугольник (площадь должна быть 0.5)
triangle <- matrix(c(
  0, 0,
  1, 0,
  0, 1
), ncol = 2, byrow = TRUE)

cat("Прямоугольный треугольник:\n")
print(triangle)
cat("Площадь (R):", polygon_area_R(triangle), "\n")
cat("Ожидаемая площадь: 0.5\n\n")

# Пятиугольник (пример)
pentagon <- matrix(c(
  0, 0,
  2, 0,
  3, 2,
  1, 3,
  -1, 2
), ncol = 2, byrow = TRUE)

cat("Пятиугольник:\n")
print(pentagon)
cat("Площадь (R):", polygon_area_R(pentagon), "\n\n")

# Реализация на C++ через Rcpp
Rcpp::cppFunction('
#include <Rcpp.h>
#include <cmath>
using namespace Rcpp;

// Функция для вычисления площади треугольника
double triangle_area_cpp(double x1, double y1, double x2, double y2, double x3, double y3) {
  return 0.5 * std::abs(x1 * (y2 - y3) + x2 * (y3 - y1) + x3 * (y1 - y2));
}

// Рекурсивная функция для вычисления площади многоугольника
double polygon_area_cpp_recursive(NumericMatrix poly, int start_idx, int end_idx) {
  int n = end_idx - start_idx + 1;
  
  // Базовый случай: треугольник
  if (n == 3) {
    return triangle_area_cpp(
      poly(start_idx, 0), poly(start_idx, 1),
      poly(start_idx + 1, 0), poly(start_idx + 1, 1),
      poly(end_idx, 0), poly(end_idx, 1)
    );
  }
  
  // Рекурсивный случай
  if (n > 3) {
    // Площадь треугольника из вершин start, start+1, start+2
    double tri_area = triangle_area_cpp(
      poly(start_idx, 0), poly(start_idx, 1),
      poly(start_idx + 1, 0), poly(start_idx + 1, 1),
      poly(start_idx + 2, 0), poly(start_idx + 2, 1)
    );
    
    // Рекурсивно вычисляем площадь многоугольника без второй вершины
    // (вершины start, start+2, start+3, ..., end)
    // Создаем новый массив без второй вершины
    NumericMatrix remaining_poly(n - 1, 2);
    remaining_poly(0, 0) = poly(start_idx, 0);
    remaining_poly(0, 1) = poly(start_idx, 1);
    for (int i = 2; i < n; i++) {
      remaining_poly(i - 1, 0) = poly(start_idx + i, 0);
      remaining_poly(i - 1, 1) = poly(start_idx + i, 1);
    }
    
    double remaining_area = polygon_area_cpp_recursive(remaining_poly, 0, n - 2);
    
    return tri_area + remaining_area;
  }
  
  return 0.0;
}

// [[Rcpp::export]]
double polygon_area_cpp(NumericMatrix poly) {
  int n = poly.nrow();
  if (n < 3) return 0.0;
  return polygon_area_cpp_recursive(poly, 0, n - 1);
}
')

# Демонстрация работы функции на C++
cat("\n--- Демонстрация работы функции на C++ ---\n")
cat("Квадрат со стороной 1:\n")
cat("Площадь (C++):", polygon_area_cpp(square), "\n")
cat("Ожидаемая площадь: 1.0\n\n")

cat("Прямоугольный треугольник:\n")
cat("Площадь (C++):", polygon_area_cpp(triangle), "\n")
cat("Ожидаемая площадь: 0.5\n\n")

cat("Пятиугольник:\n")
cat("Площадь (C++):", polygon_area_cpp(pentagon), "\n\n")

# Проверка совпадения результатов
cat("\n--- Проверка совпадения результатов ---\n")
test_polygons <- list(square, triangle, pentagon)
for (i in seq_along(test_polygons)) {
  area_r <- polygon_area_R(test_polygons[[i]])
  area_cpp <- polygon_area_cpp(test_polygons[[i]])
  cat("Многоугольник", i, "- R:", area_r, "C++:", area_cpp, 
      "Совпадают:", abs(area_r - area_cpp) < 1e-10, "\n")
}

# Сравнение производительности с помощью tictoc
cat("\n--- Сравнение производительности (tictoc) ---\n")

# Создаем большой многоугольник для тестирования
set.seed(42)
n_vertices <- 1000
large_poly <- matrix(c(
  runif(n_vertices, 0, 10),
  runif(n_vertices, 0, 10)
), ncol = 2)

# Упорядочиваем вершины по углу для выпуклого многоугольника
center <- colMeans(large_poly)
angles <- atan2(large_poly[, 2] - center[2], large_poly[, 1] - center[1])
large_poly <- large_poly[order(angles), ]

cat("Тестирование на многоугольнике с", n_vertices, "вершинами\n")

# R версия
tic("R версия")
result_r <- polygon_area_R(large_poly)
toc()

# C++ версия
tic("C++ версия")
result_cpp <- polygon_area_cpp(large_poly)
toc()

cat("\nРезультаты совпадают:", abs(result_r - result_cpp) < 1e-6, "\n")
cat("Площадь (R):", result_r, "\n")
cat("Площадь (C++):", result_cpp, "\n")

# Множественные запуски для более точного сравнения
cat("\n--- Множественные запуски для точного сравнения ---\n")
n_runs <- 100

tic("R версия (100 запусков)")
for (i in 1:n_runs) {
  result_r <- polygon_area_R(large_poly)
}
toc()

tic("C++ версия (100 запусков)")
for (i in 1:n_runs) {
  result_cpp <- polygon_area_cpp(large_poly)
}
toc()

