# Скрипт для компиляции лабораторной работы 4 в HTML

# Установка рабочей директории
setwd("lab4")

# Установка необходимых пакетов (если не установлены)
if (!require("rmarkdown")) install.packages("rmarkdown")
if (!require("knitr")) install.packages("knitr")
if (!require("moments")) install.packages("moments")
if (!require("goftest")) install.packages("goftest")

# Компилируем RMarkdown в HTML
rmarkdown::render("lab4.Rmd", output_format = "html_document")

cat("Компиляция завершена!\n")
cat("HTML файл создан в директории lab4/\n")
