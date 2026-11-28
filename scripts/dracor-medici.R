# ============================================================
# АНАЛИЗ СЕТЕЙ — ДОПОЛНИТЕЛЬНЫЙ ПРИМЕР: МЕДИЧИ
# https://locusclassicus.github.io/text_analysis/dracor.html
# Пояснения — в главе учебника; здесь только код.
# ============================================================

# install.packages(c("ergm", "igraph", "dplyr"))
library(ergm)
library(igraph)
library(dplyr)

# ------------------------------------------------------------
# 1. БРАЧНАЯ СЕТЬ ФЛОРЕНТИЙСКИХ РОДОВ
# ------------------------------------------------------------

data("florentine", package = "ergm")

# Брачная сеть 16 родов, включая Пуччи
A <- as.matrix(flomarriage, matrix.type = "adjacency")
g <- graph_from_adjacency_matrix(A, mode = "undirected", diag = FALSE)
g

# ------------------------------------------------------------
# 2. ЦЕНТРАЛЬНОСТЬ ПО ПОСРЕДНИЧЕСТВУ
# ------------------------------------------------------------

# Центральность каждого рода: исходная и нормированная.
b <- betweenness(g, normalized = FALSE)
b

b_norm <- betweenness(g, normalized = TRUE)
b_norm

result <- tibble(
  family = names(b),
  raw = unname(b),
  normalized = unname(b_norm)
)
result |>
  arrange(-normalized)

# ------------------------------------------------------------
# 3. ЦЕНТРАЛИЗАЦИЯ ПО БЛИЗОСТИ
# ------------------------------------------------------------

# Размеры связных компонент.
components(g)$csize

# Для централизации по близости берём крупнейшую связную компоненту.
g_main <- largest_component(g)
centr_clo(g_main)$centralization
