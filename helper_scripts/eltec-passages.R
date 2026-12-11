# ============================================================
# ELTeC-eng: ОТРЫВКИ И ИХ ВЕКТОРЫ (EmbeddingGemma) — ПОДГОТОВКА ДАННЫХ
# Для главы textvec.qmd и шпаргалки scripts/textvec.R.
#
# Результат:
#   data/eltec_passages.rds   — 62 тыс. отрывков по 200 слов (≈19 МБ);
#   data/eltec_vectors_256.rds — их векторы, 256 измерений (≈26 МБ);
#   data/eltec_vectors_768.rds — полные векторы, 768 измерений
#                                (только локально, в git не кладем).
#
# Запускать из корня репозитория. Нужны data/eltec_chapters.rds
# (helper_scripts/eltec.R) и запущенная Ollama с моделью:
#   ollama pull embeddinggemma
# На MacBook Air с процессором M расчет идет около полутора часов.
# Готовые порции векторов сохраняются в data/eltec_parts/: если расчет
# прервется, при повторном запуске он продолжится с места остановки.
# ============================================================

library(tidyverse)
library(tidytext)

eltec <- read_rds("data/eltec_chapters.rds")

# 1. Отрывки -------------------------------------------------
# Режем каждую главу на куски по 200 слов (разделитель — пробел,
# пунктуация и заглавные буквы сохраняются). Последний кусок главы
# обычно короче; совсем короткие хвосты (меньше 20 слов) отбрасываем.
passages <- eltec |>
  select(id, chapter, text) |>
  unnest_tokens(token, text, token = "regex", pattern = "\\s+", to_lower = FALSE) |>
  mutate(part = (row_number() - 1) %/% 200, .by = c(id, chapter)) |>
  summarise(text = str_c(token, collapse = " "), words = n(),
            .by = c(id, chapter, part)) |>
  filter(words >= 20) |>
  mutate(passage_id = row_number(), .before = 1)

nrow(passages)  # около 62 400

write_rds(passages, "data/eltec_passages.rds", compress = "xz")

# 2. Векторы -------------------------------------------------
# EmbeddingGemma ждет перед текстом документа префикс "title: none | text: ";
# у поисковых запросов будет другой префикс (см. главу).
embed_passages <- \(x) ragnar::embed_ollama(
  str_c("title: none | text: ", x), model = "embeddinggemma")

# Проверка связи с моделью: должно получиться 1 768.
embed_passages("test") |> dim()

# Считаем порциями по 1000 отрывков и сразу сохраняем каждую порцию.
dir.create("data/eltec_parts", showWarnings = FALSE)

portions <- passages |>
  mutate(portion = (passage_id - 1) %/% 1000) |>
  select(portion, text) |>
  nest(.by = portion)

walk2(portions$portion, portions$data, \(portion, data) {
  path <- sprintf("data/eltec_parts/part_%03d.rds", portion)
  if (file.exists(path)) return(invisible(NULL))  # уже посчитано
  vectors <- embed_passages(data$text)
  write_rds(vectors, path)
  message("Порция ", portion + 1, " из ", nrow(portions),
          " готова в ", format(Sys.time(), "%H:%M"))
})

# 3. Сборка и сохранение -------------------------------------
vectors <- list.files("data/eltec_parts", full.names = TRUE) |>
  sort() |>
  map(read_rds) |>
  reduce(rbind)

# Строк столько же, сколько отрывков, и в том же порядке.
stopifnot(nrow(vectors) == nrow(passages))

# Полные векторы — для себя.
write_rds(round(vectors, 5), "data/eltec_vectors_768.rds", compress = "xz")

# EmbeddingGemma обучена так, что первые 256 чисел вектора сами по себе —
# хороший, хотя и более грубый вектор (Matryoshka Representation Learning).
# Берем их и снова приводим к длине 1: так файл помещается в репозиторий.
normalize_rows <- \(m) m / sqrt(rowSums(m^2))

vectors_256 <- vectors[, 1:256] |>
  normalize_rows() |>
  round(4)

write_rds(vectors_256, "data/eltec_vectors_256.rds", compress = "xz")

file.size(c("data/eltec_passages.rds", "data/eltec_vectors_256.rds")) / 1e6

# Когда всё сохранено, папку data/eltec_parts/ можно удалить.
# Модель: embeddinggemma:latest, ID 85462619ee72 (ollama list).
