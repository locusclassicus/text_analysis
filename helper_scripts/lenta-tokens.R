# ============================================================
# НОВОСТИ LENTA.RU 2019: ТОКЕНЫ БЕЗ СТОП-СЛОВ — ПОДГОТОВКА ДАННЫХ
# Результат: data/news_tokens_pruned.Rdata (глава lda).
# Код перенесен из прежней версии главы embed (до декабря 2026).
# Запускать из корня репозитория; нужен data/news.Rdata (helper_scripts/lenta.R).
# ============================================================

library(tidyverse)
library(tidytext)
library(stopwords)

load("data/news.Rdata")

news_2019 <- news_2019 |>
  mutate(id = paste0("doc", row_number()))

# Список стоп-слов из четырех источников.
stopwords_ru <- c(
  stopwords("ru", source = "snowball"),
  stopwords("ru", source = "marimo"),
  stopwords("ru", source = "nltk"),
  stopwords("ru", source = "stopwords-iso")
)

stopwords_ru <- sort(unique(stopwords_ru))

# Слова без стоп-слов; это может занять несколько минут.
news_tokens <- news_2019 |>
  unnest_tokens(token, text) |>
  filter(!token %in% stopwords_ru)

# Убираем редкие слова (10 употреблений и меньше), цифры и латиницу.
news_tokens_pruned <- news_tokens |>
  add_count(token) |>
  filter(n > 10) |>
  select(-n) |>
  filter(str_detect(token, "[Ѐ-ӿ]")) |>
  filter(!str_detect(token, "\\d"))

save(news_tokens_pruned, file = "data/news_tokens_pruned.Rdata")
