# ============================================================
# ВЕКТОРНЫЕ ПРЕДСТАВЛЕНИЯ ТЕКСТОВ — КОД К ГЛАВЕ
# https://locusclassicus.github.io/text_analysis/textvec.html
# Поиск по словам (tf-idf) и по векторам (EmbeddingGemma)
# в 100 английских романах 1840–1920 (ELTeC-eng).
# Эталон — дословные цитаты из Библии короля Якова.
# Пояснения — в главе учебника; здесь только код.
# ============================================================

# Установка (один раз):
# install.packages(c("tidyverse", "tidytext", "ragnar"))
# Ollama: https://ollama.com/download; модель — в терминале:
# ollama pull embeddinggemma

library(tidyverse)
library(tidytext)


# ------------------------------------------------------------
# 1. ДАННЫЕ
# ------------------------------------------------------------

# Скачать один раз (из корня проекта). eltec_chapters.rds — с прошлого урока.
# Как готовились файлы: helper_scripts/eltec-passages.R и eltec-bible.R
# base_url <- "https://github.com/locusclassicus/text_analysis/raw/refs/heads/main/data/"
# files <- c("eltec_passages.rds", "eltec_vectors_256.rds",
#            "bible.rds", "bible_quotes.rds")
# walk(files, \(file) download.file(str_c(base_url, file),
#                                   destfile = str_c("data/", file), mode = "wb"))

# Отрывки по 200 слов: одна строка — один отрывок.
passages <- read_rds("data/eltec_passages.rds")

passages

# Сведения о романах: label — фамилия автора и год.
novels <- read_rds("data/eltec_chapters.rds") |>
  distinct(id, label, title, year)


# ------------------------------------------------------------
# 2. ЭТАЛОН: ДОСЛОВНЫЕ ЦИТАТЫ
# ------------------------------------------------------------

# Библия по стихам: король Яков (kjv), Bible in Basic English (bbe),
# Синодальный перевод (synodal).
bible <- read_rds("data/bible.rds")

bible |>
  filter(ref == "Mark 10:25") |>
  select(kjv, bbe, synodal) |>
  pivot_longer(everything(), names_to = "translation", values_to = "text")

# Цепочки из шести слов, общие для Библии и одного романа.
bible_ngrams <- bible |>
  select(ref, kjv) |>
  unnest_tokens(ngram, kjv, token = "ngrams", n = 6)

read_rds("data/eltec_chapters.rds") |>
  filter(id == "ENG18531_Yonge") |>
  unnest_tokens(ngram, text, token = "ngrams", n = 6) |>
  semi_join(bible_ngrams, by = "ngram") |>
  count(ngram, sort = TRUE)

# Цитаты не короче 10 слов во всех романах (посчитаны заранее):
# стих, роман и номер отрывка, где стоит цитата.
bible_quotes <- read_rds("data/bible_quotes.rds")

bible_quotes |>
  summarise(quotes = n(), novels = n_distinct(id), verses = n_distinct(ref))

bible_quotes |>
  mutate(book = str_remove(ref, " \\d+:\\d+$")) |>
  count(book, sort = TRUE)


# ------------------------------------------------------------
# 3. ПОИСК ПО СЛОВАМ: ВЕКТОРЫ TF-IDF
# ------------------------------------------------------------

# Вектор отрывка: измерения — слова, значения — tf-idf.
# Храним только ненулевые значения: «отрывок — слово — значение».
# Около минуты.
tfidf_space <- passages |>
  select(passage_id, text) |>
  unnest_tokens(word, text) |>
  count(passage_id, word) |>
  bind_tf_idf(word, passage_id, n)

# idf каждого слова понадобится для запросов.
idf <- tfidf_space |>
  distinct(word, idf)

# Делим каждый вектор на его длину: тогда косинус — просто сумма произведений.
tfidf_space <- tfidf_space |>
  mutate(value = tf_idf / sqrt(sum(tf_idf^2)), .by = passage_id) |>
  select(passage_id, word, value)

# Вектор запроса: частота слова в запросе * idf в корпусе, длина 1.
embed_tfidf <- function(query) {
  tibble(text = query) |>
    unnest_tokens(word, text) |>
    count(word) |>
    inner_join(idf, by = "word") |>
    mutate(value = n / sum(n) * idf,
           value = value / sqrt(sum(value^2))) |>
    select(word, value)
}

# Косинус: перемножаем значения общих слов и складываем.
search_words <- function(query, n = 10) {
  tfidf_space |>
    inner_join(embed_tfidf(query), by = "word", suffix = c("", "_query")) |>
    summarise(score = sum(value * value_query), .by = passage_id) |>
    slice_max(score, n = n, with_ties = FALSE)
}

# Роман, начало отрывка и отметка: есть ли в отрывке цитата из эталона.
show_results <- function(results, width = 80) {
  results |>
    left_join(passages, by = "passage_id") |>
    left_join(novels, by = "id") |>
    mutate(quote = passage_id %in% bible_quotes$passage_id,
           text = str_trunc(text, width)) |>
    select(label, score, quote, text)
}

camel <- bible |>
  filter(ref == "Mark 10:25")

search_words(camel$kjv) |>
  show_results()


# ------------------------------------------------------------
# 4. ПОИСК ПО ВЕКТОРАМ: EMBEDDINGGEMMA
# ------------------------------------------------------------

# Проверка: Ollama запущена, модель скачана. Должно быть 1 768.
test_vector <- ragnar::embed_ollama("test", model = "embeddinggemma")

dim(test_vector)
sqrt(sum(test_vector^2))          # длина всего вектора: 1
sqrt(sum(test_vector[1:256]^2))   # длина первых 256 чисел: меньше 1

# Векторы отрывков: строка — отрывок (в порядке passages),
# 256 первых чисел вектора EmbeddingGemma, длина строки — 1.
vectors <- read_rds("data/eltec_vectors_256.rds")
dim(vectors)

normalize_rows <- \(m) m / sqrt(rowSums(m^2))

# Векторы запросов: префикс запроса, первые 256 чисел,
# и снова длина 1 — чтобы сумма произведений оставалась косинусом.
embed_query <- function(query) {
  ragnar::embed_ollama(str_c("task: search result | query: ", query),
                       model = "embeddinggemma")[, 1:256, drop = FALSE] |>
    normalize_rows()
}

# Косинус = сумма произведений координат (все векторы длины 1);
# %*% считает его сразу для всех отрывков.
search_vectors <- function(query_vector, n = 10) {
  tibble(passage_id = passages$passage_id,
         score = as.vector(vectors %*% query_vector)) |>
    slice_max(score, n = n, with_ties = FALSE)
}

embed_query(camel$kjv)[1, ] |>
  search_vectors() |>
  show_results()


# ------------------------------------------------------------
# 5. ПРОВЕРКА ПО ЭТАЛОНУ
# ------------------------------------------------------------

# Синодальный перевод нумерует стихи иначе (особенно в Псалтыри),
# поэтому русские запросы — только для Нового Завета.
new_testament <- bible |>
  distinct(book) |>
  slice(which(book == "Matthew"):n()) |>
  pull(book)

# Каждая цитата — три запроса: ее стих в трех переводах.
queries <- bible_quotes |>
  left_join(bible, by = "ref") |>
  mutate(synodal = if_else(book %in% new_testament, synodal, NA)) |>
  pivot_longer(c(kjv, bbe, synodal), names_to = "translation", values_to = "query") |>
  filter(!is.na(query)) |>
  select(passage_id, ref, translation, query)

queries |>
  count(translation)

# Около минуты (векторы) и нескольких минут (поиск по словам).
query_vectors <- embed_query(queries$query)

# Попал ли отрывок с цитатой в первые 10 результатов?
checks <- queries |>
  mutate(
    by_words = map2_lgl(query, passage_id,
                        \(q, p) p %in% search_words(q)$passage_id),
    by_vectors = map2_lgl(seq_along(query), passage_id,
                          \(i, p) p %in% search_vectors(query_vectors[i, ])$passage_id)
  )

# Доля найденных цитат для каждого перевода.
recall <- checks |>
  summarise(by_words = mean(by_words), by_vectors = mean(by_vectors),
            .by = translation)

recall

# Запросы, по которым цитату нашли векторы, но не слова.
checks |>
  filter(by_vectors, !by_words) |>
  select(ref, translation, query)


# ------------------------------------------------------------
# 6. СВЕРХ ЭТАЛОНА: КНИГА РУФИ 1:16
# ------------------------------------------------------------

ruth <- bible |>
  filter(ref == "Ruth 1:16")

ruth$kjv

embed_query(ruth$kjv)[1, ] |>
  search_vectors(n = 5) |>
  show_results(width = 100)

# Пересказ стиха у Уильяма Морриса (1897), которого нет в эталоне.
passages |>
  filter(str_detect(text, "thy people should be my people")) |>
  pull(text) |>
  str_wrap(width = 90) |>
  cat()


# ------------------------------------------------------------
# 7. ПОИСК ПО ОПИСАНИЮ СЦЕНЫ
# ------------------------------------------------------------

embed_query("буря на море, корабль разбивается, люди тонут")[1, ] |>
  search_vectors() |>
  show_results(width = 120)


# ------------------------------------------------------------
# 8. МОТИВ ИЛИ РОМАН?
# ------------------------------------------------------------

# Какая доля из 10 ближайших соседей отрывка взята из того же романа?
same_novel_share <- function(neighbors, source_id) {
  neighbors |>
    left_join(select(passages, passage_id, id), by = "passage_id") |>
    summarise(share = mean(id == source_id)) |>
    pull(share)
}

quote_passages <- passages |>
  filter(passage_id %in% bible_quotes$passage_id)

# Первый сосед — сам отрывок, его отбрасываем.
neighbors_check <- quote_passages |>
  mutate(
    by_words = map2_dbl(text, id, \(t, novel) {
      search_words(t, n = 11) |>
        slice(-1) |>
        same_novel_share(novel)
    }),
    by_vectors = map2_dbl(passage_id, id, \(p, novel) {
      search_vectors(vectors[p, ], n = 11) |>
        slice(-1) |>
        same_novel_share(novel)
    })
  )

neighbors_share <- neighbors_check |>
  summarise(by_words = mean(by_words), by_vectors = mean(by_vectors))

neighbors_share


# ------------------------------------------------------------
# 9. СВОЯ ПОИСКОВАЯ БАЗА (ragnar + DuckDB)
# ------------------------------------------------------------

# Нужна версия ragnar не ниже 0.3.0 (в 0.2.x BM25 выдает результаты в обратном порядке).
library(ragnar)

# «Fern's Hollow» Хесбы Стреттон (1864) — отрывки по 50 слов.
chunk_size <- 50

# Для ragnar нужны столбцы origin (откуда отрывок), hash (отпечаток текста) и text.
fern_chunks <- read_rds("data/eltec_chapters.rds") |>
  filter(id == "ENG18641_Stretton") |>
  select(chapter, text) |>
  unnest_tokens(token, text, token = "regex", pattern = "\\s+", to_lower = FALSE) |>
  mutate(part = (row_number() - 1) %/% chunk_size, .by = chapter) |>
  summarise(text = str_c(token, collapse = " "), .by = c(chapter, part)) |>
  mutate(origin = str_c("chapter ", chapter, ", part ", part),
         hash = map_chr(text, rlang::hash)) |>
  select(origin, hash, text)

# Функцию для векторов ragnar сохраняет вместе с базой: все вызовы — с ::.
embed_document <- \(x) ragnar::embed_ollama(
  stringr::str_c("title: none | text: ", x), model = "embeddinggemma")

# База — файл DuckDB. Чтобы вернуться к ней позже, укажите свою папку
# и откройте базу командой ragnar_store_connect().
store <- ragnar_store_create(
  file.path(tempdir(), "fern_hollow.duckdb"),
  embed = embed_document,
  version = 1,
  overwrite = TRUE
)

# Меньше минуты: модель считает векторы отрывков.
ragnar_store_insert(store, fern_chunks)
ragnar_store_build_index(store)

enemies <- bible |>
  filter(ref == "Matthew 5:44")

# Полный вектор запроса (768 чисел) с префиксом запроса.
embed_query_full <- \(x) ragnar::embed_ollama(
  str_c("task: search result | query: ", x), model = "embeddinggemma")[1, ]

show_chunks <- \(results) results |>
  mutate(text = str_trunc(text, 100)) |>
  select(any_of(c("origin", "metric_name", "metric_value", "text")))

# По словам (BM25): английский и русский запрос.
ragnar_retrieve_bm25(store, enemies$kjv, top_k = 3) |>
  show_chunks()

ragnar_retrieve_bm25(store, enemies$synodal, top_k = 3) |>
  show_chunks()

# По векторам: русский запрос.
# Попробуйте chunk_size <- 200: найдется ли дословная цитата из главы 4?
ragnar_retrieve_vss(store, enemies$synodal,
                    query_vector = embed_query_full(enemies$synodal),
                    top_k = 5) |>
  show_chunks()

# Оба поиска сразу.
ragnar_retrieve(store, enemies$kjv, top_k = 3) |>
  show_chunks()
