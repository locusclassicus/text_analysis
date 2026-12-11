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

bible_quotes

bible_quotes |>
  summarise(quotes = n(), novels = n_distinct(id), verses = n_distinct(ref))

# Самые цитируемые книги Библии.
bible_quotes |>
  mutate(book = str_remove(ref, " \\d+:\\d+$")) |>
  count(book, sort = TRUE) |>
  slice_head(n = 8)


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

# Нормируем векторы отрывков: делим каждое значение tf-idf на длину вектора.
# Длина здесь — не число слов в отрывке, а длина вектора tf-idf:
# корень из суммы квадратов всех его значений, например вектор (3, 4) имеет длину 5.
# После деления длина каждого вектора равна 1, и косинус между векторами
# сводится к сумме произведений их значений.
# Без этого выше оказывались бы отрывки с длинным вектором (много редких слов),
# а не самые близкие к запросу.
tfidf_space <- tfidf_space |>
  mutate(value = tf_idf / sqrt(sum(tf_idf^2)), .by = passage_id) |>
  select(passage_id, word, value)

# Превращаем запрос в вектор tf-idf — так же, как отрывки.
embed_tfidf <- function(query) {
  tibble(text = query) |>
    unnest_tokens(word, text) |>          # запрос -> слова
    count(word) |>                        # сколько раз каждое слово в запросе
    inner_join(idf, by = "word") |>       # берем idf слова из корпуса;
                                          # те слова, которых в корпусе нет, отбрасываем
    mutate(value = n / sum(n) * idf,      # tf-idf: доля слова в запросе * idf
           value = value / sqrt(sum(value^2))) |>  # нормируем: длина вектора = 1
    select(word, value)
}

# Косинус между запросом и каждым отрывком; n лучших отрывков.
search_words <- function(query, n = 10) {
  tfidf_space |>
    # Оставляем только слова, общие для запроса и отрывка: у остальных
    # хотя бы одно из двух значений равно нулю, и произведение тоже ноль.
    # suffix: значение отрывка остается в value, значение запроса — в value_query.
    inner_join(embed_tfidf(query), by = "word", suffix = c("", "_query")) |>
    # Сумма произведений по общим словам = косинус (оба вектора длины 1).
    summarise(score = sum(value * value_query), .by = passage_id) |>
    # n отрывков с самым большим косинусом; при равных баллах — ровно n строк.
    slice_max(score, n = n, with_ties = FALSE)
}

# Делаем результаты поиска читаемыми.
show_results <- function(results, width = 80) {
  results |>
    left_join(passages, by = "passage_id") |>   # текст отрывка и id романа
    left_join(novels, by = "id") |>             # автор и год (label)
    mutate(quote = passage_id %in% bible_quotes$passage_id,  # есть ли в отрывке цитата из эталона
           text = str_trunc(text, width)) |>    # обрезаем текст до width знаков
    select(label, score, quote, text)
}

camel <- bible |>
  filter(ref == "Mark 10:25")

search_words(camel$kjv) |>
  show_results()

# Предложение с цитатой из первого найденного отрывка (Олифант, 1870).
search_words(camel$kjv) |>
  show_results(1000) |>
  slice_head(n = 1) |>
  pull(text) |>
  str_extract("[^.?!]*camel[^.?!]*[.?!]")   # чтобы не выводить весь отрывок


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

# Первый найденный отрывок целиком.
embed_query(camel$kjv)[1, ] |>
  search_vectors() |>
  show_results(1000) |>
  slice_head(n = 1) |>
  pull(text)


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

# Векторы всех запросов сразу: матрица, строка i — вектор i-го запроса
# (строки в том же порядке, что запросы в таблице queries). Около минуты.
query_vectors <- embed_query(queries$query)

# Для каждого запроса проверяем: попал ли отрывок с цитатой (passage_id)
# в первые 10 результатов поиска? Ответ — TRUE или FALSE.
# Несколько минут: поиск по словам идет по всем 62 тыс. отрывков.
checks <- queries |>
  mutate(
    # map2_lgl() идет по двум столбцам параллельно: q — текст запроса,
    # p — номер отрывка, где этот стих процитирован.
    # search_words(q) возвращает 10 лучших отрывков; %in% проверяет,
    # есть ли среди их номеров отрывок p.
    by_words = map2_lgl(query, passage_id,
                        \(q, p) p %in% search_words(q)$passage_id),
    # То же для поиска по векторам. Векторы запросов лежат в матрице,
    # поэтому идем не по тексту, а по номеру строки i:
    # query_vectors[i, ] — вектор i-го запроса.
    by_vectors = map2_lgl(seq_along(query), passage_id,
                          \(i, p) p %in% search_vectors(query_vectors[i, ])$passage_id)
  )

# Среднее от TRUE/FALSE — доля TRUE (TRUE = 1, FALSE = 0).
# Получаем долю цитат, найденных в первой десятке, отдельно для каждого перевода.
recall <- checks |>
  summarise(by_words = mean(by_words), by_vectors = mean(by_vectors),
            .by = translation)

recall

# Сколько цитат нашли оба поиска, только один из них или ни один.
checks |>
  count(translation, by_words, by_vectors)

# Цитата, которую нашли только векторы: пересказ заменил редкие слова
# (highways -> roads, hedges -> fields, compel -> make).
bible |>
  filter(ref == "Luke 14:23") |>
  select(kjv, bbe)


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

chunk_size <- 50   # размер отрывка в словах

fern_chunks <- read_rds("data/eltec_chapters.rds") |>
  filter(id == "ENG18641_Stretton") |>     # один роман: «Fern's Hollow»
  select(chapter, text) |>                 # номер главы и ее текст
  # Режем текст по пробелам: одна строка — одно слово вместе с пунктуацией;
  # to_lower = FALSE сохраняет заглавные буквы (модели они нужны).
  unnest_tokens(token, text, token = "regex", pattern = "\\s+", to_lower = FALSE) |>
  # Номер отрывка внутри главы: слова 1–50 -> 0, 51–100 -> 1 и т. д.
  # row_number() — номер слова в главе, %/% — деление нацело.
  mutate(part = (row_number() - 1) %/% chunk_size, .by = chapter) |>
  # Склеиваем слова каждого отрывка обратно в текст.
  summarise(text = str_c(token, collapse = " "), .by = c(chapter, part)) |>
  # Два столбца, которые требует ragnar:
  # origin — откуда отрывок (глава и номер отрывка в ней);
  # hash — «отпечаток» текста: одинаковый текст дает одинаковый хэш, любое
  # изменение — другой. По нему ragnar узнает, есть ли отрывок уже в базе.
  # map_chr() — чтобы посчитать хэш для каждого отрывка отдельно.
  mutate(origin = str_c("chapter ", chapter, ", part ", part),
         hash = map_chr(text, rlang::hash)) |>
  select(origin, hash, text)

# Функцию для векторов ragnar сохраняет вместе с базой: все вызовы — с ::.
embed_document <- \(x) ragnar::embed_ollama(
  stringr::str_c("title: none | text: ", x), model = "embeddinggemma")

# База — файл DuckDB. Здесь он во временной папке; чтобы вернуться к базе
# позже, укажите файл в своей папке, например "fern_hollow.duckdb".
store <- ragnar_store_create(
  file.path(tempdir(), "fern_hollow.duckdb"),
  embed = embed_document,
  version = 1,
  overwrite = TRUE
)

# Меньше минуты: модель считает векторы отрывков.
ragnar_store_insert(store, fern_chunks)
ragnar_store_build_index(store)

# Окно для поиска по базе: строка поиска, выбор BM25 (по словам)
# или VSS (по векторам), по щелчку — текст отрывка.
# Ollama должна быть запущена. Закрыть — кнопкой Stop в консоли.
# Попробуйте: love your enemies, forgive, прощение врагам.
ragnar_store_inspect(store)

# Открыть сохраненную базу в другой раз, без пересчета векторов:
# store <- ragnar_store_connect("fern_hollow.duckdb")
# ragnar_store_inspect(store)
