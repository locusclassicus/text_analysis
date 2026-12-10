# ============================================================
# ВЕКТОРНЫЕ ПРЕДСТАВЛЕНИЯ СЛОВ — КОД К ГЛАВЕ
# https://locusclassicus.github.io/text_analysis/embed.html
# 100 английских романов 1840–1920 (ELTeC-eng)
# Пояснения — в главе учебника; здесь только код.
# ============================================================

# Установка (один раз):
# install.packages(c("tidyverse", "tidytext", "widyr", "stopwords", "word2vec", "ggrepel"))

library(tidyverse)
library(tidytext)
library(widyr)
library(stopwords)


# ------------------------------------------------------------
# 1. ДАННЫЕ
# ------------------------------------------------------------

# Скачать один раз (из корня проекта). Как готовился файл: helper_scripts/eltec.R
# download.file(
#   "https://github.com/locusclassicus/text_analysis/raw/refs/heads/main/data/eltec_chapters.rds",
#   destfile = "data/eltec_chapters.rds", mode = "wb"
# )

# Одна строка — одна глава романа.
eltec <- read_rds("data/eltec_chapters.rds")

eltec

# Сто романов: автор, название, год.
eltec |>
  distinct(id, label, title)

# Слова: строчные буквы без цифр и знаков препинания.
# str_extract() берет первую цепочку букв: heathcliff's -> heathcliff.
tidy_words <- function(chapters) {
  chapters |>
    unnest_tokens(word, text) |>
    mutate(word = str_extract(word, "\\p{L}+")) |>
    filter(!is.na(word))
}

tidy_words(tibble(text = "heathcliff's"))


# ------------------------------------------------------------
# 2. PMI В ОДНОМ РОМАНЕ: «ГРОЗОВОЙ ПЕРЕВАЛ»
# ------------------------------------------------------------

# Убираем служебные слова (список snowball) и однобуквенные слова.
# position — номер слова в романе.
wh_words <- eltec |>
  filter(id == "ENG18471_Bronte") |>
  tidy_words() |>
  filter(!word %in% stopwords("en"), str_length(word) > 1) |>
  mutate(position = row_number())

# Окна по 10 слов со сдвигом на одно слово:
# окно 1 — слова 1–10, окно 2 — слова 2–11 и т. д.
# Это энграммы: склеиваем слова в строку и режем ее на энграммы по 10 слов.
window_size <- 10

wh_ngrams <- wh_words |>
  summarise(text = str_c(word, collapse = " ")) |>
  unnest_tokens(ngram, text, token = "ngrams", n = window_size) |>
  mutate(window = row_number())

wh_ngrams

# Разбиваем окна на слова: таблица «окно — слово».
# distinct(): для PMI важно, есть ли слово в окне, а не сколько раз.
wh_windows <- wh_ngrams |>
  unnest_tokens(word, ngram) |>
  distinct(window, word)

wh_windows

# PMI для всех пар слов, встретившихся в одном окне.
# widyr считает натуральный логарифм; делим на log(2), чтобы получить log2.
wh_pmi <- wh_windows |>
  pairwise_pmi(word, window) |>
  mutate(pmi = pmi / log(2))

wh_pmi |>
  filter(
    item1 == "love",
    item2 %in% c("edgar", "isabella", "linton", "catherine", "hareton", "heathcliff")
  ) |>
  arrange(desc(pmi))

# Проверка: доли окон с каждым словом и с обоими словами.
# PMI = log2(доля окон с обоими / (доля с love * доля с edgar))
n_windows <- nrow(wh_ngrams)

wh_windows |>
  count(word) |>
  filter(word %in% c("love", "edgar", "heathcliff")) |>
  mutate(p = n / n_windows)

wh_pairs <- wh_windows |>
  pairwise_count(word, window)

wh_pairs |>
  filter(item1 == "love", item2 %in% c("edgar", "heathcliff")) |>
  mutate(p = n / n_windows)

# Самые сильные партнеры love — слова, которые встречаются в романе один раз,
# и как раз рядом с love. n — число общих окон, а не употреблений:
# одна встреча попадает в 9 окон (слова рядом), 8 (через слово) и т. д.;
# 10 — если love стоит по обе стороны от слова.
love_partners <- wh_pmi |>
  filter(item1 == "love") |>
  left_join(wh_pairs, by = c("item1", "item2"))

love_partners |>
  slice_max(pmi, n = 10)

# С порогом частоты.
love_partners |>
  filter(n >= 30) |>
  slice_max(pmi, n = 10)


# ------------------------------------------------------------
# 3. СОВМЕСТНАЯ ВСТРЕЧАЕМОСТЬ В КОРПУСЕ
# ------------------------------------------------------------

# Все слова корпуса по порядку (около 12 млн строк). Служебные не убираем.
eltec_words <- eltec |>
  select(id, chapter, text) |>
  tidy_words()

eltec_words |>
  count(word, sort = TRUE)

# Словарь — 10 000 самых частых слов.
vocabulary <- eltec_words |>
  count(word, sort = TRUE) |>
  slice_head(n = 10000)

# Функция считает пары «слово — сосед» в окне ±window внутри главы.
# 1) Каждому слову даем номер в словаре (the — 1, love — 173, ...):
#    sparseMatrix() знает строки и столбцы только по номерам.
#    Слова вне словаря получают NA, но остаются на своих местах,
#    поэтому расстояния не меняются.
# 2) lead(word_id, k) — номер слова, стоящего на k мест правее;
#    .by = c(id, chapter): в конце главы lead() дает NA, такие пары отбрасываем.
# 3) Пары складываем в разреженную матрицу из пакета Matrix:
#    sparseMatrix() сама суммирует повторяющиеся пары.
#    Это намного быстрее и экономнее, чем count() для 57 млн пар
#    (12,3 млн слов × 5 соседей справа, без редких слов и границ глав).
# 4) Окно симметрично: если b стоит справа от a, то a стоит слева от b,
#    поэтому прибавляем транспонированную матрицу.
# Результат — таблица item (слово) – dimension (сосед) – n (сколько раз).

count_cooc <- function(words, vocabulary, window) {
  words <- words |>
    mutate(word_id = match(word, vocabulary$word))
  
  n_words <- nrow(vocabulary)
  
  right <- map(1:window, \(k) {
    # neighbor_id — номер в словаре слова, стоящего на k мест правее
    pairs <- words |>
      mutate(neighbor_id = lead(word_id, k), .by = c(id, chapter)) |>
      filter(!is.na(word_id), !is.na(neighbor_id))
    
    Matrix::sparseMatrix(
      i = pairs$word_id, j = pairs$neighbor_id, x = 1,
      dims = c(n_words, n_words)
    )
  })  |>
    reduce(`+`)
  
  both <- right + Matrix::t(right)
  
  # Обратно в длинную таблицу: i — номер строки, j — столбца, x — значение.
  Matrix::summary(both) |>
    as_tibble() |>
    transmute(
      item = vocabulary$word[i],
      dimension = vocabulary$word[j],
      n = x
    )
}

# Окно ±5. Расчет занимает меньше минуты.
cooc_5 <- count_cooc(eltec_words, vocabulary, window = 5)

cooc_5

# Строка матрицы «слово × слово» для station: самые частые соседи
cooc_5 |>
  filter(item == "station") |>
  slice_max(n, n = 10)


# ------------------------------------------------------------
# 4. ВЕКТОР СЛОВА И КОСИНУС
# ------------------------------------------------------------

# Векторы храним в «длинном» виде: одна строка — одна координата.
# item — слово, dimension — название координаты, value — значение.
raw_space <- cooc_5 |>
  rename(value = n)

# PPMI: во сколько раз пара встречается чаще, чем при случайном соседстве.
# Ожидаемое число = сумма строки * сумма столбца / сумма всех клеток.
ppmi <- function(counts) {
  counts |>
    mutate(item_total = sum(n), .by = item) |>
    mutate(dimension_total = sum(n), .by = dimension) |>
    mutate(
      expected = item_total * dimension_total / sum(n),
      value = log2(n / expected)
    ) |>
    filter(value > 0) |>
    select(item, dimension, value)
}

ppmi_space <- ppmi(cooc_5)

# Ближайшие соседи по косинусу.
# 1) делим каждый вектор на его длину;
# 2) перемножаем координаты с вектором target и складываем.
nearest <- function(vectors, target, n = 10) {
  unit <- vectors |>
    # делим вектор на его длину (евклидову норму: корень из суммы квадратов),
    # чтобы длина стала равна 1; нулевые координаты мы не храним,
    # но они и не меняют сумму квадратов
    mutate(value = value / sqrt(sum(value^2)), .by = item)

  target_vector <- unit |>
    filter(item == target) |>
    # переименовываем столбец перед слиянием 
    select(dimension, target_value = value)

  unit |>
    inner_join(target_vector, by = "dimension") |>
    # inner_join() поставил рядом одинаковые координаты двух векторов;
    # скалярное произведение векторов длины 1 и есть косинус
    summarise(cosine = sum(value * target_value), .by = item) |>
    filter(item != target) |>
    slice_max(cosine, n = n)
}

# Сырые частоты: у всех соседей косинус около 0,95.
nearest(raw_space, "love")

# PPMI.
nearest(ppmi_space, "love")

# Партнеры (PMI) и соседи (косинус) — не одно и то же.
# Партнеры: с какими словами love стоит рядом.
ppmi_space |>
  filter(item == "love") |>
  left_join(cooc_5, by = c("item", "dimension")) |>
  filter(n >= 20) |>
  slice_max(value, n = 10)

# Соседи: какие слова стоят в тех же контекстах, что и love.
nearest(ppmi_space, "love") |>
  pull(item)


# ------------------------------------------------------------
# 5. СЖАТИЕ: SVD
# ------------------------------------------------------------

# Из 10 000 координат оставляем 100. Расчет — около минуты.
compress <- function(space, k = 100) {
  space |>
    widely_svd(item, dimension, value, nv = k) |>
    select(item, dimension, value)
}

set.seed(9122026)
svd_space <- compress(ppmi_space)

svd_space

# Соседи после сжатия.
nearest(svd_space, "love")
nearest(svd_space, "tears")

# Косинус love — affection до и после сжатия.
# n = Inf: берем всех соседей, а не первые десять.
nearest(ppmi_space, "love", n = Inf) |>
  filter(item == "affection")

nearest(svd_space, "love", n = Inf) |>
  filter(item == "affection")


# ------------------------------------------------------------
# 6. РАЗМЕР ОКНА
# ------------------------------------------------------------

# Три пространства: окно ±1, окно ±5 и вся глава.
# Для главы контекст — сама глава: матрица «слово × глава».
cooc_1 <- count_cooc(eltec_words, vocabulary, window = 1)

cooc_chapter <- eltec_words |>
  filter(word %in% vocabulary$word) |>
  count(item = word, dimension = str_c(id, "_", chapter))

set.seed(9122026)
word_spaces <- list(
  window_1 = cooc_1 |> ppmi() |> compress(),
  window_5 = svd_space,
  chapter = cooc_chapter |> ppmi() |> compress()
)

# Если расчет слишком долгий, загрузите готовые пространства:
# download.file(
#   "https://github.com/locusclassicus/text_analysis/raw/refs/heads/main/data/eltec_word_spaces.rds",
#   destfile = "data/eltec_word_spaces.rds", mode = "wb"
# )
# word_spaces <- read_rds("data/eltec_word_spaces.rds")

# Таблица: строка — слово, столбец — пространство, в клетке — шесть соседей.
compare_spaces <- function(spaces, words, n = 6) {
  expand_grid(word = words, space = names(spaces)) |>
    mutate(neighbors = map2_chr(space, word, \(s, w) {
      nearest(spaces[[s]], w, n) |>
        pull(item) |>
        str_c(collapse = ", ")
    })) |>
    pivot_wider(names_from = space, values_from = neighbors)
}

compare_spaces(word_spaces, c("wife", "black", "quickly", "horse", "sea", "said"))


# ------------------------------------------------------------
# 7. КАРТА: ДВА ИЗМЕРЕНИЯ ИЗ СТА
# ------------------------------------------------------------

# 30 слов из пяти групп; unnest() разворачивает списки: одна строка — одно слово.
map_words <- tribble(
  ~field,          ~item,
  "верховая езда", c("horse", "rode", "saddle", "gallop", "bridle", "mounted"),
  "море",          c("sea", "ship", "sailed", "waves", "sailor", "deck"),
  "брак",          c("wife", "husband", "married", "wedding", "bride", "marry"),
  "деньги",        c("money", "pounds", "paid", "debt", "rich", "bank"),
  "цвета",         c("black", "white", "red", "grey", "blue", "green")
) |>
  unnest(item)

# Проекция на плоскость методом главных компонент (PCA).
# 1) векторы выбранных слов делаем длины 1: расстояния на карте отражают косинус;
# 2) длинная таблица -> широкая (строка — слово, столбец — измерение) для prcomp();
# 3) берем две первые компоненты; share — доля разброса, которую они сохраняют.
project_2d <- function(space, words) {
  wide <- space |>
    filter(item %in% words) |>
    mutate(value = value / sqrt(sum(value^2)), .by = item) |>
    pivot_wider(names_from = dimension, values_from = value)

  pca <- prcomp(select(wide, -item))

  tibble(
    item = wide$item,
    x = pca$x[, 1],
    y = pca$x[, 2],
    share = sum(pca$sdev[1:2]^2) / sum(pca$sdev^2)
  )
}

word_maps <- word_spaces |>
  map(\(space) project_2d(space, map_words$item)) |>
  list_rbind(names_to = "space") |>
  left_join(map_words, by = "item")

# Рисунок: в заголовке панели — доля сохраненного разброса;
# geom_text_repel() расставляет подписи так, чтобы они не налезали друг на друга.
plot_map <- function(maps) {
  maps |>
    mutate(space = str_c(space, ": ", round(share * 100), "%")) |>
    ggplot(aes(x, y, color = field, label = item)) +
    geom_point(size = 1) +
    ggrepel::geom_text_repel(size = 3.5, max.overlaps = Inf,
                             show.legend = FALSE, seed = 9122026) +
    facet_wrap(~ space, scales = "free") +
    labs(x = NULL, y = NULL, color = NULL) +
    theme_minimal() +
    theme(legend.position = "bottom")
}

# Узкое окно и глава.
word_maps |>
  filter(space %in% c("window_1", "chapter")) |>
  plot_map()

# Окно ±5: брак и деньги на карте слились.
word_maps |>
  filter(space == "window_5") |>
  plot_map()

# Проверка по полным векторам: соседи bride среди тех же 30 слов.
word_spaces$window_5 |>
  filter(item %in% map_words$item) |>
  nearest("bride", n = 3)


# ------------------------------------------------------------
# 8. WORD2VEC: ДВА ЗАПУСКА
# ------------------------------------------------------------

# Обучение на всем корпусе занимает несколько минут на каждый запуск,
# поэтому на занятии загружаем готовые векторы.
# Чтобы обучить самим, раскомментируйте блок:

# library(word2vec)
# eltec_docs <- eltec_words |>
#   summarise(text = str_c(word, collapse = " "), .by = c(id, chapter))
#
# train_w2v <- function(seed) {
#   set.seed(seed)
#   model <- word2vec(eltec_docs$text, type = "skip-gram", dim = 100,
#                     window = 5, iter = 5, min_count = 5, threads = 1)
#   as.matrix(model)[vocabulary$word, ] |>
#     as_tibble(rownames = "item", .name_repair = \(x) str_c("d", seq_along(x))) |>
#     pivot_longer(-item, names_to = "dimension", values_to = "value")
# }
#
# w2v_runs <- list(run_1 = train_w2v(1), run_2 = train_w2v(2))

# download.file(
#   "https://github.com/locusclassicus/text_analysis/raw/refs/heads/main/data/eltec_w2v.rds",
#   destfile = "data/eltec_w2v.rds", mode = "wb"
# )
w2v_runs <- read_rds("data/eltec_w2v.rds")

nearest(w2v_runs$run_1, "love")
nearest(w2v_runs$run_2, "love")

# Сколько соседей из десяти совпадает у двух списков.
common_neighbors <- function(space_a, space_b, words, n = 10) {
  tibble(word = words) |>
    mutate(common = map_int(word, \(w) {
      a <- nearest(space_a, w, n) |> pull(item)
      b <- nearest(space_b, w, n) |> pull(item)
      length(intersect(a, b))
    }))
}

test_words <- c("love", "heart", "tears", "money", "station",
                "honour", "letter", "god", "wife", "black")

# word2vec против word2vec и word2vec против PPMI + SVD.
common_neighbors(w2v_runs$run_1, w2v_runs$run_2, test_words) |>
  rename(w2v_vs_w2v = common) |>
  left_join(
    common_neighbors(w2v_runs$run_1, word_spaces$window_5, test_words) |>
      rename(w2v_vs_svd = common),
    by = "word"
  )
