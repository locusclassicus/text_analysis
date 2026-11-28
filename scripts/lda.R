# ============================================================
# ТЕМАТИЧЕСКОЕ МОДЕЛИРОВАНИЕ С LDA — КОД К ГЛАВЕ
# https://locusclassicus.github.io/text_analysis/lda.html
# Пояснения — в главе учебника; здесь только код.
# Новости «Ленты.ру» за 2019 год
# ============================================================

# Начните с разделов 1–7. После них — задания для самостоятельной работы.
# Пути data/… отсчитываются от корня проекта RStudio.
# install.packages(c("tidyverse", "tidytext", "topicmodels", "stringi", "crayon"))
library(tidyverse)
library(tidytext)
library(topicmodels)

# 1. ПРОЧИТАЕМ НОВОСТЬ ----------------------------------------------

# Для первого запуска скачайте три файла в папку data.
# В новом проекте выполните четыре строки:
# dir.create("data", showWarnings = FALSE)
# download.file("https://raw.githubusercontent.com/locusclassicus/text_analysis/main/data/news.Rdata", "data/news.Rdata", mode = "wb")
# download.file("https://raw.githubusercontent.com/locusclassicus/text_analysis/main/data/news_tokens_pruned.Rdata", "data/news_tokens_pruned.Rdata", mode = "wb")
# download.file("https://raw.githubusercontent.com/locusclassicus/text_analysis/main/data/news_lda.Rdata", "data/news_lda.Rdata", mode = "wb")

load("data/news.Rdata")   # Полные тексты и рубрики редакции.

news <- news_2019 |>
  mutate(id = paste0("doc", row_number())) |>  # Так статьи пронумерованы в модели.
  rename(rubric = topic)                       # Сохраним название рубрики отдельно.

selected_id <- "doc11"

article <- news |>
  filter(id == selected_id)

article |>
  pull(text) |>
  cat("\n")                 # Прочитайте всю заметку.

article |>
  pull(rubric)              # В какую рубрику её поставила редакция?


# В doc11 редакционная рубрика — «Культура». Какие слова подходят для неё?
# Для второго примера можно взять doc22 — заметку о гаджетах десятилетия.

# ------------------------------------------------------------
# 2. ДАННЫЕ И МАТРИЦА «ДОКУМЕНТ × СЛОВО»
# ------------------------------------------------------------

load("data/news_tokens_pruned.Rdata")

news_counts <- news_tokens_pruned |>
  count(token, id)

news_dtm <- news_counts |>
  cast_dtm(id, term = token, value = n)

news_dtm

# topic в исходных данных — рубрика редакции. Посчитаем статьи по рубрикам.
news_tokens_pruned |>
  distinct(id, topic) |>
  count(topic, sort = TRUE)

# ------------------------------------------------------------
# 3. СКОЛЬКО ТЕМ В НОВОСТИ?
# ------------------------------------------------------------

# В учебном примере выбрано 32 темы. Для повторного обучения:
# news_lda <- LDA(news_dtm, k = 32, control = list(seed = 05092024))
load("data/news_lda.Rdata")

# gamma — оценка доли темы в статье. У каждой новости есть 32 такие доли.
news_documents <- tidy(news_lda, matrix = "gamma")

article_mix <- news_documents |>
  filter(document == selected_id)

article_mix |>
  summarise(total = sum(gamma))   # Все темы вместе дают 100%.

main_topics <- article_mix |>
  slice_max(gamma, n = 3, with_ties = FALSE)   # Три самые большие доли.

main_topics |>
  mutate(percent = round(100 * gamma, 1))

# ------------------------------------------------------------
# 4. КАКИЕ СЛОВА ХАРАКТЕРНЫ ДЛЯ ТЕМЫ?
# ------------------------------------------------------------

# beta — вероятность слова при заданной теме.
news_topics <- tidy(news_lda, matrix = "beta")

news_top_terms <- news_topics |>
  group_by(topic) |>
  slice_max(beta, n = 5, with_ties = FALSE) |>
  summarise(words = paste(term, collapse = ", "))

news_topics |>
  filter(term == "чай") |>
  slice_max(beta, n = 3)

# Добавим к номерам трёх тем подсказку — их ведущие слова во всём корпусе.
main_topics |>
  left_join(news_top_terms, by = "topic")

# Цвет закреплён за номером темы во всей модели.
topic_ids <- news_topics |>
  distinct(topic) |>  # Один номер на тему.
  arrange(topic) |>   # Располагаем номера по порядку.
  pull(topic)         # Берём столбец номеров из таблицы.

# Сколько тем, столько нужно и цветов. В нашей модели их 32.
# Светлые оттенки оставляют чёрные буквы разборчивыми на цветном фоне.
colors <- rainbow(length(topic_ids), s = 0.35)

# Подписываем цвета номерами тем: первый цвет получит имя "1",
# второй — "2" и так далее. Теперь цвет можно найти по номеру темы.
topic_colors <- setNames(colors, topic_ids)

# Например, так получим цвет темы 13. Кавычки указывают,
# что "13" — это имя элемента в палитре.
topic_colors["13"]

# Построим все 32 столбика. Удобно ли описать эту новость одной темой?
mix_plot <- ggplot(article_mix, aes(factor(topic), gamma, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = topic_colors) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(title = paste("Темы новости", selected_id),
       x = "Номер темы", y = "Доля темы в статье (γ)") +
  theme_minimal()

mix_plot

# Посмотрим на слова в трёх ведущих темах выбранной статьи.
selected_topics <- main_topics |>
  pull(topic)

top_words <- news_topics |>
  filter(topic %in% selected_topics) |>        # Оставим эти темы.
  group_by(topic) |>                           # Ищем лидеров в каждой отдельно.
  slice_max(beta, n = 6, with_ties = FALSE) |> # Берём шесть самых вероятных слов. Если несколько слов делят шестое место, оставляем первое из них.
  ungroup()

top_words

# Каждая панель — одна тема. Внутри панели расположим слова по вероятности.
words_plot <- top_words |>
  mutate(label = reorder_within(term, beta, topic)) |>
  ggplot(aes(beta, label, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = topic_colors) +
  scale_y_reordered() +                        # На оси оставляем сами слова.
  facet_wrap(~ topic, scales = "free_y") +
  labs(title = "Какие слова характерны для каждой темы?",
       x = "Вероятность слова в теме (β)", y = NULL) +
  theme_minimal()
words_plot


# 5. НАЙДЁМ ЭТИ ТЕМЫ В ИСХОДНОМ ТЕКСТЕ -------------------------------

# Для каждой пары «статья и словоформа» модель хранит выбранную тему.
assignments <- augment(news_lda) |>
  rename(topic = .topic)

word_topics <- assignments |>
  filter(document == selected_id) |>
  select(term, topic)

word_topics |>
  arrange(topic, term)

# ОПЦИОНАЛЬНО. Подсветим один фрагмент текста. Если у фрагмента нет темы,
# оставим его в исходном виде. Так сохранятся и пробелы, и пунктуация.

highlight_text <- function(label, color) {
  if (is.na(color)) return(label)

  background <- crayon::make_style(color, bg = TRUE)
  background(crayon::black(label))
}

show_news <- function(article, model, topic_colors) {
  # 1. Берём номер и полный текст выбранной статьи.
  if (nrow(article) != 1) stop("Выберите одну статью для подсветки.")

  article_id <- article |> pull(id)
  text <- article |> pull(text)

  # 2. Узнаём, какую тему модель назначила каждому слову этой статьи.
  # Например, для doc11 получим строки «автобус — 12», «певицы — 9».
  word_topics <- augment(model) |>
    filter(document == article_id) |>
    select(term, topic = .topic)

  if (nrow(word_topics) == 0) {
    stop("В модели нет разметки для статьи ", article_id, ".")
  }

  # 3. Превращаем палитру в таблицу с двумя столбцами: номер темы и цвет.
  # Имена в палитре записаны как "1", "2", …, а в модели номера — числа.
  palette <- topic_colors |>
    tibble::enframe(name = "topic", value = "color") |>
    mutate(topic = as.integer(topic))

  # 4. Разбираем исходный текст на фрагменты. Отдельными строками станут
  # и слова, и пробелы, и знаки препинания. Порядок останется исходным.
  # Делим статью на фрагменты. Сохраняем слова, пробелы и знаки препинания.
  fragments <- str_split(
    text,
    boundary("word", skip_word_none = FALSE)
  ) |>
    purrr::pluck(1)  # str_split() возвращает список. Берём фрагменты первой и единственной статьи.

  marked <- tibble(original = fragments) |>
    mutate(term = str_to_lower(original, locale = "ru")) |>
    left_join(word_topics, by = "term") |>  # По слову находим тему.
    left_join(palette, by = "topic")        # По теме находим цвет.

  # 5. Готовим легенду. Каждую тему, которая встретилась в статье,
  # показываем один раз и подсвечиваем её название тем же цветом.
  key <- marked |>
    drop_na(topic) |>
    distinct(topic, color) |>
    arrange(topic) |>
    mutate(label = str_c("Тема ", topic),
           label = map2_chr(label, color, highlight_text)) |>
    pull(label) |>
    str_flatten(collapse = "   ")

  # 6. Собираем статью. map2_chr() берёт из каждой строки исходный
  # фрагмент и его цвет и передаёт эту пару в highlight_text().
  article_text <- marked |>
    mutate(display = map2_chr(original, color, highlight_text)) |>
    pull(display) |>
    str_flatten(collapse = "")  # Пробелы уже есть в самом тексте.

  cat(key, "\n\n", article_text, "\n", sep = "")
}


# Статья из корпуса: назначения слов уже хранятся в news_lda.
show_news(article, news_lda, topic_colors)


# 6. КАК ОДНА ТЕМА РАСПРЕДЕЛЕНА ПО ВСЕМ НОВОСТЯМ? -------------------

# Здесь у каждой статьи своя доля темы. Разобьём доли на интервалы по 5%.
# Высота столбика покажет, сколько статей попало в этот интервал.
distribution_plot <- news_documents |>
  filter(topic %in% selected_topics) |>
  ggplot(aes(gamma)) +
  geom_histogram(binwidth = 0.05, boundary = 0, closed = "left", fill = "#356F76") +
  facet_wrap(~ topic, ncol = 1) +
  scale_x_continuous(labels = scales::label_percent(), breaks = seq(0, 1, 0.25)) +
  scale_y_continuous(trans = "log1p", breaks = c(0, 1, 10, 100, 1000, 3000)) +
  labs(title = "Как часто тема занимает заметную часть статьи?",
       x = "Доля темы в статье (γ)", y = "Число статей") +
  theme_minimal()

distribution_plot

# Шкала числа статей сжата, чтобы были видны и редкие большие доли.
# Где больше статей — у левого края или у правого? Сверим график с числами.

news_documents |>
  filter(topic %in% selected_topics) |>
  group_by(topic) |>
  summarise(articles = n(), below_5_pct = sum(gamma < 0.05),
            above_50_pct = sum(gamma > 0.5))

# 7. КАК ПРИМЕНИТЬ ГОТОВУЮ МОДЕЛЬ К НОВОМУ ТЕКСТУ? -----------------

# Это придуманная для занятия заметка. Замените её текст своим.
new_article <- tibble(
  id = "my_news",
  text = "Самолет вернулся в аэропорт. Пассажиров попросили покинуть самолет. По словам представителя авиакомпании, на борту находились сто человек."
)

# 1. Разобьём текст на словоформы, как при подготовке новостного корпуса.
new_tokens <- new_article |>
  unnest_tokens(term, text)

# 2. Модель знает только слова из своего словаря. Посмотрим, какие совпали.
vocabulary <- news_topics |>
  distinct(term)

known_tokens <- new_tokens |>
  semi_join(vocabulary, by = "term")

new_tokens |>
  anti_join(vocabulary, by = "term") |>
  count(term, sort = TRUE)

tibble(all_tokens = nrow(new_tokens), known_tokens = nrow(known_tokens))

if (nrow(known_tokens) == 0) {
  stop("В тексте нет слов из словаря модели. Выберите другую заметку и повторите раздел 7.")
}

# 3. Посчитаем повторы. Теперь у матрицы одна строка — наша новая статья.
new_dtm <- known_tokens |>
  count(id, term) |>
  cast_dtm(document = id, term = term, value = n)

# 4. Подставим новую статью в готовую модель. model передаёт знакомые темы,
# а estimate.beta = FALSE закрепляет вероятности слов в этих темах.
# Оцениваются доли тем и назначения слов для новой статьи.
new_fit <- LDA(new_dtm, model = news_lda,
               control = list(estimate.beta = FALSE, seed = 05092024))

new_mix <- tidy(new_fit, matrix = "gamma")

new_mix |>
  slice_max(gamma, n = 3, with_ties = FALSE) |>
  mutate(percent = round(100 * gamma, 1)) |>
  left_join(news_top_terms, by = "topic")

# 5. Прочитаем ту же статью с разметкой. Цвета тем остались прежними.
new_word_topics <- augment(new_fit) |>
  select(term, topic = .topic)

show_news(new_article, new_fit, topic_colors)

# ЗАДАНИЕ. Добавьте в заметку предложение о футболе. Какие слова нового
# предложения вошли в словарь? Как изменились доли тем и подсветка?

# ДЛЯ САМОСТОЯТЕЛЬНОЙ РАБОТЫ -----------------------------------------

# Найдём статьи, в которых модель отнесла слово «рынок» к разным темам.
assignments |>
  filter(term == "рынок") |>
  distinct(topic, .keep_all = TRUE) |>          # Оставляем по одной статье на тему.
  select(document, term, topic)

# ЗАДАНИЕ. Подставьте по очереди два найденных номера в selected_id.
# Повторите выбор article и разделы 3–5. В какой фразе стоит «рынок»
# в каждом тексте? По каким соседним словам вы догадались бы о теме?

# ЕСЛИ ОСТАЛОСЬ ВРЕМЯ. СРАВНИМ ДВЕ ТЕМЫ И НЕСКОЛЬКО НОВОСТЕЙ ---------

# В каких словах темы 9 и 12 различаются сильнее всего?
comparison <- news_topics |>
  filter(topic %in% c(9, 12)) |>
  pivot_wider(names_from = topic, values_from = beta, names_prefix = "topic_") |>
  filter(topic_9 > 0.001 | topic_12 > 0.001) |>  # Уберём редкие в обеих темах слова.
  mutate(log_ratio = log2(topic_12 / topic_9)) |>
  filter(is.finite(log_ratio))

comparison

# Значение +1 означает, что слово вдвое вероятнее в теме 12, а −1 — в теме 9.
comparison |>
  group_by(favors_12 = log_ratio > 0) |>
  slice_max(abs(log_ratio), n = 6, with_ties = FALSE) |>
  ggplot(aes(log_ratio, reorder(term, log_ratio), fill = favors_12)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("FALSE" = "#B67740", "TRUE" = "#43826B")) +
  labs(x = "Левее нуля — ближе к теме 9, правее — к теме 12", y = NULL) +
  theme_minimal()

# Сравним четыре новости на одной шкале. Один столбик — доля одной темы.
news_documents |>
  filter(document %in% c("doc1", "doc11", "doc22", "doc32")) |>
  ggplot(aes(topic, gamma)) +
  geom_col(fill = "#356F76") +
  facet_wrap(~ document) +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(x = "Номер темы", y = "Доля темы в статье (γ)") +
  theme_minimal()

# В какой из четырёх новостей почти весь текст относится к одной теме?
