# ============================================================
# ELTeC-eng: БИБЛЕЙСКИЕ ЦИТАТЫ В РОМАНАХ — ЭТАЛОН ДЛЯ ГЛАВЫ textvec.qmd
#
# Результат:
#   data/bible.rds        — Библия по стихам в трех переводах: короля Якова
#                           (1769), Bible in Basic English (1949/1964)
#                           и Синодальном;
#   data/bible_quotes.rds — дословные цитаты из Библии короля Якова
#                           (не короче 10 слов) в романах ELTeC-eng
#                           с номером отрывка, где цитата стоит.
#
# Запускать из корня репозитория. Нужны data/eltec_chapters.rds
# и data/eltec_passages.rds (helper_scripts/eltec-passages.R, шаг 1).
# Тексты Библии — из github.com/scrollmapper/bible_databases.
# ============================================================

library(tidyverse)
library(tidytext)

# 1. Библия -------------------------------------------------
base_url <- "https://raw.githubusercontent.com/scrollmapper/bible_databases/master/formats/csv/"

read_bible <- function(file) {
  read_csv(str_c(base_url, file), show_col_types = FALSE) |>
    rename_with(str_to_lower)
}

# Bible in Basic English пересказывает тот же текст словарем
# из 850 простых слов: для нас это пересказ тех же стихов.
# Синодальный перевод местами нумерует стихи иначе (особенно в Псалтыри),
# поэтому соответствие по номерам надежно только для Нового Завета.
bible <- read_bible("KJV.csv") |>
  rename(kjv = text) |>
  left_join(read_bible("BBE.csv") |> rename(bbe = text),
            by = c("book", "chapter", "verse")) |>
  left_join(read_bible("RusSynodal.csv") |> rename(synodal = text),
            by = c("book", "chapter", "verse")) |>
  mutate(ref = str_c(book, " ", chapter, ":", verse), .before = 1)

write_rds(bible, "data/bible.rds", compress = "xz")

# 2. Совпадающие 6-граммы -----------------------------------
# Все шестерки слов подряд из Библии (слова в нижнем регистре, без пунктуации).
bible_ngrams <- bible |>
  select(ref, kjv) |>
  unnest_tokens(ngram, kjv, token = "ngrams", n = 6) |>
  filter(!is.na(ngram))

eltec <- read_rds("data/eltec_chapters.rds")

# Шестерки слов из романов, которые встречаются в Библии.
# Роман за романом, чтобы не держать в памяти все 12 млн n-грамм сразу.
matches <- eltec |>
  distinct(id) |>
  pull(id) |>
  map(\(novel) {
    eltec |>
      filter(id == novel) |>
      select(id, chapter, text) |>
      unnest_tokens(ngram, text, token = "ngrams", n = 6) |>
      mutate(position = row_number(), .by = chapter) |>
      semi_join(bible_ngrams, by = "ngram")
  }) |>
  list_rbind()

# 3. Цитаты -------------------------------------------------
# Совпавшие n-граммы, идущие подряд, сливаем в одну цитату.
# Цитата из k n-грамм содержит k + 5 слов. Короткие совпадения
# ("on the other side of the") — общие обороты, а не цитаты;
# оставляем цитаты от 10 слов.
quotes <- matches |>
  arrange(id, chapter, position) |>
  mutate(quote_no = cumsum(position != lag(position, default = -1) + 1),
         .by = c(id, chapter)) |>
  summarise(
    quote = str_c(c(first(ngram), word(ngram[-1], -1)), collapse = " "),
    words = n() + 5,
    start = min(position),
    ngrams = list(ngram),
    .by = c(id, chapter, quote_no)
  ) |>
  filter(words >= 10)

# Каждой цитате — стих, с которым у нее больше всего общих n-грамм.
quote_refs <- quotes |>
  select(id, chapter, quote_no, ngrams) |>
  unnest_longer(ngrams, values_to = "ngram") |>
  inner_join(bible_ngrams, by = "ngram", relationship = "many-to-many") |>
  count(id, chapter, quote_no, ref) |>
  slice_max(n, n = 1, by = c(id, chapter, quote_no), with_ties = FALSE) |>
  select(-n)

# 4. Отрывок, в котором стоит цитата --------------------------
# Отрывки идут в главе подряд, поэтому слова отрывков, пронумерованные
# сквозь всю главу, совпадают со словами, из которых мы строили n-граммы.
# Номер первого слова цитаты (start) показывает, в каком она отрывке;
# цитата на стыке двух отрывков относится к тому, где она начинается.
passages <- read_rds("data/eltec_passages.rds")

passage_ranges <- passages |>
  semi_join(quotes, by = c("id", "chapter")) |>
  select(passage_id, id, chapter, text) |>
  unnest_tokens(word, text) |>
  mutate(position = row_number(), .by = c(id, chapter)) |>
  summarise(first = min(position), last = max(position),
            .by = c(passage_id, id, chapter))

quote_passages <- quotes |>
  select(id, chapter, quote_no, start) |>
  inner_join(passage_ranges, by = join_by(id, chapter, between(start, first, last))) |>
  select(id, chapter, quote_no, passage_id)

bible_quotes <- quotes |>
  select(-ngrams) |>
  left_join(quote_refs, by = c("id", "chapter", "quote_no")) |>
  left_join(quote_passages, by = c("id", "chapter", "quote_no")) |>
  select(passage_id, id, chapter, ref, words, quote)

# Проверка: у каждой цитаты нашелся отрывок.
stopifnot(!anyNA(bible_quotes$passage_id))

write_rds(bible_quotes, "data/bible_quotes.rds", compress = "xz")

bible_quotes |>
  summarise(quotes = n(), novels = n_distinct(id), verses = n_distinct(ref))
