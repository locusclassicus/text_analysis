# ============================================================
# ELTeC-eng: 100 английских романов 1840–1920 — ПОДГОТОВКА ДАННЫХ
# Для глав и шпаргалок о векторах (scripts/embed-*.R).
# Результат: data/eltec_chapters.rds — одна строка на главу романа.
# Запускать из корня репозитория. Нужен интернет (около 75 МБ).
# ============================================================

# Источник: English Novel Corpus (ELTeC-eng), ed. Lou Burnard.
# Version 1.0.1, 2021. https://github.com/COST-ELTeC/ELTeC-eng
# Тексты — общественное достояние, разметка — CC BY 4.0.
# Берём уровень 1 (level1): TEI без лингвистической разметки.

library(tidyverse)
library(xml2)

# ------------------------------------------------------------
# 1. МЕТАДАННЫЕ
# ------------------------------------------------------------

eltec_url <- "https://raw.githubusercontent.com/COST-ELTeC/ELTeC-eng/master"

meta <- read_tsv(str_c(eltec_url, "/ELTeC-eng_metadata.tsv"),
                 show_col_types = FALSE) |>
  transmute(
    id = filename,
    author = `author-name`,
    title = `title`,
    year = `reference-year`,
    gender = `author-gender`,
    time_slot = `time-slot`
  ) |>
  arrange(id)

meta

# ------------------------------------------------------------
# 2. СКАЧИВАЕМ TEI
# ------------------------------------------------------------

# Файлы XML кладём во временную папку: в репозитории они не нужны.
tei_dir <- file.path(tempdir(), "eltec_eng")
dir.create(tei_dir, showWarnings = FALSE)

tei_files <- meta |>
  transmute(
    url = str_c(eltec_url, "/level1/", id, ".xml"),
    path = file.path(tei_dir, str_c(id, ".xml"))
  )

# walk2() скачивает файлы по одному; уже скачанные пропускаем.
options(timeout = 600)
tei_files |>
  filter(!file.exists(path)) |>
  with(walk2(url, path, \(u, p) download.file(u, p, quiet = TRUE)))

# ------------------------------------------------------------
# 3. АВТОРЫ И КОРОТКИЕ ПОДПИСИ
# ------------------------------------------------------------

# У двух романов (Reynolds, Stretton) в таблице нет автора.
# Берём его из заголовка TEI и убираем годы жизни.
read_author <- function(path) {
  read_xml(path) |>
    xml_ns_strip() |>
    xml_find_first("//titleStmt/author") |>
    xml_text() |>
    str_squish() |>
    str_remove(" *\\(.*$")
}

meta <- meta |>
  mutate(
    author = if_else(
      is.na(author),
      map_chr(file.path(tei_dir, str_c(id, ".xml")), read_author),
      author
    )
  )

# Короткое имя для подписей на графиках: фамилия и год.
# Фамилию берём до запятой: "Brontë, Emily" -> "Brontë 1847".
meta <- meta |>
  mutate(label = str_c(str_extract(author, "^[^,]+"), " ", year))

meta |>
  filter(str_detect(id, "Reynolds|Stretton"))

# ------------------------------------------------------------
# 4. ИЗВЛЕКАЕМ ГЛАВЫ
# ------------------------------------------------------------

# Из каждого файла берём только основной текст (<body>):
# без титульного листа, оглавления и предисловий (<front>).
# Убираем заголовки глав, примечания, подписи и номера страниц.
# Текст главы — абзацы <p> и стихотворные строки <l>,
# разделённые переводом строки.
read_chapters <- function(path) {
  doc <- read_xml(path) |>
    xml_ns_strip()

  body <- xml_find_first(doc, "//text/body")
  xml_find_all(body, ".//head | .//note | .//trailer | .//label | .//fw") |>
    xml_remove()

  # Глава — div type="chapter", внутри которой нет других глав.
  chapters <- xml_find_all(
    body, ".//div[@type='chapter'][not(.//div[@type='chapter'])]"
  )

  texts <- as.list(chapters) |>
    map_chr(\(ch) {
      ch |>
        xml_find_all(".//p[not(ancestor::p)] | .//l[not(ancestor::p)]") |>
        xml_text() |>
        str_squish() |>
        discard(\(x) x == "") |>
        str_c(collapse = "\n")
    })

  tibble(chapter = seq_along(texts), text = texts)
}

eltec_chapters <- meta |>
  mutate(path = file.path(tei_dir, str_c(id, ".xml"))) |>
  mutate(chapters = map(path, read_chapters, .progress = TRUE)) |>
  select(-path) |>
  unnest(chapters) |>
  filter(text != "")

# ------------------------------------------------------------
# 5. ПРОВЕРКА И СОХРАНЕНИЕ
# ------------------------------------------------------------

# Число глав и слов в каждом романе.
eltec_chapters |>
  mutate(words = str_count(text, "\\w+")) |>
  summarise(chapters = n(), words = sum(words), .by = c(id, label)) |>
  arrange(words)

# Не должно быть ни одного романа без текста
# и ни одной повторяющейся подписи.
setdiff(meta$id, eltec_chapters$id)
anyDuplicated(meta$label)

write_rds(eltec_chapters, "data/eltec_chapters.rds", compress = "xz")
