# Компьютерный анализ текста

Учебник к курсу «Компьютерный анализ текста» для магистерской программы [«Цифровые методы в гуманитарных науках»](https://www.hse.ru/ma/dh/) НИУ ВШЭ. Автор курса — Ольга Валерьевна Алиева. Учебные годы: 2023/24 — 2026/27.

Сайт учебника: <https://locusclassicus.github.io/text_analysis/>

## Что где лежит

- `book/` — исходники учебника (Quarto book): главы `*.qmd`, оглавление `_quarto.yml`, библиография `references.bib`, картинки `images/`.
- `docs/` — собранный сайт. GitHub Pages публикует его из этой папки. Вручную не правится: только через рендер.
- `data/` — готовые объекты R (`.Rdata`, `.rds`): результаты долгих вычислений, которые главы загружают через `load("../data/…")`.
- `files/` — исходные датасеты для глав, занятий и домашних заданий.
- `scripts/` — шпаргалки к занятиям: код главы с короткими пояснениями.
- `helper_scripts/` — как готовились некоторые датасеты и иллюстрации.

## Как собрать сайт

Главы выполняются из папки `book/`, поэтому пути к данным начинаются с `../`.

```bash
cd book
quarto render tokenize.qmd   # одна глава
quarto render                # вся книга
```

Результат попадает в `docs/`. После коммита и `git push` GitHub Pages обновляет сайт.

Три долгие главы заморожены (`freeze: true`): «Случайный лес» (`rf.qmd`), «Многоклассовая классификация» (`multiclass.qmd`) и «Глубокое обучение» (`dnn.qmd`). При сборке всей книги их код не выполняется, а результаты берутся из `book/_freeze/`. Чтобы пересчитать такую главу, соберите ее отдельно: `quarto render multiclass.qmd`. Для `dnn.qmd` нужны Python с TensorFlow и Keras и скачанный набор AG News (`textdata::dataset_ag_news()` в интерактивной сессии R):

```bash
source ~/.virtualenvs/r-keras3-env/bin/activate
cd book
quarto render dnn.qmd   # пересчитывает главу и обновляет book/_freeze/dnn
```

После этого закоммитьте `book/_freeze/` вместе с `docs/`.

## Главы и шпаргалки

| Глава | Шпаргалка |
|---|---|
| [Начало работы](https://locusclassicus.github.io/text_analysis/start.html) | — |
| [Таблицы. Опрятные данные](https://locusclassicus.github.io/text_analysis/tabular.html) | [tabular.R](scripts/tabular.R), [tabular-elegies.R](scripts/tabular-elegies.R) |
| [Визуализации](https://locusclassicus.github.io/text_analysis/plot.html) | [plot.R](scripts/plot.R), [plot-noveltm.R](scripts/plot-noveltm.R) |
| [Циклы, условия, функции](https://locusclassicus.github.io/text_analysis/iterate.html) | [iterate.R](scripts/iterate.R), [iterate-hp.R](scripts/iterate-hp.R) |
| [Импорт: JSON](https://locusclassicus.github.io/text_analysis/json.html) | [json.R](scripts/json.R) |
| [Разметка TEI XML](https://locusclassicus.github.io/text_analysis/xml.html) | [xml.R](scripts/xml.R) |
| [Публикационная система Quarto](https://locusclassicus.github.io/text_analysis/share.html) | [share.qmd](scripts/share.qmd) |
| [Регулярные выражения](https://locusclassicus.github.io/text_analysis/regex.html) | [regex.R](scripts/regex.R) |
| [Веб-скрапинг](https://locusclassicus.github.io/text_analysis/scrape.html) | [scrape.R](scripts/scrape.R) |
| [Токенизация и лемматизация](https://locusclassicus.github.io/text_analysis/tokenize.html) | [tokenize.R](scripts/tokenize.R) |
| [Векторные представления слов](https://locusclassicus.github.io/text_analysis/embed.html) | [embed.R](scripts/embed.R) |
| [Векторные представления текстов](https://locusclassicus.github.io/text_analysis/textvec.html) | [textvec.R](scripts/textvec.R) |
| [Эмоциональная тональность](https://locusclassicus.github.io/text_analysis/sentiment.html) | — |
| [Тематическое моделирование c LDA](https://locusclassicus.github.io/text_analysis/lda.html) | [lda.R](scripts/lda.R) |
| [Контроль версий с Git](https://locusclassicus.github.io/text_analysis/git.html) | [git.txt](scripts/git.txt) |
| [Кластеризация и метод главных компонент](https://locusclassicus.github.io/text_analysis/cluster.html) | — |
| [Стилометрический анализ с пакетом {stylo}](https://locusclassicus.github.io/text_analysis/stylo.html) | — |
| [Консенсусные деревья и сети](https://locusclassicus.github.io/text_analysis/consensus.html) | — |
| [Сетевые данные в {igraph}](https://locusclassicus.github.io/text_analysis/igraph.html) | — |
| [Графический дизайн сетей с {ggraph} и {visNetwork}](https://locusclassicus.github.io/text_analysis/ggraph.html) | — |
| [Анализ сетей и обнаружение сообществ](https://locusclassicus.github.io/text_analysis/dracor.html) | дополнительный пример: [dracor-medici.R](scripts/dracor-medici.R) |
| [Пространственные данные в R](https://locusclassicus.github.io/text_analysis/maps.html) | — |
| [Интерактивные карты с {leaflet}](https://locusclassicus.github.io/text_analysis/leaflet.html) | — |
| [Регрессионный анализ](https://locusclassicus.github.io/text_analysis/regression.html) | — |
| [Регрессионные модели: SVR](https://locusclassicus.github.io/text_analysis/multivar.html) | — |
| [Бинарная классификация](https://locusclassicus.github.io/text_analysis/classification.html) | — |
| [Случайный лес](https://locusclassicus.github.io/text_analysis/rf.html) | — |
| [Многоклассовая классификация](https://locusclassicus.github.io/text_analysis/multiclass.html) | — |
| [Глубокое обучение](https://locusclassicus.github.io/text_analysis/dnn.html) | — |
| [Приложения Shiny](https://locusclassicus.github.io/text_analysis/shiny.html) | — |
| [LLM в обработке и анализе данных](https://locusclassicus.github.io/text_analysis/llm.html) | [llm-01-start.R](scripts/llm-01-start.R) … [llm-06-errors.R](scripts/llm-06-errors.R), [llm-discuss.txt](scripts/llm-discuss.txt), [llm-ollama.txt](scripts/llm-ollama.txt) |

Шпаргалки запускаются из корня репозитория: пути в них начинаются с `files/` и `data/`.

## Данные

Студенты скачивают данные по ссылкам из глав: все файлы лежат в этом репозитории. В части глав ссылки еще ведут на `text_analysis_2024` — это прежнее название этого репозитория, GitHub перенаправляет такие ссылки сюда.

Не входят в репозиторий: рабочие файлы прежних занятий по векторам (`files/embeddings/`), полные векторы отрывков ELTeC (`data/eltec_vectors_768.rds`) и результаты обучения моделей в `data/`, которые нужны только для пересчета замороженных глав (для rf это `tree_rs`, `rf_rs`, `xgb_rs`, `xgb_fit`, `texts_baked`; часть из них больше 100 МБ, предела GitHub).

## Как готовились данные (helper_scripts)

| Скрипт | Результат | Глава |
|---|---|---|
| [NovelTM.R](helper_scripts/NovelTM.R) | `data/noveltm.Rdata` | plot |
| [prepare_sent_data.R](helper_scripts/prepare_sent_data.R) | `data/liza_tbl.Rdata` | sentiment |
| [lenta.R](helper_scripts/lenta.R) | `data/news.Rdata` | lda (через `news_tokens_pruned`) |
| [lenta-tokens.R](helper_scripts/lenta-tokens.R) | `data/news_tokens_pruned.Rdata` | lda |
| [eltec.R](helper_scripts/eltec.R) | `data/eltec_chapters.rds` (100 романов ELTeC-eng) | embed, textvec |
| [eltec-passages.R](helper_scripts/eltec-passages.R) | `data/eltec_passages.rds` (62 тыс. отрывков по 200 слов) и `data/eltec_vectors_256.rds` (их векторы EmbeddingGemma; нужна Ollama, около полутора часов) | textvec |
| [eltec-bible.R](helper_scripts/eltec-bible.R) | `data/bible.rds` (Библия в трех переводах) и `data/bible_quotes.rds` (дословные библейские цитаты в романах) | textvec |
| [chromote_coins.R](helper_scripts/chromote_coins.R) | `data/byzcoins.Rdata` | leaflet |
| [shchedrin.R](helper_scripts/shchedrin.R) | `tales_text.Rdata` (сказки Салтыкова-Щедрина) | домашнее задание к tokenize |
| [gore_ot_uma.R](helper_scripts/gore_ot_uma.R) | разбор `griboedov.xml` пакетом `{XML}` | xml |
| [linear.R](helper_scripts/linear.R), [logit.R](helper_scripts/logit.R) | `images/linear.png`, `images/logit.png` | regression, multiclass |
| [svm.R](helper_scripts/svm.R), [svr.R](helper_scripts/svr.R) | `images/svm.png`, `images/svr.png` | multiclass, multivar |
