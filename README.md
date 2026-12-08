# Econometrics final project: Hedonic pricing of laptops

Груповий проєкт з курсу Introduction to Econometrics (KSE, 2026-2027). Датасет: `data/laptop_prices.csv`.

## Структура

```
econometrics_final_project/
├── data/
│   └── laptop_prices.csv               ніхто не змінює вручну
├── sections/
│   ├── 00_intro_lit.Rmd                Єлизавета: Introduction, Literature Review
│   ├── 01_data_cleaning.Rmd            Марія
│   ├── 02_eda_visuals.Rmd              Володимир
│   ├── 03_ols_models.Rmd               Владислав
│   ├── 04_diagnostics_robust.Rmd       Анастасія
│   └── 05_conclusion.Rmd               Єлизавета: Conclusion
├── appendix/
│   └── ai_log.Rmd                      Олег: AI Appendix
├── main_report.Rmd                     Олег: збирає весь звіт
├── README.md
├── .gitignore
└── econometrics_final_project.Rproj
```

## Перший запуск

1. Клонуйте репозиторій через GitHub Desktop. Повна інструкція: [GitHub setup](https://claude.ai/artifact/5EsHHc9jKLXR4YJaLbs6pE).
2. Відкрийте файл `econometrics_final_project.Rproj`. RStudio відкриє проєкт у правильній папці.
3. Встановіть пакети одним рядком у консолі:

```r
install.packages(c("tidyverse", "here", "lmtest", "sandwich", "car", "modelsummary"))
```

4. Відкрийте `main_report.Rmd` і натисніть Knit. Звіт має зібратися без помилок.

## Робочий процес

1. GitHub Desktop: Fetch origin, потім Pull origin.
2. Редагуйте тільки свій файл у `sections/`.
3. Commit з коротким описом, що ви зробили.
4. Push origin.

Щоб працювати над своїм файлом окремо, спочатку запустіть попередні модулі. Відкрийте `01_data_cleaning.Rmd` і натисніть Run All. Для Анастасії: потім Run All у `03_ols_models.Rmd`.

## Правила

- Кожен редагує тільки свій файл. Щоб змінити чужий файл, спершу напишіть власнику.
- Child-файли не мають YAML-шапки і не викликають `library()`. Усі пакети підключаються в `main_report.Rmd`. Потрібен новий пакет: напишіть Олегу.
- Усі шляхи пишемо через `here::here()`, наприклад `here::here("data", "laptop_prices.csv")`.
- Назви чанків починаються з номера модуля: `m2-`, `m3-`, `m4-`, `m5-`. Однакові назви в різних файлах ламають Knit.
- Тимчасові об'єкти мають префікс модуля: `clean_`, `eda_`, `ols_`, `diag_`. Об'єкти з контракту нижче перезаписує тільки їхній власник.
- У чанках з випадковими числами першим рядком пишемо `set.seed()`.
- Не комітьте `.html`, `.RData`, `.Rhistory`. `.gitignore` уже блокує ці файли.

## Контракт назв об'єктів

| Об'єкт | Що це | Створює |
|---|---|---|
| `df_raw` | сирі дані | Марія, `01_data_cleaning.Rmd` |
| `df_clean` | очищені дані | Марія, `01_data_cleaning.Rmd` |
| `ln_price` | колонка в `df_clean`, `log(Price_euros)` | Марія, `01_data_cleaning.Rmd` |
| `m1_base` | базова модель | Владислав, `03_ols_models.Rmd` |
| `m2_tech` | модель з апаратними контролями | Владислав, `03_ols_models.Rmd` |
| `m3_full` | повна модель з брендом і сегментом | Владислав, `03_ols_models.Rmd` |
| `m4_inter` | модель із взаємодіями | Анастасія, `04_diagnostics_robust.Rmd` |

## AI Log

Кожен зберігає промпти й ключові відповіді ШІ та передає їх Олегу. Олег додає їх у `appendix/ai_log.Rmd`.
