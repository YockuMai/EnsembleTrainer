# MathJax — локальная копия

Версия: **3.2.2** (es5, сборка `tex-chtml`).

Источник: <https://cdn.jsdelivr.net/npm/mathjax@3.2.2/es5/>

Лицензия: Apache License 2.0 (<https://www.apache.org/licenses/LICENSE-2.0>).

## Состав

```
es5/tex-chtml.js                  # сам движок (TeX -> CHTML)
es5/output/chtml/fonts/woff-v2/   # шрифты формул (23 .woff)
```

Каталог отдаётся приложению по префиксу `vendor/` (регистрируется в
`register_ui_assets()` в `modules/ui/theme.R`), поэтому страница не
обращается в интернет: `loader.paths.mathjax` в `mathjax_config_js()`
указывает на `vendor/mathjax/es5`, а шрифты MathJax ищет рядом —
в `output/chtml/fonts/woff-v2/`.

## Обновление версии

1. Скачать `es5/tex-chtml.js` и каталог `es5/output/chtml/fonts/woff-v2/`
   из npm-пакета `mathjax` нужной версии.
2. Заменить файлы целиком, сохранив структуру каталогов.
3. Поднять параметр `?v=` у `<script src="vendor/mathjax/es5/tex-chtml.js">`
   в `modules/mainModule.R`, чтобы браузер не взял старый файл из кеша.
