# modules/ui/shell.R
# ---------------------------------------------------------------------------
# Общий каркас страниц: шапка с навигацией и меню пользователя.
# Все inputId сохранены прежними (home_btn, menu_learning_btn,
# menu_research_btn, history_btn, logout_btn), чтобы серверная логика
# маршрутизации в mainModule.R продолжила работать без изменений.
# ---------------------------------------------------------------------------

app_header <- function() {
  div(class = "app-header",
    div(class = "app-header-inner",
      # Логотип — возврат к выбору режима
      actionLink(
        "home_btn",
        class = "app-title",
        div(class = "logo-icon", icon("graduation-cap")),
        div(class = "app-title-text",
          span(class = "app-title-main", "Ensemble Trainer"),
          span(class = "app-title-sub", "ML Studio")
        )
      ),
      # Основная навигация
      tags$nav(
        class = "app-nav",
        actionLink(
          "menu_learning_btn",
          class = "app-nav-link",
          `data-page` = "learning",
          tagList(icon("graduation-cap"), span("Обучение"))
        ),
        actionLink(
          "menu_research_btn",
          class = "app-nav-link",
          `data-page` = "research",
          tagList(icon("flask"), span("Эксперименты"))
        ),
        actionLink(
          "history_btn",
          class = "app-nav-link",
          `data-page` = "history",
          tagList(icon("history"), span("История"))
        )
      ),
      div(class = "app-header-actions",
        actionLink(
          "logout_btn",
          class = "btn-logout",
          tagList(icon("sign-out"), span("Выйти"))
        )
      )
    )
  )
}

# Клиентские скрипты каркаса:
#   * подсветка активного пункта навигации по hash маршрута;
#   * переключение видимости пароля на странице входа.
app_js <- function() {
  "
(function () {
  function refreshNav() {
    var hash = (window.location.hash || '').toLowerCase();
    var links = document.querySelectorAll('.app-nav-link');
    for (var i = 0; i < links.length; i++) {
      var page = links[i].getAttribute('data-page');
      var active = !!page && hash.indexOf(page) !== -1;
      links[i].classList.toggle('is-active', active);
    }
  }

  window.togglePassword = function (button) {
    var field = button.closest('.password-field');
    if (!field) return;
    var input = field.querySelector('input');
    if (!input) return;
    var show = input.type === 'password';
    input.type = show ? 'text' : 'password';
    button.classList.toggle('is-active', show);
  };

  // Таблицы DataTables, отрисованные внутри скрытых вкладок, получают нулевую
  // ширину контейнера и «съёживаются» (шапка наезжает на данные). При показе
  // вкладки/страницы пересчитываем ширины колонок.
  function adjustDataTables() {
    try {
      if (!window.jQuery || !jQuery.fn || !jQuery.fn.dataTable || !jQuery.fn.dataTable.tables) return;
      jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
    } catch (e) { /* DataTables ещё не загружен — пропускаем */ }
  }

  function scheduleAdjust() {
    setTimeout(adjustDataTables, 60);
    setTimeout(adjustDataTables, 350);
  }

  if (window.jQuery) {
    jQuery(document).on('shown.bs.tab shown.bs.collapse shown.bs.modal', scheduleAdjust);
    jQuery(document).on('click', '.nav-tabs a, .nav-tabs .nav-link, .nav-pills a, .nav-pills .nav-link', scheduleAdjust);
    // Shiny отправляет shiny:value как jQuery-событие — addEventListener его не видит
    jQuery(document).on('shiny:value shiny:connected', scheduleAdjust);
  }
  window.addEventListener('hashchange', scheduleAdjust);
  document.addEventListener('shiny:value', scheduleAdjust);
  window.addEventListener('resize', function () { setTimeout(adjustDataTables, 120); });

  window.addEventListener('hashchange', refreshNav);
  document.addEventListener('shiny:connected', refreshNav);
  setTimeout(refreshNav, 400);
})();
"
}

# Конфигурация MathJax (движок подключается из www/vendor/mathjax).
# Формулы в уроках записываются в TeX-разметке: \( ... \) — в строке текста,
# \[ ... \] — отдельным блоком (см. math_inline()/math_block() в
# R/lessons_data.R).
mathjax_config_js <- function() {
  r"---(
window.MathJax = {
  loader: { paths: { mathjax: "vendor/mathjax/es5" } },
  tex: {
    inlineMath: [["\\(", "\\)"]],
    displayMath: [["$$", "$$"], ["\\[", "\\]"]],
    processEscapes: true
  },
  options: {
    skipHtmlTags: ["script", "noscript", "style", "textarea", "pre", "code"]
  },
  startup: { typeset: true }
};
)---"
}

# Повторная отрисовка формул: Shiny заменяет содержимое uiOutput при смене
# урока и при переходе между вопросами теста, поэтому после каждого
# обновления страницы нужно вызвать typesetPromise() заново.
mathjax_typeset_js <- function() {
  r"---(
(function () {
  var timer = null;
  var busy = false;
  var attempts = 0;

  function hasTex(text) {
    return text.indexOf('\\(') !== -1 || text.indexOf('\\[') !== -1 ||
           text.indexOf('$$') !== -1;
  }

  function typesetNow() {
    if (!window.MathJax || !window.MathJax.startup || !MathJax.startup.promise) {
      // MathJax ещё не загрузился — подождём и попробуем снова
      if (attempts++ < 20) setTimeout(typesetNow, 300);
      return;
    }
    attempts = 0;
    if (busy) return;
    busy = true;
    MathJax.startup.promise
      .then(function () { return MathJax.typesetPromise(); })
      .catch(function () { /* ошибка в формуле не должна ломать страницу */ })
      .then(function () { busy = false; });
  }

  function schedule() {
    if (timer) clearTimeout(timer);
    timer = setTimeout(typesetNow, 60);
  }

  function onMutations(records) {
    for (var i = 0; i < records.length; i++) {
      var added = records[i].addedNodes;
      for (var j = 0; j < added.length; j++) {
        var node = added[j];
        if (node.nodeType === 3 && hasTex(node.nodeValue || '')) {
          schedule();
          return;
        }
        if (node.nodeType === 1 && hasTex(node.textContent || '')) {
          schedule();
          return;
        }
      }
    }
  }

  // Shiny отправляет shiny:value как jQuery-событие ($(...).trigger(evt)),
  // поэтому document.addEventListener его не получает — нужен jQuery.
  if (window.jQuery) {
    jQuery(document).on('shiny:value shiny:connected shiny:recalculated',
                        schedule);
    jQuery(document).on('shiny:value', function () { attempts = 0; });
  }
  document.addEventListener('shiny:value', schedule);
  document.addEventListener('shiny:connected', schedule);
  window.addEventListener('load', schedule);
  window.addEventListener('hashchange', schedule);

  // Страховка: следим за появлением новой TeX-разметки в DOM. После
  // отрисовки MathJax заменяет исходный текст, поэтому повторных
  // срабатываний (и зацикливания) не возникает.
  if (window.MutationObserver) {
    new MutationObserver(onMutations).observe(document.documentElement, {
      childList: true,
      subtree: true
    });
  }
})();
)---"
}
