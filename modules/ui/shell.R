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
