/* cardiometR: browser-side behaviour of the Shiny interface. */
(function () {
  'use strict';

  // ---- Language -----------------------------------------------------------
  // Static text carries its translation key in data-i18n. Attributes use
  // data-i18n-attr="placeholder:key;aria-label:key".
  function setLanguage(data) {
    document.documentElement.lang = data.language;
    document.querySelectorAll('[data-i18n]').forEach(function (el) {
      var text = data.labels[el.getAttribute('data-i18n')];
      if (text) el.textContent = text;
    });
    document.querySelectorAll('[data-i18n-attr]').forEach(function (el) {
      el.getAttribute('data-i18n-attr').split(';').forEach(function (pair) {
        var parts = pair.split(':');
        var text = data.labels[parts[1]];
        if (text) el.setAttribute(parts[0], text);
      });
    });
  }

  // ---- Navigation ---------------------------------------------------------
  // data-goto="results" opens a tab; "results:thresholds" also opens a view.
  function goTo(target) {
    var parts = target.split(':');
    var tab = document.querySelector('.navbar .nav-link[data-value="' + parts[0] + '"]');
    if (tab) tab.click();
    if (parts[1]) {
      var view = document.querySelector(
        '.tab-pane[data-value="' + parts[0] + '"] .nav-link[data-value="' + parts[1] + '"]'
      );
      if (view) view.click();
    }
  }

  document.addEventListener('click', function (event) {
    var button = event.target.closest('[data-goto]');
    if (button) goTo(button.getAttribute('data-goto'));
  });

  // A tab opens at its top, and the menu closes after a choice on a phone.
  document.addEventListener('shown.bs.tab', function (event) {
    if (!event.target.closest('.navbar')) return;
    window.scrollTo(0, 0);
    var menu = document.querySelector('.navbar-collapse.show');
    if (menu && window.bootstrap) {
      window.bootstrap.Collapse.getOrCreateInstance(menu).hide();
    }
  });

  // ---- File drop ----------------------------------------------------------
  // Shiny accepts a dropped file only on the input group itself. The whole
  // outlined area looks like a target, so it is made one.
  function dropZone(event) {
    var zone = event.target.closest && event.target.closest('.dropzone');
    if (!zone || event.target.closest('.input-group')) return null;
    return zone;
  }

  document.addEventListener('dragover', function (event) {
    var zone = event.target.closest && event.target.closest('.dropzone');
    if (!zone) return;
    event.preventDefault();
    zone.classList.add('is-over');
  });
  document.addEventListener('dragleave', function (event) {
    var zone = event.target.closest && event.target.closest('.dropzone');
    if (zone && !zone.contains(event.relatedTarget)) zone.classList.remove('is-over');
  });
  document.addEventListener('drop', function (event) {
    document.querySelectorAll('.dropzone.is-over').forEach(function (el) {
      el.classList.remove('is-over');
    });
    var zone = dropZone(event);
    if (!zone || !event.dataTransfer || !event.dataTransfer.files.length) return;
    event.preventDefault();
    var input = zone.querySelector('input[type="file"]');
    input.files = event.dataTransfer.files;
    input.dispatchEvent(new Event('change', { bubbles: true }));
  });

  // ---- Messages from the server -------------------------------------------
  function register() {
    Shiny.addCustomMessageHandler('set_language', setLanguage);
    Shiny.addCustomMessageHandler('toggle_class', function (data) {
      var el = document.getElementById(data.id);
      if (el) el.classList.toggle(data.class, !!data.on);
    });
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) register();
  else document.addEventListener('DOMContentLoaded', register);
})();
