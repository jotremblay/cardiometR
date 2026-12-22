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
    setCalendarLanguage(data.language);
  }

  // The calendar draws its month and weekday names once, so they are redrawn.
  function setCalendarLanguage(language) {
    if (!window.jQuery) return;
    jQuery('.shiny-date-input input').each(function () {
      var picker = jQuery(this).data('datepicker');
      if (!picker) return;
      picker._process_options({ language: language });
      picker.picker.find('.datepicker-days thead .dow').parent().remove();
      picker.fillDow();
      picker.picker.find('.datepicker-months td').empty();
      picker.fillMonths();
      picker.update();
    });
  }

  // The dark mode button writes its own English name inside a shadow root, and
  // writes it again after each change of mode.
  function nameDarkModeButton() {
    var host = document.querySelector('bslib-input-dark-mode');
    if (!host) return;
    function apply() {
      var button = host.shadowRoot && host.shadowRoot.querySelector('button');
      var label = host.getAttribute('data-label');
      if (!button || !label) return;
      ['title', 'aria-label'].forEach(function (name) {
        if (button.getAttribute(name) !== label) button.setAttribute(name, label);
      });
      var pressed = String(document.documentElement.getAttribute('data-bs-theme') === 'dark');
      if (button.getAttribute('aria-pressed') !== pressed) button.setAttribute('aria-pressed', pressed);
    }
    window.customElements.whenDefined('bslib-input-dark-mode').then(function () {
      return host.updateComplete;
    }).then(function () {
      apply();
      var observer = new MutationObserver(apply);
      observer.observe(host.shadowRoot, { subtree: true, childList: true, attributes: true });
      observer.observe(host, { attributes: true });
      observer.observe(document.documentElement, { attributes: true, attributeFilter: ['data-bs-theme'] });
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
    // The button that was pressed is now hidden, so the focus moves to the
    // page that opened.
    var panes = document.querySelectorAll('.tab-pane.active[data-value="' + (parts[1] || parts[0]) + '"]');
    var pane = panes[panes.length - 1];
    if (pane) {
      pane.setAttribute('tabindex', '-1');
      pane.focus({ preventScroll: true });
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

  // ---- Sliders ------------------------------------------------------------
  // The slider library has no accessible name or value. It also simulates a
  // click when it receives the focus, which moves the value by a few steps:
  // the Tab key alone would then change a threshold.
  function sliderParts(line) {
    var box = line.closest('.shiny-input-container');
    var input = box && box.querySelector('input.js-range-slider');
    var slider = input && window.jQuery && jQuery(input).data('ionRangeSlider');
    return slider ? { box: box, input: input, slider: slider } : null;
  }

  function describeSlider(box) {
    var line = box.querySelector('.irs-line');
    var parts = line && sliderParts(line);
    if (!parts) return;
    var state = parts.slider.result;
    line.setAttribute('role', 'slider');
    line.setAttribute('aria-labelledby', parts.input.id + '-label');
    line.setAttribute('aria-valuemin', state.min);
    line.setAttribute('aria-valuemax', state.max);
    line.setAttribute('aria-valuenow', state.from);
  }

  // The library rebuilds its elements on every update from the server.
  function watchSliders() {
    document.querySelectorAll('input.js-range-slider').forEach(function (input) {
      var box = input.closest('.shiny-input-container');
      describeSlider(box);
      new MutationObserver(function () { describeSlider(box); })
        .observe(box, { childList: true, subtree: true, characterData: true });
    });
  }

  document.addEventListener('focus', function (event) {
    if (event.target.matches && event.target.matches('.irs-line')) {
      event.stopImmediatePropagation();
    }
  }, true);

  document.addEventListener('keydown', function (event) {
    // Shortcuts of the browser and of the system use these keys too.
    if (event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return;
    if (!event.target.matches || !event.target.matches('.irs-line')) return;
    var parts = sliderParts(event.target);
    if (!parts) return;
    var state = parts.slider.result;
    var step = parts.slider.options.step;
    var next = {
      ArrowRight: state.from + step, ArrowUp: state.from + step,
      ArrowLeft: state.from - step, ArrowDown: state.from - step,
      PageUp: state.from + 10 * step, PageDown: state.from - 10 * step,
      Home: state.min, End: state.max
    }[event.key];
    if (next === undefined) return;
    event.preventDefault();
    event.stopImmediatePropagation();
    parts.slider.update({ from: Math.min(state.max, Math.max(state.min, next)) });
    jQuery(parts.input).trigger('change');
    var line = parts.box.querySelector('.irs-line');
    if (line) line.focus({ preventScroll: true });
  }, true);

  // ---- Threshold methods --------------------------------------------------
  // "Use" is replaced by "In use" when the table is drawn again. The focus
  // follows, so the keyboard position is kept and the change is announced.
  var usedMethod = null;
  document.addEventListener('click', function (event) {
    var button = event.target.closest('[data-keep]');
    if (button) usedMethod = button.getAttribute('data-keep');
  });
  function focusUsedMethod() {
    if (!usedMethod) return;
    var mark = document.querySelector('[data-kept="' + usedMethod + '"]');
    if (!mark) return;
    usedMethod = null;
    mark.focus({ preventScroll: true });
  }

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
  function start() {
    nameDarkModeButton();
    watchSliders();
    if (window.jQuery) {
      jQuery(document).on('shiny:value', function (event) {
        if (event.name === 'thresholds-method_cards') setTimeout(focusUsedMethod, 50);
      });
      jQuery(document).on('shiny:connected', function () { setTimeout(describeSliders, 0); });
    }
  }
  function describeSliders() {
    document.querySelectorAll('input.js-range-slider').forEach(function (input) {
      describeSlider(input.closest('.shiny-input-container'));
    });
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start);
  else start();

  if (window.Shiny && Shiny.addCustomMessageHandler) register();
  else document.addEventListener('DOMContentLoaded', register);
})();
