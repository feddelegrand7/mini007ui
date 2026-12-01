// mini007ui - small client-side helpers.
(function () {
  // Clickable lists: an element with `data-input` contains items with
  // `data-value`; clicking an item marks it active and sends its value to the
  // Shiny input named by `data-input`.
  $(document).on('click', '[data-input] [data-value]', function () {
    var item = $(this);
    var list = item.closest('[data-input]');
    list.find('[data-value]').removeClass('active');
    item.addClass('active');
    Shiny.setInputValue(list.data('input'), item.data('value'), { priority: 'event' });
  });

  // Buttons that send an action for a given key, e.g. HITL review decisions.
  $(document).on('click', '[data-action-input]', function () {
    var btn = $(this);
    Shiny.setInputValue(
      btn.data('action-input'),
      { key: String(btn.data('key')), action: String(btn.data('action')) },
      { priority: 'event' }
    );
  });

  // Ctrl/Cmd + Enter in a textarea clicks the button named in `data-submit`.
  $(document).on('keydown', 'textarea', function (e) {
    if ((e.ctrlKey || e.metaKey) && e.key === 'Enter') {
      var target = $(this).closest('[data-submit]').data('submit');
      if (target) {
        e.preventDefault();
        $(this).trigger('change');
        setTimeout(function () { $('#' + target).trigger('click'); }, 50);
      }
    }
  });

  // Keep chat logs scrolled to the latest message.
  $(document).on('shiny:value', function (e) {
    if (/chat_log$/.test(e.name)) {
      setTimeout(function () {
        var body = document.getElementById(e.name);
        body = body && body.closest('.m7-chat-body');
        if (body) body.scrollTop = body.scrollHeight;
      }, 30);
    }
  });
})();
