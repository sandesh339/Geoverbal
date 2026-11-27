(function () {
  'use strict';

  // The server does its work in background R processes and tells this page
  // when it is busy ("gv_busy") and when it is done ("gv_idle"). Nothing here
  // waits on an animation, so the page cannot lock itself.
  var pending = false;
  var requestId = 0;
  var seen = new Set();
  var firstRender = true;
  var stick = true;

  function byId(id) { return document.getElementById(id); }
  function appEl() { return document.querySelector('.gv-app'); }
  function paneEl() { return document.querySelector('.gv-main'); }

  function scrollToEnd(force) {
    var pane = paneEl();
    if (!pane) return;
    if (force) stick = true;
    if (stick) pane.scrollTop = pane.scrollHeight;
  }

  function setSidebar(open) {
    var app = appEl();
    var sidebar = byId('project_sidebar');
    var toggle = byId('toggle_data');
    if (!app || !sidebar || !toggle) return;
    app.classList.toggle('gv-sidebar-open', open);
    toggle.setAttribute('aria-expanded', String(open));
    sidebar.setAttribute('aria-hidden', String(!open));
    if (open) {
      sidebar.removeAttribute('inert');
      byId('close_data').focus();
    } else {
      sidebar.setAttribute('inert', '');
    }
  }

  // Drawn by the browser the moment a request starts, and kept last in the
  // conversation, so there is always visible feedback and a way to stop.
  function indicator() {
    var el = byId('gv_working');
    if (!el) {
      var host = document.querySelector('.gv-conversation');
      if (!host) return null;
      el = document.createElement('div');
      el.id = 'gv_working';
      el.className = 'gv-working';
      el.setAttribute('role', 'status');
      el.innerHTML =
        '<span class="gv-working-dots"><i></i><i></i><i></i></span>' +
        '<span class="gv-working-text"></span>' +
        '<button type="button" id="gv_stop" class="gv-stop">Stop</button>';
      host.appendChild(el);
    }
    return el;
  }

  function setBusy(on, label, stoppable) {
    pending = on;
    var send = byId('plan');
    if (send) send.disabled = on;
    var el = indicator();
    if (!el) return;
    if (on) {
      el.querySelector('.gv-working-text').textContent = label || 'Thinking\u2026';
      el.querySelector('.gv-stop').style.display =
        stoppable === false ? 'none' : '';
      el.classList.add('gv-working-on');
      scrollToEnd(true);
    } else {
      el.classList.remove('gv-working-on');
    }
  }

  function showSubmittedMessage(text) {
    var history = byId('history');
    if (!history) return;
    var empty = history.querySelector('.gv-empty');
    if (empty) empty.remove();
    var message = document.createElement('div');
    message.className = 'gv-message gv-user gv-optimistic';
    var body = document.createElement('div');
    body.className = 'gv-message-body';
    var paragraph = document.createElement('p');
    paragraph.textContent = text;
    body.appendChild(paragraph);
    message.appendChild(body);
    history.appendChild(message);
  }

  function submit() {
    var prompt = byId('prompt');
    if (!prompt || pending) return;
    var text = prompt.value.trim();
    if (!text) {
      prompt.focus();
      return;
    }
    if (!window.Shiny || !Shiny.setInputValue) return;
    showSubmittedMessage(text);
    setBusy(true, 'Thinking\u2026', true);
    prompt.value = '';
    prompt.dispatchEvent(new Event('input', {bubbles: true}));
    setSidebar(false);
    Shiny.setInputValue('chat_submit',
      {text: text, request_id: ++requestId}, {priority: 'event'});
  }

  function copyText(text, button) {
    var label = button.textContent;
    function done(ok) {
      button.textContent = ok ? 'Copied' : 'Copy failed';
      window.setTimeout(function () { button.textContent = label; }, 1400);
    }
    function fallback() {
      var area = document.createElement('textarea');
      area.value = text;
      area.style.position = 'fixed';
      area.style.opacity = '0';
      document.body.appendChild(area);
      area.select();
      var ok = false;
      try { ok = document.execCommand('copy'); } catch (e) { ok = false; }
      document.body.removeChild(area);
      done(ok);
    }
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(text).then(function () { done(true); },
                                               fallback);
    } else {
      fallback();
    }
  }

  function codeFor(button) {
    var wrap = button.closest('.gv-code-wrap');
    var pre = wrap ? wrap.querySelector('pre') : null;
    return pre ? pre.textContent : '';
  }

  function openLightbox(src) {
    closeLightbox();
    var box = document.createElement('div');
    box.className = 'gv-lightbox';
    box.setAttribute('role', 'dialog');
    box.setAttribute('aria-label', 'Enlarged plot. Click or press Escape to close.');
    var image = document.createElement('img');
    image.src = src;
    image.alt = 'Enlarged analysis plot';
    box.appendChild(image);
    document.body.appendChild(box);
  }

  function closeLightbox() {
    var box = document.querySelector('.gv-lightbox');
    if (box) box.remove();
  }

  document.addEventListener('click', function (event) {
    var target = event.target;
    if (!target.closest) return;
    if (target.closest('.gv-lightbox')) {
      closeLightbox();
    } else if (target.closest('#toggle_data')) {
      setSidebar(!appEl().classList.contains('gv-sidebar-open'));
    } else if (target.closest('#close_data, .gv-sidebar-backdrop')) {
      setSidebar(false);
    } else if (target.closest('#plan')) {
      event.preventDefault();
      submit();
    } else if (target.closest('#gv_stop')) {
      if (window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue('stop', ++requestId, {priority: 'event'});
      }
    } else if (target.closest('#choose_sources')) {
      if (document.querySelector('#choice_sources input:checked')) {
        setBusy(true, 'Thinking\u2026', true);
      }
    } else if (target.closest('#run')) {
      setBusy(true, 'Running code\u2026', true);
    } else if (target.closest('#revise_failed, #to_code')) {
      setBusy(true, 'Thinking\u2026', true);
    } else if (target.closest('.gv-copy')) {
      var copyButton = target.closest('.gv-copy');
      copyText(codeFor(copyButton), copyButton);
    } else if (target.closest('.gv-open-code')) {
      var code = codeFor(target.closest('.gv-open-code'));
      if (code && window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue('open_code', {code: code, nonce: ++requestId},
                            {priority: 'event'});
      }
    } else if (target.closest('.gv-plot img')) {
      openLightbox(target.closest('.gv-plot img').src);
    }
  });

  document.addEventListener('keydown', function (event) {
    if (event.key === 'Escape') {
      if (document.querySelector('.gv-lightbox')) {
        closeLightbox();
        return;
      }
      var app = appEl();
      if (app && app.classList.contains('gv-sidebar-open')) {
        setSidebar(false);
        byId('toggle_data').focus();
      }
    }
    if (event.target && event.target.id === 'prompt' &&
        event.key === 'Enter' && !event.shiftKey && !event.isComposing) {
      event.preventDefault();
      submit();
    }
  });

  // New messages fade in once. A conversation restored at startup does not.
  function markNewMessages() {
    var history = byId('history');
    if (!history) return;
    var nodes = history.querySelectorAll('[data-message-id]');
    nodes.forEach(function (node) {
      var id = node.getAttribute('data-message-id');
      if (seen.has(id)) return;
      seen.add(id);
      if (!firstRender && !node.classList.contains('gv-user')) {
        node.classList.add('gv-new');
      }
    });
    if (nodes.length || history.querySelector('.gv-empty')) firstRender = false;
  }

  function registerHandlers() {
    if (!(window.Shiny && Shiny.addCustomMessageHandler)) {
      window.setTimeout(registerHandlers, 50);
      return;
    }
    Shiny.addCustomMessageHandler('gv_busy', function (message) {
      setBusy(true, message && message.label,
              !(message && message.stoppable === false));
    });
    // Shiny requires handlers to declare exactly one argument.
    Shiny.addCustomMessageHandler('gv_idle', function (message) {
      setBusy(false);
      window.setTimeout(function () { scrollToEnd(false); }, 60);
    });
    Shiny.addCustomMessageHandler('gv_reset', function (message) {
      seen = new Set();
      firstRender = false;
      setBusy(false);
    });
    if (window.jQuery) {
      window.jQuery(document).on('shiny:disconnected', function () {
        setBusy(false);
      });
    }
  }

  function start() {
    registerHandlers();
    var pane = paneEl();
    var conversation = document.querySelector('.gv-conversation');
    if (pane) {
      pane.addEventListener('scroll', function () {
        var distance = pane.scrollHeight - pane.scrollTop - pane.clientHeight;
        stick = distance < 140;
      });
    }
    if (conversation) {
      // Follow new content to the bottom unless the reader has scrolled up.
      new MutationObserver(function () {
        markNewMessages();
        scrollToEnd(false);
      }).observe(conversation, {childList: true, subtree: true});
      conversation.addEventListener('load', function () {
        scrollToEnd(false);
      }, true);
      markNewMessages();
    }
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', start);
  } else {
    start();
  }
}());
