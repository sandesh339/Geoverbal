(function () {
  'use strict';

  var shownMessages = new Set();
  var shownProposals = new Set();
  var completedAssistantId = null;
  var pending = false;
  var requestId = 0;

  function reducedMotion() {
    return window.matchMedia &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  }

  function scrollConversation(force) {
    var pane = document.querySelector('.gv-main');
    if (!pane) return;
    var distance = pane.scrollHeight - pane.scrollTop - pane.clientHeight;
    if (force || distance < 80) pane.scrollTop = pane.scrollHeight;
  }

  function setSidebar(open) {
    var app = document.querySelector('.gv-app');
    var sidebar = document.getElementById('project_sidebar');
    var toggle = document.getElementById('toggle_data');
    if (!app || !sidebar || !toggle) return;
    app.classList.toggle('gv-sidebar-open', open);
    toggle.setAttribute('aria-expanded', String(open));
    sidebar.setAttribute('aria-hidden', String(!open));
    if (open) {
      sidebar.removeAttribute('inert');
      document.getElementById('close_data').focus();
    } else {
      sidebar.setAttribute('inert', '');
    }
  }

  // R is busy while it plans or runs, so the page cannot update during that
  // time. This indicator is drawn by the browser before the request starts,
  // and sits last in the conversation, so it never looks frozen.
  function workingIndicator() {
    var el = document.getElementById('gv_working');
    if (!el) {
      var host = document.querySelector('.gv-conversation');
      if (!host) return null;
      el = document.createElement('div');
      el.id = 'gv_working';
      el.className = 'gv-working';
      el.setAttribute('role', 'status');
      el.innerHTML = '<span class="gv-working-dots"><i></i><i></i><i></i></span>' +
        '<span class="gv-working-text"></span>';
      host.appendChild(el);
    }
    return el;
  }

  function setPending(value, label) {
    pending = value;
    var button = document.getElementById('plan');
    if (button) button.disabled = value;
    var el = workingIndicator();
    if (!el) return;
    if (value) {
      el.querySelector('.gv-working-text').textContent = label || 'Thinking\u2026';
      el.classList.add('gv-working-on');
      scrollConversation(true);
    } else {
      el.classList.remove('gv-working-on');
    }
  }

  function animateText(node, fullText, maxTicks, delay, done) {
    var characters = Array.from(fullText);
    if (reducedMotion() || !characters.length) {
      node.textContent = fullText;
      done();
      return;
    }
    var step = Math.max(1, Math.ceil(characters.length / maxTicks));
    var position = 0;
    node.setAttribute('aria-label', fullText);
    node.setAttribute('aria-live', 'off');
    node.textContent = '';
    node.classList.add('gv-typing');
    function reveal() {
      if (!node.isConnected) {
        // The server re-rendered this node mid-animation. Finish the chain
        // anyway so the page never waits on a node that no longer exists.
        done();
        return;
      }
      position = Math.min(position + step, characters.length);
      node.textContent = characters.slice(0, position).join('');
      scrollConversation(false);
      if (position < characters.length) {
        window.setTimeout(reveal, delay);
      } else {
        node.classList.remove('gv-typing');
        node.removeAttribute('aria-label');
        done();
      }
    }
    reveal();
  }

  function revealProposal() {
    var panel = document.querySelector('#proposal .gv-panel');
    if (!panel || !completedAssistantId) return false;
    var id = panel.getAttribute('data-response-id');
    if (id !== completedAssistantId || shownProposals.has(id)) return false;
    shownProposals.add(id);
    var items = Array.from(panel.querySelectorAll('.gv-proposal-typewriter'));
    var contents = items.map(function (item) { return item.textContent; });
    items.forEach(function (item, index) {
      item.setAttribute('aria-label', contents[index]);
      item.textContent = '';
    });
    var app = document.querySelector('.gv-app');
    app.classList.remove('gv-awaiting-reply');
    app.classList.add('gv-proposal-typing');
    function next(index) {
      if (!panel.isConnected || index === items.length) {
        app.classList.remove('gv-proposal-typing');
        setPending(false);
        return;
      }
      animateText(items[index], contents[index], 70, 12, function () {
        next(index + 1);
      });
    }
    next(0);
    return true;
  }

  function finishAssistant(id) {
    completedAssistantId = id;
    var app = document.querySelector('.gv-app');
    if (app.classList.contains('gv-awaiting-result')) {
      app.classList.remove('gv-awaiting-result');
      setPending(false);
      return;
    }
    if (!revealProposal()) {
      app.classList.remove('gv-awaiting-reply');
      setPending(false);
    }
  }

  function showNewMessages() {
    var history = document.getElementById('history');
    if (!history) return;
    history.querySelectorAll('.gv-typewriter').forEach(function (node) {
      var id = node.getAttribute('data-message-id');
      if (shownMessages.has(id)) return;
      shownMessages.add(id);
      var text = node.textContent;
      scrollConversation(true);
      animateText(node, text, 100, 18, function () {
        finishAssistant(id);
      });
    });
  }

  function showSubmittedMessage(text) {
    var history = document.getElementById('history');
    if (!history) return;
    var empty = history.querySelector('.gv-empty');
    if (empty) empty.remove();
    var message = document.createElement('div');
    message.className = 'gv-message gv-user gv-optimistic';
    var avatar = document.createElement('span');
    avatar.className = 'gv-message-avatar';
    avatar.textContent = 'You';
    var body = document.createElement('div');
    body.className = 'gv-message-body';
    var label = document.createElement('strong');
    label.textContent = 'You';
    var paragraph = document.createElement('p');
    paragraph.textContent = text;
    body.appendChild(label);
    body.appendChild(paragraph);
    message.appendChild(avatar);
    message.appendChild(body);
    history.appendChild(message);
    scrollConversation(true);
  }

  function submit() {
    var prompt = document.getElementById('prompt');
    if (!prompt || pending) return;
    var text = prompt.value.trim();
    if (!text) {
      prompt.focus();
      return;
    }
    if (!window.Shiny || !Shiny.setInputValue) return;
    completedAssistantId = null;
    document.querySelector('.gv-app').classList.add('gv-awaiting-reply');
    setPending(true);
    showSubmittedMessage(text);
    prompt.value = '';
    prompt.dispatchEvent(new Event('input', {bubbles: true}));
    setSidebar(false);
    Shiny.setInputValue('chat_submit',
      {text: text, request_id: ++requestId}, {priority: 'event'});
  }

  document.addEventListener('click', function (event) {
    if (!event.target.closest) return;
    if (event.target.closest('#toggle_data')) {
      setSidebar(!document.querySelector('.gv-app')
        .classList.contains('gv-sidebar-open'));
    } else if (event.target.closest('#close_data, .gv-sidebar-backdrop')) {
      setSidebar(false);
    } else if (event.target.closest('#plan')) {
      event.preventDefault();
      submit();
    } else if (event.target.closest('#choose_sources')) {
      if (document.querySelector('#choice_sources input:checked')) {
        completedAssistantId = null;
        document.querySelector('.gv-app').classList.add('gv-awaiting-reply');
        setPending(true);
      }
    } else if (event.target.closest('#run')) {
      completedAssistantId = null;
      document.querySelector('.gv-app').classList.add('gv-awaiting-result');
      setPending(true, 'Running code\u2026');
    } else if (event.target.closest('#revise_failed, #to_code')) {
      completedAssistantId = null;
      document.querySelector('.gv-app').classList.add('gv-awaiting-reply');
      setPending(true);
    }
  });

  document.addEventListener('keydown', function (event) {
    var app = document.querySelector('.gv-app');
    if (event.key === 'Escape' && app &&
        app.classList.contains('gv-sidebar-open')) {
      setSidebar(false);
      document.getElementById('toggle_data').focus();
    }
    if (event.target && event.target.id === 'prompt' &&
        event.key === 'Enter' && !event.shiftKey && !event.isComposing) {
      event.preventDefault();
      submit();
    }
  });

  // The server sends this when it finished without adding a chat message
  // (for example, a choice that changed nothing), so Send never stays locked.
  function registerIdleHandler() {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('gv_idle', function (message) {
        function clearWaiting() {
          var app = document.querySelector('.gv-app');
          if (app) {
            app.classList.remove('gv-awaiting-reply', 'gv-awaiting-result',
                                 'gv-proposal-typing');
          }
        }
        // The server is done, so Send must work regardless of animations.
        setPending(false);
        if (message && message.immediate) {
          clearWaiting();
        } else {
          // Let the typing animation finish, then force the page unstuck.
          window.setTimeout(clearWaiting, 4000);
        }
      });
    } else {
      window.setTimeout(registerIdleHandler, 50);
    }
  }

  function start() {
    registerIdleHandler();
    var history = document.getElementById('history');
    var proposal = document.getElementById('proposal');
    if (history) {
      new MutationObserver(showNewMessages).observe(history, {childList: true});
      showNewMessages();
    }
    if (proposal) {
      new MutationObserver(revealProposal).observe(proposal, {childList: true});
      revealProposal();
    }
  }
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', start);
  } else {
    start();
  }
}());
