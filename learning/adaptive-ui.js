'use strict';
(function () {
  const E = window.AdaptiveEngine;
  const H = window.AdaptiveUIHelpers;
  const V = window.AdaptiveUIViews;
  const {uid, node, button} = H;

  function mount(root, course) {
    const model = E.compile(course);
    let storage;
    try { storage = window.localStorage; } catch {}
    const store = E.makeStore(storage, course.id);
    for (const evidence of course.legacy || []) E.record(model, store, {...evidence, method: 'legacy'});
    const saved = store.read('settings') || {};
    let settings = {
      minutes: E.clamp(Number(saved.minutes) || 15, 5, 90),
      goal: Object.hasOwn(E.GOALS, saved.goal) ? saved.goal : 'balanced',
      topic: course.topics.some(topic => topic.id === saved.topic) ? saved.topic : '',
      examDate: /^\d{4}-\d{2}-\d{2}$/.test(saved.examDate || '') ? saved.examDate : '',
      focus: Boolean(saved.focus)
    };
    let session = store.read('active');
    let analysis = E.build(model, store.events());
    let page = session && !session.finished ? 'session' : 'home';
    let notice = '';
    let refreshPending = false;
    let clock = null;
    let clockTick = null;

    const current = () => session?.steps[session.steps.length - 1];
    function sync() { analysis = E.build(model, store.events()); }
    function saveSession() { store.write('active', session); }

    function stopClock() {
      if (clock === null) return;
      clearInterval(clock);
      clock = null;
      const fn = clockTick;
      clockTick = null;
      if (fn) fn();
    }

    function startClock(fn) {
      stopClock();
      clockTick = fn;
      clock = setInterval(fn, 1000);
    }

    function openPage(target) {
      if (target === 'session') session = store.read('active');
      page = target;
      sync();
      render(true);
    }

    function start() {
      const latest = store.read('active');
      if (latest && !latest.finished) {
        openPage('session');
        return;
      }
      const now = Date.now();
      sync();
      const plan = E.planSession(model, analysis, settings, now);
      session = {
        id: uid(), startedAt: now, settings: {...settings}, plan, steps: [], retries: [],
        spent: 0, completed: null, finished: false, nextBreak: 25 * 60
      };
      const step = E.nextStep(model, analysis, session, now);
      if (!step) {
        notice = '現在の条件では復習期限の項目や新規項目がありません。学習範囲を変えるか、次の復習日を確認してください。';
        render(true);
        return;
      }
      saveSession();
      openPage('session');
    }

    function changeSession(action) {
      const latest = store.read('active');
      if (latest?.id === session.id && !latest.finished) {
        session = latest;
        action();
      } else {
        session = latest;
        page = 'home';
        notice = 'このセッションは別のタブで終了しました。';
      }
      sync();
      render(true);
    }

    function advance(step, breakAccepted = false) {
      changeSession(() => {
        if (current()?.id !== step.id) return;
        const event = store.read('attempt:' + step.id);
        E.completeStep(model, session, current(), event);
        if (breakAccepted) session.nextBreak += 25 * 60;
        if (session.spent >= session.nextBreak && session.spent < session.settings.minutes * 60) {
          session.break = true;
        } else {
          session.break = false;
          sync();
          if (!E.nextStep(model, analysis, session, Date.now())) session.finished = Date.now();
        }
        saveSession();
      });
    }

    function end() {
      changeSession(() => {
        if (current()) E.completeStep(model, session, current(), store.read('attempt:' + current().id));
        session.finished = Date.now();
        saveSession();
      });
    }

    const ctx = {
      root,
      course,
      model,
      store,
      E,
      getState: () => ({settings, session, analysis, page}),
      setSettings: next => { settings = next; },
      setSession: next => { session = next; },
      setNotice: next => { notice = next; },
      sync,
      render,
      openPage,
      start,
      advance,
      end,
      startClock,
      stopClock
    };

    const viewMap = {
      home: V.renderHome,
      settings: V.renderSettings,
      session: V.renderSession,
      analysis: V.renderAnalysis,
      map: V.renderKnowledgeMap
    };

    function render(moveFocus = false) {
      stopClock();
      root.classList.add('adaptive-study');
      root.classList.toggle('as-focused', page === 'session' && !session?.finished && Boolean(session?.settings.focus));
      root.replaceChildren();
      if (page !== 'home' && page !== 'session') {
        const subnav = node('nav', null, 'as-subnav');
        subnav.setAttribute('aria-label', '学習メニュー');
        const others = node('div', null, 'as-subnav-links');
        for (const [target, label] of [['analysis', '学習分析'], ['map', '知識マップ'], ['settings', '学習設定']]) {
          if (target !== page) others.append(button(label, () => openPage(target)));
        }
        subnav.append(button('学習ホームへ', () => openPage('home')), others);
        root.append(subnav);
      }
      (viewMap[page] || V.renderHome)(ctx);
      if (notice || !store.available()) {
        const status = node('p', [notice, store.available() ? '' : 'ブラウザーに保存できません。現在のページ内に一時保持します。'].filter(Boolean).join(' '), 'as-notice');
        status.setAttribute('role', 'status');
        root.prepend(status);
        notice = '';
      }
      if (moveFocus) root.querySelector('h1')?.focus();
    }

    function refresh() {
      sync();
      if (page !== 'session' || !root.querySelector('input,textarea')) render();
    }

    window.addEventListener('storage', event => {
      const prefix = 'adaptive-study:v1:' + course.id + ':';
      if (event.key && (!event.key.startsWith(prefix) || event.key.startsWith(prefix + 'draft:'))) return;
      if (refreshPending) return;
      refreshPending = true;
      setTimeout(() => {
        refreshPending = false;
        if (page !== 'session') {
          session = store.read('active');
          refresh();
        }
      }, 0);
    });
    window.addEventListener('pagehide', () => stopClock());
    window.addEventListener('pageshow', event => { if (event.persisted) render(); });
    render();
    return {
      refresh,
      recordLegacy(evidence) {
        if (!evidence) return;
        E.record(model, store, {...evidence, method: 'legacy'});
        refresh();
      }
    };
  }

  window.AdaptiveStudy = {mount};
})();
