/* Statistics Pre-1 (Stat Lab) application controller. */
(function () {
  'use strict';

  const { M, Q, SOURCES } = window.STAT_DATA;
  const { LABS, math, utils } = window.StatLabs;
  const { $, $$, escape } = utils;
  const { ncdf, nq, logGamma, ibeta, gammaP, fpvalue, chiP, ols } = math;
  const U = window.LearningUtils;
  const V = window.StatViews;

  const KEY = 'statistics-pre1-statlab-v1';
  let state = { scope: '2026', answers: {}, learned: {}, last: 'prob', exam: null };
  let storeAvailable = true;
  try {
    const saved = JSON.parse(localStorage.getItem(KEY) || 'null');
    if (saved && saved.answers && saved.learned) state = { ...state, ...saved };
  } catch (e) {
    storeAvailable = false;
  }

  function save() {
    try {
      localStorage.setItem(KEY, JSON.stringify(state));
    } catch (e) {
      storeAvailable = false;
    }
  }

  function notify(message) {
    const toast = $('#toast');
    toast.textContent = message;
    toast.hidden = false;
    clearTimeout(notify.t);
    notify.t = setTimeout(() => { toast.hidden = true; }, 3500);
  }

  const eligibleM = () => M.filter(m => m.scope !== 'new' || state.scope === '2027');
  const eligibleQ = () => Q.filter(q => eligibleM().some(m => m.id === q.m));
  const answered = () => eligibleQ().filter(q => state.answers[q.id]);
  const wrong = () => eligibleQ().filter(q => state.answers[q.id] && !state.answers[q.id].correct);
  const correct = () => answered().filter(q => state.answers[q.id].correct);
  const getM = id => M.find(m => m.id === id);

  function validateAnswer(q, v) {
    return q.type === 'mc'
      ? Number(v) === q.a
      : Number.isFinite(Number(v)) && Math.abs(Number(v) - q.a) <= q.tol;
  }

  let route = { page: 'adaptive', tab: 'lesson' };
  let clockId = null;
  const clearClock = () => { clearInterval(clockId); clockId = null; };
  const setClock = id => { clockId = id; };

  const adaptiveRoot = document.createElement('div');
  const adaptiveHandle = window.AdaptiveStudy && window.createStatisticsAdaptiveCourse
    ? window.AdaptiveStudy.mount(adaptiveRoot, window.createStatisticsAdaptiveCourse(M, Q, () => state))
    : null;

  function updateNav() {
    const done = answered();
    const totalQ = eligibleQ().length;
    $('#side-count').textContent = done.length + ' / ' + totalQ;
    $('#side-progress').style.width = (totalQ ? done.length / totalQ * 100 : 0) + '%';

    const query = $('#search').value.trim().toLowerCase();
    let html = ''
      + '<button data-go="adaptive"><span class="num">◇</span>おすすめ学習</button>'
      + '<button data-go="home"><span class="num">⌂</span>章一覧・概要</button>'
      + '<button data-go="practice"><span class="num">✎</span>演習室・誤答復習</button>'
      + '<button data-go="coverage"><span class="num">≡</span>範囲対応表・学習記録</button>';

    let group = '';
    eligibleM().forEach(m => {
      if (query && !(m.title + ' ' + m.terms).toLowerCase().includes(query)) return;
      if (m.group !== group) {
        group = m.group;
        html += '<div class="nav-group">' + escape(group) + '</div>';
      }
      html += '<button data-go="' + m.id + '">'
        + '<span class="num">' + String(M.indexOf(m) + 1).padStart(2, '0') + '</span>'
        + escape(m.title)
        + '<span class="dot">' + (state.learned[m.id] ? '✓' : '') + '</span>'
        + '</button>';
    });

    html += '<div class="nav-group">資料</div>'
      + '<button data-go="sources"><span class="num">↗</span>出典・利用方法</button>';

    $('#nav').innerHTML = html;
    $$('#nav button').forEach(b => b.classList.toggle('active', b.dataset.go === route.page));
  }

  function record(q, value) {
    const old = state.answers[q.id];
    const ok = validateAnswer(q, value);
    state.answers[q.id] = {
      value,
      correct: ok,
      firstCorrect: old ? old.firstCorrect : ok,
      tries: (old?.tries || 0) + 1,
      at: new Date().toISOString()
    };
    save();
    adaptiveHandle?.recordLegacy(window.statisticsAdaptiveEvidence(q, state.answers[q.id]));
    updateNav();
  }

  const practice = window.StatPractice.create({
    getState: () => state,
    save,
    notify,
    eligibleM,
    eligibleQ,
    answered,
    wrong,
    correct,
    getM,
    validateAnswer,
    record,
    updateNav,
    setClock,
    clearClock,
    M,
    Q,
    StatViews: V,
    LearningUtils: U
  });

  function readRoute() {
    const parts = location.hash.replace('#', '').split('/');
    return { page: parts[0] || 'adaptive', tab: parts[1] || 'lesson' };
  }

  function closeMenu() {
    $('#sidebar').classList.remove('open');
    $('#backdrop').classList.remove('open');
    $('#menu').setAttribute('aria-expanded', 'false');
  }

  function go(page, tab) {
    const target = '#' + page + (tab ? '/' + tab : '');
    if (location.hash === target) render();
    else location.hash = target;
    closeMenu();
  }

  const CRUMB_LABELS = {
    adaptive: 'おすすめ学習',
    home: '章一覧・概要',
    practice: '演習室',
    coverage: '範囲対応表・学習記録',
    sources: '出典・利用方法'
  };

  function render() {
    clearClock();
    route = readRoute();
    if (getM(route.page)?.scope === 'new' && state.scope === '2026') {
      go('coverage');
      return;
    }
    $('#scope').value = state.scope;
    updateNav();

    const m = getM(route.page);
    $('#crumb').textContent = m ? m.group + ' / ' + m.title : (CRUMB_LABELS[route.page] || '章一覧・概要');

    const root = $('#content');
    if (route.page === 'adaptive') {
      root.replaceChildren(adaptiveRoot);
      if (!adaptiveHandle) {
        adaptiveRoot.textContent = 'おすすめ学習を読み込めませんでした。各章と演習室はメニューから利用できます。';
      }
    } else if (m) {
      state.last = m.id;
      save();
      root.innerHTML = V.chapterHTML({
        m, index: M.indexOf(m) + 1, tab: route.tab, state, list: eligibleM(), Q, SOURCES
      });
      if (route.tab === 'lab') {
        LABS[m.lab]($('#lab-main'));
        if (m.extraLab) LABS[m.extraLab]($('#lab-extra'));
      }
      if (route.tab === 'quiz') practice.bindQuestions(root);
    } else if (route.page === 'practice') {
      practice.renderPractice();
    } else if (route.page === 'coverage') {
      root.innerHTML = V.coverageHTML({
        list: eligibleM(), eligibleQ: eligibleQ(), answered: answered(), wrong: wrong(), state, storeAvailable
      });
    } else if (route.page === 'sources') {
      root.innerHTML = V.sourcesHTML(SOURCES);
    } else {
      root.innerHTML = V.overviewHTML({
        list: eligibleM(), eligibleQ: eligibleQ(), answered: answered(), state
      });
    }
    window.scrollTo(0, 0);
  }

  document.addEventListener('click', e => {
    const toggle = e.target.closest('[data-sections-toggle]');
    if (toggle) {
      $$('.lesson-section').forEach(el => { el.open = toggle.dataset.sectionsToggle === 'open'; });
      return;
    }
    const navBtn = e.target.closest('[data-go]');
    if (navBtn) go(navBtn.dataset.go, navBtn.dataset.tab);
    if (e.target.id === 'export') {
      U.downloadJson('statlab-progress.json', { format: 'statlab-v1', ...state }, 3000);
    }
    if (e.target.id === 'reset' && confirm('この教材の解答・理解チェック・演習記録を初期化しますか？')) {
      state = { scope: state.scope, answers: {}, learned: {}, last: 'prob', exam: null };
      save();
      render();
      notify('学習記録を初期化しました。');
    }
  });

  document.addEventListener('change', e => {
    if (e.target.dataset.learned) {
      state.learned[e.target.dataset.learned] = e.target.checked;
      save();
      updateNav();
    }
    if (e.target.id === 'import') {
      const file = e.target.files[0];
      if (!file) return;
      const reader = new FileReader();
      reader.onload = () => {
        try {
          const parsed = JSON.parse(reader.result);
          if (parsed.format !== 'statlab-v1' || !['2026', '2027'].includes(parsed.scope) ||
              typeof parsed.answers !== 'object' || !parsed.answers ||
              typeof parsed.learned !== 'object' || !parsed.learned) {
            throw Error('format');
          }
          const cleanAnswers = {};
          for (const q of Q) {
            const a = parsed.answers[q.id];
            if (a && typeof a.correct === 'boolean' && typeof a.firstCorrect === 'boolean' && Number.isFinite(Number(a.value))) {
              cleanAnswers[q.id] = {
                value: a.value,
                correct: validateAnswer(q, a.value),
                firstCorrect: a.firstCorrect,
                tries: Math.max(1, Number(a.tries) || 1),
                at: String(a.at || '')
              };
            }
          }
          const cleanLearned = {};
          M.forEach(m => { cleanLearned[m.id] = parsed.learned[m.id] === true; });
          state = {
            scope: parsed.scope,
            answers: cleanAnswers,
            learned: cleanLearned,
            last: getM(parsed.last) ? parsed.last : 'prob',
            exam: null
          };
          save();
          Q.forEach(q => {
            const entry = window.statisticsAdaptiveEvidence(q, state.answers[q.id]);
            if (entry) adaptiveHandle?.recordLegacy(entry);
          });
          adaptiveHandle?.refresh?.();
          render();
          notify('学習記録を読み込みました。');
        } catch (err) {
          notify('この教材から出力した学習記録JSONを選択してください。');
        }
      };
      reader.readAsText(file);
    }
  });

  $('#scope').addEventListener('change', e => {
    if (state.exam && !state.exam.finished) {
      notify('時間制限演習中は範囲を切り替えられません。');
      e.target.value = state.scope;
      return;
    }
    state.scope = e.target.value;
    save();
    adaptiveHandle?.refresh?.();
    render();
  });

  $('#search').addEventListener('input', updateNav);
  $('#menu').onclick = () => {
    const open = !$('#sidebar').classList.contains('open');
    $('#sidebar').classList.toggle('open', open);
    $('#backdrop').classList.toggle('open', open);
    $('#menu').setAttribute('aria-expanded', String(open));
  };
  $('#backdrop').onclick = closeMenu;
  $('#print').onclick = () => {
    $$('.lesson-section').forEach(x => { x.open = true; });
    window.print();
  };
  window.addEventListener('hashchange', render);

  let resizeTimer;
  window.addEventListener('resize', () => {
    clearTimeout(resizeTimer);
    resizeTimer = setTimeout(() => {
      $$('#lab-main,#lab-extra').forEach(el => el._update?.());
    }, 160);
  });

  window.StatLab = {
    M,
    Q,
    SOURCES,
    LABS,
    math: { ncdf, nq, logGamma, ibeta, gammaP, fpvalue, chiP, ols, validateAnswer },
    getState: () => state
  };

  render();
})();
