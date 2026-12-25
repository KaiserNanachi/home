'use strict';
(() => {
  const U = window.LearningUtils;
  const rows = window.CHINESE_VOCABULARY;
  const search = document.getElementById('search');
  const stage = document.getElementById('stage');
  const use = document.getElementById('use');
  const results = document.getElementById('results');
  const status = document.getElementById('status');
  const pageLabel = document.getElementById('page');
  const previous = document.getElementById('previous');
  const next = document.getElementById('next');
  const adaptiveView = document.getElementById('adaptive-study');
  const adaptiveButton = document.getElementById('show-adaptive');
  const legacyControls = document.getElementById('legacy-controls');
  const listView = document.getElementById('list-view');
  const quizView = document.getElementById('quiz-view');
  const showList = document.getElementById('show-list');
  const showQuiz = document.getElementById('show-quiz');
  const direction = document.getElementById('quiz-direction');
  const countSelect = document.getElementById('quiz-count');
  const availability = document.getElementById('quiz-availability');
  const settingsNote = document.getElementById('quiz-settings-note');
  const startButton = document.getElementById('quiz-start');
  const endButton = document.getElementById('quiz-end');
  const quizContent = document.getElementById('quiz-content');

  const element = U.createNode;
  const normalise = U.normalizeSearch;
  const shuffle = U.shuffle;

  const pageSize = 50;
  let page = 0;
  let filtered = [];
  let quiz = null;
  let activeModeId = 'adaptive';
  const modes = new Map();
  const filterListeners = new Set();

  function addOptions(select, values, label) {
    [...new Set(values)].filter(Boolean).forEach(value => {
      const option = document.createElement('option');
      option.value = value;
      option.textContent = label(value);
      select.appendChild(option);
    });
  }

  function registerMode(id, config) {
    modes.set(id, config);
    if (config.button) {
      config.button.addEventListener('click', () => switchMode(id));
    }
  }

  function switchMode(id, force = false) {
    const target = modes.get(id);
    if (!target || (!force && id === activeModeId)) return;
    const prev = modes.get(activeModeId);
    if (prev && prev.onClose) prev.onClose();
    activeModeId = id;
    const activePanels = new Set([target.panel]);
    for (const [modeId, mode] of modes.entries()) {
      const isActive = modeId === id;
      if (mode.button) mode.button.setAttribute('aria-pressed', String(isActive));
      if (mode.panel && !activePanels.has(mode.panel)) mode.panel.hidden = true;
    }
    if (target.panel) target.panel.hidden = false;
    legacyControls.hidden = !target.usesLegacyControls;
    if (target.onOpen) target.onOpen();
  }

  function setModesLocked(locked, exceptId = null) {
    for (const [modeId, mode] of modes.entries()) {
      if (mode.button && modeId !== exceptId) mode.button.disabled = locked;
    }
  }

  function subscribeFilter(fn) {
    filterListeners.add(fn);
    return () => filterListeners.delete(fn);
  }

  function getFilteredRows() {
    return filtered.map(item => item.row);
  }

  if (!Array.isArray(rows)) {
    status.textContent = '単語データを読み込めませんでした。CSVをダウンロードしてご覧ください。';
    previous.disabled = next.disabled = true;
    return;
  }

  window.ChineseApp = {
    getFilteredRows,
    subscribeFilter,
    registerMode,
    switchMode,
    setModesLocked
  };

  addOptions(stage, rows.map(row => row[1]), value => `段階 ${value}`);
  addOptions(use, rows.map(row => row[2]), value => value);
  const indexed = rows.map(row => ({row, text: normalise(row.slice(3, 8).join(' '))}));

  function renderList() {
    const count = filtered.length;
    const pages = Math.max(1, Math.ceil(count / pageSize));
    page = Math.min(page, pages - 1);
    const start = page * pageSize;
    status.textContent = count
      ? `${count.toLocaleString()}語中 ${start + 1}〜${Math.min(start + pageSize, count)}語を表示`
      : '該当する単語はありません。検索条件を変えてください。';
    pageLabel.textContent = `${page + 1} / ${pages}`;
    previous.disabled = page === 0;
    next.disabled = page >= pages - 1;
    results.replaceChildren();
    if (!count) {
      results.appendChild(element('p', '条件に一致する単語が見つかりませんでした。', 'empty'));
      return;
    }
    const fragment = document.createDocumentFragment();
    filtered.slice(start, start + pageSize).forEach(({row}) => {
      const card = document.createElement('article');
      card.className = 'card';
      const head = document.createElement('div');
      head.className = 'card-head';
      const word = element('h2', row[3], 'word');
      word.lang = 'zh-Hans';
      head.append(word, element('span', `#${row[0]}`, 'rank'));
      const example = document.createElement('div');
      example.className = 'example';
      const chineseExample = element('p', row[6], '');
      chineseExample.lang = 'zh-Hans';
      example.append(chineseExample, element('p', row[7], 'ja'));
      card.append(
        head,
        element('p', row[4], 'pinyin'),
        element('p', row[5], 'meaning'),
        element('p', `段階 ${row[1]} · ${row[2]}`, 'meta'),
        example,
        element('p', `出典区分：${row[8]}　${row[9]}`, 'note')
      );
      fragment.appendChild(card);
    });
    results.appendChild(fragment);
  }

  function applyFilter() {
    const query = normalise(search.value.trim());
    filtered = indexed.filter(item =>
      (!query || item.text.includes(query)) &&
      (!stage.value || item.row[1] === stage.value) &&
      (!use.value || item.row[2] === use.value)
    );
    page = 0;
    renderList();
    filterListeners.forEach(fn => fn(getFilteredRows()));
  }

  const formats = {
    'zh-ja': {promptIndex: 3, answerIndex: 5, title: 'この中国語の意味は？', promptLang: 'zh-Hans', answerLang: 'ja'},
    'ja-zh': {promptIndex: 5, answerIndex: 3, title: 'この日本語に合う中国語は？', promptLang: 'ja', answerLang: 'zh-Hans'},
    'zh-pinyin': {promptIndex: 3, answerIndex: 4, title: 'この中国語のピンインは？', promptLang: 'zh-Hans', answerLang: 'zh-Latn-pinyin'},
    'pinyin-zh': {promptIndex: 4, answerIndex: 3, title: 'このピンインに合う中国語は？', promptLang: 'zh-Latn-pinyin', answerLang: 'zh-Hans'},
    'example-zh-ja': {promptIndex: 6, answerIndex: 7, title: 'この中国語例文の意味は？', promptLang: 'zh-Hans', answerLang: 'ja'},
    'example-ja-zh': {promptIndex: 7, answerIndex: 6, title: 'この日本語例文に合う中国語は？', promptLang: 'ja', answerLang: 'zh-Hans'}
  };

  const answerSets = Object.fromEntries(Object.keys(formats).map(dir => [dir, new Map()]));
  for (const row of rows) {
    for (const [dir, {promptIndex, answerIndex}] of Object.entries(formats)) {
      const prompt = row[promptIndex].trim();
      const answer = row[answerIndex].trim();
      if (!prompt || !answer) continue;
      if (!answerSets[dir].has(prompt)) answerSets[dir].set(prompt, new Set());
      answerSets[dir].get(prompt).add(answer);
    }
  }

  function uniqueQuestions(source, dir) {
    const {promptIndex, answerIndex} = formats[dir];
    const seen = new Set();
    return shuffle(source).filter(row => {
      const prompt = row[promptIndex].trim();
      if (!prompt || !row[answerIndex].trim() || seen.has(prompt)) return false;
      seen.add(prompt);
      return true;
    });
  }

  function updateQuizAvailability() {
    const available = uniqueQuestions(getFilteredRows(), direction.value).length;
    const requested = Number(countSelect.value);
    availability.textContent = available
      ? `現在の条件で出題できる問題は${available.toLocaleString()}問です。${Math.min(available, requested)}問を出題します。`
      : '現在の条件では出題できる単語がありません。検索条件を変更してください。';
    startButton.disabled = available === 0;
  }

  function quizSettingsChanged() {
    updateQuizAvailability();
    if (quiz && quiz.active) {
      settingsNote.textContent = '設定を変更しました。進行中のテストは開始時の設定で続き、再開始すると新しい設定が適用されます。';
    }
  }

  function choicesFor(row, dir) {
    const {promptIndex, answerIndex} = formats[dir];
    const correct = row[answerIndex].trim();
    const accepted = answerSets[dir].get(row[promptIndex].trim());
    const alternatives = [...new Set(rows.map(item => item[answerIndex].trim()).filter(answer => answer && !accepted.has(answer)))];
    return shuffle([correct, ...shuffle(alternatives).slice(0, 3)]);
  }

  function beginQuiz(source, dir, limit) {
    const questions = uniqueQuestions(source, dir).slice(0, limit);
    if (!questions.length) return;
    quiz = {questions, dir, index: 0, correct: 0, wrong: [], answered: false, active: true};
    setModesLocked(true, 'quiz');
    startButton.textContent = '新しい設定で再開始';
    endButton.hidden = false;
    settingsNote.textContent = '進行中は開始時の条件で出題します。設定の変更は再開始後に反映されます。';
    renderQuizQuestion();
  }

  function finishQuiz() {
    quiz.active = false;
    setModesLocked(false);
    startButton.textContent = '新しいテストを開始';
    endButton.hidden = true;
    settingsNote.textContent = '';
    const panel = document.createElement('section');
    panel.className = 'quiz-panel';
    const resultTitle = element('h2', 'テスト結果');
    resultTitle.tabIndex = -1;
    panel.append(resultTitle);
    const total = quiz.questions.length;
    panel.append(element('p', `${total}問中 ${quiz.correct}問正解（正答率 ${Math.round(quiz.correct / total * 100)}%）`, 'quiz-score'));
    if (quiz.wrong.length) {
      panel.append(element('h3', '間違えた単語'));
      const list = document.createElement('ul');
      list.className = 'quiz-result-list';
      quiz.wrong.forEach(row => list.append(element('li', `${row[3]}（${row[4]}）— ${row[5]}｜${row[6]} / ${row[7]}`)));
      panel.append(list);
      const retry = U.createButton('間違えた語だけ再テスト', () => beginQuiz(quiz.wrong.slice(), quiz.dir, quiz.wrong.length), 'primary');
      retry.id = 'quiz-retry';
      panel.append(retry);
    } else {
      panel.append(element('p', '全問正解です。'));
    }
    quizContent.replaceChildren(panel);
    resultTitle.focus();
  }

  function renderQuizQuestion() {
    const row = quiz.questions[quiz.index];
    const {promptIndex, answerIndex, title, promptLang, answerLang} = formats[quiz.dir];
    quiz.answered = false;
    const panel = document.createElement('section');
    panel.className = 'quiz-panel';
    const promptTitle = element('h2', title);
    promptTitle.tabIndex = -1;
    const progress = element('p', `第 ${quiz.index + 1} / ${quiz.questions.length} 問 · 正解 ${quiz.correct} 問`, 'quiz-progress');
    const prompt = element('p', row[promptIndex], 'quiz-question');
    prompt.lang = promptLang;
    const options = document.createElement('div');
    options.className = 'quiz-options';
    options.setAttribute('aria-label', '回答の選択肢');
    const feedback = document.createElement('div');
    feedback.className = 'quiz-feedback';
    feedback.hidden = true;
    choicesFor(row, quiz.dir).forEach(choice => {
      const button = U.createButton(choice, () => {
        if (quiz.answered) return;
        quiz.answered = true;
        const correct = choice === row[answerIndex].trim();
        if (correct) quiz.correct++; else quiz.wrong.push(row);
        if (quiz.dir === 'zh-ja' && window.chineseAdaptive) {
          window.chineseAdaptive.recordLegacy({
            id: `quiz-${Date.now()}-${Math.random().toString(36).slice(2)}`,
            itemId: `vocab-${row[0]}`,
            questionId: `vocab-${row[0]}-meaning`,
            at: Date.now(),
            correct,
            response: choice
          });
        }
        options.querySelectorAll('button').forEach(item => { item.disabled = true; });
        progress.textContent = `第 ${quiz.index + 1} / ${quiz.questions.length} 問 · 正解 ${quiz.correct} 問`;
        feedback.append(element('strong', correct ? '正解！' : '不正解'));
        feedback.append(element('p', `正答：${row[answerIndex]}`));
        feedback.append(element('p', `単語：${row[3]}（${row[4]}）— ${row[5]}`));
        const example = element('p', row[6]);
        example.lang = 'zh-Hans';
        feedback.append(example, element('p', row[7]));
        const nextQuestion = U.createButton(
          quiz.index + 1 === quiz.questions.length ? '結果を見る' : '次の問題へ',
          () => {
            quiz.index++;
            if (quiz.index === quiz.questions.length) finishQuiz(); else renderQuizQuestion();
          },
          'primary'
        );
        nextQuestion.id = 'quiz-next';
        feedback.append(nextQuestion);
        feedback.hidden = false;
        nextQuestion.focus();
      });
      button.lang = answerLang;
      options.append(button);
    });
    panel.append(promptTitle, progress, prompt, options, feedback);
    quizContent.replaceChildren(panel);
    promptTitle.focus();
  }

  registerMode('adaptive', {button: adaptiveButton, panel: adaptiveView, usesLegacyControls: false});
  registerMode('list', {button: showList, panel: listView, usesLegacyControls: true});
  registerMode('quiz', {button: showQuiz, panel: quizView, usesLegacyControls: true, onOpen: updateQuizAvailability});

  startButton.addEventListener('click', () => beginQuiz(getFilteredRows(), direction.value, Number(countSelect.value)));
  endButton.addEventListener('click', () => {
    quiz = null;
    setModesLocked(false);
    startButton.textContent = 'テスト開始';
    endButton.hidden = true;
    settingsNote.textContent = 'テストを終了しました。';
    quizContent.replaceChildren();
  });
  direction.addEventListener('change', quizSettingsChanged);
  countSelect.addEventListener('change', quizSettingsChanged);
  for (const control of [search, stage, use]) {
    control.addEventListener(control === search ? 'input' : 'change', () => {
      applyFilter();
      quizSettingsChanged();
    });
  }
  previous.addEventListener('click', () => { if (page > 0) { page--; renderList(); } });
  next.addEventListener('click', () => { if ((page + 1) * pageSize < filtered.length) { page++; renderList(); } });

  applyFilter();
  switchMode('adaptive', true);
})();
