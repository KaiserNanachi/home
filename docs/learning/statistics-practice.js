/* Practice room, drill generator, calculator, and timed exam controller for Stat Lab. */
(function (global) {
  'use strict';

  function create(ctx) {
    const {
      getState, save, notify,
      eligibleM, eligibleQ, answered, wrong, correct, getM,
      validateAnswer, record, updateNav, setClock, clearClock,
      Q, StatViews, LearningUtils
    } = ctx;
    const { $, $$, escape } = global.StatLabs.utils;
    const shuffle = LearningUtils.shuffle;
    let examIndex = 0;

    function bindCalc(root) {
      const run = () => {
        const inp = $('[data-calc-input]', root);
        const out = $('[data-calc-out]', root);
        if (inp && out) out.textContent = LearningUtils.formatCalcResult(inp.value);
      };
      const btn = $('[data-calc-run]', root);
      const inp = $('[data-calc-input]', root);
      if (btn) btn.onclick = run;
      if (inp) {
        inp.addEventListener('keydown', e => {
          if (e.key === 'Enter') {
            e.preventDefault();
            run();
          }
        });
      }
    }

    function bindQuestions(root) {
      $$('[data-check]', root).forEach(btn => btn.addEventListener('click', () => {
        const q = Q.find(entry => entry.id === btn.dataset.check);
        const box = btn.closest('.q-card');
        const v = q.type === 'mc' ? $('input:checked', box)?.value : $('input[type=number]', box).value;
        if (v === undefined || v === '') {
          notify('解答を選択、または数値を入力してください。');
          return;
        }
        const ok = validateAnswer(q, v);
        record(q, v);
        const f = $('.feedback', box);
        f.hidden = false;
        f.className = 'feedback' + (ok ? '' : ' bad');
        f.innerHTML = `<strong>${ok ? '正答' : '要復習'}</strong>${q.e}<div class="correct-answer">答え：${q.type === 'mc' ? String.fromCharCode(65 + q.a) + '. ' + escape(q.o[q.a]) : q.a}</div>`;
        if (q.type === 'mc') {
          $$('.q-option', box).forEach((label, i) => {
            label.classList.toggle('correct', i === q.a);
            label.classList.toggle('wrong', i === Number(v) && !ok);
          });
        }
        $('.q-number span:last-child', box).textContent = ok ? '最新：正答' : '最新：要復習';
      }));
      $$('[data-hint]', root).forEach(btn => btn.addEventListener('click', () => {
        const h = $('.q-hint', btn.closest('.q-card'));
        h.hidden = !h.hidden;
        btn.setAttribute('aria-expanded', String(!h.hidden));
      }));
    }

    function stratifiedExamIds() {
      const byChapter = new Map();
      for (const m of eligibleM()) {
        const qs = shuffle(Q.filter(q => q.m === m.id));
        if (qs.length) byChapter.set(m.id, qs);
      }
      const picked = [];
      for (const qs of byChapter.values()) {
        if (picked.length < 25) picked.push(qs.shift().id);
      }
      const rest = shuffle([...byChapter.values()].flat().map(q => q.id));
      while (picked.length < 25 && rest.length) picked.push(rest.shift());
      return shuffle(picked);
    }

    function showDrills() {
      if (!global.StatDrills) return;
      const drills = global.StatDrills.generate(6, Date.now());
      const host = $('#practice-questions');
      host.innerHTML = StatViews.drillsHTML(drills);
      bindCalc(host);
      $$('[data-drill-check]', host).forEach(btn => {
        btn.onclick = () => {
          const i = +btn.dataset.drillCheck;
          const d = drills[i];
          const box = btn.closest('.q-card');
          const v = $('input', box).value;
          if (v === '') {
            notify('数値を入力してください。');
            return;
          }
          const ok = Number.isFinite(Number(v)) && Math.abs(Number(v) - d.answer) <= d.tolerance;
          const f = $('.feedback', box);
          f.hidden = false;
          f.className = 'feedback' + (ok ? '' : ' bad');
          f.innerHTML = `<strong>${ok ? '正答' : '要復習'}</strong>${escape(d.explanation)}<div class="correct-answer">答え：${d.answer}</div>`;
        };
      });
      $$('[data-drill-hint]', host).forEach(btn => {
        btn.onclick = () => {
          const h = $('.q-hint', btn.closest('.q-card'));
          h.hidden = !h.hidden;
          btn.setAttribute('aria-expanded', String(!h.hidden));
        };
      });
      $('#drill-regen').onclick = showDrills;
      host.scrollIntoView({ behavior: 'smooth', block: 'start' });
    }

    function showPractice(list, title) {
      const state = getState();
      const host = $('#practice-questions');
      host.innerHTML = '<h2>' + title + '</h2>' + StatViews.calcWidgetHTML()
        + list.map(q => StatViews.questionHTML(q, state)).join('');
      bindCalc(host);
      bindQuestions(host);
      host.scrollIntoView({ behavior: 'smooth', block: 'start' });
    }

    function finishExam(expired = false) {
      clearClock();
      const state = getState();
      const ex = state.exam;
      if (ex.finished) return;
      ex.finished = true;
      let count = 0;
      ex.ids.forEach(id => {
        const q = Q.find(entry => entry.id === id);
        const v = ex.responses[id];
        if (v !== undefined) {
          record(q, v);
          if (validateAnswer(q, v)) count++;
        }
      });
      ex.score = count;
      save();
      $('#content').innerHTML = StatViews.examResultHTML({
        count, expired, ex, list: eligibleM(), Q, getM, validateAnswer
      });
      $('#exam-done').onclick = () => {
        state.exam = null;
        save();
        renderPractice();
      };
      updateNav();
    }

    function renderExam() {
      const root = $('#content');
      const state = getState();
      const ex = state.exam;
      clearClock();
      examIndex = Math.min(examIndex, ex.ids.length - 1);
      const q = Q.find(entry => entry.id === ex.ids[examIndex]);
      const response = ex.responses[q.id];

      root.innerHTML = StatViews.examHTML({ ex, examIndex, q, response });
      bindCalc(root);

      const stash = () => {
        const input = q.type === 'mc' ? $('input:checked', $('#exam-question')) : $('#exam-number');
        const value = input?.value;
        if (value === undefined || value === '') delete ex.responses[q.id];
        else ex.responses[q.id] = value;
        save();
        $('[data-exam-index="' + examIndex + '"]').classList.toggle('answered', ex.responses[q.id] !== undefined);
        $('#exam-count').textContent = '解答済み ' + Object.keys(ex.responses).length + ' / 25';
      };

      $$('#exam-question input').forEach(input => input.addEventListener('change', () => {
        if (input.id === 'exam-flag') {
          ex.flags[q.id] = input.checked;
          save();
          $('[data-exam-index="' + examIndex + '"]').classList.toggle('flagged', input.checked);
        } else {
          stash();
        }
      }));
      if (q.type === 'num') $('#exam-number').addEventListener('input', stash);
      $$('[data-exam-index]').forEach(b => {
        b.onclick = () => { stash(); examIndex = +b.dataset.examIndex; renderExam(); };
      });
      $('#exam-prev').onclick = () => { stash(); examIndex--; renderExam(); };
      $('#exam-next').onclick = () => { stash(); examIndex++; renderExam(); };
      $('#exam-submit').onclick = () => {
        stash();
        if (confirm('提出して採点します。未解答は誤答として集計されます。')) finishExam();
      };

      const tick = () => {
        const remain = Math.max(0, ex.end - Date.now());
        const sec = Math.ceil(remain / 1000);
        $('#timer').textContent = String(Math.floor(sec / 60)).padStart(2, '0') + ':' + String(sec % 60).padStart(2, '0');
        if (remain <= 0) finishExam(true);
      };
      tick();
      if (!ex.finished) setClock(setInterval(tick, 1000));
    }

    function renderPractice() {
      clearClock();
      const state = getState();
      const root = $('#content');
      if (state.exam && !state.exam.finished) {
        renderExam();
        return;
      }
      root.innerHTML = StatViews.practiceHomeHTML({
        wrongCount: wrong().length,
        answeredCount: answered().length,
        totalQ: eligibleQ().length,
        correctCount: correct().length
      });
      $('#practice-random').onclick = () => showPractice(shuffle(eligibleQ()).slice(0, 10), '10問練習');
      $('#practice-drill').onclick = showDrills;
      $('#practice-wrong').onclick = () => showPractice(wrong(), '誤答の復習');
      $('#exam-start').onclick = () => {
        state.exam = {
          ids: stratifiedExamIds(),
          responses: {},
          flags: {},
          end: Date.now() + 90 * 60000,
          scope: state.scope,
          finished: false
        };
        examIndex = 0;
        save();
        renderExam();
      };
    }

    return {
      bindQuestions,
      bindCalc,
      stratifiedExamIds,
      showDrills,
      showPractice,
      renderPractice,
      renderExam,
      finishExam
    };
  }

  global.StatPractice = { create };
})(window);
