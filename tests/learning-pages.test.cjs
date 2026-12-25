'use strict';
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const path = require('node:path');
const test = require('node:test');
const { JSDOM, ResourceLoader, VirtualConsole } = require('jsdom');

const root = path.resolve(__dirname, '..');
const origin = 'https://study.test';
const published = process.env.STUDY_SOURCE === '1' ? root : path.join(root, 'docs');

class LocalFiles extends ResourceLoader {
  fetch(url) {
    const address = new URL(url);
    if (address.origin !== origin) return null;
    return Promise.resolve(readFileSync(path.join(published, address.pathname)));
  }
}

async function open(page, options = {}) {
  const errors = [];
  const virtualConsole = new VirtualConsole();
  virtualConsole.on('jsdomError', error => errors.push(error.message));
  virtualConsole.on('error', error => errors.push(String(error)));
  const pathname = '/learning/' + page + '.html';
  const dom = new JSDOM(readFileSync(path.join(published, pathname), 'utf8'), {
    url: origin + pathname + (options.hash || ''),
    runScripts: 'dangerously',
    resources: new LocalFiles(),
    pretendToBeVisual: true,
    virtualConsole,
    beforeParse(window) {
      window.scrollTo = () => {};
      window.HTMLElement.prototype.scrollIntoView = () => {};
      window.confirm = () => true;
    }
  });
  await new Promise(resolve => dom.window.addEventListener('load', resolve, { once: true }));
  return { dom, errors, window: dom.window, document: dom.window.document };
}

const inputValue = (window, el, value) => {
  el.value = value;
  el.dispatchEvent(new window.Event('input', { bubbles: true }));
};

const changeValue = (window, el, value) => {
  el.value = value;
  el.dispatchEvent(new window.Event('change', { bubbles: true }));
};

const advanceHash = window => new Promise(resolve => {
  window.addEventListener('hashchange', () => resolve(), { capture: true, once: true });
});

test('constitutions page renders 8 countries, enforces 2-country limit, filters, and resets', async () => {
  const site = await open('constitutions');
  try {
    const { window, document, errors } = site;
    const countryButtons = [...document.querySelectorAll('#country-filters [data-country]')];
    assert.equal(countryButtons.length, 8);
    assert.match(document.getElementById('collection-stats').textContent, /8 COUNTRIES/);
    const totalCards = document.querySelectorAll('.excerpt-card').length;
    assert.ok(totalCards >= 8);

    countryButtons[0].click();
    countryButtons[1].click();
    countryButtons[2].click();
    assert.match(document.getElementById('country-message').textContent, /2か国まで/);
    assert.equal(countryButtons[0].getAttribute('aria-pressed'), 'true');
    assert.equal(countryButtons[1].getAttribute('aria-pressed'), 'true');
    assert.equal(countryButtons[2].getAttribute('aria-pressed'), 'false');

    const filteredCount = document.querySelectorAll('.excerpt-card').length;
    assert.ok(filteredCount > 0 && filteredCount < totalCards);

    const themeSelect = document.getElementById('theme');
    assert.ok(themeSelect.options.length > 1);
    changeValue(window, themeSelect, themeSelect.options[1].value);
    assert.ok(document.querySelectorAll('.excerpt-card').length <= filteredCount);

    inputValue(window, document.getElementById('search'), 'zzzznotfound');
    assert.equal(document.querySelectorAll('.excerpt-card').length, 0);
    assert.ok(document.querySelector('.empty-state'));

    document.getElementById('reset').click();
    assert.equal(document.querySelectorAll('.excerpt-card').length, totalCards);
    assert.equal(document.getElementById('country-message').textContent, '');
    assert.deepEqual(errors, []);
  } finally {
    site.dom.window.close();
  }
});

test('Chinese page supports list filtering, pagination, quiz flow, and practice mode switching', async () => {
  const site = await open('chinese');
  try {
    const { window, document, errors } = site;
    document.getElementById('show-list').click();
    assert.equal(document.getElementById('list-view').hidden, false);
    assert.equal(document.getElementById('legacy-controls').hidden, false);
    assert.equal(document.querySelectorAll('#results .card').length, 50);

    document.getElementById('next').click();
    assert.match(document.getElementById('page').textContent, /^2 \/ /);

    const stage = document.getElementById('stage');
    const use = document.getElementById('use');
    assert.ok(stage.options.length > 1);
    assert.ok(use.options.length > 1);
    changeValue(window, stage, stage.options[1].value);
    inputValue(window, document.getElementById('search'), '我');
    assert.ok(document.querySelectorAll('#results .card').length >= 1);

    inputValue(window, document.getElementById('search'), '');
    changeValue(window, stage, '');

    document.getElementById('show-quiz').click();
    assert.equal(document.getElementById('quiz-view').hidden, false);
    changeValue(window, document.getElementById('quiz-count'), '10');
    document.getElementById('quiz-start').click();
    assert.equal(document.getElementById('show-list').disabled, true);
    assert.equal(document.getElementById('show-dictation').disabled, true);

    for (let i = 0; i < 10; i++) {
      document.querySelector('.quiz-options button').click();
      document.getElementById('quiz-next').click();
    }
    assert.match(document.querySelector('.quiz-score').textContent, /10問中/);
    assert.equal(document.getElementById('show-list').disabled, false);

    const retry = document.getElementById('quiz-retry');
    if (retry) {
      retry.click();
      assert.ok(document.querySelector('.quiz-options button'));
      document.getElementById('quiz-end').click();
    }

    document.getElementById('show-dictation').click();
    assert.equal(document.getElementById('practice-view').hidden, false);
    assert.equal(document.getElementById('practice-title').textContent, 'ディクテーション');
    const allAvailability = document.getElementById('practice-availability').textContent;
    assert.match(allAvailability, /1,992 問練習できます/);

    inputValue(window, document.getElementById('search'), '地铁');
    assert.notEqual(document.getElementById('practice-availability').textContent, allAvailability);
    assert.doesNotMatch(document.getElementById('practice-availability').textContent, /1,992/);

    document.getElementById('show-shadowing').click();
    assert.equal(document.getElementById('practice-title').textContent, 'シャドーイング');
    assert.deepEqual(errors, []);
  } finally {
    site.dom.window.close();
  }
});

test('statistics page renders overview, interactive lab SVG, drills, calculator, and timed exam', async () => {
  const site = await open('statistics-pre1-interactive', { hash: '#home' });
  try {
    const { window, document, errors } = site;
    assert.ok(document.querySelectorAll('.course-card').length >= 10);

    const toProbLab = advanceHash(window);
    window.location.hash = '#prob/lab';
    await toProbLab;
    assert.ok(document.querySelector('#lab-main svg'));
    const slider = document.querySelector('#lab-main input[type=range]');
    assert.ok(slider);
    inputValue(window, slider, String(Number(slider.value) + 1));
    assert.ok(document.querySelector('#lab-main svg'));

    const toPractice = advanceHash(window);
    window.location.hash = '#practice';
    await toPractice;
    document.getElementById('practice-drill').click();
    assert.equal(document.querySelectorAll('[data-drill]').length, 6);

    const calcInput = document.querySelector('[data-calc-input]');
    calcInput.value = '(1.96/0.05)^2 * 0.25';
    document.querySelector('[data-calc-run]').click();
    assert.equal(document.querySelector('[data-calc-out]').textContent, '384.16');

    calcInput.value = 'process.exit(1)';
    document.querySelector('[data-calc-run]').click();
    assert.match(document.querySelector('[data-calc-out]').textContent, /使用できる記号/);

    document.getElementById('exam-start').click();
    assert.equal(document.querySelectorAll('[data-exam-index]').length, 25);
    const mcChoice = document.querySelector('#exam-question input[type=radio]');
    const numInput = document.getElementById('exam-number');
    if (mcChoice) {
      mcChoice.checked = true;
      mcChoice.dispatchEvent(new window.Event('change', { bubbles: true }));
    } else if (numInput) {
      inputValue(window, numInput, '1');
    }
    assert.match(document.getElementById('exam-count').textContent, /1 \/ 25/);

    document.getElementById('exam-submit').click();
    assert.match(document.querySelector('h1').textContent, /\/25問 正答/);
    assert.deepEqual(errors, []);
  } finally {
    site.dom.window.close();
  }
});
