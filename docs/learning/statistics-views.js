/* Pure HTML template builders for Statistics Pre-1 (Stat Lab). */
(function (global) {
  'use strict';

  const { escape, pct } = global.StatLabs.utils;

  function formatInline(s) {
    return escape(s).replace(/【([^】]+)】/g, '<strong>【$1】</strong>');
  }

  function formatRichText(text) {
    return String(text || '').split(/\n\n+/).map(block => {
      const lines = block.split('\n').map(l => l.trim()).filter(Boolean);
      if (!lines.length) return '';
      if (lines.every(l => l.startsWith('・'))) {
        return '<ul class="lesson-list">' + lines.map(l => '<li>' + formatInline(l.slice(1).trim()) + '</li>').join('') + '</ul>';
      }
      return '<p>' + lines.map(formatInline).join('<br>') + '</p>';
    }).join('');
  }

  function questionHTML(q, state) {
    const a = state.answers[q.id];
    return `
      <div class="q-card" data-question="${q.id}">
        <div class="q-number">
          <span>${q.id.toUpperCase()} / ${q.type === 'mc' ? '5肢選択' : '数値入力'}</span>
          <span>${a ? (a.correct ? '最新：正答' : '最新：要復習') : '未解答'}</span>
        </div>
        <div class="q-prompt">${q.t}</div>
        ${q.type === 'mc'
          ? `<div class="q-options">${q.o.map((o, i) =>
              `<label class="q-option"><input type="radio" name="${q.id}" value="${i}"><span>${String.fromCharCode(65 + i)}. ${escape(o)}</span></label>`
            ).join('')}</div>`
          : `<div class="q-answer"><label class="sr-only" for="answer-${q.id}">数値解答</label><input type="number" id="answer-${q.id}" step="any" placeholder="数値を入力"></div>`}
        <div class="q-action">
          <button class="btn primary" data-check="${q.id}">解答を確認</button>
          <button class="btn" data-hint="${q.id}" aria-expanded="false">ヒント</button>
        </div>
        <div class="q-hint" hidden>${q.h}</div>
        <div class="feedback" role="status" hidden></div>
      </div>`;
  }

  function overviewHTML(ctx) {
    const { list, eligibleQ, answered, state } = ctx;
    const resumeId = state.last && list.some(m => m.id === state.last) ? state.last : 'prob';
    return `
      <div class="hero">
        <div>
          <div class="eyebrow">統計検定準1級 / 章一覧・概要</div>
          <h1>数式を、動かして理解する。</h1>
          <p>統計検定準1級の主要分野を、解説・実験・演習でつなぐ学習ノート。条件を変え、結果を読み、手法を選ぶ理由まで確かめます。</p>
          <button class="btn primary" data-go="${resumeId}">${state.last === 'prob' ? '学習を始める' : '前回の章から続ける'} →</button>
        </div>
        <svg class="hero-svg" viewBox="0 0 420 220" role="img" aria-label="母分布と標本平均の分布をイメージした曲線">
          <path d="M25 188H402" stroke="#d6d8cc"/>
          <path d="M28 185C66 182 80 136 126 89S227 123 261 162S338 185 395 187" fill="none" stroke="#35607a" stroke-width="2.6"/>
          <path d="M30 188C138 188 149 187 169 168S195 53 215 33S244 110 268 167S313 187 392 188" fill="none" stroke="#2e5a34" stroke-width="2.8"/>
          <line x1="215" y1="22" x2="215" y2="189" stroke="#b8bca9" stroke-dasharray="4 5"/>
          <text x="215" y="16" fill="#1f241c" font-size="13" text-anchor="middle">μ</text>
          <text x="72" y="74" fill="#35607a" font-size="12">元の分布</text>
          <text x="272" y="64" fill="#2e5a34" font-size="12">標本平均</text>
          <text x="26" y="210" fill="#5d6558" font-size="11">概念図（縮尺は模式的）</text>
        </svg>
      </div>
      <div class="stats-row">
        <div class="stat"><strong>${list.length}</strong><span>学習分野</span></div>
        <div class="stat"><strong>${eligibleQ.length}</strong><span>独自作成の確認問題</span></div>
        <div class="stat"><strong>${answered.length}</strong><span>解答済みの問題</span></div>
      </div>
      <div class="panel" style="margin-bottom:20px">
        <h3>1章の進め方</h3>
        <div class="flow">
          <span>① 目的と仮定を読む</span><b>→</b>
          <span>② パラメータを動かす</span><b>→</b>
          <span>③ 3問を解く</span><b>→</b>
          <span>④ 誤答を説明し直す</span>
        </div>
        <p class="small muted">まず確率・推測を順番に学び、次に手法の選択へ進みます。左上の検索で用語から章へ移動できます。</p>
      </div>
      <div class="callout orange">
        <strong>${state.scope === '2026' ? '現行範囲を表示中' : '2027年改訂範囲を表示中'}</strong>
        <p>${state.scope === '2026'
          ? '2027年1月1日から追加される因果推論は、左上の範囲切替で表示できます。'
          : '因果推論の章と、既存分野の用語の整理に対応した補足も読めます。'}
          公式の範囲・試験概要は2026年10月11日に確認。教材の学習構成・例題・生成データは独自作成です。</p>
      </div>
      <div class="section" style="margin-top:24px">
        <h2>学習マップ</h2>
        <p class="small muted" style="margin:6px 0 14px">主要な考え方を解説。周辺手法は要点を比較し、詳細は公式教材へつなぎます。</p>
        <div class="cards">${list.map((m, i) => `
          <button class="course-card" data-go="${m.id}">
            <span class="index">${String(i + 1).padStart(2, '0')}</span>
            <h3>${m.title}</h3>
            <p>${m.lead}</p>
            <span class="small muted">${state.learned[m.id] ? '✓ 理解確認済み' : '解説・実験・3問'}${m.scope === 'new' ? ' / 2027追加' : ''}</span>
          </button>`).join('')}
        </div>
      </div>
      <div class="panel" style="margin-top:20px">
        <h3>独自演習の使い方</h3>
        <p class="small muted">章別演習と10問練習は即時解説付き。25問の時間制限演習は90分で、提出後に解説を表示します。各問を等配点で集計するため、公式試験の得点や合格見込みには換算しません。</p>
        <div style="margin-top:14px"><button class="btn primary" data-go="practice">演習室を開く</button></div>
      </div>`;
  }

  function chapterHTML(ctx) {
    const { m, index, tab, state, list, Q, SOURCES } = ctx;
    const sections = m.sections.filter(s => s[3] !== 'new' || state.scope === '2027');
    const nextChapter = list[Math.min(list.indexOf(m) + 1, list.length - 1)];
    const tabContent = tab === 'lab'
      ? `<div id="lab-main" class="panel"></div>${m.extraLab ? '<div id="lab-extra" class="panel"></div>' : ''}`
      : tab === 'quiz'
        ? `<p class="small muted">5肢選択・数値入力の独自問題です。数値は指定の単位・丸めで入力してください。最初の解答と最新の解答を別に記録します。</p>${Q.filter(q => q.m === m.id).map(q => questionHTML(q, state)).join('')}`
        : `<div class="lesson-tools">
            <span class="small muted">各トピックをクリックして開閉できます</span>
            <div class="lesson-tool-btns">
              <button class="btn small" type="button" data-sections-toggle="open">すべて開く</button>
              <button class="btn small" type="button" data-sections-toggle="close">すべて閉じる</button>
            </div>
          </div>
          ${sections.map((s, j) => `
            <details class="lesson-section" ${j < 2 ? 'open' : ''}>
              <summary>${s[0]}</summary>
              <div class="detail">
                ${formatRichText(s[1])}
                <div class="formula">${escape(s[2])}</div>
                ${s[4] ? `<div class="formula-note"><strong>式の読み方：</strong>${formatInline(s[4])}</div>` : ''}
              </div>
            </details>`).join('')}
          <div class="lesson-example"><h3>数値で確かめる</h3>${formatRichText(m.example)}</div>
          <div class="callout orange" style="margin-top:18px"><strong>解釈で確認すること（よくある落とし穴）</strong>${formatRichText(m.pitfall)}</div>
          <div style="margin-top:18px"><button class="btn primary" data-go="${m.id}" data-tab="lab">パラメータを動かす →</button></div>`;

    return `
      <div class="page-head">
        <div class="eyebrow">Chapter ${String(index).padStart(2, '0')} / ${m.group}</div>
        <h1>${m.title}</h1>
        <p>${m.lead}</p>
        <div class="tags">
          <span class="tag">${m.scope === 'new' ? '2027年からの追加' : '現行・改訂に共通'}</span>
          <span class="tag">確認問題 3問</span>
        </div>
      </div>
      <div class="callout"><strong>到達目標</strong><p>${m.goal}</p></div>
      <div class="tabs" role="tablist">
        ${[['lesson', '理解する'], ['lab', '動かす'], ['quiz', '確かめる']].map(([t, n]) =>
          `<button class="tab ${tab === t ? 'active' : ''}" role="tab" aria-selected="${tab === t}" data-go="${m.id}" data-tab="${t}">${n}</button>`
        ).join('')}
      </div>
      <div class="chapter-body">
        ${tabContent}
        <div class="lesson-footer">
          <label class="small"><input type="checkbox" data-learned="${m.id}" ${state.learned[m.id] ? 'checked' : ''}> 仮定と結論を自分で説明できた</label>
          <button class="btn" data-go="${nextChapter.id}">次の章 →</button>
        </div>
        <p class="chapter-source">範囲・参考：${m.source.map(id => {
          const s = SOURCES.find(entry => entry.id === id);
          const label = id === 'old' ? '現行範囲' : id === 'new' ? '改訂範囲' : s.name.split('｜')[0];
          return `<a href="${s.url}" target="_blank" rel="noopener">${label}</a>`;
        }).join('')}<a href="#sources">引用と補足</a></p>
      </div>`;
  }

  function coverageHTML(ctx) {
    const { list, eligibleQ, answered, wrong, state, storeAvailable } = ctx;
    const first = answered.filter(q => state.answers[q.id].firstCorrect).length;
    return `
      <div class="page-head">
        <div class="eyebrow">Syllabus & progress</div>
        <h1>範囲対応表・学習記録</h1>
        <p>公式範囲の主要項目を教材の章へ対応させました。各章の概要を押さえ、公式ワークブックの例題・問題集で計算と導出を補います。</p>
      </div>
      <div class="stats-row">
        <div class="stat"><strong>${answered.length}/${eligibleQ.length}</strong><span>解答済み</span></div>
        <div class="stat"><strong>${answered.length ? pct(first / answered.length) : '—'}</strong><span>初回正答率（解答済みのみ）</span></div>
        <div class="stat"><strong>${wrong.length}</strong><span>最新解答が誤答の問題</span></div>
      </div>
      <div class="panel">
        <h3>対応する範囲と扱う深さ</h3>
        <div class="table-wrap">
          <table>
            <thead><tr><th>教材の章</th><th>用語・範囲</th><th>教材内の扱い</th><th>確認</th></tr></thead>
            <tbody>${list.map(m => `
              <tr>
                <td><a href="#${m.id}">${m.title}</a></td>
                <td>${m.terms}</td>
                <td>${m.id === 'multivariate'
                  ? 'PCAは操作・計算。他の方法は目的・仮定の要点'
                  : m.id === 'glm'
                    ? 'logitは操作。生存時間・非線形は要点'
                    : m.id === 'bayesian'
                      ? '共役更新・bootstrapは操作。MCMCは手順の要点'
                      : '主要概念の解説・操作・3問'}${m.scope === 'new' ? '（2027追加）' : ''}</td>
                <td>${state.learned[m.id] ? '✓' : '—'}</td>
              </tr>`).join('')}
            </tbody>
          </table>
        </div>
        <div class="callout orange">
          <strong>補う学習</strong>
          <p>非心分布、各検定法の完全な導出、正準判別・数量化法・構造方程式の詳細、要因計画のalias、MCMCの収束診断などは概要にとどまります。公式範囲表と対応する公式教材で例題を解き、適用条件・計算を確認してください。</p>
        </div>
      </div>
      <div class="panel">
        <h3>学習記録の保存</h3>
        <p class="small muted">同じブラウザで開くと、解答・理解チェック・受験範囲が保存されます。別端末へ移す場合はJSONを出力して読み込めます。プライベートモードやファイルURLで保存が制限される環境では出力を使ってください。</p>
        <div style="display:flex;gap:10px;flex-wrap:wrap;margin-top:14px">
          <button class="btn" id="export">記録を出力</button>
          <label class="btn">記録を読み込む<input type="file" id="import" accept="application/json,.json" hidden></label>
          <button class="btn danger" id="reset">記録を初期化</button>
        </div>
        <p class="storage-note">${storeAvailable ? 'この環境ではブラウザへの保存が利用できます。' : 'この環境ではブラウザ保存を利用できません。記録の出力を使ってください。'}</p>
      </div>`;
  }

  function sourcesHTML(SOURCES) {
    return `
      <div class="page-head">
        <div class="eyebrow">References / checked 2026-10-11</div>
        <h1>出典・利用方法</h1>
        <p>公式の範囲と一次教材を参照し、解説・数値例・問題・図は独自に作成しました。以下は検証に使った短い引用と、その使い方です。</p>
      </div>
      <div class="panel">
        <h3>教材の前提</h3>
        <p class="small">外部ライブラリ・画像・フォントを使いません。教材と同じ場所にあるスクリプトとスタイルシートがあれば、インターネット接続がなくても解説・操作・演習を使えます。出典リンクは接続時に開いてください。</p>
        <p class="small">表記：N(μ,σ²)の第2引数は分散、Gamma(a,b)のbは率、幾何は初成功までの試行数、負の二項はr回成功までの失敗数、logは自然対数。分位点zpはP(Z≤zp)=pの値。回帰のpは切片を含む係数数です。</p>
        <p class="small">数値：CDF・分位点・p値は近似計算。乱数実験は有限回なので理論値と一致しません。表示される電力需要・設備故障の例は学習用の仮想データです。</p>
        <p class="small">演習：5肢選択・数値入力で独自作成。公式過去問を転載していません。時間制限演習は25問・90分、教材内では各問等配点で正答率を表示します。</p>
      </div>
      <div class="panel">
        <h2>引用と参考資料</h2>
        ${SOURCES.map(s => `
          <article class="source-card">
            <h3>${s.name}</h3>
            <div class="small muted">original_text</div>
            <blockquote>${escape(s.quote)}</blockquote>
            <div><b>source</b> — <a href="${s.url}" target="_blank" rel="noopener">${s.url}</a></div>
            <p class="small muted">引用位置：${s.location}</p>
            <p style="margin-top:8px"><b>note</b> — ${s.note}</p>
          </article>`).join('')}
      </div>`;
  }

  function calcWidgetHTML() {
    return `<details class="panel" style="margin-top:14px">
      <summary style="cursor:pointer;font-weight:700">CBT用 簡易電卓（四則・√・ln・exp）</summary>
      <div class="calc-row">
        <input class="calc-input" type="text" data-calc-input placeholder="例: (1.96/0.05)^2 * 0.25 または exp(0.5)">
        <button class="btn" type="button" data-calc-run>計算</button>
        <output class="calc-out" data-calc-out></output>
      </div>
    </details>`;
  }

  function practiceHomeHTML(ctx) {
    const { wrongCount, answeredCount, totalQ, correctCount } = ctx;
    return `
      <div class="page-head">
        <div class="eyebrow">Practice room</div>
        <h1>演習室</h1>
        <p>解答を思い出せるかに加えて、どの仮定を使ったかを言葉にして確認します。</p>
      </div>
      <div class="grid">
        <div class="panel">
          <h3>10問練習</h3>
          <p class="small muted">表示中の範囲からランダムに10問。解答ごとにヒント・解説を確認できます。</p>
          <button class="btn primary" id="practice-random" style="margin-top:14px">10問を選ぶ</button>
        </div>
        <div class="panel">
          <h3>ランダム計算ドリル（変動練習）</h3>
          <p class="small muted">ベイズ・必要標本数・ANOVA表・ネイマン配分・PCA・マルコフ等の頻出計算を毎回新しい数値で生成します。</p>
          <button class="btn primary" id="practice-drill" style="margin-top:14px">計算ドリルを生成（6問）</button>
        </div>
        <div class="panel">
          <h3>誤答を復習</h3>
          <p class="small muted">最新の解答が誤答の${wrongCount}問を表示。正答するまで復習対象として残ります。</p>
          <button class="btn" id="practice-wrong" style="margin-top:14px" ${wrongCount ? '' : 'disabled'}>誤答を解き直す</button>
        </div>
        <div class="panel">
          <h3>時間制限演習（分野バランス抽出）</h3>
          <p class="small muted">全分野からバランスよく抽出した25問・90分（CBT電卓付き）。提出後に解説を表示します。</p>
          <button class="btn primary" id="exam-start" style="margin-top:14px">25問・90分で開始</button>
        </div>
        <div class="panel">
          <h3>学習状況</h3>
          <div class="metrics">
            <span>解答済み<strong>${answeredCount}/${totalQ}</strong></span>
            <span>最新の正答率<strong>${answeredCount ? pct(correctCount / answeredCount) : '—'}</strong></span>
          </div>
          <button class="btn" data-go="coverage">章別の記録を見る</button>
        </div>
      </div>
      <div id="practice-questions" style="margin-top:22px"></div>`;
  }

  function drillsHTML(drills) {
    return '<h2>ランダム計算ドリル（毎回数値が変わる変動練習）</h2>'
      + '<p class="small muted">準1級頻出の計算パターンを新しい数値で演習します。四則電卓を使い、手順ごと定着させましょう。</p>'
      + calcWidgetHTML()
      + drills.map((d, i) => `
        <div class="q-card" data-drill="${i}">
          <div class="q-number"><span>DRILL ${i + 1} / ${d.title}</span><span>変動数値問題</span></div>
          <div class="q-prompt">${escape(d.prompt)}</div>
          <div class="q-answer"><label class="sr-only" for="drill-${i}">数値解答</label><input type="number" id="drill-${i}" step="any" placeholder="数値を入力"></div>
          <div class="q-action">
            <button class="btn primary" type="button" data-drill-check="${i}">解答を確認</button>
            <button class="btn" type="button" data-drill-hint="${i}" aria-expanded="false">ヒント</button>
          </div>
          <div class="q-hint" hidden>${escape(d.hint)}</div>
          <div class="feedback" role="status" hidden></div>
        </div>`).join('')
      + '<div style="margin-top:16px"><button class="btn primary" type="button" id="drill-regen">新しい数値で6問再生成</button></div>';
  }

  function examHTML(ctx) {
    const { ex, examIndex, q, response } = ctx;
    return `
      <div class="page-head">
        <div class="eyebrow">Timed practice / original questions</div>
        <div class="exam-head"><h1>時間制限演習</h1><span class="timer" id="timer" role="timer"></span></div>
        <p>25問・90分。${ex.scope === '2026' ? '現行' : '2027改訂'}範囲（全分野バランス抽出）。解説は提出後に表示します。ブラウザを閉じても制限時間は経過します。</p>
      </div>
      ${calcWidgetHTML()}
      <div class="progress-dots">${ex.ids.map((id, i) => `
        <button data-exam-index="${i}" aria-label="問題${i + 1}${ex.responses[id] !== undefined ? '、解答済み' : ''}${ex.flags[id] ? '、見直し' : ''}"
          class="${i === examIndex ? 'current' : ''} ${ex.responses[id] !== undefined ? 'answered' : ''} ${ex.flags[id] ? 'flagged' : ''}">${i + 1}</button>`).join('')}
      </div>
      <div class="q-card" id="exam-question">
        <div class="q-number"><span>問題 ${examIndex + 1} / 25</span><span>${q.type === 'mc' ? '5肢選択' : '数値入力'}</span></div>
        <div class="q-prompt">${q.t}</div>
        ${q.type === 'mc'
          ? `<div class="q-options">${q.o.map((o, i) =>
              `<label class="q-option"><input type="radio" name="exam-choice" value="${i}" ${String(response) === String(i) ? 'checked' : ''}><span>${String.fromCharCode(65 + i)}. ${escape(o)}</span></label>`
            ).join('')}</div>`
          : `<div class="q-answer"><label class="sr-only" for="exam-number">数値解答</label><input id="exam-number" type="number" step="any" placeholder="数値を入力" value="${escape(response ?? '')}"></div>`}
        <div class="q-action">
          <button class="btn" id="exam-prev" ${examIndex === 0 ? 'disabled' : ''}>← 前へ</button>
          <button class="btn primary" id="exam-next" ${examIndex === 24 ? 'disabled' : ''}>次へ →</button>
          <label class="small"><input type="checkbox" id="exam-flag" ${ex.flags[q.id] ? 'checked' : ''}> 後で見直す</label>
        </div>
      </div>
      <div class="lesson-footer">
        <span class="small muted" id="exam-count">解答済み ${Object.keys(ex.responses).length} / 25</span>
        <button class="btn primary" id="exam-submit">提出して採点</button>
      </div>`;
  }

  function examResultHTML(ctx) {
    const { count, expired, ex, list, Q, getM, validateAnswer } = ctx;
    return `
      <div class="page-head">
        <div class="eyebrow">Practice result</div>
        <h1>${count}/25問 正答</h1>
        <p>${expired ? '制限時間に達したため採点しました。' : '演習を提出しました。'} 正答率${pct(count / 25)}。公式配点・合格判定とは別の教材内集計です。</p>
      </div>
      <div class="panel">
        <h3>分野別の確認</h3>
        <div class="table-wrap">
          <table>
            <thead><tr><th>分野</th><th>正答 / 出題</th></tr></thead>
            <tbody>${list.filter(m => ex.ids.some(id => Q.find(q => q.id === id).m === m.id)).map(m => {
              const ids = ex.ids.filter(id => Q.find(q => q.id === id).m === m.id);
              const n = ids.filter(id => ex.responses[id] !== undefined && validateAnswer(Q.find(q => q.id === id), ex.responses[id])).length;
              return `<tr><td><a href="#${m.id}">${m.title}</a></td><td>${n}/${ids.length}</td></tr>`;
            }).join('')}</tbody>
          </table>
        </div>
      </div>
      <div class="panel">
        <h3>全問の解説</h3>
        ${ex.ids.map((id, i) => {
          const q = Q.find(entry => entry.id === id);
          const v = ex.responses[id];
          const ok = v !== undefined && validateAnswer(q, v);
          return `<details class="q-review">
            <summary class="${ok ? 'result-ok' : 'result-bad'}">${i + 1}. ${ok ? '正答' : v === undefined ? '未解答' : '要復習'} — ${getM(q.m).title}</summary>
            <h3>${q.t}</h3>
            <p>解答：${v === undefined ? '未解答' : q.type === 'mc' ? escape(q.o[+v]) : escape(v)}</p>
            <p>正答：${q.type === 'mc' ? escape(q.o[q.a]) : q.a}</p>
            <p>${q.e}</p>
            <a href="#${q.m}/lesson">この章を読む</a>
          </details>`;
        }).join('')}
      </div>
      <button class="btn primary" id="exam-done" style="margin-top:20px">演習室へ戻る</button>`;
  }

  global.StatViews = {
    formatInline,
    formatRichText,
    overviewHTML,
    chapterHTML,
    questionHTML,
    coverageHTML,
    sourcesHTML,
    calcWidgetHTML,
    practiceHomeHTML,
    drillsHTML,
    examHTML,
    examResultHTML
  };
})(window);
