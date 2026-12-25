(() => {
  'use strict';
  if (window.__fieldnotesSiteLoaded) return;
  window.__fieldnotesSiteLoaded = true;

  const script = document.currentScript;
  const base = new URL('../', script.src);

  if (!document.querySelector('link[rel~="icon"]')) {
    const icon = document.createElement('link');
    icon.rel = 'icon';
    icon.type = 'image/svg+xml';
    icon.href = new URL('site-assets/favicon.svg', base).href;
    document.head.append(icon);
  }

  /* SITE_CONFIG_START */
  const siteConfig = {
    siteName: "FIELD NOTES",
    homeLabel: "FIELD NOTES ホーム",
    navGroups: [
      [
        ["中国語", "learning/chinese.html"],
        ["統計学", "learning/statistics-pre1-interactive.html"],
        ["世界の憲法", "learning/constitutions.html"]
      ],
      [
        ["夜間光", "shumi.html"],
        ["テキスト分析", "topicmodel.html"],
        ["受験生マップ", "childexp.html"]
      ]
    ]
  };
  /* SITE_CONFIG_END */

  function createHeader(path) {
    const header = document.createElement('header');
    header.id = 'site-header';
    header.className = 'site-header';

    const inner = document.createElement('div');
    inner.className = 'site-header-inner';

    const logo = document.createElement('a');
    logo.className = 'site-logo';
    logo.href = new URL('index.html', base).href;
    logo.setAttribute('aria-label', siteConfig.homeLabel);
    logo.textContent = siteConfig.siteName;

    const nav = document.createElement('nav');
    nav.className = 'site-nav';
    nav.setAttribute('aria-label', 'メインナビゲーション');

    siteConfig.navGroups.forEach((group, groupIndex) => {
      if (groupIndex > 0) {
        const sep = document.createElement('span');
        sep.className = 'site-nav-sep';
        sep.setAttribute('aria-hidden', 'true');
        nav.append(sep);
      }
      for (const [label, href] of group) {
        const anchor = document.createElement('a');
        anchor.href = new URL(href, base).href;
        anchor.textContent = label;
        if (path.endsWith('/' + href)) anchor.setAttribute('aria-current', 'page');
        nav.append(anchor);
      }
    });

    inner.append(logo, nav);
    header.append(inner);
    return header;
  }

  let initialized = false;
  function initialize() {
    if (initialized) return;
    initialized = true;

    const path = window.location.pathname;
    const isStat = path.endsWith('/learning/statistics-pre1-interactive.html');
    const isChinese = path.endsWith('/learning/chinese.html');
    const isConstitutions = path.endsWith('/learning/constitutions.html');
    const isHome = path.endsWith('/') || path.endsWith('/index.html');

    const pageClass = isStat
      ? 'site-stat'
      : isChinese
        ? 'site-chinese'
        : isConstitutions
          ? 'site-constitutions'
          : 'site-legacy';
    document.body.classList.add(pageClass);
    if (isHome) document.body.classList.add('field-home');

    let header = document.getElementById('site-header');
    if (!header) {
      header = createHeader(path);
      document.body.prepend(header);
    }

    header.querySelectorAll('.site-nav a').forEach(anchor => {
      if (new URL(anchor.href).pathname === path) anchor.setAttribute('aria-current', 'page');
    });

    document.body.classList.add('site-ready');

    // Legacy htmlwidgets can initialize before the asynchronously loaded shell
    // changes their width. Trigger resize handlers so maps and tables remeasure.
    if (!isStat && !isChinese && !isConstitutions && !isHome &&
        (document.querySelector('.navbar.navbar-default') || document.querySelector('.html-widget'))) {
      const remeasure = () => setTimeout(() => window.dispatchEvent(new Event('resize')), 0);
      document.querySelectorAll('link[href*="site-assets/site.css"]').forEach(link => {
        if (!link.sheet) link.addEventListener('load', remeasure, {once: true});
      });
      remeasure();
    }

    if (isStat) {
      const updateHeight = () => {
        const bottom = Math.max(0, header.getBoundingClientRect().bottom);
        document.documentElement.style.setProperty('--site-header-height', `${bottom}px`);
      };
      updateHeight();
      window.addEventListener('resize', updateHeight);
      window.addEventListener('scroll', updateHeight, {passive: true});
      if ('ResizeObserver' in window) new ResizeObserver(updateHeight).observe(header);
    }
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', initialize, {once: true});
    // Readiness fallback for older report scripts that suppress DOMContentLoaded listeners.
    const checkReady = () => {
      if (document.readyState !== 'loading') initialize();
      else setTimeout(checkReady, 25);
    };
    setTimeout(checkReady, 25);
  } else {
    initialize();
  }
})();
