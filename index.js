(() => {
  'use strict';

  const requested = new URL(location.href).searchParams.get('lang');
  const japanese = requested === 'ja' || (requested !== 'en' && /^ja\b/i.test(navigator.language));
  const lang = japanese ? 'ja' : 'en';
  const text = (en, ja) => japanese ? ja : en;
  const find = selector => document.querySelector(selector);
  const all = selector => document.querySelectorAll(selector);

  document.documentElement.lang = lang;
  if (japanese) {
    document.title = 'いとなみ · Haskell でつくるゲームの住民の暮らし';
    find('meta[name="description"]').content = 'いとなみは、ゲームの住民の暮らしをつくるオープンソースの Haskell ライブラリです。「鐘の渡し」で小麦粉を運ぶ時間を変えて、二通りの夕暮れを見比べられます。';
  }
  document.addEventListener('DOMContentLoaded', () => {
    if (japanese) {
      for (const element of all('[data-label-ja]')) {
        element.setAttribute('aria-label', element.dataset.labelJa);
      }
    }
    find('.language [lang="' + lang + '"]').setAttribute('aria-current', 'page');
    for (const link of all('.studio, .character')) {
      const url = new URL(link.href);
      url.searchParams.set('lang', lang);
      link.href = url.href;
    }
    setupExamples();
    if (window.ItonamiArt && window.ItonamiScene) {
      setupScene(window.ItonamiArt, window.ItonamiScene);
    }
  });

  function setupScene(art, scene) {
    const canvas = find('#world');
    const portrait = find('.portrait');
    const clock = find('#clock');
    const range = find('#time');
    const play = find('#play');
    const picks = all('[name="trip"]');
    const outcomes = all('.outcome');
    const motion = matchMedia('(prefers-reduced-motion: reduce)');
    const period = scene.project.period;
    const versions = [
      { project: scene.project, trace: scene.trace },
      { project: scene.alternate, trace: scene.comparison }
    ];
    let version = picks[1].checked ? 1 : 0;
    let playing = !motion.matches;
    let time = 38;
    let seconds = 0;
    let lastTick = null;
    let previous = null;
    let frame = 0;
    let visible = true;
    range.max = String(period - 1);

    function paint() {
      art.draw(canvas, {
        ...versions[version], time, now: seconds, selected: null,
        place: null, lang, reduced: motion.matches
      });
      const tick = Math.floor(time);
      if (tick !== lastTick) {
        lastTick = tick;
        range.value = tick;
        range.style.setProperty('--value', (tick / (period - 1) * 100) + '%');
        range.setAttribute('aria-valuetext', text('Tick ' + tick, tick + ' 刻'));
        clock.textContent = text('Tick ' + String(tick).padStart(3, '0'), String(tick).padStart(3, '0') + ' 刻');
      }
    }
    function updateStory() {
      outcomes.forEach((outcome, i) => { outcome.hidden = i !== version; });
      const { project, trace } = versions[version];
      const passenger = trace.events.find(event =>
        event.rule === 'cross-ferry' && event.status === 'ok' && event.who !== 'oren');
      const actor = project.residents.find(person => person.id === passenger?.who);
      if (actor) art.portrait(portrait, actor);
    }
    function animate(now) {
      if (previous === null || now - previous >= 1000 / 30 - 1) {
        const delta = previous === null ? 0 : Math.min(0.2, (now - previous) / 1000);
        previous = now;
        seconds += delta;
        time = (time + delta * 3) % period;
        paint();
      }
      frame = requestAnimationFrame(animate);
    }
    function syncPlayback() {
      cancelAnimationFrame(frame);
      previous = null;
      if (playing && visible && !document.hidden) frame = requestAnimationFrame(animate);
      const label = playing ? text('Pause', '一時停止') : text('Play', '再生');
      play.setAttribute('aria-label', label);
      play.title = label;
      play.querySelector('use').setAttribute('href', playing ? '#stop' : '#go');
    }
    function seek(tick) {
      playing = false;
      time = tick;
      syncPlayback();
      paint();
    }
    play.addEventListener('click', () => {
      playing = !playing;
      syncPlayback();
    });
    range.addEventListener('input', () => seek(range.valueAsNumber));
    for (const button of all('[data-tick]')) {
      const tick = Number(button.dataset.tick);
      button.setAttribute('aria-label', text('Jump to tick ' + tick, tick + ' 刻に移動'));
      button.addEventListener('click', () => seek(tick));
      button.disabled = false;
    }
    for (const pick of picks) {
      pick.addEventListener('change', () => {
        version = Number(pick.value);
        updateStory();
        paint();
      });
    }
    new ResizeObserver(() => {
      paint();
      updateStory();
    }).observe(canvas);
    new IntersectionObserver(([entry]) => {
      visible = entry.isIntersecting;
      syncPlayback();
    }).observe(canvas);
    document.addEventListener('visibilitychange', syncPlayback);
    motion.addEventListener('change', () => {
      if (motion.matches) playing = false;
      syncPlayback();
      paint();
    });
    paint();
    updateStory();
    syncPlayback();
    find('#unavailable').hidden = true;
    find('.delivery').disabled = play.disabled = range.disabled = false;
  }

  function setupExamples() {
    const programs = all('.program');
    const buttons = all('.topics button');
    const notes = all('.notes p');
    const copy = find('#copy-code');
    const status = find('#copied');
    let reset;
    for (const block of all('pre code')) {
      const pieces = block.textContent.split(/("[^"]*"|\b(?:import|qualified|as|True|\d+|L\.\w+)\b)/);
      block.replaceChildren(...pieces.map((part, i) => {
        if (i % 2 === 0) return part;
        const span = document.createElement('span');
        span.className = part.startsWith('L.') ? 'function' : /^(import|qualified|as)$/.test(part) ? 'keyword' : 'value';
        span.textContent = part;
        return span;
      }));
    }
    buttons.forEach((button, i) => {
      button.addEventListener('click', () => {
        status.textContent = '';
        programs.forEach((program, j) => {
          program.hidden = notes[j].hidden = i !== j;
          buttons[j].setAttribute('aria-pressed', String(i === j));
        });
      });
    });
    find('.topics').hidden = false;
    copy.hidden = false;
    copy.addEventListener('click', async () => {
      const code = find('.program:not([hidden]) code');
      try {
        await navigator.clipboard.writeText(code.textContent + '\n');
        status.textContent = text('Copied', 'コピー済み');
      } catch {
        window.getSelection().selectAllChildren(code);
        status.textContent = text('Selected', '選択済み');
      }
      clearTimeout(reset);
      reset = setTimeout(() => { status.textContent = ''; }, 2000);
    });
  }
})();
