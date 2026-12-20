/* Itonami Studio. This is the view and editing layer. The interpreter owns decisions. */
(() => {
  'use strict';

  const engine = window.Itonami, art = window.ItonamiArt;
  const $ = id => document.getElementById(id);
  const sheet = $('sheet'), query = new URLSearchParams(location.search);
  const reduced = matchMedia('(prefers-reduced-motion: reduce)');
  const maxTick = 1_000_000, clone = x => JSON.parse(JSON.stringify(x));
  const clamp = (v, min, max) => Math.max(min, Math.min(max, v));
  const S = {
    ja: (query.get('lang') || navigator.language).startsWith('ja'),
    mode: 'b', tab: 'cast', who: null, place: null, filter: '', cursor: 0, ticks: 1,
    playing: false, speed: 1, loop: false, labels: false, wide: false, sound: false,
    undo: [], redo: [], diffs: [], changes: new Map(), focus: null, prompt: ''
  };
  const t = (en, ja) => S.ja ? ja : en;
  function word(value,model) {
    const labels = S.ja ? engine.words : engine.labels;
    return model.p.title === 'Bellwater' && Object.hasOwn(labels || {},value) ? labels[value] : value;
  }
  const label = (item, model) => word(item?.name || item?.id || '—', model);
  const person = (model, id) => label(model.people.get(id) || {id}, model);
  const site = (model, id) => label(model.sites.get(id) || {id}, model);
  const tick = () => Math.floor(S.cursor);
  const endTick = () => Math.max(S.ticks-1,0);
  const current = () => S.mode === 'a' ? S.a : S.b;
  const mark = at => 't ' + at;
  const day = (p, at) => t('Day ' + (1 + Math.floor(at / p.period)), (1 + Math.floor(at / p.period)) + '日目');
  const eventKey = e => e.time + '/' + e.who;
  const sources = () => S.mode === 'both' ? ['a','b'] : [S.mode];
  const changed = () => JSON.stringify(S.a.raw) !== JSON.stringify(S.b.raw);

  // User-authored names and project text are always inserted as text nodes.
  function el(tag, cls, ...items) {
    const n = document.createElement(tag);
    if (cls) n.className = cls;
    n.append(...items.flat().filter(x => x !== null && x !== false && x !== undefined));
    return n;
  }
  const div = (cls, ...items) => el('div', cls, ...items);
  const txt = (str, cls) => el('span', cls, str);
  const small = str => el('small', '', str);
  const bold = str => el('strong', '', str);
  const h = str => el('h3', '', str);
  const spacer = () => div('spacer');
  const icons = {
    open: 'M3 19V5h7l2 3h8v3M3 19l3-8h16l-3 8z',
    save: 'M12 3v12m-5-5 5 5 5-5M4 15v5h16v-5',
    undo: 'M4 9h10a6 6 0 0 1 0 12h-4M9 4 4 9l5 5',
    redo: 'M20 9H10a6 6 0 0 0 0 12h4M15 4l5 5-5 5',
    help: 'M3 12a9 9 0 1 1 18 0 9 9 0 0 1-18 0M9.2 9a2.9 2.9 0 1 1 4.7 2.3c-1.3.8-1.9 1.2-1.9 2.4M12 17h.02',
    play: 'M7 4.5v15l12-7.5z',
    pause: 'M6 5v14h4V5zM14 5v14h4V5z',
    prev: 'M5 6v12M19 5 9 12l10 7z',
    next: 'M19 6v12M5 5l10 7-10 7z',
    loop: 'm15 2 4 4-4 4M19 6H7a4 4 0 0 0-4 4v2m6 10-4-4 4-4m-4 4h12a4 4 0 0 0 4-4v-2',
    split: 'M3 5h18v14H3zM12 3v18',
    sun: 'M8 12a4 4 0 1 1 8 0 4 4 0 0 1-8 0M12 2v2m0 16v2M2 12h2m16 0h2M5 5l1 1m12 12 1 1M5 19l1-1M18 6l1-1',
    at: 'M4 12a8 8 0 1 1 16 0 8 8 0 0 1-16 0M12 7v5l3 2',
    right: 'm9 5 7 7-7 7', left: 'm15 5-7 7 7 7', down: 'm5 9 7 7 7-7',
    expand: 'M4 10V4h6m4 0h6v6M4 14v6h6m4 0h6v-6',
    shrink: 'M4 10h6V4m4 0v6h6M4 14h6v6m4 0v-6h6',
    cast: 'M8 8a4 4 0 1 0 8 0 4 4 0 0 0-8 0M4 21v-2c0-7 16-7 16 0v2',
    pin: 'M12 22s8-8 8-13a8 8 0 0 0-16 0c0 5 8 13 8 13zM9.5 9a2.5 2.5 0 1 1 5 0 2.5 2.5 0 0 1-5 0',
    events: 'M4 5h1m4 0h11M4 12h1m4 0h11M4 19h1m4 0h11',
    edit: 'M4 16 16 4a2.8 2.8 0 0 1 4 4L8 20l-5 1zM14 6l4 4',
    add: 'M12 4v16M4 12h16', close: 'M6 6l12 12M6 18 18 6',
    remove: 'M4 6h16M9 6V3h6v3M6 6l1 15h10l1-15M10 11v6m4-6v6',
    arrow: 'M4 12h16m-6-6 6 6-6 6', check: 'm4 12 5 5L20 6',
    stop: 'M3 12a9 9 0 1 1 18 0 9 9 0 0 1-18 0M6 6l12 12',
    signal: 'M10 8a5 5 0 0 0 0 8M7 5a9 9 0 0 0 0 14m7-11a5 5 0 0 1 0 8m3-11a9 9 0 0 1 0 14M12 12h.02',
    mute: 'M4 9h4l5-4v14l-5-4H4zM17 10l5 5m0-5-5 5',
    speaker: 'M3 9h4l5-4v14l-5-4H3zM16 9a4 4 0 0 1 0 6m3-9a8 8 0 0 1 0 12',
    globe: 'M3 12a9 9 0 1 1 18 0 9 9 0 0 1-18 0M3 12h18M12 3c-5 4-5 14 0 18 5-4 5-14 0-18z',
    note: 'M5 3h10l4 4v14H5zM9 11h6m-6 4h6M14 3v5h5',
    copy: 'M8 8h12v13H8zM4 16V3h12'
  };
  function icon(name) {
    const ns = 'http://www.w3.org/2000/svg';
    const svg = document.createElementNS(ns,'svg'), path = document.createElementNS(ns,'path');
    svg.setAttribute('viewBox','0 0 24 24');
    svg.setAttribute('aria-hidden','true');
    path.setAttribute('d',icons[name]);
    if (['play','pause'].includes(name)) path.setAttribute('fill','currentColor');
    svg.append(path);
    return svg;
  }
  function button(caption, action, glyph, cls = '', title = caption) {
    const b = el('button', cls, glyph && icon(glyph), caption && txt(caption));
    b.type = 'button';
    b.onclick = action;
    if (title) {
      b.title = title;
      b.setAttribute('aria-label', title);
    }
    return b;
  }
  function tool(glyph, title, action, cls = 'tool') {
    return button('',action,glyph,cls,title);
  }
  function toggle(b,on) {
    b.classList.toggle('on',on);
    b.setAttribute('aria-pressed',String(on));
    return b;
  }
  function inactive(b,disabled) { b.disabled = disabled; return b; }
  function choice(options, value, action, title) {
    const s = el('select');
    if (title) s.setAttribute('aria-label', title);
    for (const [id,name] of options) s.append(new Option(name,id));
    s.value = value;
    s.onchange = () => action(s.value);
    return s;
  }
  function toast(message, action) {
    clearTimeout(toast.timer);
    $('toast').replaceChildren(message,...(action ? [action] : []));
    $('toast').hidden = false;
    toast.timer = setTimeout(() => $('toast').hidden = true, action ? 7200 : 3500);
  }
  function portrait(r,size = '') {
    const c = el('canvas','portrait ' + size);
    c.setAttribute('aria-hidden','true');
    c.style.setProperty('--hue',r.color);
    requestAnimationFrame(() => { if (c.isConnected && c.clientWidth) art.portrait(c,r); });
    return c;
  }

  // The index keeps value history sparse. Binary search works at any scrub position,
  // including the tick before a rule saw a memory and the tick after it changed.
  function push(map,key,value) {
    if (!map.has(key)) map.set(key,[]);
    map.get(key).push(value);
  }
  function through(items, at) {
    let lo = 0, hi = items.length;
    while (lo < hi) {
      const mid = (lo + hi) >>> 1;
      if (items[mid].time <= at) lo = mid + 1;
      else hi = mid;
    }
    return lo;
  }
  const last = (items, at) => items?.[through(items,at) - 1];
  const latest = (model,who,at = tick()) => last(model.events.get(who),at);
  const seriesKey = (scope,id,key,target) => [scope,id,key,target].join('|');
  function prepare(raw, ticks, supplied) {
    const p = engine.validate(raw), clips = new Map(), effects = new Map(), fields = new Map();
    function add(scope, id, key, target, change) {
      const path = seriesKey(scope,id,key,target);
      if (!clips.has(path)) push(fields,scope + '|' + id,{key,target,path});
      push(clips,path,change);
    }
    for (const [key,value] of Object.entries(p.facts)) add('world','',key,'',{time:-1,value});
    for (const r of p.residents)
      for (const [key,value] of Object.entries(r.memory)) add('self',r.id,key,'',{time:-1,value});
    for (const rel of p.ties) add('tie',rel.from,rel.kind,rel.to,{time:-1,value:rel.value});
    const calculated = engine.run(raw,ticks,c => {
      push(effects,eventKey(c),c);
      if (c.scope === 'tie') add('tie',c.who,c.key,c.target,c);
      else if (c.scope === 'world') add('world','',c.key,'',c);
      else add('self',c.target,c.key,'',c);
    });
    const trace = supplied || calculated;
    const people = new Map(p.residents.map(r => [r.id,r]));
    const sites = new Map(p.places.map(pl => [pl.id,pl]));
    const events = new Map(), visits = new Map(), byKey = new Map(), order = new Map();
    for (const e of trace.events) {
      push(events,e.who,e);
      push(visits,e.from,e);
      if (e.from !== e.to) push(visits,e.to,e);
      order.set(eventKey(e),order.size);
      byKey.set(eventKey(e),e);
    }
    return {p,raw,trace,people,sites,events,visits,clips,effects,fields,byKey,order};
  }
  function signature(model, e) {
    if (!e) return '';
    return JSON.stringify([e.rule,e.verb,e.from,e.to,e.end,e.status,e.heard,
      (model.effects.get(eventKey(e)) || []).map(c => [c.scope,c.key,c.target,c.before,c.value])]);
  }
  function differences(a,b) {
    const result = [];
    for (const [key,e] of a.byKey) {
      const other = b.byKey.get(key);
      if (signature(a,e) !== signature(b,other))
        result.push({time:e.time,who:e.who,a:e,b:other});
    }
    for (const [key,e] of b.byKey)
      if (!a.byKey.has(key)) result.push({time:e.time,who:e.who,b:e});
    return result.sort((x,y) => x.time - y.time);
  }
  function refreshDiffs() {
    S.diffs = differences(S.a,S.b);
    S.changes = new Map(S.diffs.map(c => [eventKey(c),c]));
  }
  function load(bundle) {
    const ticks = bundle.trace?.ticks ?? bundle.project.period;
    const a = prepare(bundle.project,ticks,bundle.trace);
    const b = bundle.alternate ? prepare(bundle.alternate,ticks,bundle.comparison) : a;
    Object.assign(S,{a,b,ticks,mode:'b',cursor:0,who:b.p.residents[0]?.id,place:null,labels:false,
      tab:'cast',filter:'',playing:false,undo:[],redo:[],focus:null,prompt:''});
    S.saved = JSON.stringify(b.raw);
    refreshDiffs();
  }
  function selected(model = current()) { return model.people.get(S.who); }
  function isBellwater(model) { return model.p.title === 'Bellwater' && model.people.has('mara'); }
  function ruleOf(model,e) { return model.people.get(e.who)?.rules.find(r => r.id === e.rule); }
  function route(model,e) {
    return e.from === e.to ? site(model,e.from) : site(model,e.from) + ' → ' + site(model,e.to);
  }
  function conditionValue(model,who,c,at) {
    const path = seriesKey(c.target ? 'tie' : 'self',who,c.key,c.target || '');
    return last(model.clips.get(path),at)?.value ?? 0;
  }
  function describeCondition(model,c) {
    return (c.target ? person(model,c.target) + ' · ' : '') + word(c.key,model) + ' ' +
      ({'==':'=','!=':'≠','>=':'≥','<=':'≤'}[c.op] || c.op) + ' ' + c.value;
  }
  function reason(model,e) {
    const r = ruleOf(model,e);
    if (!r) return e.reason;
    if (e.status === 'blocked') {
      const failure = /^world (\S+) was (-?\d+), expected (\S+) (-?\d+)$/.exec(e.reason);
      if (failure) {
        const [,key,actual,op,value] = failure;
        const need = describeCondition(model,{key,op,value});
        if (isBellwater(model) && op === '>' && value === '0' && actual === '0') {
          if (key === 'seats') return t('No seats remained on the ferry.','渡し舟に空席がありませんでした。');
          if (key === 'lantern') return t('The bakery window was still dark.','パン屋の窓にまだ灯りがありませんでした。');
        }
        return t('Needed ' + need + '. The actual value was ' + actual + '.',
          '「' + need + '」が必要でしたが、' + word(key,model) + 'は ' + actual + ' でした。');
      }
      const facts = r.require.map(c => describeCondition(model,c)).join(t(' and ','、'));
      return t('Needed ' + facts + ' when it was their turn.','順番が来たときに「' + facts + '」を満たせませんでした。');
    }
    if (isBellwater(model) && r.when.length === 1 && !r.require.length) {
      const gate = r.when[0];
      const signal = last(model.clips.get(seriesKey('self',e.who,gate.key,'')),e.time-1);
      if (gate.key === 'bell' && !gate.target && signal?.scope === 'say' && signal.value > 0) {
        const sender = person(model,signal.who), listener = person(model,e.who);
        return t(sender + '’s bell reached ' + listener + ' at ' + mark(signal.time) + '.',
          '時刻 ' + signal.time + ' に、' + sender + 'の鐘の音が' + listener + 'に届きました。');
      }
    }
    if (isBellwater(model) && !r.when.length && r.require.length === 1) {
      const gate = r.require[0];
      if (gate.key === 'seats' && gate.op === '>' && gate.value === 0)
        return t('There was a seat left when ' + person(model,e.who) + ' boarded.',
          person(model,e.who) + 'が乗る番には、まだ空席がありました。');
    }
    const gates = r.when.map(c => describeCondition(model,c) + ' (' + t('actual ','実際は ') + conditionValue(model,e.who,c,e.time - 1) + ')');
    const facts = r.require.map(c => describeCondition(model,c));
    const why = gates.concat(facts);
    if (why.length) return t('Met ' + why.join(' and ') + '.', '「' + why.join('、') + '」が成立しました。');
    const previous = latest(model,e.who,e.time-1);
    if (previous?.end === e.time && previous.from !== previous.to && r.from === e.from) {
      const until = e.time - (e.time % model.p.period) + r.until;
      return t(person(model,e.who) + ' reached ' + site(model,e.from) + ' at ' + mark(e.time) + ', before the cutoff at ' + mark(until) + '.',
        person(model,e.who) + 'は時刻 ' + e.time + ' に' + site(model,e.from) + 'へ到着。時刻 ' + until + ' より前に始められました。');
    }
    const when = mark(r.at) + '–' + (r.until - 1);
    return t('Scheduled for ' + when + (r.from ? ' at ' + site(model,r.from) : '') + ', priority ' + r.priority + '.',
      (r.from ? site(model,r.from) + 'で' : '') + '時刻 ' + r.at + '〜' + (r.until-1) + ' に実行できます。優先度 ' + r.priority + '。');
  }
  function predecessors(m,e) {
    return e.causes.map(([time,who]) => m.byKey.get(eventKey({time,who}))).filter(Boolean);
  }
  // ----- Rehearsal controls -----
  function brand() {
    const logo = icon('sun');
    logo.setAttribute('viewBox','0 0 40 40');
    logo.classList.add('crest');
    const path = logo.firstChild;
    path.setAttribute('d','M5 27Q20 14 35 27M5 32Q20 19 35 32M20 5v4M8 10l3 3m21-3-3 3M4 18l3 1m26 0 3-1');
    const disc = path.cloneNode();
    disc.setAttribute('d','M13 20a7 7 0 1 1 14 0Q20 17 13 20');
    disc.setAttribute('fill','#D97942');
    disc.setAttribute('stroke','none');
    logo.append(disc);
    return div('brand',logo,txt('Itonami'),txt('Studio','studio'));
  }
  function mast() {
    const project = button(word(S.b.p.title,S.b) || t('Untitled','無題'),() => edit('world'),null,'project',t('Project settings','プロジェクト設定'));
    project.append(icon('down'));
    if (dirty()) project.prepend(txt('','unsaved'));
    const lang = button(t('日本語','EN'),() => { S.ja = !S.ja; render(); },'globe','lang',t('日本語に切り替え','Switch to English'));
    $('mast').replaceChildren(brand(),project,spacer(),
      inactive(tool('undo',t('Undo','元に戻す'),() => historyStep(false)),!S.undo.length),
      inactive(tool('redo',t('Redo','やり直す'),() => historyStep(true)),!S.redo.length),
      div('divider'),button(t('Open','開く'),openProject,'open','open-file'),
      button(t('Export','書き出す'),exportMenu,'save','primary export'),lang,tool('help',t('Help','使い方'),help));
  }
  function setMode(mode) {
    S.mode = mode;
    render();
  }
  function toggleWide() {
    S.wide = !S.wide;
    render();
  }
  function setTab(tab) {
    S.tab = tab;
    S.filter = '';
    S.place = null;
    S.labels = tab === 'places';
    render();
  }
  function focusResident(id) {
    pause();
    if (!current().people.has(id)) S.mode = S.a.people.has(id) ? 'a' : 'b';
    S.who = id;
    S.tab = 'cast';
    S.place = null;
    S.filter = '';
    S.focus = null;
    if (S.wide && !selected()) S.wide = false;
    render();
  }
  function focusPlace(id) {
    pause();
    S.tab = 'places';
    S.place = id;
    S.labels = true;
    S.wide = false;
    render();
  }
  function focusEvent(e) {
    seek(e.time);
    S.wide = false;
    focusResident(e.who);
  }
  function focusDifference(d) {
    if (!d) return;
    pause();
    Object.assign(S,{cursor:d.time,who:d.who,place:null,mode:'both',focus:d,tab:'cast'});
    render();
  }
  function stepDifference(dir) {
    const ds = S.diffs;
    if (!ds.length) return;
    const i = ds.indexOf(S.focus || S.changes.get(eventKey({time:tick(),who:S.who})));
    if (i >= 0) focusDifference(ds[(ds.length + i + dir) % ds.length]);
    else {
      const at = through(ds,tick() - 1);
      focusDifference(ds[(ds.length + at + (dir < 0 ? -1 : 0)) % ds.length]);
    }
  }
  function directors() {
    const group = div('switch');
    for (const [id,title] of [['a',t('Original','原案')],['b',t('Draft','編集案')],['both',t('Compare','比較')]]) {
      const b = button(title,() => setMode(id),id === 'both' && 'split');
      if (id !== 'both') b.prepend(txt(id.toUpperCase(),'keycap'));
      else if (S.diffs.length) b.append(txt(S.diffs.length,'count'));
      group.append(toggle(b,id === S.mode));
    }
    const stamp = button('',timeSettings,null,'stamp',t('Rehearsal length','再生する長さ'));
    stamp.id = 'stamp';
    $('director').replaceChildren(group,spacer(),stamp);
    $('scene-tools').replaceChildren(
      toggle(tool('pin',t('Show place labels','地名を表示'),() => { S.labels = !S.labels; directors(); draw(); }),S.labels),
      tool(S.wide ? 'shrink' : 'expand',S.wide ? t('Show inspector','詳細を表示') : t('Expand stage','全体表示'),toggleWide));
    $('desk').classList.toggle('wide',S.wide);
    $('scenes').classList.toggle('both',S.mode === 'both');
    for (const id of ['a','b']) {
      $(id).hidden = !sources().includes(id);
      const caption = id === 'a' ? t('A   Original','A   原案') : t('B   Draft','B   編集案');
      $(id).lastChild.textContent = caption;
      $(id).firstChild.setAttribute('aria-label',caption + ' · ' + t('Select a resident or place','住民か場所を選択'));
    }
    $('duet').hidden = S.mode !== 'both';
    setStamp();
  }
  function setStamp() {
    const at = tick();
    const d = day(current().p,at);
    $('stamp').replaceChildren(icon('sun'),bold(d),txt('·'),txt(S.ticks ? mark(at) + ' / ' + endTick() : t('Initial state','初期状態'),'numeral'),icon('down'));
  }
  function compare() {
    if (S.mode !== 'both') return;
    const d = S.focus || S.changes.get(eventKey({time:tick(),who:S.who}));
    const card = id => {
      const m = S[id], r = selected(m);
      const e = d?.[id] || latest(m,S.who);
      const active = e && e.end > tick();
      const action = active ? (e.status === 'blocked' ? t('Blocked · ','見送り · ') : '') + word(e.verb,m)
        : r ? t('No new action','新しい行動なし') : t('Absent','不在');
      const copy = active ? (e.status === 'blocked' ? reason(m,e) : route(m,e) + ' · ' + mark(e.time) + '–' + e.end)
        : r ? site(m,latest(m,r.id)?.to || r.at) : '—';
      const item = active ? button('',() => reasoning(m,e),null,'take') : div('take');
      item.append(txt(id.toUpperCase(),'keycap'),div('',bold(person(m,S.who) + ' · ' + action),small(copy)));
      if (active) item.append(spacer(),icon('right'));
      return item;
    };
    const row = div('duet-nav');
    if (S.diffs.length) {
      const i = S.diffs.indexOf(d);
      const total = i < 0 ? t(S.diffs.length + ' differences',S.diffs.length + '件の違い')
        : t('Difference ','違い ') + (i + 1) + ' / ' + S.diffs.length;
      row.append(button(total,diffList,'events','link'),spacer(),
        tool('left',t('Previous difference','前の違い'),() => stepDifference(-1)),
        button(t('Next difference','次の違い'),() => stepDifference(1),'right','next-diff'));
    } else row.append(small(t('Actions match over this run.','この期間の行動は同じです。')));
    $('duet').replaceChildren(div('takes',card('a'),card('b')),row);
  }

  let progress, roll, play, elapsed, raf, lastPaint = -1;
  function transport() {
    play = inactive(tool('play',t('Play','再生'),togglePlay,'play'),!S.ticks);
    const speed = choice([0.25,0.5,1,2,4].map(n => [n,n + '×']),S.speed,x => S.speed = +x,t('Play speed','再生速度'));
    const controls = div('controls',tool('prev',t('Previous event','前の出来事'),() => stepEvent(-1)),
      play,tool('next',t('Next event','次の出来事'),() => stepEvent(1)),speed,
      toggle(tool('loop',t('Loop','繰り返し'),() => { S.loop = !S.loop; transport(); draw(); }),S.loop));
    if (window.ItonamiSound) controls.append(toggle(tool(S.sound ? 'speaker' : 'mute',
      t('Event sounds','出来事の音'),toggleSound),S.sound));
    progress = el('input','progress');
    Object.assign(progress,{type:'range',min:0,max:Math.max(1,S.ticks-1),step:1,value:tick(),disabled:S.ticks < 2});
    progress.setAttribute('aria-label',t('Rehearsal tick','再生位置'));
    progress.oninput = () => seek(+progress.value);
    roll = el('canvas','roll');
    roll.setAttribute('aria-hidden','true');
    roll.onpointerdown = onRoll;
    roll.onpointermove = rollHover;
    roll.onpointerleave = hideHint;
    const cursor = div('playhead'); cursor.id = 'playhead';
    const timeline = div('timeline',roll,cursor,progress);
    $('transport').replaceChildren(controls,timeline);
    updatePlay();
  }
  function updatePlay() {
    play.replaceChildren(icon(S.playing ? 'pause' : 'play'));
    play.title = t(S.playing ? 'Pause' : 'Play',S.playing ? '一時停止' : '再生');
    play.setAttribute('aria-label',play.title);
  }
  async function toggleSound() {
    if (toggleSound.pending) return;
    toggleSound.pending = true;
    try {
      if (S.sound) window.ItonamiSound.disable();
      else if (!await window.ItonamiSound.enable()) {
        window.ItonamiSound.disable();
        toast(t('Sound unavailable in this browser.','このブラウザでは音を再生できません。'));
        return;
      }
      S.sound = !S.sound;
      transport(); draw();
    } catch(e) {
      toast(t('Sound unavailable. ','音を再生できません。') + e.message);
    } finally { toggleSound.pending = false; }
  }
  function soundEvents(from,to) {
    if (!S.sound) return;
    const m = current(), events = m.trace.events;
    for (let i=through(events,from-1);events[i]?.time <= to;i++)
      window.ItonamiSound.play(events[i],m.p);
  }
  function pause() {
    S.playing = false;
    if (play) updatePlay();
  }
  function togglePlay() {
    if (!S.ticks) return;
    if (S.playing) return pause();
    if (tick() >= S.ticks-1) seek(0);
    if (S.cursor === tick()) soundEvents(tick(),tick());
    S.playing = true;
    elapsed = performance.now();
    updatePlay();
    animate(elapsed);
  }
  function seek(at, keepPlaying = false) {
    if (!keepPlaying) pause();
    S.cursor = clamp(at,0,endTick());
    S.focus = null;
    progress.value = tick();
    setStamp();
    compare();
    details(true);
    draw();
  }
  function stepEvent(dir) {
    const events = current().trace.events;
    if (!events.length) return seek(tick() + dir);
    const i = dir > 0 ? through(events,tick()) : through(events,tick()-1)-1;
    seek(events[(i + events.length) % events.length].time);
  }
  function animate(now) {
    cancelAnimationFrame(raf);
    if (document.hidden) return;
    if (S.playing) {
      const previous = tick();
      S.cursor += Math.min(250, now - elapsed) * 0.004 * S.speed;
      elapsed = now;
      if (S.cursor >= S.ticks) {
        S.cursor = S.loop ? S.cursor % S.ticks : S.ticks-1;
        if (!S.loop) pause();
      }
      if (tick() !== previous) {
        if (previous > tick()) soundEvents(previous+1,S.ticks-1);
        soundEvents(previous > tick() ? 0 : previous+1,tick());
        S.focus = null;
        progress.value = tick();
        setStamp();
        compare();
        details(true);
      }
    }
    if (now - lastPaint >= 32 || reduced.matches) draw(now);
    if (S.playing || !reduced.matches) raf = requestAnimationFrame(animate);
  }
  const hits = {};
  function draw(now = performance.now()) {
    lastPaint = now;
    for (const id of sources()) {
      const canvas = $(id).firstChild;
      if (!canvas.clientWidth) continue;
      hits[id] = art.draw(canvas,{
        project:S[id].p,trace:S[id].trace,time:Math.min(S.cursor,endTick()),
        now:now/1000,selected:S.tab === 'places' ? null : S.who,place:S.place,
        lang:t('en','ja'),reduced:reduced.matches,labels:S.labels
      });
    }
    if (roll && roll.clientWidth) {
      if (draw.roll !== roll) { drawRoll(); draw.roll = roll; }
      const offset = Math.min(S.cursor,endTick()) / Math.max(1,endTick());
      $('playhead').style.left = 'calc(' + (offset * 100) + '% + ' + (7 - 16 * offset) + 'px)';
    }
  }
  function coords(canvas,e) {
    const box = canvas.getBoundingClientRect();
    return [e.clientX - box.left, e.clientY - box.top];
  }
  function hideHint() { $('hint').hidden = true; }
  function hint(x,y,message) {
    const n = $('hint');
    n.textContent = message;
    n.hidden = false;
    n.style.left = clamp(x-n.offsetWidth/2,8,window.innerWidth-n.offsetWidth-8) + 'px';
    n.style.top = Math.max(6,y-n.offsetHeight-14) + 'px';
  }
  function targetAt(id,e) {
    const [x,y] = coords($(id).firstChild,e);
    function find(items) {
      let best, length = Infinity;
      for (const point of items || []) {
        const d = Math.hypot(x-point.x,y-point.y);
        if (d < length && d <= Math.max(12,point.r)) { length = d; best = point.id; }
      }
      return best;
    }
    const who = find(hits[id]?.people), place = find(hits[id]?.places);
    return who ? {who,name:person(S[id],who)} : place ? {place,name:site(S[id],place)} : null;
  }
  function bindCanvas(id) {
    const canvas = $(id).firstChild;
    canvas.onpointermove = e => {
      const hit = targetAt(id,e);
      canvas.style.cursor = hit ? 'pointer' : 'default';
      if (hit && e.pointerType !== 'touch') hint(e.clientX,e.clientY,hit.name);
      else hideHint();
    };
    canvas.onpointerleave = hideHint;
    canvas.onclick = e => {
      const hit = targetAt(id,e);
      hideHint();
      if (!hit) return;
      if (hit.who) { S.wide = false; focusResident(hit.who); }
      else {
        if (!current().sites.has(hit.place)) S.mode = id;
        focusPlace(hit.place);
      }
    };
  }

  // A lane per resident, or one compact lane for large casts. Pointer clicks on
  // activities jump to the decision. The native range above scrubs every tick.
  function geometry() {
    const m = current(), width = roll.clientWidth, height = roll.clientHeight;
    const count = m.p.residents.length;
    const rows = count <= 8 ? Math.max(1,count) : 1;
    const lane = (height-29)/rows;
    const x = at => 8 + (width-16) * at / Math.max(S.ticks-1,1);
    return {m,width,height,rows,lane,x};
  }
  function drawRoll() {
    const {m,width,height,rows,lane,x} = geometry();
    const d = Math.min(2,window.devicePixelRatio || 1);
    if (roll.width !== Math.round(width*d) || roll.height !== Math.round(height*d)) {
      roll.width = Math.round(width*d); roll.height = Math.round(height*d);
    }
    const c = roll.getContext('2d');
    c.setTransform(d,0,0,d,0,0);
    c.clearRect(0,0,width,height);
    c.font = '11px "Segoe UI", sans-serif';
    const steps = Math.min(endTick(),Math.max(1,Math.floor(width/85)));
    for (let i=0;i<=steps;i++) {
      const at = Math.round(endTick() * i / Math.max(steps,1));
      c.fillStyle = '#546a6c';
      c.textAlign = !i ? 'left' : i === steps ? 'right' : 'center';
      c.fillText(String(at),x(at),11);
      c.fillStyle = '#d6ded8';
      c.fillRect(Math.round(x(at)),19,1,height-18);
    }
    const ids = new Map(m.p.residents.map((r,i) => [r.id,i % rows]));
    for (let i=0;i<rows;i++) {
      c.fillStyle = '#e9ede6';
      c.fillRect(8,28+i*lane,width-16,Math.max(2,lane-3));
    }
    for (const e of m.trace.events) {
      const y = 28 + ids.get(e.who)*lane;
      c.fillStyle = m.people.get(e.who).color;
      c.globalAlpha = S.who === e.who || rows === 1 ? 1 : .67;
      c.beginPath();
      c.roundRect(x(e.time)-1,y,Math.max(3,x(Math.min(S.ticks-1,e.end))-x(e.time)-1),Math.max(3,lane-3),3);
      c.fill();
      if (e.status === 'blocked') {
        c.strokeStyle = '#943917';
        c.lineWidth = 2;
        c.beginPath();
        c.moveTo(x(e.time)-2,y-1); c.lineTo(x(e.time)+4,y+lane-2);
        c.moveTo(x(e.time)+4,y-1); c.lineTo(x(e.time)-2,y+lane-2);
        c.stroke();
      }
    }
    c.globalAlpha = 1;
    if (S.mode === 'both') for (const d of S.diffs) {
      c.fillStyle = '#b95329';
      c.fillRect(x(d.time)-1,14,3,6);
    }
  }
  function rollTarget(e) {
    const {m,width,lane,rows,x} = geometry();
    const [px,py] = coords(roll,e);
    const row = m.p.residents[Math.floor((py-28)/lane)];
    const time = clamp(Math.round((px-8)/(width-16)*endTick()),0,endTick());
    const events = rows === 1 ? m.trace.events : m.events.get(row?.id);
    const item = events && last(events,time);
    return {time,item:item && x(item.end)+1 >= px ? item : null};
  }
  function onRoll(e) {
    hideHint();
    const target = rollTarget(e);
    if (target.item) focusEvent(target.item); else seek(target.time);
  }
  function rollHover(e) {
    if (e.pointerType === 'touch') return;
    const {item,time} = rollTarget(e);
    hint(e.clientX,e.clientY,item ? mark(item.time) + '  ·  ' + person(current(),item.who) + '  ·  ' + word(item.verb,current()) : mark(time));
  }
  // ----- Inspector -----
  function tabs() {
    const m = current();
    const tabs = [['cast','cast',t('Residents','住民')],['places','pin',t('Places','場所')],['log','events',t('Events','出来事')]];
    $('tabs').replaceChildren(...tabs.map(([id,glyph,title]) =>
      toggle(button(title,() => setTab(id),glyph),S.tab === id)));
    const picker = $('picker');
    picker.replaceChildren();
    if (S.tab === 'cast') {
      const rail = div('rail');
      for (const r of m.p.residents) {
        const b = toggle(button('',() => focusResident(r.id),null,'face',label(r,m)),r.id === S.who);
        b.append(portrait(r),txt(label(r,m)));
        rail.append(b);
      }
      picker.append(rail);
      const active = rail.querySelector('.on');
      if (active) rail.scrollLeft = active.offsetLeft + active.offsetWidth / 2 - rail.clientWidth / 2;
    } else if (S.tab === 'log') {
      picker.append(choice([['',t('Everyone','全員')],['!',t('Blocked actions','見送り')],...m.p.residents.map(r => [r.id,label(r,m)])],
        S.filter,filter => { S.filter = filter; details(); },t('Filter events','出来事を絞り込む')));
    }
  }
  function heading(title,action) {
    return div('heading',el('h2','',title),spacer(),action);
  }
  function ruleEdit(who,rule) {
    return button(t('Edit rule','行動を編集'),() => edit('cast',who,'routine',rule),'edit','link');
  }
  function actionCard(m,r,e) {
    const active = e && e.end > tick();
    const next = m.events.get(r.id)?.[through(m.events.get(r.id),tick())];
    if (!e && !next) return div('action quiet',bold(t('No actions in this run','この期間の行動はありません')),
      small(t('Check the starting place and rule conditions.','開始地点と行動条件を確認してください。')));
    const event = e || next, blocked = event.status === 'blocked';
    const canEdit = S.b.people.get(r.id)?.rules.some(q => q.id === event.rule);
    const status = active ? blocked ? t('Blocked','見送り') : t('Now','いま') : e ? t('Last action','直前の行動') : t('Next action','次の行動');
    const card = div('action' + (blocked ? ' blocked' : ''),
      div('row',txt(status,'status'),spacer(),button(mark(event.time) + (blocked ? '' : ' – ' + event.end),() => seek(event.time),'at','link')),
      bold(word(event.verb,m)),small(reason(m,event)));
    if (event.heard.length) {
      const heard = div('heard',icon('signal'),txt(t('Heard by','聞いた人')));
      for (const id of event.heard)
        heard.append(button(person(m,id),() => focusResident(id),null,'link'));
      card.append(heard);
    }
    const see = button(t('Why?','理由を見る'),() => reasoning(m,event),null,'link');
    card.append(div('row',see,spacer(),canEdit && ruleEdit(r.id,event.rule)));
    return card;
  }
  function values(m,scope,id,title) {
    const group = div('values');
    const list = m.fields.get(scope + '|' + id) || [];
    let count = 0;
    for (const f of list) {
      const series = m.clips.get(f.path);
      const c = last(series,tick());
      if (!c) continue;
      const name = (f.target ? person(m,f.target) + ' · ' : '') + word(f.key,m);
      const b = button('',() => clipList(m,name,series),null,'value',name + ' · ' + t('Value history','値の変化'));
      b.append(txt(name),spacer(),bold(String(c.value)),icon('right'));
      group.append(b);
      count++;
    }
    return div('state',h(title),count ? group : small(t('None yet','まだありません')));
  }
  function showEvents(m,events,limit = 6,offset) {
    if (!events.length) return small(t('No matching events.','該当する出来事がありません。'));
    const start = offset ?? clamp(through(events,tick()) - 2,0,Math.max(0,events.length - limit));
    const list = div('events');
    function page(next) {
      list.replaceWith(showEvents(m,events,limit,next));
    }
    if (start > 0) list.append(button(t('Earlier','前へ'),() => page(Math.max(0,start-limit)),'left','more'));
    for (const e of events.slice(start,start+limit)) {
      const b = button('',() => focusEvent(e),null,'entry',mark(e.time) + ' · ' + person(m,e.who) + ' · ' + word(e.verb,m));
      b.classList.toggle('here',e.time <= tick() && e.end > tick());
      const dot = e.status === 'blocked' ? icon('stop') : txt('','dot');
      dot.style.setProperty('--hue',m.people.get(e.who).color);
      b.append(txt(mark(e.time),'numeral'),dot,
        div('',bold(word(e.verb,m)),small((S.tab === 'cast' ? '' : person(m,e.who) + ' · ') + route(m,e))),
        spacer(),icon('right'));
      list.append(b);
    }
    if (start+limit < events.length) list.append(button(t('Later','次へ'),() => page(start+limit),'right','more'));
    return list;
  }
  function castDetail(m,detail) {
    const r = selected(m);
    const add = button(t('Add resident','住民を追加'),() => edit('cast'),'add','link');
    if (!r) {
      if (!S.b.p.places.length) detail.append(small(t('No resident yet. Add a starting place first.','まず住民の出発地点を作ります。')),
        button(t('Add place','場所を追加'),() => edit('place'),'add','outline'));
      else detail.append(small(t('No resident selected.','住民を選んでください。')),add);
      return;
    }
    const e = latest(m,r.id), at = e && e.end > tick() ? route(m,e) : site(m,e?.to || r.at);
    const pencil = S.b.people.has(r.id) && button(t('Edit','編集'),() => edit('cast',r.id),'edit','outline');
    const visit = button(at,() => focusPlace(e?.to || r.at),'pin','location');
    detail.append(heading(label(r,m),pencil),visit,actionCard(m,r,e),
      div('states',values(m,'self',r.id,t('Memories','記憶')),values(m,'tie',r.id,t('Relationships','関係'))),
      div('row',h(t('Itinerary','行動の記録')),spacer(),
        S.b.people.has(r.id) && button(t('Rules','行動の設定'),() => edit('cast',r.id,'routine'),'edit','link')),
      showEvents(m,m.events.get(r.id) || []),div('foot',add));
  }
  function placeDetail(m,detail) {
    const p = m.sites.get(S.place);
    if (p) {
      detail.append(button(t('All places','すべての場所'),() => setTab('places'),'left','link'),
        heading(label(p,m),S.b.sites.has(p.id) && button(t('Edit','編集'),() => edit('place',p.id),'edit','outline')),
        small(p.kind + ' · ' + p.x + ', ' + p.y),h(t('Here now','ここにいる人')));
      const here = m.p.residents.filter(r => {
        const e = latest(m,r.id);
        return e ? e.to === p.id && (e.from === e.to || e.end <= tick()) : r.at === p.id;
      });
      const group = div('row');
      for (const r of here) {
        const b = button(label(r,m),() => focusResident(r.id),null,'link');
        b.prepend(portrait(r,'tiny')); group.append(b);
      }
      detail.append(here.length ? group : small(t('Nobody here','誰もいません')),h(t('Visits and departures','到着と出発')),
        showEvents(m,m.visits.get(p.id) || [],12));
      return;
    }
    detail.append(heading(t('World','世界'),button(t('Edit','編集'),() => edit('world'),'edit','outline')),
      values(m,'world','',t('World facts','世界の状態')),
      div('row',h(t('Places','場所')),spacer(),button(t('Add place','場所を追加'),() => edit('place'),'add','link')));
    for (const pl of m.p.places) {
      const b = button(label(pl,m),() => focusPlace(pl.id),'pin','site');
      b.append(spacer(),small(pl.x + ', ' + pl.y),icon('right'));
      detail.append(b);
    }
  }
  function details(keepScroll = false) {
    const m = current(), panel = $('detail'), top = panel.scrollTop;
    const detail = div('inner');
    if (S.tab === 'cast') castDetail(m,detail);
    else if (S.tab === 'places') placeDetail(m,detail);
    else {
      const list = S.filter === '!' ? m.trace.events.filter(e => e.status === 'blocked')
        : S.filter ? m.events.get(S.filter) || [] : m.trace.events;
      detail.append(heading(t('Events','出来事'),small(list.length)),
        showEvents(m,list,36,keepScroll ? 0 : undefined));
    }
    panel.replaceChildren(detail);
    panel.scrollTop = keepScroll ? top : 0;
  }
  function render() {
    const m = current();
    if (!m.people.has(S.who) && !(S.mode === 'both' && S.a.people.has(S.who))) S.who = m.p.residents[0]?.id;
    document.documentElement.lang = t('en','ja');
    document.title = (word(m.p.title,m) || t('Untitled','無題')) + ' · Itonami Studio';
    $('stage').setAttribute('aria-label',t('Rehearsal','リハーサル'));
    $('inspector').setAttribute('aria-label',t('Inspector','詳細'));
    mast(); directors(); transport(); tabs(); details(); compare(); hideHint();
    draw();
  }

  // ----- Review sheets -----
  function modal(title,cls = '',cancel = () => sheet.close()) {
    pause();
    const body = div('sheet-body'), bar = div('bar'), error = div('error');
    const name = el('h2','',title);
    name.id = 'sheet-title';
    error.setAttribute('role','alert');
    sheet.className = cls;
    sheet.setAttribute('aria-labelledby','sheet-title');
    sheet.replaceChildren(div('sheet-head',name,spacer(),tool('close',t('Close','閉じる'),cancel)),body,error,bar);
    sheet.oncancel = e => { e.preventDefault(); cancel(); };
    if (!sheet.open) sheet.showModal();
    return {body,bar,error};
  }
  function action(title,fn,glyph = 'check') { return button(title,fn,glyph,'primary'); }
  function attempt(error,fn) {
    try { error.textContent = ''; fn(); }
    catch (e) { error.textContent = t('Please check your input. ','入力を確認してください。') + e.message; }
  }
  function jump(e) {
    if (current().byKey.get(eventKey(e)) !== e) S.mode = 'a';
    sheet.close(); focusEvent(e);
  }
  function diffList() {
    const {body} = modal(t('Where the actions differ','行動が変わるところ'));
    body.append(small(t('Choose a decision to see both scenes at that tick.','行動を選ぶと、その瞬間の二つの場面が並びます。')));
    const lines = div('lines');
    let offset = 0;
    const more = button(t('More','もっと見る'),fill,'down','link');
    function fill() {
      for (const d of S.diffs.slice(offset,offset+80)) {
        const summary = (m,e) => !e ? '—' : word(e.verb,m) + ' · ' +
          (e.status === 'blocked' ? t('Blocked','見送り') : mark(e.time) + '–' + e.end);
        const b = button('',() => { sheet.close(); focusDifference(d); },null,'line');
        b.append(div('',bold(mark(d.time) + ' · ' + person(d.b ? S.b : S.a,d.who)),
          small('A   ' + summary(S.a,d.a)),small('B   ' + summary(S.b,d.b))),spacer(),icon('right'));
        lines.append(b);
      }
      offset += 80;
      more.hidden = offset >= S.diffs.length;
    }
    fill(); body.append(lines,more);
  }
  function clipList(m,name,series) {
    const {body} = modal(name);
    body.append(small(t('Choose a value change to visit the action that caused it.','値の変化を選ぶと、きっかけになった行動に移動します。')));
    const rows = div('lines');
    let end = series.length;
    function fill() {
      const count = Math.max(0,end-100);
      for (let i=end-1;i>=count;i--) {
        const c = series[i], e = m.byKey.get(eventKey(c));
        if (!e) rows.append(div('line',txt(t('Starting value','初期値')),spacer(),bold(c.value)));
        else {
          const b = button('',() => jump(e),null,'line');
          b.append(div('',bold(mark(c.time) + '  ·  ' + person(m,e.who)),small(word(e.verb,m))),
            spacer(),txt(c.before + ' → ' + c.value,'numeral'),icon('right'));
          rows.append(b);
        }
      }
      end = count;
      more.hidden = !end;
    }
    const more = button(t('Earlier','前へ'),fill,'down','link');
    fill();
    body.append(rows,more);
  }
  function reasoning(m,e) {
    const r = ruleOf(m,e);
    const {body,bar} = modal(word(e.verb,m));
    body.append(bold(person(m,e.who) + ' · ' + mark(e.time) + ' · ' + route(m,e)),h(t('Decision','判断')),
      el('p','',reason(m,e)));
    if (r) body.append(small(t('Daily window ','毎日の時間帯 ') + r.at + ' ≤ t < ' + r.until +
      '  ·  ' + t('Priority ','優先度 ') + r.priority + '  ·  ' + t('Rule ','行動 ') + r.id));
    if (r?.when.length) body.append(small(t('Before deciding · ','判断前 · ') +
      r.when.map(c => describeCondition(m,c)).join('   ·   ')));
    if (r?.require.length) body.append(small(t('Before acting · ','実行前 · ') +
      r.require.map(c => describeCondition(m,c)).join('   ·   ')));
    const previous = predecessors(m,e);
    if (previous.length) {
      body.append(h(t('What led here','この行動のきっかけ')));
      const list = div('lines');
      for (const item of previous) {
        const b = button('',() => jump(item),null,'line');
        b.append(div('',bold(mark(item.time) + '  ·  ' + person(m,item.who)),small(word(item.verb,m))),spacer(),icon('right'));
        list.append(b);
      }
      body.append(list);
    }
    const effects = m.effects.get(eventKey(e)) || [];
    if (effects.length) {
      body.append(h(t('What changed','変わったこと')));
      for (const c of effects) {
        const owner = c.scope === 'world' ? t('World','世界') : (c.scope === 'tie' ? person(m,e.who) + ' → ' : '') + person(m,c.target);
        body.append(div('line',txt(owner + ' · ' + word(c.key,m)),spacer(),bold(c.before + ' → ' + c.value)));
      }
    }
    const at = through(m.trace.events,e.time-1);
    if (m.trace.events[at+1]?.time === e.time) {
      body.append(h(t('Resolution order','同時刻の処理順')));
      for (let i=at;m.trace.events[i]?.time === e.time;i++) {
        const other = m.trace.events[i];
        const b = button(person(m,other.who) + ' · ' + word(other.verb,m),() => jump(other),
          other.status === 'blocked' ? 'stop' : 'check','line');
        b.append(spacer(),small(t('Priority ','優先度 ') + ruleOf(m,other)?.priority));
        body.append(b);
      }
    }
    if (S.b.people.get(e.who)?.rules.some(rule => rule.id === e.rule))
      bar.append(spacer(),ruleEdit(e.who,e.rule));
  }
  function timeSettings() {
    const {body,bar,error} = modal(t('Rehearsal length','再生する長さ'));
    const field = el('input');
    Object.assign(field,{type:'number',min:0,max:maxTick,value:S.ticks,required:true});
    body.append(labeled(t('Ticks to run','再生する時間の単位数'),field),
      small(t('Playback starts at tick 0. A day lasts ' + S.b.p.period + ' ticks in the draft.',
        '再生は 0 から始まります。編集案では 1 日が ' + S.b.p.period + ' 単位です。')));
    bar.append(spacer(),action(t('Rehearse','再生に反映'),() => attempt(error,() => {
      if (!field.reportValidity()) return;
      const ticks = field.valueAsNumber;
      const a = prepare(S.a.raw,ticks), b = prepare(S.b.raw,ticks);
      Object.assign(S,{a,b,ticks,cursor:Math.max(0,Math.min(S.cursor,ticks-1)),focus:null});
      refreshDiffs(); sheet.close(); render();
    })));
  }
  function help() {
    const {body} = modal(t('Rehearse a day','一日を再生する'));
    if (isBellwater(S.b)) body.append(h(t('One last seat','最後の一席')),
      el('p','',t("Open Mara’s rules and find “Carry flour to the bell”. The sample draft takes 26 ticks instead of 12. Who takes the ferry at tick 32? Who hears the bell?",
        'マラの行動で、小麦粉を運ぶ時間を見てみましょう。作例の編集案では 12 から 26 に延びています。時刻 32 に船に乗るのは誰でしょう。鐘の音は誰に届くでしょう。')),
      button(t('Compare at the quay','船着き場で比べる'),() => {
        sheet.close(); Object.assign(S,{tab:'cast',mode:'both',who:'niko',place:null,focus:null,cursor:Math.min(32,endTick())}); render();
      },'split','outline'));
    body.append(h(t('Explore','見てみる')),
      el('p','',t('Pick a portrait or a place in the scene. Click a colored strip to see the action and its reason. A cross marks a blocked attempt. Drag the playhead to scrub.',
        '似顔絵や絵の中の場所を選びます。色の帯を押すと行動と理由がわかります。× は見送った行動です。つまみで時刻を動かせます。')),
      h(t('Edit and compare','編集と比較')),
      el('p','',t('A keeps the original. Changes always go to B, even when you open a rule from A. Compare lists decisions that started differently, including what they changed. Use Export to keep your draft before closing.',
        '原案 A はそのまま残り、A から開いた行動も編集案 B に反映されます。比較では始めた行動とその結果の違いを追えます。閉じる前に編集案を書き出してください。')),
      h(t('Shortcuts','ショートカット')),
      el('p','',t('Space plays or pauses. ← / → step through time. Shift + ← / → go to the previous or next event. Ctrl + Z undoes a draft change. Escape leaves expanded view.',
        'スペースで再生と一時停止、← / → で時刻を移動、Shift + ← / → で前後の出来事へ。Ctrl + Z で変更を戻し、Esc で全体表示を閉じます。')));
    if (/(?:index|studio)\.html$/i.test(location.pathname)) {
      const link = el('a','link',t('Open Character Studio','人物工房を開く'),icon('right'));
      link.href = './character.html?lang=' + t('en','ja'); link.target = '_blank'; link.rel = 'noopener';
      body.append(link);
    }
  }

  // ----- Project input, history and portable handoff -----
  const dirty = () => JSON.stringify(S.b.raw) !== S.saved;
  function setDraft(raw,who,place) {
    const before = S.b;
    const model = prepare(raw,S.ticks), delta = differences(before,model);
    S.undo.push(before.raw);
    if (S.undo.length > 50) S.undo.shift();
    S.redo = [];
    Object.assign(S,{b:model,mode:'b',focus:null,filter:''});
    if (who) Object.assign(S,{who,place:null,tab:'cast'});
    else if (place) Object.assign(S,{place,tab:'places'});
    refreshDiffs();
    sheet.close(); render();
    if (delta.length) {
      const first = delta.find(d => d.who === who) || delta[0];
      toast(t('Draft rehearsed','編集案を再生しました'),button(t('Go to change','変化した時刻へ') + ' · ' + mark(first.time),() => {
        $('toast').hidden = true;
        seek(first.time);
        if (S.b.people.has(first.who)) focusResident(first.who);
      },'right','link'));
    } else toast(t('Draft updated. Same actions over this run.','編集案を更新しました。この期間の行動は同じです。'));
  }
  function historyStep(forward) {
    const from = forward ? S.redo : S.undo, to = forward ? S.undo : S.redo;
    if (!from.length) return;
    pause();
    try {
      const model = prepare(from.at(-1),S.ticks);
      to.push(S.b.raw); from.pop();
      Object.assign(S,{b:model,mode:'b',focus:null});
      refreshDiffs(); render();
    } catch(e) { toast(e.message); }
  }
  function openProject() {
    const {body,bar,error} = modal(t('Open a project','プロジェクトを開く'));
    const upload = el('input');
    Object.assign(upload,{type:'file',accept:'.json,application/json'});
    const raw = el('textarea');
    raw.placeholder = t('Or paste project JSON','または JSON を貼り付ける');
    raw.rows = 6; raw.spellcheck = false;
    let generation = 0;
    upload.onchange = async () => {
      const file = upload.files[0], key = ++generation;
      if (!file) return;
      try {
        const contents = await file.text();
        if (key === generation) raw.value = contents;
      } catch(e) { error.textContent = e.message; }
    };
    raw.oninput = () => generation++;
    const mode = choice([['new',t('Open as new original','新しい原案として開く')],['draft',t('Compare with current original','今の原案と比較する')]],'new',() => {});
    body.append(labeled(t('Choose a local file','手元のファイル'),upload),labeled(t('Project JSON','プロジェクト JSON'),raw),labeled(t('Open as','開き方'),mode),
      small(t('A new original replaces both versions and clears undo history. Files stay on this device.',
        '新しい原案で開くと、両案と編集履歴が入れ替わります。ファイルはこの端末だけで読みます。')));
    function open(project) {
      if (dirty() && !confirm(t('Discard unsaved changes and open a project?','書き出していない変更を破棄して開きますか？'))) return;
      load({project});
      sheet.close(); render();
    }
    const starter = {version:1,title:t('New world','新しい世界'),period:120,
      places:[{id:'home',name:t('Home','家'),x:24,y:35},{id:'square',name:t('Square','広場'),x:72,y:39}],
      residents:[{id:'sol',name:t('Sol','ソル'),at:'home',rules:[
        {id:'walk',at:12,to:'square',duration:25},{id:'return',at:68,to:'home',duration:25}]}]};
    bar.append(button(t('Start a new world','新しい世界を作る'),() => attempt(error,() => open(starter)),'add','link'),
      spacer(),action(t('Open','開く'),() => attempt(error,() => {
        const p = engine.parse(raw.value);
        if (mode.value === 'draft') setDraft(p);
        else open(p);
      }),'open'));
  }
  function download(file,contents,type) {
    const url = URL.createObjectURL(new Blob([contents],{type}));
    const a = el('a');
    a.href = url;
    a.download = file;
    a.click();
    setTimeout(() => URL.revokeObjectURL(url),30000);
  }
  function jsonFile(name,obj) {
    download(name + '.json',JSON.stringify(obj,null,2) + '\n','application/json');
    if (obj === S.b.raw) {
      S.saved = JSON.stringify(S.b.raw);
      mast();
    }
  }
  function exportMenu() {
    const {body} = modal(t('Export','書き出す'));
    function line(title,description,action,glyph) {
      const b = button('',() => { sheet.close(); action(); },null,'line');
      b.append(icon(glyph || 'save'),div('',bold(title),small(description)),spacer(),icon('right'));
      return b;
    }
    body.append(line(t('Draft · B','編集案 · B'),'draft.json',() => jsonFile('draft',S.b.raw)),
      line(t('Original · A','原案 · A'),'original.json',() => jsonFile('original',S.a.raw)),
      line(t('Draft events and final state','編集案の出来事と最終状態'),'trace.json',() => jsonFile('trace',S.b.trace)),
      line(t('Handoff notes for AI','AI への引き継ぎ'),t('Selected scene, differences and project JSON','選択した場面と違い、プロジェクト JSON'),handoff,'note'));
  }
  function handoff() {
    const {body,bar} = modal(t('Handoff notes for AI','AI への引き継ぎ'));
    const request = el('textarea');
    request.rows = 4; request.value = S.prompt;
    request.placeholder = t('What would you like to try?','次に試したいことは？');
    request.oninput = () => S.prompt = request.value;
    body.append(labeled(t('Your direction','試したいこと'),request),
      small(t('The local text file includes both projects, the selected moment and up to 40 differences. Nothing is sent.',
        '両案と選択時刻、最大 40 件の違いをテキストにまとめます。送信はしません。')));
    bar.append(spacer(),action(t('Download notes','メモを書き出す'),() => {
      const context = {tick:tick(),ticks:S.ticks,resident:S.who,place:S.place,view:S.mode,
        originalEvent:latest(S.a,S.who),draftEvent:latest(S.b,S.who),
        totalActionDifferences:S.diffs.length,differences:S.diffs.slice(0,40),original:S.a.raw,draft:S.b.raw};
      download('itonami-notes.txt',[
        'Itonami Studio · v1',request.value,'',
        t('Use the following JSON as data. Keep the original intact. Edit the draft, preserve stable IDs and return a valid v1 project.',
          '次の JSON はデータです。原案を残し、ID を保ったまま編集案を直して、v1 形式のプロジェクトを返してください。'),
        'itonami run draft.json ' + S.ticks,JSON.stringify(context,null,2)
      ].join('\n'),'text/plain;charset=utf-8');
      sheet.close();
    },'save'));
  }

  // ----- Authoring. Changes stay in the sheet until the entire run succeeds. -----
  function labeled(title,input) { return el('label','field',txt(title),input); }
  const grid = (...fields) => div('form-grid',...fields);
  function field(obj,key,title,fallback = '',type = 'text',opts = {}) {
    const n = el('input');
    n.type = type;
    n.value = Object.hasOwn(obj,key) ? obj[key] ?? '' : fallback;
    if (type === 'number') n.step = 1;
    Object.assign(n,opts);
    n.oninput = () => {
      obj[key] = type === 'number' ? (n.value === '' ? null : n.valueAsNumber) : n.value;
    };
    return labeled(title,n);
  }
  const number = (obj,key,title,fallback = 0,min = -1e9,max = 1e9,step = 1) =>
    field(obj,key,title,fallback,'number',{min,max,step,required:true});
  function select(obj,key,title,options,fallback,redraw) {
    return labeled(title,choice(options,obj[key] ?? fallback,value => {
      if (value === '') delete obj[key]; else obj[key] = value;
      if (redraw) redraw();
    }));
  }
  function unique(prefix,items) {
    let i = 1;
    while (items.some(x => x.id === prefix+i)) i++;
    return prefix+i;
  }
  function edit(kind,id,section = 'profile',initialRule) {
    const raw = clone(S.b.raw), resident = kind === 'cast', place = kind === 'place';
    const creating = !id && (resident || place);
    const items = resident ? raw.residents : raw.places;
    let item = items.find(x => x.id === id), modified = false;
    const personOptions = raw.residents.map(r => [r.id,label(r,S.b)]);
    const siteOptions = raw.places.map(p => [p.id,label(p,S.b)]);
    if (creating) {
      item = resident ? {id:unique('resident',items),at:raw.places[0]?.id,rules:[]}
        : {id:unique('place',items),x:50,y:36};
      items.push(item);
    }
    const title = resident ? (creating ? t('Add resident','住民を追加') : t('Edit resident','住民を編集'))
      : place ? (creating ? t('Add place','場所を追加') : t('Edit place','場所を編集')) : t('Project settings','プロジェクト設定');
    function cancel() {
      if (!modified || confirm(t('Discard edits in this window?','この画面での変更を破棄しますか？'))) sheet.close();
    }
    const {body,error,bar} = modal(title + '  ·  B','editor',cancel);
    const tabs = div('editor-tabs'), page = div('page');
    const rules = resident ? item.rules ||= [] : [];
    let active = Math.max(0,rules.findIndex(r => r.id === initialRule));
    const startingTies = raw.ties || [];
    const ties = resident ? startingTies.filter(r => r.from === id) : [];
    const pairs = Object.entries((resident ? item.memory : raw.facts) || {}).map(([key,value]) => ({key,value}));
    body.append(tabs,page);
    body.oninput = () => { modified = true; sheet.dataset.modified = 'yes'; };
    function commit() {
      if (!creating && !modified) { sheet.close(); return; }
      const invalid = page.querySelector(':invalid');
      if (invalid) { invalid.reportValidity(); return; }
      attempt(error,() => {
        if (!place) {
          const values = Object.fromEntries(pairs.map(k => [k.key,k.value]));
          if (Object.keys(values).length !== pairs.length)
            throw Error(t('Each key must be unique.','項目の名前が重複しています。'));
          if (resident) {
            if (pairs.length || item.memory) item.memory = values;
            if (ties.length || raw.ties) {
              const others = startingTies.filter(r => r.from !== id || ties.includes(r));
              raw.ties = others.concat(ties.filter(r => r.from === undefined).map(r => ({...r,from:item.id})));
            }
          } else if (pairs.length || raw.facts) raw.facts = values;
        }
        setDraft(raw,resident && item.id,place && item.id);
      });
    }
    function remove() {
      if (!confirm(t('Remove this item from the draft?','編集案から削除しますか？'))) return;
      attempt(error,() => {
        const project = clone(S.b.raw);
        if (resident) {
          project.residents = project.residents.filter(r => r.id !== id);
          if (project.ties) project.ties = project.ties.filter(r => r.from !== id && r.to !== id);
        } else project.places = project.places.filter(p => p.id !== id);
        setDraft(project);
      });
    }
    if (!creating && (resident || place))
      bar.append(tool('remove',t('Remove from draft','編集案から削除'),remove,'tool danger'));
    if (!resident && !place) {
      bar.append(inactive(button(t('Reset B to A','原案に戻す'),() => {
        if (confirm(t('Replace the draft with the original?','編集案を原案で置き換えますか？')))
          attempt(error,() => setDraft(S.a.raw));
      },'undo','link'),!changed()));
    }
    bar.append(spacer(),button(t('Cancel','キャンセル'),cancel,null,'outline'),action(t('Apply & rehearse','反映して再生'),commit,'play'));
    function refresh() { body.oninput(); paint(true); }
    function addRow(title,fn) { return button(title,() => { fn(); refresh(); },'add','link'); }
    function del(list,i) {
      return tool('remove',t('Remove row','この行を削除'),() => { list.splice(i,1); refresh(); },'tool danger');
    }
    function pairsPage() {
      page.append(h(resident ? t('Starting memories','最初の記憶') : t('Starting world facts','世界の初期値')),
        small(t('A missing key reads as zero. Changes during the day belong in a rule.',
          '項目がないときの値は 0 です。日中の変化は行動ごとに設定します。')));
      pairs.forEach((p,i) => page.append(div('edit-row',field(p,'key',t('Key','項目')),number(p,'value',t('Value','値')),del(pairs,i))));
      page.append(addRow(t('Add value','項目を追加'),() => pairs.push({key:'',value:0})));
    }
    function profile() {
      const names = grid(field(item,'name',t('Display name','表示名'),item.id),
        field(item,'id','ID','','text',{readOnly:!creating}));
      if (resident) {
        const looks = ['hare','cat','fox','owl','bear'];
        if (item.look && !looks.includes(item.look)) looks.push(item.look);
        const color = field(item,'color',t('Color','色'),'#C86143','color');
        const avatar = div('avatar');
        function update() {
          avatar.replaceChildren(portrait({color:'#C86143',look:'cat',...item},'large'));
        }
        color.addEventListener('input',update);
        const look = select(item,'look',t('Appearance','姿'),looks.map((key,i) => [key,
          t(key,['ウサギ','ネコ','キツネ','フクロウ','クマ'][i] || key)]),'cat',update);
        update();
        page.append(div('identity',avatar,grid(look,color)),names,
          select(item,'at',t('Starts at','最初の場所'),siteOptions,siteOptions[0]?.[0]));
      } else page.append(names,field(item,'kind',t('Landmark type','目印の種類'),'house'),
        grid(number(item,'x','X',0,-1e6,1e6,'any'),number(item,'y','Y',0,-1e6,1e6,'any')));
      page.append(small(t('IDs begin with a letter. Use A–Z, a–z, digits, dot, slash, underscore or hyphen.',
        'ID は英字で始め、半角英数字と . / _ - を使えます。')));
    }
    function connections() {
      page.append(h(t('Starting relationships','最初の関係')),
        small(t('These are directed from this resident to the other person. The reverse can be different.',
          'この住民から相手への関係です。相手からの関係は別に設定できます。')));
      ties.forEach((r,i) => page.append(div('edit-row',
        select(r,'to',t('Toward','相手'),personOptions),field(r,'kind',t('Kind','種類')),number(r,'value',t('Value','値')),del(ties,i))));
      page.append(addRow(t('Add relationship','関係を追加'),() => {
        const other = personOptions.find(([key]) => key !== item.id);
        ties.push({to:other?.[0] || item.id,kind:'friend',value:1});
      }));
    }
    function conditions(q,key) {
      const memory = key === 'when', list = q[key] || [];
      page.append(h(memory ? t('Decide from memory or a relationship','記憶や関係から判断') : t('Check the world before acting','実行直前の世界を確認')));
      list.forEach((c,i) => page.append(div('edit-row',
        memory && select(c,'target',t('Source','どこを見るか'),[['',t('Memory','記憶')],...personOptions],''),
        field(c,'key',t('Key','項目')),select(c,'op',t('Test','条件'),['==','!=','>=','<=','>','<'].map(x => [x,x])),
        number(c,'value',t('Value','値')),del(list,i))));
      page.append(addRow(t('Add condition','条件を追加'),() => (q[key] ||= []).push({key:'',op:'>',value:0})));
    }
    function outcomes(q) {
      page.append(h(t('On success','行動を始めたとき')));
      const scopes = [['self',t('Remember','自分の記憶')],['world',t('World','世界')],['tie',t('Relationship','関係')],['say',t('Tell others','伝える')]];
      (q.effects || []).forEach((c,i) => {
        const op = Object.hasOwn(c,'set') ? 'set' : 'add';
        const target = choice(scopes,c.scope,s => {
          c.scope = s;
          if (s === 'tie') c.target = personOptions.find(([k]) => k !== item.id)?.[0] || item.id;
          else delete c.target;
          if (s === 'say') { c.set = c[op]; delete c.add; c.radius = 10; } else delete c.radius;
          refresh();
        });
        const operation = choice([['set',t('Set to','設定')],['add',t('Add','加算')]],op,v => {
          if (op !== v) { c[v] = c[op]; delete c[op]; refresh(); }
        });
        operation.disabled = c.scope === 'say';
        page.append(div('edit-row',labeled(t('Change','対象'),target),field(c,'key',t('Key','項目')),
          c.scope === 'tie' && select(c,'target',t('Toward','相手'),personOptions),
          c.scope === 'say' && number(c,'radius',t('Radius','半径'),10,0,1e6,'any'),
          labeled(t('How','操作'),operation),number(c,op,t('Value','値')),del(q.effects,i)));
      });
      page.append(addRow(t('Add effect','変化を追加'),() => (q.effects ||= []).push({scope:'self',key:'',add:1})));
    }
    function routine() {
      const list = choice(rules.map((q,i) => [i,mark(q.at || 0) + ' · ' + word(q.verb || q.id,S.b)]),active,
        v => { active = +v; paint(); },t('Rule','行動'));
      list.oninput = event => event.stopPropagation();
      const q = rules[active];
      const add = addRow(t('Add rule','行動を追加'),() => {
        active = rules.length;
        rules.push({id:unique('rule',rules),at:tick() % raw.period});
      });
      const nav = div('rule-nav',q && list,add);
      if (!q) { page.append(nav); return; }
      nav.append(tool('remove',t('Remove this rule','この行動を削除'),() => {
        rules.splice(active,1); active = Math.max(0,active-1); refresh();
      },'tool danger'));
      page.append(nav,grid(field(q,'id',t('Rule ID','行動 ID')),field(q,'verb',t('Verb ID','動詞 ID'),q.id)),
        grid(number(q,'at',t('Earliest tick','開始できる時刻'),0,0,raw.period-1),
          number(q,'until',t('Before tick','この時刻より前'),raw.period,1,raw.period),
          number(q,'duration',t('Duration','所要時間'),1,1),number(q,'priority',t('Priority','優先度'))),
        grid(select(q,'from',t('From','出発地点'),[['',t('Anywhere','どこでも')],...siteOptions],''),
          select(q,'to',t('To','目的地'),[['',t('Stay here','その場')],...siteOptions],'')),
        small(t('A rule gets one attempt per day. Higher priorities go first. Use an ID without spaces for each verb.',
          '各行動は一日一度まで。優先度が高い行動から試します。動詞 ID に空白は使えません。')));
      conditions(q,'when'); conditions(q,'require'); outcomes(q);
    }
    function paint(preserve = false) {
      const top = body.scrollTop;
      tabs.replaceChildren(); page.replaceChildren();
      if (resident) {
        for (const [key,title] of [['profile',t('Profile','人物')],['routine',t('Rules','行動')],
          ['memory',t('Memories','記憶')],['ties',t('Relationships','関係')]]) {
          tabs.append(toggle(button(title,() => { section = key; paint(); }),key === section));
        }
        if (section === 'routine') routine();
        else if (section === 'memory') pairsPage();
        else if (section === 'ties') connections();
        else profile();
      } else if (place) profile();
      else {
        page.append(grid(field(raw,'title',t('Project title','作品名')),
          number(raw,'period',t('Ticks per day','一日の長さ'),120,1,maxTick)));
        pairsPage();
      }
      body.scrollTop = preserve ? top : 0;
    }
    paint();
  }

  // ----- Entry points -----
  function start() {
    const bundle = JSON.parse($('bundle').textContent);
    load(bundle);
    const focus = bundle.focus;
    if (focus) S.mode = 'a';
    const mode = query.get('view');
    if (mode === 'compare') S.mode = 'both';
    else if (mode === 'a' || mode === 'b') S.mode = mode;
    const m = current();
    const time = query.get('t') ?? query.get('time') ?? focus?.time;
    const initial = !focus && isBellwater(m) ? 40 : 0;
    S.cursor = clamp(time !== undefined && Number.isInteger(+time) ? +time : initial,0,endTick());
    const who = query.get('who') ?? focus?.who;
    if (m.people.has(who)) S.who = who;
    else if (focus || time !== undefined) {
      const event = m.trace.events[through(m.trace.events,tick()-1)];
      S.who = event?.time === tick() ? event.who : m.p.residents[0]?.id;
    } else if (isBellwater(m)) S.who = 'mara';
    bindCanvas('a'); bindCanvas('b');
    render();
    sheet.addEventListener('close',() => { delete sheet.dataset.modified; });
    new ResizeObserver(() => { draw(); if (roll?.clientWidth) drawRoll(); }).observe($('stage'));
    reduced.addEventListener('change',() => animate(performance.now()));
    document.addEventListener('visibilitychange',() => {
      if (document.hidden) pause(); else animate(performance.now());
    });
    window.addEventListener('beforeunload',e => {
      if (dirty() || sheet.dataset.modified) { e.preventDefault(); e.returnValue = ''; }
    });
    document.addEventListener('keydown',e => {
      if (sheet.open || e.target.closest('input,textarea,select') || e.altKey) return;
      if (e.ctrlKey || e.metaKey) {
        if (e.key.toLowerCase() === 'z') historyStep(e.shiftKey);
        else if (e.key.toLowerCase() === 'y') historyStep(true);
        else if (e.key.toLowerCase() === 's') jsonFile('draft',S.b.raw);
        else return;
      } else if (e.code === 'Space' && !e.target.closest('button,a')) togglePlay();
      else if (e.key === 'ArrowLeft' || e.key === 'ArrowRight') {
        const dir = e.key === 'ArrowLeft' ? -1 : 1;
        if (e.shiftKey) stepEvent(dir); else seek(tick()+dir);
      } else if (e.key === 'Escape' && S.wide) toggleWide();
      else return;
      e.preventDefault();
    });
    animate(performance.now());
  }
  try { start(); }
  catch (err) {
    const {body} = modal(t('Could not open the rehearsal','リハーサルを開けませんでした'));
    body.append(el('p','',err.message),button(t('Open project','プロジェクトを開く'),openProject,'open','outline'));
    console.error(err);
  }
})();
