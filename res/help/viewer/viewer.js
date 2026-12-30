// Shows the pages of helpData, which Make Studio writes each time the help is
// opened. See source/framework/msHelpPages.pas
(function () {
  'use strict';
  const texts = helpData.texts, topics = helpData.topics;
  const byId = new Map(topics.map(t => [t.id, t]));
  const page = document.getElementById('page');
  const search = document.getElementById('search');
  const results = document.getElementById('results');
  const contents = document.getElementById('contents');
  const firstPage = 'makestudio/index';
  const links = new Map();
  let words = [];

  function element(tag, parent, text) {
    const e = document.createElement(tag);
    if (text) e.textContent = text;
    if (parent) parent.append(e);
    return e;
  }

  // "#topic~place", because the place is not the anchor of the browser
  function address(topic, place) {
    return '#' + encodeURI(topic) + (place ? '~' + encodeURIComponent(place) : '');
  }

  function topicLink(parent, topic, text) {
    const a = element('a', parent, text);
    a.href = address(topic.id);
    return a;
  }

  // Plugins and extensions are sorted by title, all others by their order
  function children(id) {
    const list = topics.filter(t => t.parent === id);
    if (id === 'plugins' || id === 'extensions') {
      list.sort((a, b) => a.title.localeCompare(b.title, helpData.language));
    }
    return list;
  }

  function addContents(parentId, list) {
    for (const t of children(parentId)) {
      const li = element('li', list);
      const a = topicLink(li, t, t.title);
      links.set(t.id, a);
      if (!t.html) a.className = 'group';
      if (topics.some(c => c.parent === t.id)) addContents(t.id, element('ul', li));
    }
  }

  // The page without scripts, with links and pictures which work here
  function build(topic) {
    const doc = new DOMParser().parseFromString(topic.html || '', 'text/html');
    doc.querySelectorAll('script, style, link, iframe, object, embed, form, base, meta').forEach(e => e.remove());
    for (const e of doc.querySelectorAll('*')) {
      for (const name of e.getAttributeNames()) if (/^on/i.test(name)) e.removeAttribute(name);
    }
    const folder = topic.id.startsWith('makestudio/') ? 'makestudio' :
      topic.id.split('/').slice(0, 2).join('/');
    for (const a of doc.querySelectorAll('a[href]')) {
      const href = a.getAttribute('href');
      let m;
      if (/^https?:/i.test(href)) {
        a.target = '_blank';
        a.rel = 'noreferrer';
      } else if ((m = /^help:([^#]*)(?:#(.*))?$/.exec(href))) {
        a.href = address(m[1], m[2]);
      } else if ((m = /^([\w.-]+)\.html?(?:#(.*))?$/i.exec(href))) {
        const name = m[1].toLowerCase();
        const id = name === 'index' && folder !== 'makestudio' ? folder : folder + '/' + name;
        a.href = address(id, m[2]);
      } else if ((m = /^#(.*)$/.exec(href))) {
        a.href = address(topic.id, m[1]);
      } else {
        a.removeAttribute('href');
      }
    }
    for (const img of doc.querySelectorAll('img[src]')) {
      const src = img.getAttribute('src');
      if (!/^data:/i.test(src)) img.src = topic.base + src;
    }
    return doc.body;
  }

  function mark(root) {
    if (!words.length) return;
    const pattern = new RegExp('(' + words.map(w => w.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')).join('|') + ')', 'gi');
    const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
    const nodes = [];
    while (walker.nextNode()) nodes.push(walker.currentNode);
    for (const node of nodes) {
      const parts = node.data.split(pattern);
      if (parts.length < 2) continue;
      node.replaceWith(...parts.map((p, i) => {
        if (i % 2 === 0) return p;
        return element('mark', null, p);
      }));
    }
  }

  function show() {
    let hash = location.hash.slice(1), place = '';
    const i = hash.indexOf('~');
    if (i >= 0) {
      place = decodeURIComponent(hash.slice(i + 1));
      hash = hash.slice(0, i);
    }
    const topic = byId.get(decodeURI(hash)) || byId.get(firstPage);
    document.title = topic.title + ' - ' + texts.title;
    page.replaceChildren(...build(topic).childNodes);
    if (!topic.html) {
      element('h1', page, topic.title);
      const list = element('ul', page);
      for (const t of children(topic.id)) topicLink(element('li', list), t, t.title);
    }
    mark(page);
    for (const [id, a] of links) a.classList.toggle('active', id === topic.id);
    links.get(topic.id).scrollIntoView({ block: 'nearest' });
    const target = place && [...page.querySelectorAll('[id], a[name]')].find(e => e.id === place || e.name === place);
    if (target) target.scrollIntoView(); else page.scrollTop = 0;
  }

  // plain text of the pages, only created for the first search
  function plainText(topic) {
    if (topic.text === undefined) topic.text = build(topic).textContent.replace(/\s+/g, ' ');
    return topic.text;
  }

  function find() {
    words = search.value.trim().toLowerCase().split(/\s+/).filter(w => w);
    results.replaceChildren();
    results.hidden = !words.length;
    contents.hidden = !!words.length;
    if (!words.length) return;
    const found = [];
    for (const t of topics) {
      const text = plainText(t), lower = text.toLowerCase(), title = t.title.toLowerCase();
      if (!t.html || !words.every(w => lower.includes(w) || title.includes(w))) continue;
      const count = lower.split(words[0]).length - 1;
      found.push({ t, text, at: Math.max(0, lower.indexOf(words[0])),
        rank: (words.every(w => title.includes(w)) ? 1000 : 0) + Math.min(count, 100) });
    }
    found.sort((a, b) => b.rank - a.rank);
    for (const f of found) {
      const a = topicLink(element('li', results), f.t, f.t.title);
      const from = Math.max(0, f.at - 30);
      element('small', a, (from ? '\u2026' : '') + f.text.slice(from, f.at + 60) + '\u2026');
    }
    if (!found.length) element('li', results, texts.nothing);
  }

  function startAddress(start) {
    let m = /^command:(.*)$/i.exec(start);
    if (m) start = helpData.commands[m[1].toLowerCase()] || '';
    m = /^([^#]*)(?:#(.*))?$/.exec(start);
    return address(byId.has(m[1]) ? m[1] : firstPage, m[2]);
  }

  search.placeholder = texts.search;
  search.setAttribute('aria-label', texts.search);
  document.querySelector('nav').setAttribute('aria-label', texts.contents);
  addContents('', contents);
  search.addEventListener('input', find);
  // the marks of a search are removed with the next page
  results.addEventListener('click', e => {
    const a = e.target.closest('a');
    if (a && a.hash === location.hash) show();
  });
  window.addEventListener('hashchange', show);
  if (!location.hash) history.replaceState(null, '', startAddress(helpData.start));
  show();
})();
