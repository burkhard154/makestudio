// Runs in the browser behind viewer.js, see run.py. The result is the title
(async function () {
  'use strict';
  const failed = [];
  try {
    await test(failed);
  } catch (e) {
    failed.push(e.stack);
  }
  const pre = document.createElement('pre');
  pre.id = 'test-result';
  pre.textContent = failed.length + ' failed\n' + failed.join('\n');
  document.body.replaceChildren(pre);
})();

async function test(failed) {
  'use strict';
  const page = document.getElementById('page');
  const search = document.getElementById('search');
  const contents = document.getElementById('contents');
  const results = document.getElementById('results');
  const check = (name, ok) => { if (!ok) failed.push(name); };
  const wait = () => new Promise(done => setTimeout(done, 50));
  const go = async hash => { location.hash = hash; await wait(); };

  check('start with the command', location.hash === '#plugins/utils~cmd-batch');
  check('page of the command', page.querySelector('#cmd-batch'));
  check('three parts', [...contents.children].map(e => e.firstChild.hash).join() ===
    '#makestudio,#plugins,#extensions');

  // every page can be shown, no link leads to nowhere, all pictures are there
  let count = 0;
  for (const topic of helpData.topics) {
    await go(encodeURI(topic.id));
    count++;
    check(topic.id + ': title', page.querySelector('h1'));
    check(topic.id + ': contents', contents.querySelector('.active').hash === '#' + encodeURI(topic.id));
    for (const a of page.querySelectorAll('a')) {
      if (a.target === '_blank' || a.id === 'bad') continue;
      const id = decodeURI((a.getAttribute('href') || '').slice(1).split('~')[0]);
      check(topic.id + ': link ' + a.textContent, helpData.topics.some(t => t.id === id));
    }
    for (const img of page.querySelectorAll('img')) {
      if (topic.id === 'extensions/zz-help') continue; // the picture does not exist
      for (let i = 0; i < 100 && !img.complete; i++) await wait();
      check(topic.id + ': picture', img.naturalWidth);
    }
  }
  check('number of pages', count > 30);

  for (const [name, target] of Object.entries(helpData.commands)) {
    const [id, place] = target.split('#');
    const topic = helpData.topics.find(t => t.id === id);
    check('command ' + name, topic && topic.html.includes('id="' + place + '"'));
  }

  // an extension with everything that must not work
  await go('extensions/zz-help');
  check('own page', page.textContent.includes('Own page'));
  check('no script', !page.querySelector('script, iframe, form') && !window.hacked);
  check('no handler', page.querySelector('img') && !page.querySelector('[onerror], [onclick]'));
  check('no unknown link', !page.querySelector('#bad').hasAttribute('href'));
  check('text of the script', page.textContent.includes('Says <b>hello</b>'));
  // a page without an order is behind the first one, and there is only one of each
  check('order', helpData.topics.filter(t => t.id.startsWith('extensions/zz-help')).map(t => t.id).join() ===
    'extensions/zz-help,extensions/zz-help/a-page,extensions/zz-help/second');
  await go('extensions/zz-help/second');
  check('second page', page.textContent.includes('More pages'));

  search.value = 'json python';
  search.dispatchEvent(new Event('input'));
  await wait();
  check('found', results.querySelectorAll('a').length > 1 && contents.hidden);
  results.querySelector('a').click();
  await wait();
  check('marked', page.querySelectorAll('mark').length > 1);
  search.value = 'zzzz-nothing';
  search.dispatchEvent(new Event('input'));
  check('nothing found', results.textContent === helpData.texts.nothing);
  search.value = '';
  search.dispatchEvent(new Event('input'));
  check('contents again', results.hidden && !contents.hidden);
}
