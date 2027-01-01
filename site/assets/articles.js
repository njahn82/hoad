// Articles of an agreement page: filters by year, access type, institution and journal.
// Reads figures/agreements/<page>/articles-<year>.json.gz, written by R/figures.R, when
// the reader comes near the table. Links with data-inst or data-issn in the other tabs
// set the filter. The choices stand in the address:
// ?year=2025&access=s&inst=Heidelberg&journal=chirurgie#articles
(() => {
  const $ = (id) => document.getElementById(id);
  const D = JSON.parse($('ar-data').textContent);
  const { count: C, share: P, esc, pager, load, fold, words } = oaTables;
  const type = { h: [D.lab.open, D.col.open], f: [D.lab.full_oa, D.col.full_oa], s: [D.lab.closed, D.col.closed] };
  const text = (id) => $(id).value.trim();
  const scroll = $('ar-rows').closest('.oa-jscroll'), table = scroll.querySelector('table');
  const pages = pager(scroll, () => draw());
  let J, rows = [], sort = 'journal', up = true;

  const files = {};
  const read = (year) => (files[year] ??= load(`${D.root}figures/agreements/${D.page}/articles-${year}.json.gz`).then((F) => {
    F.at = F.i.map((x) => String(x).split(',').map(Number));
    F.findInst = F.inst.map((x, k) => fold(`${x} ${F.words[k]} ${F.ror[k]}`));
    F.findJour = F.jour.map((x, k) => fold(`${x} ${F.issn[k]} ${F.issns[k]}`));
    return F;
  }, (e) => { delete files[year]; throw e; }));

  // Positions that fit what was typed; a full name fits this one only. null: no filter
  function fits(names, find, typed) {
    if (!typed) return null;
    const same = names.flatMap((x, k) => (x === typed ? [k] : [])), w = words(typed);
    return new Set(same.length ? same : find.flatMap((x, k) => (oaTables.fits(x, w) ? [k] : [])));
  }
  const at = (k) => J.at[k].map((i) => J.inst[i]).join(', ');
  const cols = [
    ['doi', 'DOI', 'oa-adoi', (k) => `<a href="https://doi.org/${esc(encodeURI(J.d[k]))}">${esc(J.d[k])}</a>`, (k) => J.d[k]],
    ['journal', 'Journal', 'oa-acut', (k) => esc(J.jour[J.j[k]]), (k) => J.jour[J.j[k]]],
    ['inst', 'Institution', 'oa-acut', (k) => esc(at(k)), at],
    ['access', 'Access type', 'oa-jkind', (k) => `<i style="background:${type[J.a[k]][1]}"></i>${type[J.a[k]][0]}`, (k) => type[J.a[k]][0]],
    ['licence', 'Licence', 'oa-alic', (k) => (J.l[k] ? esc(J.lic[J.l[k] - 1]) : '–'), (k) => (J.l[k] ? J.lic[J.l[k] - 1] : '')],
  ];

  function select() {
    const a = $('ar-access').value, inst = fits(J.inst, J.findInst, text('ar-inst')), jour = fits(J.jour, J.findJour, text('ar-journal'));
    rows = [];
    for (let k = 0; k < J.d.length; k++) {
      if (a && (a === 'o' ? J.a[k] === 's' : J.a[k] !== a)) continue;
      if (jour && !jour.has(J.j[k])) continue;
      if (inst && !J.at[k].some((i) => inst.has(i))) continue;
      rows.push(k);
    }
    // the file is sorted by journal and DOI
    if (sort !== 'journal' || !up) {
      const by = cols.find(([k]) => k === sort)[4], key = new Map(rows.map((k) => [k, by(k)])), turn = up ? 1 : -1, order = new Intl.Collator('en').compare;
      rows.sort((x, y) => turn * order(key.get(x), key.get(y)) || x - y);
    }
  }
  function draw() {
    table.tHead.innerHTML = `<tr>${cols.map(([k, title, cls]) => `<th scope="col" class="${cls}" ${sort === k ? `aria-sort="${up ? 'ascending' : 'descending'}"` : ''}><button type="button" data-sort="${k}">${title}</button></th>`).join('')}</tr>`;
    $('ar-rows').innerHTML = pages.show(rows).map((k) => `<tr>${cols.map(([, , cls, cell]) => `<td class="${cls}">${cell(k)}</td>`).join('')}</tr>`).join('');
    const n = rows.length, of = (x) => rows.reduce((s, k) => s + (J.a[k] === x), 0), h = of('h'), f = of('f');
    $('ar-sum').innerHTML = !n ? `No articles for this choice in ${oaTables.year(J.year)}.`
      : `<b>${C(n)}</b> ${n === 1 ? 'article' : 'articles'} in ${oaTables.year(J.year)}` + ($('ar-access').value ? '.' : D.mixed === false ? `: <b>${P(h, n)}</b> open access.` : `: <b>${P(h + f, n)}</b> open access, ${P(h, n)} in hybrid and ${P(f, n)} in fully open access journals.`);
    $('ar-csv').disabled = !n;
    follow();
    $('ar-clear').hidden = !($('ar-access').value || text('ar-inst') || text('ar-journal'));
  }
  function choices() {
    const q = new URLSearchParams();
    if (+$('ar-year').value !== D.year) q.set('year', $('ar-year').value);
    for (const f of ['access', 'inst', 'journal']) if (text(`ar-${f}`)) q.set(f, text(`ar-${f}`));
    return q;
  }
  function address() {
    const q = `${choices()}`;
    history.replaceState(null, '', `${location.pathname}${q && `?${q}`}#articles`);
  }
  // "Data viewer" below the table counts the same articles. An institution is a row there,
  // pointed out, because its filter goes by address and not by participation. Without a link:
  // a text that fits several names, and hospitals and institutes, which have no row
  const query = $('articles').querySelector('.oa-open-query');
  let tops = null;
  async function follow() {
    if (!query) return;
    const now = J, one = (names, find, id) => { const s = fits(names, find, text(id)); return s && (s.size === 1 ? [...s][0] : -1); };
    const inst = one(J.inst, J.findInst, 'ar-inst'), jour = one(J.jour, J.findJour, 'ar-journal'), typed = `${choices()}`;
    let ok = inst !== -1 && jour !== -1;
    if (ok && inst !== null) {
      tops ??= load(`${D.root}figures/agreements/${D.page}/institutions.json.gz`).then((x) => new Set(x.i), () => { tops = null; return new Set(); });
      ok = (await tops).has(now.ror[inst]);
      if (now !== J || typed !== `${choices()}`) return; // another choice meanwhile
    }
    query.hidden = !ok;
    if (!ok) return;
    const q = new URLSearchParams({ by: inst === null ? 'year' : 'institution', show: 'access', year: now.year, agreement: now.id });
    const access = { h: 'hybrid open access', f: 'fully open access', s: 'subscription' }[$('ar-access').value];
    if (access) q.set('access', access);
    if (jour !== null) q.set('issn', now.issn[jour]);
    if (inst !== null) { q.set('mark', 'articles'); q.set('row.institution_id', now.ror[inst]); }
    q.set('back', 'articles'); q.set('at', `agreements/${D.page}/`);
    for (const [k, v] of choices()) q.set(`j.${k}`, v);
    query.href = `${D.root}data/#${q}`;
  }

  async function show({ keep = false } = {}) {
    const year = +$('ar-year').value;
    if (J?.year !== year) { $('ar-sum').textContent = 'Loading articles …'; if (query) query.hidden = true; } // until follow() knows the choice
    try {
      const F = await read(year);
      if (year !== +$('ar-year').value) return; // another year was chosen meanwhile
      if (J !== F) {
        J = F;
        $('ar-insts').replaceChildren(...[...J.inst].sort((a, b) => a.localeCompare(b, 'en')).map((x) => new Option('', x)));
      }
    } catch (e) {
      console.error(e);
      $('ar-sum').textContent = /^https?:$/.test(location.protocol) ? 'The articles could not be loaded. Please reload the page.' : 'This page was opened as a file. Browsers only load the articles from a web address.';
      return;
    }
    // a link gives the ROR ID or the ISSN; the reader sees the name
    const r = J.ror.indexOf(text('ar-inst')), s = J.issn.indexOf(text('ar-journal'));
    if (r >= 0) $('ar-inst').value = J.inst[r];
    if (s >= 0) $('ar-journal').value = J.jour[s];
    if (!keep) pages.page = 0;
    select(); draw();
  }
  const changed = () => { address(); scroll.style.minHeight = ''; return show(); };

  function csv() {
    const q = (x) => (/[",\n]/.test(x) ? `"${String(x).replaceAll('"', '""')}"` : x);
    const lines = rows.map((k) => [J.d[k], J.year, J.id, J.jour[J.j[k]], J.issn[J.j[k]], J.at[k].map((i) => J.inst[i]).join('; '), type[J.a[k]][0].toLowerCase(), J.l[k] ? J.lic[J.l[k] - 1] : ''].map(q).join(','));
    const a = document.createElement('a');
    a.href = URL.createObjectURL(new Blob([['doi,pub_year,agreement_id,journal,issn_l,institutions,access,cc_license', ...lines].join('\n') + '\n'], { type: 'text/csv' }));
    a.download = `articles-${J.id}-${J.year}.csv`;
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 1000);
  }

  // ---- Start ------------------------------------------------------------------------
  function arrive() {
    const q = new URLSearchParams(location.search);
    $('ar-year').value = D.years.includes(+q.get('year')) ? q.get('year') : D.year;
    $('ar-access').value = [...$('ar-access').options].some((o) => o.value === q.get('access')) ? q.get('access') : '';
    for (const f of ['inst', 'journal']) $(`ar-${f}`).value = (q.get(f) ?? '').slice(0, 200);
  }
  arrive();
  // Back and Forward of the browser, between a table and the articles of one of its rows
  addEventListener('popstate', () => { if (location.hash === '#articles') { arrive(); show(); } });

  $('ar-form').addEventListener('submit', (e) => e.preventDefault());
  for (const id of ['ar-year', 'ar-access']) $(id).addEventListener('change', changed);
  // The tables of journals and institutions show the same year, see lists.js
  const tell = () => document.dispatchEvent(new CustomEvent('oa-year', { detail: +$('ar-year').value }));
  $('ar-year').addEventListener('change', tell);
  document.addEventListener('oa-year', (e) => {
    if (+$('ar-year').value === e.detail) return;
    $('ar-year').value = e.detail;
    if (J) show();
  });
  for (const id of ['ar-inst', 'ar-journal']) $(id).addEventListener('input', changed);
  $('ar-csv').addEventListener('click', csv);
  $('ar-clear').addEventListener('click', () => { for (const f of ['access', 'inst', 'journal']) $(`ar-${f}`).value = ''; changed(); $('ar-inst').focus(); });
  table.addEventListener('click', (e) => {
    const by = e.target.closest('[data-sort]')?.dataset.sort;
    if (!by) return;
    up = by === sort ? !up : true; sort = by; pages.page = 0;
    select(); draw();
    table.querySelector(`[data-sort="${by}"]`).focus();
  });
  // an institution or a journal in the other tabs
  document.addEventListener('click', async (e) => {
    const a = e.target.closest('a[data-inst], a[data-issn]');
    if (!a || e.metaKey || e.ctrlKey || e.shiftKey) return;
    e.preventDefault();
    // a step in the history, so that Back leads to the table
    const from = a.dataset.from ?? a.closest('[role="tabpanel"]')?.id;
    if (from) { history.replaceState(null, '', `${location.pathname}#${from}`); history.pushState(null, '', location.href); }
    $('ar-year').value = a.dataset.year ?? D.year; $('ar-access').value = a.dataset.access ?? '';
    $('ar-inst').value = a.dataset.inst ?? ''; $('ar-journal').value = a.dataset.issn ?? '';
    if (window.oaTab) oaTab('articles', true);
    await changed();
    address(); // now with the name
    if (!window.oaTab) $('articles').scrollIntoView();
  });
  const near = new IntersectionObserver((seen) => { if (seen.some((x) => x.isIntersecting)) { near.disconnect(); if (!J) show(); } }, { rootMargin: '1200px 0px' });
  near.observe($('articles'));
})();
