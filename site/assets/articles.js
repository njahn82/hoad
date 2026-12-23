// Articles of an agreement page: filters by year, access type, institution and journal.
// Reads figures/agreements/<page>/articles-<year>.json.gz, written by R/figures.R, when
// the reader comes near the table. Links with data-inst or data-issn in the other tabs
// set the filter. The choices stand in the address:
// ?year=2025&access=s&inst=Heidelberg&journal=chirurgie#articles
(() => {
  const $ = (id) => document.getElementById(id);
  const D = JSON.parse($('ar-data').textContent);
  const { count: C, share: P, esc, pager, load } = oaTables;
  const fold = (s) => s.toLowerCase().replace(/ä|ae/g, 'a').replace(/ö|oe/g, 'o').replace(/ü|ue/g, 'u').replace(/ß/g, 'ss').normalize('NFD').replace(/\p{M}/gu, '');
  const words = (s) => fold(s).split(/\s+/).filter(Boolean);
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
    return new Set(same.length ? same : find.flatMap((x, k) => (w.every((v) => x.includes(v)) ? [k] : [])));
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
    $('ar-rows').innerHTML = pages.show(rows).map((k) => `<tr>${cols.map(([, , cls, cell, value]) => `<td class="${cls}"${cls === 'oa-acut' ? ` title="${esc(value(k))}"` : ''}>${cell(k)}</td>`).join('')}</tr>`).join('');
    const n = rows.length, of = (x) => rows.reduce((s, k) => s + (J.a[k] === x), 0), h = of('h'), f = of('f');
    $('ar-sum').innerHTML = !n ? `No articles for this choice in ${oaTables.year(J.year)}.`
      : `<b>${C(n)}</b> ${n === 1 ? 'article' : 'articles'} in ${oaTables.year(J.year)}` + ($('ar-access').value ? '.' : D.mixed === false ? `: <b>${P(h, n)}</b> open access.` : `: <b>${P(h + f, n)}</b> open access, ${P(h, n)} in hybrid and ${P(f, n)} in fully open access journals.`);
    $('ar-csv').disabled = !n;
    $('ar-clear').hidden = !($('ar-access').value || text('ar-inst') || text('ar-journal'));
  }
  function address() {
    const q = new URLSearchParams();
    if (+$('ar-year').value !== D.year) q.set('year', $('ar-year').value);
    for (const f of ['access', 'inst', 'journal']) if (text(`ar-${f}`)) q.set(f, text(`ar-${f}`));
    history.replaceState(null, '', `${location.pathname}${`${q}` && `?${q}`}#articles`);
  }

  async function show({ keep = false } = {}) {
    const year = +$('ar-year').value;
    if (J?.year !== year) $('ar-sum').textContent = 'Loading articles …';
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
  const q = new URLSearchParams(location.search);
  if (D.years.includes(+q.get('year'))) $('ar-year').value = q.get('year');
  if ([...$('ar-access').options].some((o) => o.value === q.get('access'))) $('ar-access').value = q.get('access');
  for (const f of ['inst', 'journal']) $(`ar-${f}`).value = (q.get(f) ?? '').slice(0, 200);

  $('ar-form').addEventListener('submit', (e) => e.preventDefault());
  for (const id of ['ar-year', 'ar-access']) $(id).addEventListener('change', changed);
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
    $('ar-year').value = D.year; $('ar-access').value = '';
    $('ar-inst').value = a.dataset.inst ?? ''; $('ar-journal').value = a.dataset.issn ?? '';
    if (window.oaTab) oaTab('articles', true);
    await changed();
    address(); // now with the name
    if (!window.oaTab) $('articles').scrollIntoView();
  });
  const near = new IntersectionObserver((seen) => { if (seen.some((x) => x.isIntersecting)) { near.disconnect(); if (!J) show(); } }, { rootMargin: '1200px 0px' });
  near.observe($('articles'));
})();
