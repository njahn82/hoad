// Journals page: filters, table and the numbers per year of a journal. Reads
// figures/journals.json.gz, and journals-agreements.json.gz once an agreement is
// wanted. Both are written by R/figures.R. The choices stand in the address:
// ?year=2025&pub=Wiley&agr=wiley2024deal&type=hybrid&find=physics&sort=oa
(() => {
  const $ = (id) => document.getElementById(id);
  const D = JSON.parse($('jn-data').textContent);
  const { count: C, share: P, esc, trend, pager } = oaTables;
  let J, A; // journals and agreements
  let years = [], sort = 'n', up = false, open = new Set();

  const read = (file) => oaTables.load(`${D.root}figures/${file}`);

  // One journal-year: n articles, o open access, lo and lc eligible under an agreement (est.)
  // (open access and subscription), r repository only, full: fully open access
  const nothing = { n: 0, o: 0, lo: 0, lc: 0, r: 0, full: null };
  function unpack(text) {
    if (!text) return nothing;
    if (text[0] === 'f') { const [n, lo] = text.slice(1).split(',').map(Number); return { n, o: n, lo, lc: 0, r: 0, full: true }; }
    const [n, o, lo, lc, r] = text.split(',').map(Number);
    return { n, o, lo, lc, r, full: false };
  }
  const per = []; // journal -> its years, unpacked when needed
  const yearsOf = (j) => (per[j] ??= J.v[j].split(';').map(unpack));

  // ---- Choices --------------------------------------------------------------------
  const text = (id) => $(id).value.trim();
  const label = (k) => `${A.name[k]}, ${A.id[k]}`;
  // a full name, or on leaving the field the only match; undefined: not found
  function match(names, typed, loose) {
    const t = typed.toLowerCase();
    if (!t) return -1;
    const at = names.findIndex((x) => x.toLowerCase() === t);
    if (at >= 0 || !loose) return at >= 0 ? at : undefined;
    const some = names.flatMap((x, i) => (x.toLowerCase().includes(t) ? [i] : []));
    return some.length === 1 ? some[0] : undefined;
  }
  let pub = -1, agr = -1; // positions in J.pubs and A.id
  const agrByName = (typed, loose) => {
    const id = A.id.indexOf(typed);
    return id >= 0 ? id : match(A.label, typed, loose);
  };
  function offer() { // agreements of the chosen publisher
    $('jn-agrs').replaceChildren(...A.id.flatMap((_, k) => (pub < 0 || A.p[k].includes(pub) ? [new Option('', A.label[k])] : [])));
  }
  let asked = null;
  const agreements = () => (asked ??= read('journals-agreements.json.gz').then((a) => { A = a; A.label = A.id.map((_, k) => label(k)); offer(); }, (e) => { asked = null; throw e; }));
  // journal -> [articles, open access] in the chosen agreement and year
  const cache = new Map();
  function inAgreement(k, i) {
    const key = `${k} ${i}`;
    if (!cache.has(key)) cache.set(key, new Map((A.v[k][i] || '').split(';').filter(Boolean).map((x) => { const [j, n, o] = x.split(',').map(Number); return [j, [n, o]]; })));
    return cache.get(key);
  }

  // ---- Rows -----------------------------------------------------------------------
  const value = {
    name: (r) => r.name, pub: (r) => J.pubs[J.p[r.j]], type: (r) => (r.full ? 1 : 0), n: (r) => r.n, oa: (r) => r.o / r.n,
    listed: (r) => (r.lo + r.lc) / r.n, repo: (r) => r.r / r.n, an: (r) => r.an, aoa: (r) => r.ao / r.an,
  };
  const textual = new Set(['name', 'pub', 'type']);
  function select() {
    const i = years.indexOf(+$('jn-year').value), type = $('jn-type').value;
    const words = text('jn-find').toLowerCase().split(/\s+/).filter(Boolean);
    const listed = agr >= 0 ? inAgreement(agr, i) : null;
    const rows = [];
    for (let j = 0; j < J.t.length; j++) {
      if (pub >= 0 && J.p[j] !== pub) continue;
      if (listed && !listed.has(j)) continue;
      const y = yearsOf(j)[i];
      if (!y.n || (type && (type === 'full') !== y.full)) continue;
      if (words.length) { const hay = J.find[j]; if (!words.every((w) => hay.includes(w))) continue; }
      const [an, ao] = listed ? listed.get(j) : [0, 0];
      rows.push({ j, name: J.t[j], ...y, an, ao });
    }
    const f = value[sort], order = up ? 1 : -1;
    rows.sort((a, b) => (textual.has(sort) && sort !== 'type' ? order * f(a).localeCompare(f(b), 'en') : order * (f(a) - f(b))) || b.n - a.n || a.j - b.j);
    return { rows, i };
  }

  const columns = () => [
    ['name', 'Journal'],
    ...(pub < 0 && agr < 0 ? [['pub', 'Publisher']] : []),
    ['type', 'Journal type'],
    ['n', `Articles, ${$('jn-year').value}`, 'num'], ['oa', 'Open access', 'num'],
    ...(agr < 0 ? [['listed', 'Eligible (est.)', 'num oa-est']] : []),
    ['repo', 'Repository only', 'num oa-est'],
    ...(agr >= 0 ? [['an', 'Eligible under this agreement (est.)', 'num oa-cut'], ['aoa', 'Of these, open access', 'num']] : []),
  ];
  const typeName = (full) => (full ? 'Fully open access' : 'Hybrid');
  const typeCell = (full, since) => `<td class="oa-jkind"><i style="background:${full ? D.col.full_oa : D.col.open}"></i>${typeName(full)}${full && since ? ` <small>since ${since}</small>` : ''}</td>`;
  const cell = {
    name: (r) => `<td class="oa-jname"><button type="button" class="oa-jopen" aria-expanded="${open.has(r.j)}" aria-label="Every year"></button><span title="${esc(r.name)}">${esc(r.name)}</span></td>`,
    pub: (r) => `<td class="oa-jpub" title="${esc(J.pubs[J.p[r.j]])}">${esc(J.pubs[J.p[r.j]])}</td>`, type: (r) => typeCell(r.full, J.since[r.j]),
    n: (r) => `<td class="num">${number(link(r.j), r.n)}</td>`, oa: (r) => `<td class="num"><b>${P(r.o, r.n)}</b></td>`,
    listed: (r) => `<td class="num oa-est">${P(r.lo + r.lc, r.n)}</td>`, repo: (r) => `<td class="num oa-est">${P(r.r, r.n)}</td>`,
    an: (r) => `<td class="num oa-cut">${number(link(r.j, true), r.an)}</td>`, aoa: (r) => `<td class="num"><b>${P(r.ao, r.an)}</b></td>`,
  };
  const number = (href, n) => `<a class="oa-number" href="${esc(href)}" title="Open in the data viewer">${C(n)}</a>`;
  const spark = (j) => trend(J.t[j], yearsOf(j).map((y) => [y.n, y.n - y.o, y.full ? 0 : y.o, y.full ? y.o : 0]), { years, lab: D.lab, col: D.col });

  function perYear(j) {
    const td = (x, cls = 'num') => `<td class="${cls}">${x}</td>`;
    const own = agr >= 0 ? years.map((_, i) => inAgreement(agr, i).get(j) ?? [0, 0]) : null;
    const head = ['Year', 'Journal type', 'Articles', 'Subscription', 'Open access'].map((x) => `<th>${x}</th>`).join('') + '<th class="oa-est">Eligible (est.)</th><th class="oa-est">Repository only</th>' +
      (own ? '<th>Eligible under this agreement (est.)</th><th>Of these, open access</th>' : '');
    const body = yearsOf(j).map((y, i) => (y.n ? `<tr><td>${oaTables.year(years[i])}</td>${td(typeName(y.full), '')}${td(C(y.n))}${td(P(y.n - y.o, y.n))}${td(`<b>${P(y.o, y.n)}</b>`)}${td(P(y.lo + y.lc, y.n), 'num oa-est')}${td(P(y.r, y.n), 'num oa-est')}${own ? td(own[i][0] ? C(own[i][0]) : '–') + td(P(own[i][1], own[i][0])) : ''}</tr>` : ''));
    const issns = [J.i[j], ...(J.o[j] ? J.o[j].split(' ') : [])].join(', ');
    return `<p class="oa-jissn">${esc(J.pubs[J.p[j]])} | ISSN ${issns}${J.since[j] ? ` | Hybrid before ${J.since[j]}, fully open access since` : ''}<span class="oa-to-viewer"> | <a href="${esc(link(j))}">Open in the data viewer</a></span></p><table class="oa-drill"><thead><tr>${head}</tr></thead><tbody>${body.reverse().join('')}</tbody></table>`;
  }

  // by articles, or by those in the chosen agreement
  const usual = () => (agr >= 0 ? 'an' : 'n');

  // ---- Address and links ------------------------------------------------------------
  function state() {
    const q = new URLSearchParams();
    if (+$('jn-year').value !== D.year || noArticles()) q.set('year', $('jn-year').value);
    if (pub >= 0) q.set('pub', J.pubs[pub]);
    if (agr >= 0) q.set('agr', A.id[agr]);
    if ($('jn-type').value) q.set('type', $('jn-type').value);
    if (text('jn-find')) q.set('find', text('jn-find'));
    if (sort !== usual() || up) q.set('sort', (up ? '-' : '') + sort);
    if (pages.size) q.set('size', pages.size);
    if (pages.page) q.set('page', pages.page + 1);
    return q;
  }
  // the way back from the data viewer keeps the choices, as j.pub, j.year, …
  const back = () => '&back=journals&at=journals/' + [...state()].map(([k, v]) => `&j.${k}=${encodeURIComponent(v)}`).join('');
  const link = (j, own) => `${D.root}data/#by=year&show=access&issn=${J.i[j]}${own ? `&agreement=${A.id[agr]}` : ''}&mark=articles&row.year=${$('jn-year').value}${back()}`;

  // ---- Draw -------------------------------------------------------------------------
  const scroll = document.querySelector('.oa-jscroll');
  const pages = pager(scroll, () => draw());
  let current = [];
  function draw() {
    const { rows } = select();
    current = rows;
    const now = pages.show(rows), cols = columns(), q = state().toString();
    history.replaceState(null, '', location.pathname + (q ? `?${q}` : '') + location.hash);
    document.querySelector('.oa-jt thead').innerHTML = `<tr>${cols.map(([k, name, cls = '']) => `<th scope="col" class="${cls}" data-k="${k}" ${sort === k ? `aria-sort="${up ? 'ascending' : 'descending'}"` : ''}><button type="button" data-sort="${k}">${name}</button></th>`).join('')}<th scope="col" class="oa-jmini">Trend</th></tr>`;
    $('jn-rows').innerHTML = now.map((r) => `<tr data-j="${r.j}">${cols.map(([k]) => cell[k](r)).join('')}<td class="oa-jmini">${spark(r.j)}</td></tr>` +
      (open.has(r.j) ? `<tr class="oa-jmore"><td colspan="${cols.length + 1}">${perYear(r.j)}</td></tr>` : '')).join('');
    summary(rows);
    $('jn-clear').hidden = !(pub >= 0 || agr >= 0 || $('jn-type').value || text('jn-find'));
    $('jn-csv').disabled = !rows.length;
    const query = document.querySelector('.oa-journals .oa-open-query');
    if (query) query.href = `${D.root}data/#by=journal&show=access&year=${$('jn-year').value}${pub >= 0 ? `&publisher=${encodeURIComponent(J.pubs[pub])}` : ''}${agr >= 0 ? `&agreement=${A.id[agr]}` : ''}${back()}`;
  }
  function summary(rows) {
    const y = $('jn-year').value, sum = (k) => rows.reduce((s, r) => s + r[k], 0), n = sum('n');
    const journals = `${C(rows.length)} ${rows.length === 1 ? 'journal' : 'journals'}`;
    if (!rows.length) {
      const has = agr >= 0 ? years.filter((_, i) => A.v[agr][i]) : [];
      $('jn-sum').textContent = has.length && !has.includes(+y) ? `No articles in ${y}. ${A.id[agr]} has articles in ${has.join(', ')}.` : 'No journals for this choice.';
    } else if (agr >= 0) {
      $('jn-sum').innerHTML = `${journals} with <b>${C(sum('an'))}</b> articles eligible under this agreement (est.) in ${oaTables.year(y)}, <b>${P(sum('ao'), sum('an'))}</b> open access.`;
    } else {
      $('jn-sum').innerHTML = `${journals} with <b>${C(n)}</b> articles in ${oaTables.year(y)}: <b>${P(sum('o'), n)}</b> open access, ${P(sum('lo') + sum('lc'), n)} eligible under an agreement (est.), ${P(sum('r'), n)} repository only.`;
    }
  }

  // ---- CSV of the selection -----------------------------------------------------------
  function csv() {
    const q = (x) => (/[",\n]/.test(x) ? `"${String(x).replaceAll('"', '""')}"` : x), y = $('jn-year').value;
    const head = ['title', 'issn_l', 'publisher', 'pub_year', 'journal_type', 'fully_open_since', 'articles', 'open_access', 'subscription', 'listed_in_agreement', 'repository_only', ...(agr >= 0 ? ['agreement_id', 'agreement_articles', 'agreement_open_access'] : [])];
    const lines = current.map((r) => [r.name, J.i[r.j], J.pubs[J.p[r.j]], y, r.full ? 'fully open' : 'hybrid', J.since[r.j] || '', r.n, r.o, r.n - r.o, r.lo + r.lc, r.r, ...(agr >= 0 ? [A.id[agr], r.an, r.ao] : [])].map(q).join(','));
    const a = document.createElement('a');
    a.href = URL.createObjectURL(new Blob([[head.join(','), ...lines].join('\n') + '\n'], { type: 'text/csv' }));
    a.download = ['journals', y, agr >= 0 ? A.id[agr] : pub >= 0 ? J.pubs[pub].toLowerCase().replace(/[^a-z0-9]+/g, '-') : ''].filter(Boolean).join('-') + '.csv';
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 1000);
  }

  // ---- Start --------------------------------------------------------------------------
  const redraw = () => { pages.page = 0; scroll.style.minHeight = ''; draw(); };
  const failed = () => { $('jn-sum').textContent = /^https?:$/.test(location.protocol) ? 'The journals could not be loaded. Please reload the page.' : 'This page was opened as a file. Browsers only load the journals from a web address.'; };

  function setPub(loose) {
    const at = match(J.pubs, text('jn-pub'), loose);
    if (at === undefined) { if (loose) $('jn-pub').value = pub >= 0 ? J.pubs[pub] : ''; return; }
    if (loose && at >= 0) $('jn-pub').value = J.pubs[at];
    if (at === pub) return;
    pub = at;
    // an agreement with another publisher no longer fits
    if (agr >= 0 && pub >= 0 && !A.p[agr].includes(pub)) { agr = -1; $('jn-agr').value = ''; if (['an', 'aoa'].includes(sort)) { sort = 'n'; up = false; } }
    if (A) offer();
    redraw();
  }
  // an agreement that has no articles in the chosen year: go to its last year with some
  const noArticles = () => agr >= 0 && !A.v[agr][years.indexOf(+$('jn-year').value)];
  function lastYear() {
    const i = A.v[agr].findLastIndex(Boolean);
    if (i >= 0) $('jn-year').value = years[i];
  }

  async function setAgr(loose) {
    const typed = text('jn-agr');
    if (!typed) { if (agr >= 0) { agr = -1; if (['an', 'aoa'].includes(sort)) { sort = 'n'; up = false; } redraw(); } return; }
    try { await agreements(); } catch { failed(); return; }
    if (typed !== text('jn-agr')) return; // typed on while loading
    const at = agrByName(typed, loose);
    if (at === undefined) { if (loose) $('jn-agr').value = agr >= 0 ? A.label[agr] : ''; return; }
    if (loose) $('jn-agr').value = A.label[at];
    if (at === agr) return;
    agr = at;
    if (pub >= 0 && !A.p[agr].includes(pub)) { pub = -1; $('jn-pub').value = ''; offer(); }
    if (noArticles()) lastYear();
    if (['n', 'listed'].includes(sort)) { sort = 'an'; up = false; }
    redraw();
  }

  read('journals.json.gz').then(async (j) => {
    J = j; years = J.years;
    J.find = J.t.map((t, k) => `${t} ${J.i[k]} ${J.o[k]}`.toLowerCase());
    const q = new URLSearchParams(location.search);
    if (years.includes(+q.get('year'))) $('jn-year').value = q.get('year');
    if (['hybrid', 'full'].includes(q.get('type'))) $('jn-type').value = q.get('type');
    $('jn-find').value = (q.get('find') ?? '').slice(0, 80);
    pub = J.pubs.indexOf(q.get('pub'));
    $('jn-pub').value = pub >= 0 ? J.pubs[pub] : '';
    if (q.get('agr')) {
      await agreements().catch(() => {});
      agr = A ? A.id.indexOf(q.get('agr')) : -1;
      $('jn-agr').value = agr >= 0 ? A.label[agr] : '';
      if (!q.has('year') && noArticles()) lastYear();
    }
    sort = usual();
    const by = /^(-?)(\w+)$/.exec(q.get('sort') ?? '');
    if (by && Object.hasOwn(value, by[2]) && (agr >= 0 ? by[2] !== 'listed' : !['an', 'aoa'].includes(by[2]))) { sort = by[2]; up = by[1] === '-'; }
    pages.size = q.get('size');
    pages.page = Math.max(0, (parseInt(q.get('page'), 10) || 1) - 1);
    draw();

    $('jn-form').addEventListener('submit', (e) => e.preventDefault());
    $('jn-year').addEventListener('change', redraw);
    $('jn-type').addEventListener('change', redraw);
    $('jn-find').addEventListener('input', redraw);
    $('jn-pub').addEventListener('input', () => setPub(false));
    $('jn-pub').addEventListener('change', () => setPub(true));
    $('jn-agr').addEventListener('focus', () => agreements().catch(failed));
    $('jn-agr').addEventListener('input', () => setAgr(false));
    $('jn-agr').addEventListener('change', () => setAgr(true));
    $('jn-csv').addEventListener('click', csv);
    $('jn-clear').addEventListener('click', () => {
      for (const id of ['jn-pub', 'jn-agr', 'jn-type', 'jn-find']) $(id).value = '';
      pub = agr = -1; sort = 'n'; up = false;
      if (A) offer();
      redraw();
      $('jn-pub').focus();
    });
    document.querySelector('.oa-jt').addEventListener('click', (e) => {
      const by = e.target.closest('[data-sort]')?.dataset.sort;
      if (by) {
        up = by === sort ? !up : textual.has(by);
        sort = by; redraw();
        document.querySelector(`.oa-jt [data-sort="${by}"]`).focus();
        return;
      }
      const tr = e.target.closest('tr[data-j]');
      if (!tr || e.target.closest('a')) return;
      const k = +tr.dataset.j;
      if (!open.delete(k)) open.add(k);
      draw();
      document.querySelector(`tr[data-j="${k}"] .oa-jopen`).focus({ preventScroll: true });
    });
  }, failed);
})();
