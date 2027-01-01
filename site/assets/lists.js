// Journals and institutions of a country, publisher or agreement page, and the publishers of
// a country page, or the countries and income groups of a publisher page, the overview and
// the pages Countries and Publishers, which stand in the page itself (#publishers-data, #countries-data, #income-data). Each other section
// loads one packed file when the reader comes near: journals.json.gz, institutions.json.gz
// or metadata.json.gz in the folder of the page in figures/, written by R/figures.R.
// The Agreements page puts the institutions of several agreement pages side by side.
// The search filters the table, see oaTables.words().
// On the page of a country, publisher or agreement the reader can choose the year; the tables with a
// field for it share the choice, see oa-year. All others stay at the last complete year.
(() => {
  const D = JSON.parse(document.getElementById('lists-data').textContent);
  const { count: C, share: P, esc, trend, tip, tipRow, pager, load, fold, words, fits } = oaTables;
  // D.year changes with the choice of the reader, here or in articles.js, or with the address
  const first = D.year, asked = new URLSearchParams(location.search).get('year');
  if (D.choose?.includes(+asked)) D.year = +asked;
  document.addEventListener('oa-year', (e) => { D.year = e.detail; });
  const full = (y) => y.f > 0; // a fully open access journal in that year
  const mixed = D.mixed !== false; // an agreement without articles in fully open journals needs no split by journal type

  // articles, hybrid open access, fully open access, listed, repository only
  const unpack = (text) => { const [n = 0, h = 0, f = 0, l = 0, r = 0] = text ? text.split(',').map(Number) : []; return { n, h, f, l, r }; };

  // key, title, class, cell, value to sort by (text sorts from A to Z first)
  const grey = 'num oa-est';
  const shares = [
    ['oa', 'Open access', 'num', (r) => `<b>${P(r.h + r.f, r.n)}</b>`, (r) => (r.h + r.f) / r.n],
  ];
  const last = [
    // on an agreement page every article is listed
    ...(D.agreement ? [] : [['listed', 'Eligible (est.)', grey, (r) => P(r.l, r.n), (r) => r.l / r.n]]),
    ['repo', 'Repository only', grey, (r) => P(r.r, r.n), (r) => r.r / r.n],
  ];
  const type = (y) => (full(y) ? 'Fully open access' : 'Hybrid');
  const parts = () => (mixed ? [['hyb', 'Hybrid', 'num', (r) => P(r.h, r.n), (r) => r.h / r.n], ['full', 'Fully open access', 'num', (r) => P(r.f, r.n), (r) => r.f / r.n]] : []);
  const partYears = mixed ? [['Hybrid', 'num', (y) => P(y.h, y.n)], ['Fully open access', 'num', (y) => P(y.f, y.n)]] : [];
  // rows that stand in the page. `a`: all articles of the page that year
  const group = (title, field) => ({
    field,
    columns: (J, name, articles) => [name(title), articles, ['all', 'Share of all', 'num', (r) => P(r.n, r.a), (r) => r.n], ...shares, ...parts(), ...last.filter(([k]) => k !== 'repo' || J.repo)],
    years: [['Share of all', 'num', (y) => P(y.n, y.a)], ...partYears],
    about: () => '',
    hay: (J, j) => J.t[j],
  });
  const KIND = {
    publishers: group('Publisher', 'publisher'),
    countries: group('Country', 'country'),
    income: group('Income group'),
    journals: {
      file: 'journals', field: 'issn', param: 'issn',
      columns: (J, name, articles) => [name('Journal'),
        ...(D.agreement || D.publisher ? [] : [['pub', 'Publisher', 'oa-jpub', (r) => esc(J.pubs[J.p[r.j]]), (r) => J.pubs[J.p[r.j]]]]),
        ...(mixed ? [['type', 'Journal type', 'oa-jkind', (r) => `<i style="background:${full(r) ? D.col.full_oa : D.col.open}"></i>${type(r)}${full(r) && J.since[r.j] ? ` <small>since ${J.since[r.j]}</small>` : ''}`, (r) => type(r)]] : []),
        articles, ...shares, ...last],
      years: mixed ? [['Journal type', '', type]] : [],
      about: (J, j) => `${esc(J.pubs[J.p[j]])} | ISSN ${[J.i[j], ...(J.o[j] ? J.o[j].split(' ') : [])].join(', ')}${J.since[j] ? ` | Hybrid before ${J.since[j]}, fully open access since` : ''}`,
      hay: (J, j) => `${J.t[j]} ${J.pubs[J.p[j]]} ${J.i[j]} ${J.o[j]}`,
    },
    institutions: {
      file: 'institutions', field: 'institution', param: 'inst',
      columns: (J, name, articles) => [name('Institution'),
        // worldwide on a publisher page
        ...(D.publisher ? [['country', 'Country', 'oa-jpub', (r) => esc(J.countries[J.c[r.j]]), (r) => J.countries[J.c[r.j]]]] : []),
        // Germany, as coded by the KB
        ...(J.s && !D.publisher ? [['sector', 'Sector', 'oa-jpub', (r) => esc(J.sectors[J.s[r.j]]), (r) => J.sectors[J.s[r.j]]]] : []),
        articles, ...shares,
        ...parts(), ...last],
      years: partYears,
      about: (J, j) => (J.i[j] ? `ROR <a href="https://ror.org/${J.i[j]}">${J.i[j]}</a>` : 'Articles for which OpenAlex gives no institution of the first author.'),
      hay: (J, j) => `${J.t[j]} ${J.o[j]} ${J.i[j]} ${D.publisher ? J.countries[J.c[j]] : J.s ? J.sectors[J.s[j]] : ''}`,
    },
    // Open metadata by journal, on a publisher page. On a country page, md_table() has it by publisher
    metadata: {
      file: 'metadata', field: 'issn', show: 'metadata', number: ['cc_licensed', 'CC-licensed'], trend: false,
      // CC-licensed articles, then those with each kind of information
      unpack: (text) => { const [n = 0, ...has] = text ? text.split(',').map(Number) : []; return { n, has }; },
      columns: (J, name, articles, yearsOf) => [name('Journal'), articles,
        ...J.vars.map((v, k) => [v, D.vars[v], 'num', (r) => oaTables.metadataCell(r.name, yearsOf(r.j).map((y) => [y.n, ...y.has]), k + 1, D.vars[v], { years: J.years, col: D.metadata }), (r) => r.has[k] / r.n])],
      perYear: (J) => [['CC-licensed articles', 'num', (y) => C(y.n)], ...J.vars.map((v, k) => [D.vars[v], 'num', (y) => P(y.has[k], y.n)])],
      about: (J, j) => `ISSN ${[J.i[j], ...(J.o[j] ? J.o[j].split(' ') : [])].join(', ')}`,
      hay: (J, j) => `${J.t[j]} ${J.i[j]} ${J.o[j]}`,
    },
  };
  if (D.across) {
    // one row per institution, its years added up over the publishers
    KIND.institutions.columns = (J, name, articles) => [name('Institution'), articles, ...shares,
      ...D.across.map((p, k) => { const y = (r) => J.part(r.j, k); return [`p${k}`, p.name, `num oa-jpart${k ? '' : ' first'}`, (r) => (y(r).n ? P(y(r).h + y(r).f, y(r).n) : '–'), (r) => (y(r).n ? (y(r).h + y(r).f) / y(r).n : -1)]; }), ...last];
  }
  function joined(files) {
    const J = { years: files[0].years, t: [], i: [], o: [], parts: [], names: [] }, at = new Map();
    files.forEach((F, k) => F.i.forEach((id, f) => {
      if (!at.has(id)) { at.set(id, J.i.push(id) - 1); J.t.push(F.t[f]); J.o.push(''); J.parts.push([]); J.names.push([]); }
      const j = at.get(id);
      J.o[j] += ` ${F.t[f]} ${F.o[f]}`; J.names[j][k] = F.t[f];
      J.parts[j][k] = F.v[f].split(';');
    }));
    J.part = (j, k) => unpack(J.parts[j][k]?.[J.years.indexOf(D.year)]);
    J.v = J.parts.map((p) => J.years.map((_, y) => p.reduce((sum, v) => (v[y] ?? '').split(',').reduce((s, n, i) => { s[i] = (s[i] ?? 0) + Number(n); return s; }, sum), []).join(',')).join(';'));
    return J;
  }

  function start(section) {
    if (!section.querySelector('.oa-list')) return; // a table of another kind
    const kind = section.id, K = KIND[kind];
    const find = section.querySelector('.oa-list-find'), table = section.querySelector('.oa-jt'), scroll = section.querySelector('.oa-jscroll');
    // back from the data viewer: the search, the order and the page as they were
    const q = new URLSearchParams(location.hash === `#${kind}` ? location.search : '');
    find.value = q.get('find') ?? '';
    const pick = section.querySelector('.oa-list-year select');

    const own = document.getElementById(`${kind}-data`);
    (own ? Promise.resolve(JSON.parse(own.textContent)) : D.across ? Promise.all(D.across.map((p) => load(`${D.root}figures/agreements/${p.page}/${K.file}.json.gz`))).then(joined) : load(`${D.root}figures/${D.folder}/${K.file}.json.gz`)).then((J) => {
      const per = [];
      let year, now, all, columns; // `now`: place of the year in the files, see turnTo()
      const yearsOf = (j) => (per[j] ??= J.v[j].split(';').map((v, k) => ({ ...(K.unpack ?? unpack)(v), a: J.all?.[k] })));
      const words1 = J.t.map((_, j) => fold(K.hay(J, j)));
      // hospitals and institutes below an institution: name, numbers per year, words
      const units = (j) => J.u?.[j] ?? [];
      const unitHay = J.t.map((_, j) => units(j).map(([t, , o]) => fold(`${t} ${o}`)));
      const hay = words1.map((x, j) => [x, ...unitHay[j]].join(' '));
      const unitPage = new Map();
      let sort = J.fixed ? '' : 'n', up = false, rows = []; // '': in the order of the page
      const open = new Set();
      const pages = pager(scroll, () => draw());
      pages.size = q.get('size');
      pages.page = Math.max(0, (parseInt(q.get('page'), 10) || 1) - 1);

      // A name leads to a page, the number of articles to the data viewer, or on an agreement
      // page to the articles in the next tab, see articles.js
      const here = (j) => `<a href="?${K.param}=${J.i[j]}${year === first ? '' : `&year=${year}`}#articles" data-${K.param}="${J.i[j]}" data-year="${year}"`;
      const scope = D.at !== undefined ? '' : !D.publisher ? `country=${D.country}` : K.field === 'issn' ? '' : `publisher=${encodeURIComponent(D.name)}`;
      const at = D.at !== undefined ? D.at : D.publisher ? `publishers/${D.publisher}/` : `countries/${D.country}/`;
      const back = () => `&back=${kind}&at=${at}` + (find.value.trim() ? `&find=${encodeURIComponent(find.value.trim())}` : '') + (J.fixed || (sort === 'n' && !up) ? '' : `&sort=${up ? '-' : ''}${sort}`) + (pages.size ? `&size=${pages.size}` : '') + (pages.page ? `&page=${pages.page + 1}` : '') + (year === first ? '' : `&j.year=${year}`);
      const [number, counted] = K.number ?? ['articles', 'Articles'];
      const link = (j) => `${D.root}data/#by=year&show=${K.show ?? 'access'}&${scope ? `${scope}&` : ''}${K.field}=${J.i[j]}${back()}&mark=${number}&row.year=${year}`;
      // an institution by publisher, on a publisher page also with the others
      const byPublisher = (j) => `${D.root}data/#by=publisher&show=access&year=${year}&${D.publisher ? '' : `${scope}&`}institution=${J.i[j]}${back()}`;
      const articles = () => ['n', `${counted}, ${oaTables.year(year)}`, 'num', (r) => (r.i === '' || J.fixed || D.across ? C(r.n) : `${D.agreement ? `${here(r.j)} title="List these articles"` : `<a href="${esc(link(r.j))}" title="Open in the data viewer"`} class="oa-number">${C(r.n)}</a>`), (r) => r.n];
      const name = (title) => ['name', title, 'oa-jname', (r) => `<button type="button" class="oa-jopen" aria-expanded="${wide(r)}" aria-label="${D.across ? 'By publisher' : 'Every year'}"></button>${J.own?.[r.j] ? `<a class="oa-own" href="${D.root}${J.own[r.j]}">${esc(r.name)}</a>` : esc(r.name)}`, (r) => r.name];
      function turnTo() {
        year = pick ? D.year : first;
        now = J.years.indexOf(year);
        all = J.t.flatMap((t, j) => { const y = yearsOf(j)[now]; return y.n ? [{ j, i: J.i[j], name: t, ...y }] : []; });
        columns = K.columns(J, name, articles(), yearsOf);
        if (!pick) return;
        pick.value = year;
        // "Data viewer" below the table: the same year, and on an agreement page its agreement
        const link = section.querySelector('.oa-open-query');
        if (!link) return;
        const [to, query] = link.getAttribute('href').split('#'), p = new URLSearchParams(query);
        p.set('year', year);
        if (D.agreements) p.set('agreement', D.agreements[year]);
        if (year === first) p.delete('j.year'); else p.set('j.year', year); // for the way back
        link.href = `${to}#${p}`;
      }
      turnTo();
      const order = /^(-?)(\w+)$/.exec(q.get('sort') ?? '');
      if (order && !J.fixed && columns.some(([k]) => k === order[2])) { sort = order[2]; up = order[1] === '-'; }
      // on an agreement page only its own years
      const [a, z] = D.trend ? D.trend.map((y) => J.years.indexOf(y)) : [0, J.years.length - 1];
      const withTrend = K.trend !== false; // the publication model as small columns per year
      const mini = (name, ys) => trend(name, ys.slice(a, z + 1).map((y) => [y.n, y.n - y.h - y.f, y.h, y.f]), { years: J.years.slice(a, z + 1), lab: D.lab, col: D.col });
      const spark = (j) => mini(J.t[j], yearsOf(j));

      // the parts that fit the search, if the institution itself does not
      const found = (j) => { const w = words(find.value); return w.length && !fits(words1[j], w) ? units(j).filter((_, k) => fits(unitHay[j][k], w)) : []; };
      function parts(j, cols) {
        const hits = found(j), list = (hits.length ? hits : units(j)).map(([t, v]) => [t, v.split(';').map(unpack)]).filter(([, y]) => y[now].n)
          .sort((a, b) => a[0].startsWith('NA') - b[0].startsWith('NA') || b[1][now].n - a[1][now].n);
        if (!list.length) return '';
        const size = 10, last = Math.ceil(list.length / size) - 1, page = Math.min(unitPage.get(j) ?? 0, last), from = page * size, some = list.slice(from, from + size);
        const nav = last ? `<div class="oa-pager"><span class="oa-pager-rows">${from + 1}–${from + some.length} of ${list.length} rows</span><span class="oa-pager-nav"><button type="button" data-unit="${page - 1}"${page ? '' : ' disabled'}>Previous</button><span>${page + 1} of ${last + 1}</span><button type="button" data-unit="${page + 1}"${page < last ? '' : ' disabled'}>Next</button></span></div>` : '';
        const head = J.sectors[J.s[j]].startsWith('University') ? 'With and without hospital' : 'Institute';
        return `<table class="oa-drill oa-units"><thead><tr><th>${head}, ${oaTables.year(year)}</th>${cols.map(([t, cls]) => `<th class="${cls.replace('num', '').trim()}">${t}</th>`).join('')}<th></th></tr></thead><tbody>` +
          some.map(([t, y]) => `<tr><td>${esc(t)}</td>${cols.map(([, cls, f]) => `<td class="${cls}">${f(y[now])}</td>`).join('')}<td class="oa-jmini">${mini(t, y)}</td></tr>`).join('') + `</tbody></table>${nav}`;
      }
      const wide = (r) => open.has(r.j) || found(r.j).length > 0; // a part that fits the search is shown at once
      function perYear(j) {
        const cols = K.perYear?.(J) ?? [...K.years, ['Articles', 'num', (y) => C(y.n)], ['Subscription', 'num', (y) => P(y.n - y.h - y.f, y.n)], ['Open access', 'num', (y) => `<b>${P(y.h + y.f, y.n)}</b>`],
          ...(D.agreement ? [] : [['Eligible (est.)', grey, (y) => P(y.l, y.n)]]), ...(J.repo === false ? [] : [['Repository only', grey, (y) => P(y.r, y.n)]])];
        // articles first, then the parts of open access
        if (kind !== 'journals' && !K.perYear) cols.unshift(...cols.splice(K.years.length, 3));
        // the newest year first, or one row per publisher
        const lines = D.across ? D.across.map((p, k) => [J.part(j, k), `${esc(p.name)}<a class="oa-who-link oa-own oa-agr-page" href="${p.page}/?find=${encodeURIComponent(J.names[j][k] ?? '')}#institutions">Agreement page</a>`]).reverse() : yearsOf(j).map((y, i) => [y, oaTables.year(J.years[i]), pick && i === now]); // the chosen year is marked
        const body = lines.map(([y, title, chosen]) => (y.n ? `<tr${chosen ? ' aria-current="true"' : ''}><td>${title}</td>${cols.map(([, cls, f]) => `<td class="${cls}">${f(y)}</td>`).join('')}</tr>` : ''));
        const about = K.about(J, j), viewer = J.i[j] !== '' && !J.fixed && !D.across && !D.agreement; // .oa-to-viewer: not on phones
        const more = J.i[j] === '' || J.fixed ? '' : D.across ? `Articles in ${year}. The agreement pages have every year.` : D.agreement ? `${here(j)}>Articles in ${oaTables.year(year)}</a>`
          : kind === 'institutions' ? `Open in the data viewer <a href="${esc(link(j))}">by year</a> or <a href="${esc(byPublisher(j))}">by publisher</a>` : `<a href="${esc(link(j))}">Open in the data viewer</a>`;
        return `<p class="oa-jissn${viewer && !about ? ' oa-to-viewer' : ''}">${about}<span${viewer ? ' class="oa-to-viewer"' : ''}>${about && more ? ' | ' : ''}${more}</span></p>` + (units(j).length ? parts(j, cols) : '') +
          `<table class="oa-drill"><thead><tr><th>${D.across ? 'Publisher' : 'Year'}</th>${cols.map(([t, cls]) => `<th class="${cls.replace('num', '').trim()}">${t}</th>`).join('')}</tr></thead><tbody>${body.reverse().join('')}</tbody></table>`;
      }

      function draw() {
        const w = words(find.value), by = columns.find(([k]) => k === sort)?.[4] ?? ((r) => -r.j), turn = up ? 1 : -1;
        // a full name, as in a link from the Agreements page, finds this one only
        const same = all.filter((r) => r.name === find.value.trim());
        rows = same.length ? same : w.length ? all.filter((r) => fits(hay[r.j], w)) : [...all];
        // articles without an institution always come last
        rows.sort((a, b) => { if (!a.i !== !b.i) return a.i ? -1 : 1; const [x, y] = [by(a), by(b)]; return turn * (typeof x === 'string' ? x.localeCompare(y, 'en') : x - y) || b.n - a.n || a.j - b.j; });
        const page = pages.show(rows), width = columns.length + (withTrend ? 1 : 0);
        table.tHead.innerHTML = `<tr>${columns.map(([k, title, cls]) => `<th scope="col" class="${cls}" data-k="${k}" ${sort === k ? `aria-sort="${up ? 'ascending' : 'descending'}"` : ''}><button type="button" data-sort="${k}">${title}</button></th>`).join('')}${withTrend ? '<th scope="col" class="oa-jmini">Trend</th>' : ''}</tr>`;
        table.tBodies[0].innerHTML = page.map((r) => `<tr data-j="${r.j}">${columns.map(([, , cls, f]) => `<td class="${cls}">${f(r)}</td>`).join('')}${withTrend ? `<td class="oa-jmini">${spark(r.j)}</td>` : ''}</tr>` +
          (wide(r) ? `<tr class="oa-jmore"><td colspan="${width}">${perYear(r.j)}</td></tr>` : '')).join('') || `<tr><td colspan="${width}">Nothing found for this search.</td></tr>`;
      }

      const again = () => { pages.page = 0; unitPage.clear(); scroll.style.minHeight = ''; draw(); };
      find.addEventListener('input', again);
      if (pick) {
        pick.addEventListener('change', () => document.dispatchEvent(new CustomEvent('oa-year', { detail: +pick.value })));
        document.addEventListener('oa-year', () => { turnTo(); again(); });
        pick.disabled = false;
      }
      table.addEventListener('click', (e) => {
        const turn = e.target.closest('[data-unit]');
        if (turn) {
          const j = +turn.closest('tr.oa-jmore').previousElementSibling.dataset.j, next = turn.textContent;
          unitPage.set(j, +turn.dataset.unit);
          draw();
          const buttons = [...table.querySelectorAll(`tr[data-j="${j}"] + tr [data-unit]`)];
          (buttons.find((b) => b.textContent === next && !b.disabled) ?? buttons.find((b) => !b.disabled))?.focus({ preventScroll: true });
          return;
        }
        const by = e.target.closest('[data-sort]')?.dataset.sort;
        if (by) {
          up = by === sort ? !up : typeof columns.find(([k]) => k === by)[4](all[0]) === 'string';
          sort = by; again();
          table.querySelector(`[data-sort="${by}"]`).focus();
          return;
        }
        const tr = e.target.closest('tr[data-j]');
        if (!tr || e.target.closest('a')) return;
        const j = +tr.dataset.j;
        if (!open.delete(j)) open.add(j);
        draw();
        table.querySelector(`tr[data-j="${j}"] .oa-jopen`).focus({ preventScroll: true });
      });
      draw();
      find.disabled = false;
    }).catch((e) => {
      console.error(e);
      table.tBodies[0].innerHTML = `<tr><td>${/^https?:$/.test(location.protocol) ? 'The table could not be loaded. Please reload the page.' : 'This page was opened as a file. Browsers only load this table from a web address.'}</td></tr>`;
    });
  }

  // mini columns in a table written by R
  for (const td of document.querySelectorAll('td[data-trend]')) td.innerHTML = trend(td.dataset.name, JSON.parse(td.dataset.trend), { years: D.years, lab: D.lab, col: D.col });

  const near = new IntersectionObserver((seen) => {
    for (const x of seen) if (x.isIntersecting) begin(x.target);
  }, { rootMargin: '1200px 0px' });
  const waiting = new Set(Object.keys(KIND).map((id) => document.getElementById(id)).filter(Boolean));
  const begin = (section) => { near.unobserve(section); if (waiting.delete(section)) start(section); };
  for (const section of waiting) near.observe(section);
})();
