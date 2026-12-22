// Journals and institutions of a country, publisher or agreement page. Each section
// loads one packed file when the reader comes near: journals.json.gz or
// institutions.json.gz in the folder of the page in figures/, written by R/figures.R.
// The Agreements page puts the institutions of several agreement pages side by side.
// The search filters the table and marks the dots of the institutions above it.
(() => {
  const D = JSON.parse(document.getElementById('lists-data').textContent);
  const { count: C, share: P, esc, trend, tip, tipRow, pager, load } = oaTables;
  const fold = (s) => s.toLowerCase().replace(/ä|ae/g, 'a').replace(/ö|oe/g, 'o').replace(/ü|ue/g, 'u').replace(/ß/g, 'ss').normalize('NFD').replace(/\p{M}/gu, '');
  const full = (y) => y.f > 0; // a fully open access journal in that year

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
  const KIND = {
    journals: {
      file: 'journals', field: 'issn', param: 'issn',
      columns: (J, name) => [name('Journal'),
        ...(D.agreement || D.publisher ? [] : [['pub', 'Publisher', 'oa-jpub', (r) => esc(J.pubs[J.p[r.j]]), (r) => J.pubs[J.p[r.j]]]]),
        ['type', 'Journal type', 'oa-jkind', (r) => `<i style="background:${full(r) ? D.col.full_oa : D.col.open}"></i>${type(r)}`, (r) => type(r)],
        articles, ...shares, ...last],
      years: [['Journal type', '', type]],
      about: (J, j) => `${esc(J.pubs[J.p[j]])} | ISSN ${[J.i[j], ...(J.o[j] ? J.o[j].split(' ') : [])].join(', ')} | `,
      hay: (J, j) => `${J.t[j]} ${J.pubs[J.p[j]]} ${J.i[j]} ${J.o[j]}`,
    },
    institutions: {
      file: 'institutions', field: 'institution', param: 'inst',
      columns: (J, name) => [name('Institution'),
        // worldwide on a publisher page
        ...(D.publisher ? [['country', 'Country', 'oa-jpub', (r) => esc(J.countries[J.c[r.j]]), (r) => J.countries[J.c[r.j]]]] : []),
        // Germany, as coded by the KB
        ...(J.s ? [['sector', 'Sector', 'oa-jpub', (r) => `<span title="${esc(J.sectors[J.s[r.j]])}">${esc(J.sectors[J.s[r.j]])}</span>`, (r) => J.sectors[J.s[r.j]]]] : []),
        articles, ...shares,
        ['hyb', 'Hybrid', 'num', (r) => P(r.h, r.n), (r) => r.h / r.n], ['full', 'Fully open access', 'num', (r) => P(r.f, r.n), (r) => r.f / r.n], ...last],
      years: [['Hybrid', 'num', (y) => P(y.h, y.n)], ['Fully open access', 'num', (y) => P(y.f, y.n)]],
      about: (J, j) => (J.i[j] ? `ROR <a href="https://ror.org/${J.i[j]}">${J.i[j]}</a> | ` : 'Articles for which OpenAlex gives no institution of the first author.'),
      hay: (J, j) => `${J.t[j]} ${J.o[j]} ${J.i[j]} ${D.publisher ? J.countries[J.c[j]] : ''} ${J.s ? J.sectors[J.s[j]] : ''}`,
    },
  };
  if (D.across) {
    // one row per institution, its years added up over the publishers
    KIND.institutions.columns = (J, name) => [name('Institution'), articles, ...shares,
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
  const articles = ['n', `Articles, ${D.year}`, 'num', (r) => C(r.n), (r) => r.n];

  function start(section) {
    const kind = section.id, K = KIND[kind];
    const find = section.querySelector('.oa-list-find'), table = section.querySelector('.oa-jt'), scroll = section.querySelector('.oa-jscroll'), plot = section.querySelector('.oa-swarm');
    // back from the data viewer: the search and the page as they were
    const q = new URLSearchParams(location.hash === `#${kind}` ? location.search : '');
    find.value = q.get('find') ?? '';

    (D.across ? Promise.all(D.across.map((p) => load(`${D.root}figures/agreements/${p.page}/${K.file}.json.gz`))).then(joined) : load(`${D.root}figures/${D.folder}/${K.file}.json.gz`)).then((J) => {
      const now = J.years.indexOf(D.year), per = [];
      const yearsOf = (j) => (per[j] ??= J.v[j].split(';').map(unpack));
      const all = J.t.flatMap((t, j) => { const y = yearsOf(j)[now]; return y.n ? [{ j, i: J.i[j], name: t, ...y }] : []; });
      const own = J.t.map((_, j) => fold(K.hay(J, j)));
      // hospitals and institutes below an institution: name, numbers per year, words
      const units = (j) => J.u?.[j] ?? [];
      const unitHay = J.t.map((_, j) => units(j).map(([t, , o]) => fold(`${t} ${o}`)));
      const hay = own.map((x, j) => [x, ...unitHay[j]].join(' '));
      const unitPage = new Map();
      let sort = 'n', up = false, rows = all;
      const open = new Set();
      const pages = pager(scroll, () => draw());
      pages.page = Math.max(0, (parseInt(q.get('page'), 10) || 1) - 1);

      // on an agreement page a name leads to its articles further down, see articles.js
      const here = (j) => `<a href="?${K.param}=${J.i[j]}#articles" data-${K.param}="${J.i[j]}"`;
      // publisher pages list hospitals and institutes on their own: "u:" in the data viewer
      const scope = !D.publisher ? `country=${D.country}` : kind === 'journals' ? '' : `publisher=${encodeURIComponent(D.name)}`;
      const at = D.publisher ? `publishers/${D.publisher}/` : `countries/${D.country}/`;
      const link = (j) => `${D.root}data/#by=year&show=agreements&${scope}&${K.field}=${D.publisher && kind === 'institutions' ? 'u:' : ''}${J.i[j]}&back=${kind}&at=${at}` +
        (find.value.trim() ? `&find=${encodeURIComponent(find.value.trim())}` : '') + (pages.page ? `&page=${pages.page + 1}` : '');
      const name = (title) => ['name', title, 'oa-jname', (r) => r.i === '' ? `<button type="button" class="oa-jopen" aria-expanded="${wide(r)}" aria-label="Every year"></button><span>${esc(r.name)}</span>` : `<button type="button" class="oa-jopen" aria-expanded="${wide(r)}" aria-label="${D.across ? 'By publisher' : 'Every year'}"></button>${D.across ? '<span' : D.agreement ? here(r.j) : `<a href="${esc(link(r.j))}"`} title="${esc(r.name)}">${esc(r.name)}</${D.across ? 'span' : 'a'}>`, (r) => r.name];
      const columns = K.columns(J, name);
      const words = () => fold(find.value).split(/\s+/).filter(Boolean);
      const spark = (j) => trend(J.t[j], yearsOf(j).map((y) => [y.n, y.n - y.h - y.f, y.h, y.f]), { years: J.years, lab: D.lab, col: D.col });

      // the parts that fit the search, if the institution itself does not
      const found = (j) => { const w = words(); return w.length && !w.every((x) => own[j].includes(x)) ? units(j).filter((_, k) => w.every((x) => unitHay[j][k].includes(x))) : []; };
      function parts(j, cols) {
        const hits = found(j), list = (hits.length ? hits : units(j)).map(([t, v]) => [t, v.split(';').map(unpack)]).filter(([, y]) => y[now].n)
          .sort((a, b) => a[0].startsWith('NA') - b[0].startsWith('NA') || b[1][now].n - a[1][now].n);
        if (!list.length) return '';
        const size = 10, last = Math.ceil(list.length / size) - 1, page = Math.min(unitPage.get(j) ?? 0, last), from = page * size, some = list.slice(from, from + size);
        const nav = last ? `<div class="oa-pager"><span class="oa-pager-rows">${from + 1}–${from + some.length} of ${list.length} rows</span><span class="oa-pager-nav"><button type="button" data-unit="${page - 1}"${page ? '' : ' disabled'}>Previous</button><span>${page + 1} of ${last + 1}</span><button type="button" data-unit="${page + 1}"${page < last ? '' : ' disabled'}>Next</button></span></div>` : '';
        const head = J.sectors[J.s[j]].startsWith('University') ? 'With and without hospital' : 'Institute';
        return `<table class="oa-drill oa-units"><thead><tr><th>${head}, ${D.year}</th>${cols.map(([t, cls]) => `<th class="${cls.replace('num', '').trim()}">${t}</th>`).join('')}<th></th></tr></thead><tbody>` +
          some.map(([t, y]) => `<tr><td title="${esc(t)}">${esc(t)}</td>${cols.map(([, cls, f]) => `<td class="${cls}">${f(y[now])}</td>`).join('')}<td class="oa-jmini">${trend(t, y.map((x) => [x.n, x.n - x.h - x.f, x.h, x.f]), { years: J.years, lab: D.lab, col: D.col })}</td></tr>`).join('') + `</tbody></table>${nav}`;
      }
      const wide = (r) => open.has(r.j) || found(r.j).length > 0; // a part that fits the search is shown at once
      function perYear(j) {
        const cols = [...K.years, ['Articles', 'num', (y) => C(y.n)], ['Subscription', 'num', (y) => P(y.n - y.h - y.f, y.n)], ['Open access', 'num', (y) => `<b>${P(y.h + y.f, y.n)}</b>`],
          ...(D.agreement ? [] : [['Eligible (est.)', grey, (y) => P(y.l, y.n)]]), ['Repository only', grey, (y) => P(y.r, y.n)]];
        // articles first, then the parts of open access
        if (kind === 'institutions') cols.unshift(...cols.splice(2, 3));
        // the newest year first, or one row per publisher
        const lines = D.across ? D.across.map((p, k) => [J.part(j, k), `<a href="${p.page}/?find=${encodeURIComponent(J.names[j][k] ?? '')}#institutions">${esc(p.name)}</a>`]).reverse() : yearsOf(j).map((y, i) => [y, oaTables.year(J.years[i])]);
        const body = lines.map(([y, first]) => (y.n ? `<tr><td>${first}</td>${cols.map(([, cls, f]) => `<td class="${cls}">${f(y)}</td>`).join('')}</tr>` : ''));
        const more = J.i[j] === '' ? '' : D.across ? `Articles in ${D.year}. A publisher leads to every year.` : D.agreement ? `${here(j)}>Articles in ${D.year}</a>` : `<a href="${esc(link(j))}">Numbers and articles in the data viewer</a>`;
        return `<p class="oa-jissn">${K.about(J, j)}${more}</p>` + (units(j).length ? parts(j, cols) : '') +
          `<table class="oa-drill"><thead><tr><th>${D.across ? 'Publisher' : 'Year'}</th>${cols.map(([t, cls]) => `<th class="${cls.replace('num', '').trim()}">${t}</th>`).join('')}</tr></thead><tbody>${body.reverse().join('')}</tbody></table>`;
      }

      function draw() {
        const w = words(), by = columns.find(([k]) => k === sort)[4], turn = up ? 1 : -1;
        // a full name, as after a click on a dot, finds this one only
        const same = all.filter((r) => r.name === find.value.trim());
        rows = same.length ? same : w.length ? all.filter((r) => w.every((x) => hay[r.j].includes(x))) : [...all];
        // articles without an institution always come last
        rows.sort((a, b) => { if (!a.i !== !b.i) return a.i ? -1 : 1; const [x, y] = [by(a), by(b)]; return turn * (typeof x === 'string' ? x.localeCompare(y, 'en') : x - y) || b.n - a.n || a.j - b.j; });
        const page = pages.show(rows);
        table.tHead.innerHTML = `<tr>${columns.map(([k, title, cls]) => `<th scope="col" class="${cls}" data-k="${k}" ${sort === k ? `aria-sort="${up ? 'ascending' : 'descending'}"` : ''}><button type="button" data-sort="${k}">${title}</button></th>`).join('')}<th scope="col" class="oa-jmini">${J.years[0]} to ${J.years.at(-1)}</th></tr>`;
        table.tBodies[0].innerHTML = page.map((r) => `<tr data-j="${r.j}">${columns.map(([, , cls, f]) => `<td class="${cls}">${f(r)}</td>`).join('')}<td class="oa-jmini">${spark(r.j)}</td></tr>` +
          (wide(r) ? `<tr class="oa-jmore"><td colspan="${columns.length + 1}">${perYear(r.j)}</td></tr>` : '')).join('') || `<tr><td colspan="${columns.length + 1}">No ${kind} for this search.</td></tr>`;
        if (plot) mark(w.length ? new Set(rows.map((r) => r.j)) : null);
      }

      // ---- One dot per institution ---------------------------------------------------
      const dots = all.filter((r) => r.n >= D.min && r.i !== '').sort((a, b) => b.n - a.n);
      const byShare = dots.map((r) => (r.h + r.f) / r.n).sort((a, b) => a - b), mid = byShare.length >> 1;
      const median = byShare.length % 2 ? byShare[mid] : (byShare[mid - 1] + byShare[mid]) / 2;
      // Large dots first, each as close to the line as it fits
      function swarm(w, max, min) {
        const set = [];
        for (const r of dots) {
          const R = Math.max(min, max * Math.sqrt(r.n / dots[0].n)) + 0.5, x = ((r.h + r.f) / r.n) * w;
          const near = set.filter((o) => Math.abs(o.x - x) < o.R + R);
          const reach = near.map((o) => Math.sqrt((o.R + R) ** 2 - (o.x - x) ** 2));
          const y = [0, ...near.flatMap((o, k) => [o.y + reach[k], o.y - reach[k]])].filter((v) => near.every((o, k) => Math.abs(o.y - v) >= reach[k] - 1e-6)).sort((a, b) => Math.abs(a) - Math.abs(b))[0];
          set.push({ r, x, y, R });
        }
        return set;
      }
      let width = 0;
      function dotPlot() {
        if (plot.clientWidth === width) return;
        width = plot.clientWidth;
        const side = 20, w = width - 2 * side, wide = w > 600, set = swarm(w, wide ? 12 : 7, wide ? 2 : 1.4);
        const top = Math.min(...set.map((o) => o.y - o.R)) - 6, bottom = Math.max(...set.map((o) => o.y + o.R)) + 8;
        const ticks = [0, 0.25, 0.5, 0.75, 1].map((t) => `<line class="tick" x1="${t * w}" x2="${t * w}" y1="${bottom}" y2="${bottom + 4}"/><text x="${t * w}" y="${bottom + 17}">${100 * t}%</text>`).join('');
        const circles = set.map(({ r, x, y, R }) => `<circle data-j="${r.j}" cx="${x.toFixed(1)}" cy="${y.toFixed(1)}" r="${(R - 0.5).toFixed(1)}" data-tip="${tip(r.name, tipRow(`Articles, ${D.year}`, C(r.n)) + tipRow(D.lab.open, P(r.h, r.n), D.col.open) + tipRow(D.lab.full_oa, P(r.f, r.n), D.col.full_oa) + tipRow('Open access', P(r.h + r.f, r.n), null, 'total'))}"/>`).join('');
        plot.innerHTML = `<svg viewBox="${-side} ${top - 18} ${width} ${bottom - top + 40}" width="${width}" height="${bottom - top + 40}" role="img" aria-label="Open access share of ${dots.length} institutions with ${D.min} or more articles in ${D.year}. Median ${P(median, 1)}. The table below has all values.">` +
          `<line class="axis" x1="0" x2="${w}" y1="${bottom}" y2="${bottom}"/>${ticks}${circles}<line class="median" x1="${median * w}" x2="${median * w}" y1="${top}" y2="${bottom}"/><text class="median" x="${median * w}" y="${top - 6}">median ${P(median, 1)}</text></svg>`;
        mark(words().length ? new Set(rows.map((r) => r.j)) : null);
      }
      function mark(found) {
        plot.classList.toggle('has-pick', !!found);
        const svg = plot.querySelector('svg');
        for (const c of plot.querySelectorAll('circle')) c.classList.toggle('pick', !!found?.has(+c.dataset.j));
        // the marked dots in front, below the median line
        if (svg && found) for (const c of svg.querySelectorAll('.pick')) svg.insertBefore(c, svg.querySelector('line.median'));
      }

      const again = () => { pages.page = 0; unitPage.clear(); scroll.style.minHeight = ''; draw(); };
      find.addEventListener('input', again);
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
      if (plot) {
        // a dot puts its name into the search, a second click empties it
        plot.addEventListener('click', (e) => {
          const c = e.target.closest('circle');
          const to = c ? J.t[+c.dataset.j] : '';
          find.value = find.value === to ? '' : to;
          again();
        });
        new ResizeObserver(dotPlot).observe(plot);
        dotPlot();
      }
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
    for (const x of seen) if (x.isIntersecting) { near.unobserve(x.target); start(x.target); }
  }, { rootMargin: '1200px 0px' });
  for (const id of Object.keys(KIND)) { const s = document.getElementById(id); if (s) near.observe(s); }
})();
