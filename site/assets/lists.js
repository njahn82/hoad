// Journals and institutions of a country page. Each section reads one packed file,
// figures/<CC>/journals.json.gz or institutions.json.gz (written by R/figures.R),
// when the reader comes near it. The search filters the table; for institutions it
// also marks the dots above it.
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
    ['listed', 'Listed in an agreement', grey, (r) => P(r.l, r.n), (r) => r.l / r.n],
    ['repo', 'Repository only', grey, (r) => P(r.r, r.n), (r) => r.r / r.n],
  ];
  const type = (y) => (full(y) ? 'Fully open access' : 'Hybrid');
  const KIND = {
    journals: {
      file: 'journals', question: 'country-journal', field: 'issn',
      columns: (J, name) => [name('Journal'),
        ['pub', 'Publisher', 'oa-jpub', (r) => esc(J.pubs[J.p[r.j]]), (r) => J.pubs[J.p[r.j]]],
        ['type', 'Journal type', 'oa-jkind', (r) => `<i style="background:${full(r) ? D.col.full_oa : D.col.open}"></i>${type(r)}`, (r) => type(r)],
        articles, ...shares, ...last],
      years: [['Journal type', '', type]],
      about: (J, j) => `${esc(J.pubs[J.p[j]])} | ISSN ${[J.i[j], ...(J.o[j] ? J.o[j].split(' ') : [])].join(', ')} | `,
      hay: (J, j) => `${J.t[j]} ${J.pubs[J.p[j]]} ${J.i[j]} ${J.o[j]}`,
    },
    institutions: {
      file: 'institutions', question: 'institution', field: 'ror',
      columns: (J, name) => [name('Institution'), articles, ...shares,
        ['hyb', 'Hybrid', 'num', (r) => P(r.h, r.n), (r) => r.h / r.n], ['full', 'Fully open access', 'num', (r) => P(r.f, r.n), (r) => r.f / r.n], ...last],
      years: [['Hybrid', 'num', (y) => P(y.h, y.n)], ['Fully open access', 'num', (y) => P(y.f, y.n)]],
      about: (J, j) => `ROR <a href="https://ror.org/${J.i[j]}">${J.i[j]}</a> | `,
      hay: (J, j) => `${J.t[j]} ${J.o[j]} ${J.i[j]}`,
    },
  };
  const articles = ['n', `Articles, ${D.year}`, 'num', (r) => C(r.n), (r) => r.n];

  function start(section) {
    const kind = section.id, K = KIND[kind];
    const find = section.querySelector('.oa-list-find'), table = section.querySelector('.oa-jt'), scroll = section.querySelector('.oa-jscroll'), plot = section.querySelector('.oa-swarm');
    // back from the data viewer: the search and the page as they were
    const q = new URLSearchParams(location.hash === `#${kind}` ? location.search : '');
    find.value = q.get('find') ?? '';

    load(`${D.root}figures/${D.country}/${K.file}.json.gz`).then((J) => {
      const now = J.years.indexOf(D.year), per = [];
      const yearsOf = (j) => (per[j] ??= J.v[j].split(';').map(unpack));
      const all = J.t.flatMap((t, j) => { const y = yearsOf(j)[now]; return y.n ? [{ j, name: t, ...y }] : []; });
      const hay = J.t.map((_, j) => fold(K.hay(J, j)));
      let sort = 'n', up = false, rows = all;
      const open = new Set();
      const pages = pager(scroll, () => draw());
      pages.page = Math.max(0, (parseInt(q.get('page'), 10) || 1) - 1);

      const link = (j) => `${D.root}data/#question=${K.question}&page_country=${D.country}&${K.field}=${J.i[j]}&back=${kind}&at=countries/${D.country}/` +
        (find.value.trim() ? `&find=${encodeURIComponent(find.value.trim())}` : '') + (pages.page ? `&page=${pages.page + 1}` : '');
      const name = (title) => ['name', title, 'oa-jname', (r) => `<button type="button" class="oa-jopen" aria-expanded="${open.has(r.j)}" aria-label="Every year"></button><a href="${esc(link(r.j))}" title="${esc(r.name)}">${esc(r.name)}</a>`, (r) => r.name];
      const columns = K.columns(J, name);
      const words = () => fold(find.value).split(/\s+/).filter(Boolean);
      const spark = (j) => trend(J.t[j], yearsOf(j).map((y) => [y.n, y.n - y.h - y.f, y.h, y.f]), { years: J.years, lab: D.lab, col: D.col });

      function perYear(j) {
        const cols = [...K.years, ['Articles', 'num', (y) => C(y.n)], ['Subscription', 'num', (y) => P(y.n - y.h - y.f, y.n)], ['Open access', 'num', (y) => `<b>${P(y.h + y.f, y.n)}</b>`],
          ['Listed in an agreement', grey, (y) => P(y.l, y.n)], ['Repository only', grey, (y) => P(y.r, y.n)]];
        // articles first, then the parts of open access
        if (kind === 'institutions') cols.unshift(...cols.splice(2, 3));
        const body = yearsOf(j).map((y, i) => (y.n ? `<tr><td>${J.years[i]}</td>${cols.map(([, cls, f]) => `<td class="${cls}">${f(y)}</td>`).join('')}</tr>` : ''));
        return `<p class="oa-jissn">${K.about(J, j)}<a href="${esc(link(j))}">Numbers and articles in the data viewer</a></p>` +
          `<table class="oa-drill"><thead><tr><th>Year</th>${cols.map(([t, cls]) => `<th class="${cls.replace('num', '').trim()}">${t}</th>`).join('')}</tr></thead><tbody>${body.reverse().join('')}</tbody></table>`;
      }

      function draw() {
        const w = words(), by = columns.find(([k]) => k === sort)[4], turn = up ? 1 : -1;
        // a full name, as after a click on a dot, finds this one only
        const same = all.filter((r) => r.name === find.value.trim());
        rows = same.length ? same : w.length ? all.filter((r) => w.every((x) => hay[r.j].includes(x))) : [...all];
        rows.sort((a, b) => { const [x, y] = [by(a), by(b)]; return turn * (typeof x === 'string' ? x.localeCompare(y, 'en') : x - y) || b.n - a.n || a.j - b.j; });
        const page = pages.show(rows);
        table.tHead.innerHTML = `<tr>${columns.map(([k, title, cls]) => `<th scope="col" class="${cls}" data-k="${k}" ${sort === k ? `aria-sort="${up ? 'ascending' : 'descending'}"` : ''}><button type="button" data-sort="${k}">${title}</button></th>`).join('')}<th scope="col" class="oa-jmini">${J.years[0]} to ${J.years.at(-1)}</th></tr>`;
        table.tBodies[0].innerHTML = page.map((r) => `<tr data-j="${r.j}">${columns.map(([, , cls, f]) => `<td class="${cls}">${f(r)}</td>`).join('')}<td class="oa-jmini">${spark(r.j)}</td></tr>` +
          (open.has(r.j) ? `<tr class="oa-jmore"><td colspan="${columns.length + 1}">${perYear(r.j)}</td></tr>` : '')).join('') || `<tr><td colspan="${columns.length + 1}">No ${kind} for this search.</td></tr>`;
        if (plot) mark(w.length ? new Set(rows.map((r) => r.j)) : null);
      }

      // ---- One dot per institution ---------------------------------------------------
      const dots = all.filter((r) => r.n >= D.min).sort((a, b) => b.n - a.n);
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

      const again = () => { pages.page = 0; scroll.style.minHeight = ''; draw(); };
      find.addEventListener('input', again);
      table.addEventListener('click', (e) => {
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

  const near = new IntersectionObserver((seen) => {
    for (const x of seen) if (x.isIntersecting) { near.unobserve(x.target); start(x.target); }
  }, { rootMargin: '1200px 0px' });
  for (const id of Object.keys(KIND)) { const s = document.getElementById(id); if (s) near.observe(s); }
})();
