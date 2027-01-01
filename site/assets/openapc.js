// Open access articles in the estimate and in OpenAPC: by publisher on a country page, by
// country on a publisher page, by institution on the page of an agreement.
// Data from #apc-data, written by openapc_block(): in both, only in the estimate, only in OpenAPC.
(function () {
  const D = JSON.parse(document.getElementById('apc-data').textContent);
  const year = document.getElementById('apc-year'), search = document.getElementById('apc-search'), body = document.getElementById('apc-rows');
  const buttons = body.closest('table').querySelectorAll('[data-sort]');
  // back from the data viewer: the year as it was
  const first = year.value, asked = new URLSearchParams(location.search).get('apc');
  if ([...year.options].some((o) => o.value === asked)) year.value = asked;
  const query = document.querySelector('.oa-open-query[href*="show=openapc"]');
  let sort = 'n';
  const pages = oaTables.pager(body.closest('.oa-chg-scroll'), () => draw());
  const C = (x) => x.toLocaleString('en-US');
  const esc = (s) => String(s).replace(/[&<>"']/g, (c) => '&#' + c.charCodeAt(0) + ';');
  const share = (r) => (r.n ? r.both / r.n : -1); // no estimate: last
  const P = (r) => (r.n ? Math.round(100 * share(r)) + '%' : '');
  const row = (l, v, c, cls = '') => `<tr class='${cls}'><td><i class='oa-tip-mark' style='background:${c || 'transparent'}'></i>${l}</td><td class='num'>${v}</td></tr>`;
  const tip = (r) => `<div class='oa-tip'><b>${esc(r.p)}, ${oaTables.year(year.value)}</b><table>${row(D.lab.est, C(r.est), D.col.est)}${row(D.lab.both, C(r.both), D.col.both)}${row(D.lab.only, C(r.only), D.col.only)}` +
    `${r.n ? row('Share of the estimate in OpenAPC', P(r), null, 'total') : ''}</table></div>`;
  // A number leads to the data viewer, where it is pointed out among the years. On the page of an
  // agreement the estimate leads to the articles in the tab Articles, see articles.js
  const back = () => (year.value === first ? '' : `&j.apc=${year.value}`);
  function number(r, n, column) {
    const id = D.ids[r.p], y = year.value;
    if (!n || !id || (!D.link && column !== 'eligible_open')) return C(n);
    return D.link ? `<a class='oa-number' title='Open in the data viewer' href='${esc(`${D.link}&${D.by}=${encodeURIComponent(id)}${back()}&mark=${column}&row.year=${y}`)}'>${C(n)}</a>`
      : `<a class='oa-number' title='List these articles' href='?inst=${id}&year=${y}&access=o#articles' data-inst='${id}' data-year='${y}' data-access='o' data-from='openapc'>${C(n)}</a>`;
  }
  const order = { n: (r) => r.n, s: share, o: (r) => r.only };

  function draw() {
    const words = oaTables.words(search.value);
    const rows = Object.entries(D.pubs).filter(([p, v]) => v[year.value] && oaTables.fits(oaTables.fold(p), words))
      .map(([p, v]) => { const [both, est, only] = v[year.value]; return { p, both, est, only, n: both + est }; })
      .sort((a, b) => order[sort](b) - order[sort](a) || b.n - a.n || b.only - a.only || (a.p < b.p ? -1 : 1));
    document.getElementById('apc-cap').textContent = `By ${D.by}, ${oaTables.year(year.value)}`;
    body.innerHTML = pages.show(rows).map((r) =>
      `<tr data-tip="${esc(tip(r))}"><td>${D.pages[r.p] ? `<a class='oa-who-link oa-own' href='${esc(D.pages[r.p])}'>${esc(r.p)}</a>` : esc(r.p)}</td>` +
      `<td class='num'>${number(r, r.n, 'eligible_open')}</td><td class='num'>${number(r, r.both, 'in_openapc')}</td><td class='num'><b>${P(r)}</b></td><td class='num'>${number(r, r.only, 'only_in_openapc')}</td></tr>`
    ).join('') || `<tr><td colspan='5' class='oa-fig-note'>No ${D.by} found.</td></tr>`;
    if (query) { // "Data viewer" below the table: the same year
      const [to, text] = query.getAttribute('href').split('#'), q = new URLSearchParams(text);
      q.set('year', year.value);
      if (year.value === first) q.delete('j.apc'); else q.set('j.apc', year.value);
      query.href = `${to}#${q}`;
    }
    buttons.forEach((b) => b.setAttribute('aria-pressed', b.dataset.sort === sort));
  }
  year.addEventListener('change', () => { pages.page = 0; draw(); });
  search.addEventListener('input', () => { pages.page = 0; draw(); });
  buttons.forEach((b) => b.addEventListener('click', () => { sort = b.dataset.sort; pages.page = 0; draw(); }));
  draw();
})();
