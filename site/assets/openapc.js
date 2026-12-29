// Open access articles in the estimate and in OpenAPC: by publisher on a country page, by
// country on a publisher page, by institution on the page of an agreement.
// Data from #apc-data, written by openapc_block(): in both, only in the estimate, only in OpenAPC.
(function () {
  const D = JSON.parse(document.getElementById('apc-data').textContent);
  const year = document.getElementById('apc-year'), search = document.getElementById('apc-search'), body = document.getElementById('apc-rows');
  const buttons = body.closest('table').querySelectorAll('[data-sort]');
  let sort = 'n';
  const pages = oaTables.pager(body.closest('.oa-chg-scroll'), () => draw());
  const C = (x) => x.toLocaleString('en-US');
  const esc = (s) => String(s).replace(/[&<>"']/g, (c) => '&#' + c.charCodeAt(0) + ';');
  const share = (r) => (r.n ? r.both / r.n : -1); // no estimate: last
  const P = (r) => (r.n ? Math.round(100 * share(r)) + '%' : '');
  const row = (l, v, c, cls = '') => `<tr class='${cls}'><td><i class='oa-tip-mark' style='background:${c || 'transparent'}'></i>${l}</td><td class='num'>${v}</td></tr>`;
  const tip = (r) => `<div class='oa-tip'><b>${esc(r.p)}, ${oaTables.year(year.value)}</b><table>${row(D.lab.est, C(r.est), D.col.est)}${row(D.lab.both, C(r.both), D.col.both)}${row(D.lab.only, C(r.only), D.col.only)}` +
    `${r.n ? row('Share of the estimate in OpenAPC', P(r), null, 'total') : ''}</table></div>`;
  const order = { n: (r) => r.n, s: share, o: (r) => r.only };

  function draw() {
    const words = oaTables.words(search.value);
    const rows = Object.entries(D.pubs).filter(([p, v]) => v[year.value] && oaTables.fits(oaTables.fold(p), words))
      .map(([p, v]) => { const [both, est, only] = v[year.value]; return { p, both, est, only, n: both + est }; })
      .sort((a, b) => order[sort](b) - order[sort](a) || b.n - a.n || b.only - a.only || (a.p < b.p ? -1 : 1));
    document.getElementById('apc-cap').textContent = `By ${D.by}, ${oaTables.year(year.value)}`;
    body.innerHTML = pages.show(rows).map((r) =>
      `<tr data-tip="${esc(tip(r))}"><td title='${esc(r.p)}'>${D.pages[r.p] ? `<a class='oa-who-link oa-own' title='${esc(r.p)} has its own page' href='${esc(D.pages[r.p])}'>${esc(r.p)}</a>` : esc(r.p)}</td>` +
      `<td class='num'>${C(r.n)}</td><td class='num'>${C(r.both)}</td><td class='num'><b>${P(r)}</b></td><td class='num'>${C(r.only)}</td></tr>`
    ).join('') || `<tr><td colspan='5' class='oa-fig-note'>No ${D.by} found.</td></tr>`;
    buttons.forEach((b) => b.setAttribute('aria-pressed', b.dataset.sort === sort));
  }
  year.addEventListener('change', () => { pages.page = 0; draw(); });
  search.addEventListener('input', () => { pages.page = 0; draw(); });
  buttons.forEach((b) => b.addEventListener('click', () => { sort = b.dataset.sort; pages.page = 0; draw(); }));
  draw();
})();
