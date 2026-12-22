// Open access share of countries per year (country pages). Black: the country of
// the page. Grey: the countries with most articles. The reader picks which ones
// to name, by typing or by clicking a line. Data from #cmp-data, written by
// compare_block(): per country and year open access articles and all articles.
(function () {
  const D = JSON.parse(document.getElementById('cmp-data').textContent);
  const box = document.getElementById('cmp-plot'), add = document.getElementById('cmp-add'), list = document.getElementById('cmp-picked');
  const C = (x) => Math.round(x).toLocaleString('en-US');
  const P = (r) => `${Math.round((100 * r[0]) / r[1])}%`;
  const esc = (s) => String(s).replace(/[&<>"']/g, (c) => `&#${c.charCodeAt(0)};`);
  const row = (l, v, cls = '') => `<tr class='${cls}'><td>${l}</td><td class='num'>${v}</td></tr>`;
  const n = D.years.length;
  let picked = (new URLSearchParams(location.search).get('with') ?? '').split(',').filter((k) => k !== D.home && D.v[k]).slice(0, 8);

  function draw() {
    const W = box.clientWidth, H = box.clientHeight, small = W < 600;
    const left = 40, right = small ? 132 : 190, top = 10, bottom = 26;
    const X = (i) => left + 8 + ((W - left - 8 - right) * i) / (n - 1), Y = (s) => top + (H - top - bottom) * (1 - s);
    const grid = [0, 0.25, 0.5, 0.75, 1].map((s) => `<line x1="${left}" x2="${W - right}" y1="${Y(s)}" y2="${Y(s)}" stroke="${s ? '#EBEBEB' : '#333'}"/><text x="${left - 8}" y="${Y(s) + 4}" text-anchor="end" fill="#6A6A6A">${100 * s}%</text>`).join('');
    const years = D.years.map((y, i) => (small && i % 2 ? '' : `<text x="${X(i)}" y="${H - 6}" text-anchor="middle" fill="#6A6A6A">${y}</text>`)).join('');
    const line = (k, cls) => {
      const v = D.v[k], at = v.map((r, i) => [X(i).toFixed(1), Y(r[1] ? r[0] / r[1] : 0).toFixed(1)]);
      const dots = at.map(([x, y], i) => `<circle cx="${x}" cy="${y}" r="7" data-tip="${esc(`<div class='oa-tip'><b>${esc(D.names[k])} ${D.years[i]}</b><table>${row('Open access', P(v[i]))}${row('Articles', C(v[i][1]), 'total')}</table></div>`)}"/>`).join('');
      return `<g class="${cls}" data-key="${k}"><path d="M${at.map((p) => p.join(',')).join('L')}"/>${dots}</g>`;
    };
    // names at the end of the black and the picked lines, kept apart
    const named = [D.home, ...picked].map((k) => ({ k, r: D.v[k][n - 1] })).map((x) => ({ ...x, y: Y(x.r[0] / x.r[1]) })).sort((a, b) => a.y - b.y);
    for (let i = 1; i < named.length; i++) named[i].y = Math.max(named[i].y, named[i - 1].y + 16);
    const over = named.length ? named.at(-1).y - (H - bottom) : 0;
    if (over > 0) for (let i = named.length - 1, max = H - bottom; i >= 0; i--, max -= 16) named[i].y = Math.min(named[i].y, max);
    const labels = named.map(({ k, r, y }) => `<text x="${W - right + 10}" y="${y + 4}" fill="#333" ${k === D.home ? 'font-weight="700"' : ''}>${esc(D.names[k])} ${P(r)}</text>`).join('');
    box.innerHTML = `<svg width="${W}" height="${H}" viewBox="0 0 ${W} ${H}">${grid}${years}${D.big.filter((k) => !picked.includes(k)).map((k) => line(k, '')).join('')}${picked.map((k) => line(k, 'pick')).join('')}${line(D.home, 'home')}${labels}</svg>`;
    list.innerHTML = picked.map((k) => `<button type="button" data-key="${k}" aria-label="Remove ${esc(D.names[k])}">${esc(D.names[k])} ×</button>`).join('');
    // the address keeps the choice, for the way back and for sharing
    const q = new URLSearchParams(location.search);
    if (picked.length) q.set('with', picked.join(',')); else q.delete('with');
    const search = q.size ? `?${q.toString().replaceAll('%2C', ',')}` : '';
    if (search !== location.search) history.replaceState(history.state, '', location.pathname + search + location.hash);
  }
  const toggle = (k) => {
    if (!k || k === D.home) return;
    picked = picked.includes(k) ? picked.filter((x) => x !== k) : [...picked, k].slice(-8);
    draw();
  };
  const typed = (loose) => {
    const t = add.value.trim().toLowerCase(), all = Object.keys(D.names).filter((k) => k !== D.home);
    if (!t) return;
    let hit = all.find((k) => D.names[k].toLowerCase() === t);
    if (!hit && loose) { const some = all.filter((k) => D.names[k].toLowerCase().includes(t)); if (some.length === 1) [hit] = some; }
    if (!hit) return;
    add.value = '';
    if (!picked.includes(hit)) toggle(hit);
  };
  // a name picked from the suggestions arrives at once; a typed one with Enter,
  // as "Niger" would otherwise be taken on the way to "Nigeria"
  add.addEventListener('input', (e) => { if (!e.inputType || e.inputType === 'insertReplacementText') typed(false); });
  add.addEventListener('change', () => typed(true));
  box.addEventListener('click', (e) => toggle(e.target.closest('g[data-key]')?.dataset.key));
  list.addEventListener('click', (e) => toggle(e.target.closest('button')?.dataset.key));
  let width = 0;
  new ResizeObserver(() => { if (box.clientWidth !== width) { width = box.clientWidth; draw(); } }).observe(box);
})();
