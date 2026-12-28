// The list of fields beside the query. It shows the fields of the table the query reads
// (#fields-data, written by data/index.qmd). A name adds the field to the query, an
// example adds it as a condition; with the cursor in the query, a name goes there.

const $ = (id) => document.getElementById(id);

// A copy of the query of the same length with spaces for comments and # for texts and
// for what is in brackets, to find the clauses of the outer query
function outer(sql) {
  let depth = 0;
  return sql.replace(/'(?:[^']|'')*'|--[^\n]*|\/\*[^]*?\*\//g, (m) => (m[0] === "'" ? '#' : ' ').repeat(m.length))
    .replace(/[^]/g, (c) => { if (/[)\]]/.test(c)) depth--; const x = depth > 0 && !/\s/.test(c) ? '#' : c; if (/[([]/.test(c)) depth++; return x; });
}
// Where the clauses start and end, or null for a query of another form
function places(sql) {
  const text = outer(sql), find = (word) => { const m = new RegExp(`\\b${word}\\b`, 'i').exec(text); return m && { at: m.index, from: m.index + m[0].length }; };
  if ((text.match(/\bselect\b/gi) ?? []).length !== 1 || !find('from')) return null;
  const c = { select: find('select'), from: find('from'), where: find('where'), group: find('group\\s+by') };
  const starts = [...Object.values(c), ...['having', 'qualify', 'window', 'order\\s+by', 'limit', 'offset', ';'].map((w) => (w === ';' ? { at: text.indexOf(';') } : find(w)))].filter((x) => x && x.at >= 0).map((x) => x.at);
  for (const x of Object.values(c)) if (x) { x.to = Math.min(text.length, ...starts.filter((s) => s > x.at)); x.to = x.from + text.slice(x.from, x.to).trimEnd().length; }
  return { text, ...c };
}
export const tableOf = (sql) => { const p = places(sql); return p ? /^\s*(\w+)/.exec(sql.slice(p.from.from))?.[1].toLowerCase() : undefined; };

const put = (sql, changes) => changes.sort((a, b) => b.at - a.at).reduce((s, { at, text }) => s.slice(0, at) + text + s.slice(at), sql);
export function withCondition(sql, condition) {
  const p = places(sql);
  if (!p) return null;
  if (!p.where) return put(sql, [{ at: p.from.to, text: `\nWHERE ${condition}` }]);
  const now = sql.slice(p.where.from, p.where.to);
  if (now.split(/\s+AND\s+/i).some((x) => x.trim() === condition)) return sql;
  const either = /\bor\b/i.test(p.text.slice(p.where.from, p.where.to)), lead = /^\s*/.exec(now)[0].length;
  return put(sql, [...(either ? [{ at: p.where.from + lead, text: '(' }] : []), { at: p.where.to, text: `${either ? ')' : ''}\n  AND ${condition}` }]);
}
// As a column. A query that counts then counts by this field, too
export function withField(sql, name) {
  const p = places(sql);
  if (!p) return null;
  const select = p.text.slice(p.select.from, p.select.to), group = p.group && p.text.slice(p.group.from, p.group.to);
  const items = select.split(',').map((x) => x.trim().toLowerCase());
  if (items.includes(name) || items.includes('*')) return sql;
  // one number for all articles: from now on one per value of the field
  if (!group && /\b(count|sum|avg|min|max|median)\s*\(/i.test(sql.slice(p.select.from, p.select.to))) return put(sql, [{ at: p.select.from, text: ` ${name},` }, { at: (p.where ?? p.from).to, text: `\nGROUP BY ${name}` }]);
  const commas = [...select.matchAll(/,/g)].map((m) => p.select.from + m.index + 1), keys = group ? group.split(',').length : Infinity;
  const all = group && /^\s*all\s*$/i.test(group), at = commas[(all ? 1 : keys) - 1];
  return put(sql, [at ? { at, text: `\n  ${name},` } : { at: p.select.to, text: `,\n  ${name}` }, ...(group && !all ? [{ at: p.group.to, text: `, ${name}` }] : [])]);
}

export function startFields() {
  const D = JSON.parse($('fields-data').textContent), sql = $('sql'), list = $('fields-list'), panes = document.querySelector('.oa-panes');
  let cursor = false, table;
  sql.addEventListener('pointerup', () => { cursor = true; });
  sql.addEventListener('keyup', () => { cursor = true; });

  // as if typed, so that the browser can undo it
  function type(text, from, to) {
    sql.focus({ preventScroll: true }); sql.setSelectionRange(from, to);
    if (!document.execCommand('insertText', false, text)) { sql.setRangeText(text, from, to, 'end'); sql.dispatchEvent(new Event('input', { bubbles: true })); }
  }
  // only the part that changed, which is then marked
  function change(next) {
    const now = sql.value;
    if (next === now) { sql.focus({ preventScroll: true }); return; }
    let a = 0, z = 0;
    while (a < now.length && now[a] === next[a]) a++;
    while (z < now.length - a && now[now.length - 1 - z] === next[next.length - 1 - z]) z++;
    type(next.slice(a, next.length - z), a, now.length - z);
    // marked if it is one piece; a field also goes into GROUP BY
    sql.setSelectionRange(a, next.length - z - a > next.length - now.length ? a : next.length - z);
    const box = sql.parentNode, line = next.slice(0, a).split('\n').length, height = parseFloat(getComputedStyle(sql).lineHeight);
    if (line * height > box.scrollTop + box.clientHeight - 40) box.scrollTop = line * height - box.clientHeight / 2;
  }
  list.addEventListener('click', (e) => {
    const b = e.target.closest('button');
    if (!b) return;
    const { field, condition } = b.dataset, next = condition ? withCondition(sql.value, condition) : cursor ? null : withField(sql.value, field);
    if (next === null) type(condition ?? field, sql.selectionStart, sql.selectionEnd); else change(next);
  });

  function draw() {
    const now = tableOf(sql.value);
    if (now === table) return;
    table = now;
    const known = D.fields.filter((f) => f.tables.includes(table)), text = (tag, cls, x) => { const el = document.createElement(tag); if (cls) el.className = cls; el.textContent = x; return el; };
    const button = (cls, x, data, label) => { const b = text('button', cls, x); b.type = 'button'; Object.assign(b.dataset, data); b.setAttribute('aria-label', label); return b; };
    $('fields-table').textContent = known.length ? table : '';
    list.replaceChildren(...(known.length ? known.map((f) => {
      const li = document.createElement('li');
      li.append(button('oa-fname', f.name, { field: f.name }, `Add ${f.name} to the query`), text('span', 'oa-fabout', f.about), ...f.examples.map((x) => button('oa-fexample', x, { condition: x }, `Add the condition ${x}`)));
      return li;
    }) : [text('li', 'oa-fabout', `The query reads none of the tables: ${D.tables.join(', ')}.`)]));
    list.parentNode.scrollTop = 0;
  }

  const wide = matchMedia('(min-width: 1360px)'), remembered = () => { try { return localStorage.getItem('hoad-fields'); } catch { return null; } };
  function show(on) { panes.classList.toggle('with-fields', on); $('fields').hidden = !on; $('fields-show').hidden = on; }
  const pick = (on) => { show(on); try { localStorage.setItem('hoad-fields', on ? 'on' : 'off'); } catch { /* not remembered */ } };
  $('fields-show').addEventListener('click', () => { pick(true); $('fields-hide').focus(); });
  $('fields-hide').addEventListener('click', () => { pick(false); $('fields-show').focus(); });
  show(remembered() ? remembered() === 'on' : wide.matches);
  sql.addEventListener('input', draw);
  // called when the form has written a query: the cursor is no longer the reader's
  return () => { cursor = false; draw(); };
}
