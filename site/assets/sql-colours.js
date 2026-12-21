// Colours SQL. The text field itself cannot show colours, so the coloured text
// lies exactly behind it and the field's own text is transparent, see #sql in
// components.css.

const keywords = new Set(`all and anti any array as asc between by case cast create cross date desc describe
  distinct else end except exclude exists false filter first from full group having in inner intersect is
  join last lateral left like ilike limit natural not null nulls offset on or order outer over partition
  pivot qualify replace right sample select semi set summarize table temp then true union unnest unpivot
  using values view when where window with`.split(/\s+/));
const token = /(?<comment>--[^\n]*|\/\*[^]*?(?:\*\/|$))|(?<text>'(?:[^']|'')*'?)|(?<name>"(?:[^"]|"")*"?)|(?<number>\b\d+(?:\.\d+)?\b)|(?<word>[A-Za-z_]\w*)/g;

export function colour(sql, target) {
  const parts = [];
  let end = 0;
  for (const m of sql.matchAll(token)) {
    let kind = Object.keys(m.groups).find((k) => m.groups[k] !== undefined);
    if (kind === 'word') kind = keywords.has(m[0].toLowerCase()) ? 'keyword' : /^\s*\(/.test(sql.slice(m.index + m[0].length, m.index + m[0].length + 9)) ? 'function' : null;
    if (!kind || kind === 'name') continue;
    const span = document.createElement('span');
    span.className = `sql-${kind}`;
    span.textContent = m[0];
    parts.push(sql.slice(end, m.index), span);
    end = m.index + m[0].length;
  }
  // a last empty line has no height without the space
  target.replaceChildren(...parts, sql.slice(end) + (sql.endsWith('\n') ? ' ' : ''));
}
