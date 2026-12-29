// The fields above the table of the Agreements page: publisher, country and search. Publisher and
// country suggest names while the reader types, and offer only what has agreements together with
// the other field. A full name finds exactly this one ("The Royal Society"), a part of it all that
// fit ("royal"). The fields stand in the address, so the way back from an agreement page keeps them.
addEventListener('load', () => {
  const TABLE = 'agreement-pages', { fold, words, fits } = oaTables;
  const pairs = JSON.parse(document.getElementById('agreement-pairs').textContent); // publisher and country of each row
  const field = (name) => document.getElementById(`agr-${name}`);
  const fields = { publisher: field('publisher'), country: field('country'), find: field('find') };
  const SHORT = { uk: 'United Kingdom', usa: 'United States' };

  // The names that fit what is typed, null if the field is empty
  function named(at, typed) {
    if (!typed.trim()) return null;
    const all = [...new Set(pairs.map((x) => x[at]))], text = SHORT[fold(typed)] ?? typed;
    const exact = all.filter((name) => fold(name) === fold(text));
    return exact.length ? exact : all.filter((name) => fits(fold(name), words(text)));
  }
  function suggest(id, names) {
    const sorted = [...new Set(names)].sort((a, b) => a.localeCompare(b, 'en'));
    document.getElementById(id).replaceChildren(...sorted.map((name) => new Option('', name)));
  }

  function show() {
    const p = named(0, fields.publisher.value), c = named(1, fields.country.value);
    suggest('agr-publishers', pairs.filter((x) => !c || c.includes(x[1])).map((x) => x[0]));
    suggest('agr-countries', pairs.filter((x) => !p || p.includes(x[0])).map((x) => x[1]));
    Reactable.setFilter(TABLE, 'publisher', p ?? undefined);
    Reactable.setFilter(TABLE, 'country', c ?? undefined);
    Reactable.setSearch(TABLE, fields.find.value || undefined);
    const address = new URLSearchParams(Object.entries(fields).map(([k, f]) => [k, f.value.trim()]).filter((x) => x[1]));
    history.replaceState(history.state, '', `${location.pathname}${address.size ? `?${address}` : ''}${location.hash}`);
  }

  const chosen = new URLSearchParams(location.search);
  for (const [name, f] of Object.entries(fields)) {
    f.value = chosen.get(name) ?? '';
    f.disabled = false;
    f.addEventListener('input', show);
  }
  show();
});
