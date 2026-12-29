// "Run this query" in the tutorial: opens the query above the link in the data viewer. The
// address is made here, because Quarto would change the line breaks in it
document.querySelectorAll('a.oa-run').forEach((a) => {
  let at = a.closest('p');
  while (at && !at.querySelector('pre') && at.tagName !== 'PRE') at = at.previousElementSibling;
  if (at) a.href = `${a.getAttribute('href')}#sql=${encodeURIComponent(at.textContent.trim())}`;
});
