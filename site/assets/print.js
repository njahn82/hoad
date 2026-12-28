// "Print or save as PDF": loads the tables behind the tabs, then opens the print dialog.
// What a printed page shows is set in components.css, under @media print.
(() => {
  const button = document.querySelector('.oa-print');
  const ready = () => [...document.querySelectorAll('.oa-list .oa-jt')].every((t) => t.tHead.children.length);
  const wait = (ms) => new Promise((done) => setTimeout(done, ms));
  button.addEventListener('click', async () => {
    const label = button.textContent;
    button.disabled = true;
    button.textContent = 'Loading the tables …';
    window.oaLoadLists?.();
    for (let i = 0; i < 100 && !ready(); i++) await wait(100); // at most 10 seconds
    button.disabled = false;
    button.textContent = label;
    print();
  });
})();
