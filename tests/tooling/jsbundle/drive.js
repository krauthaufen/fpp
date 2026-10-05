// load a page in the persistent headed Chromium, print the text of some ids
// and every page error, as JSON (used by jsbundle-gate.sh)
// load a page, optionally click #go N times, print the texts of the given ids
const { browser } = require(require('path').join(require('os').homedir(), '.headed-chrome'));
(async () => {
  const [url, clicks, ...ids] = process.argv.slice(2);
  const b = await browser();
  const page = await b.newPage();
  const errors = [];
  page.on('pageerror', e => errors.push(String(e)));
  // a failed REQUEST is reported by its URL (the console line has none);
  // the favicon a bare page does not have is not an error of the page
  page.on('console', m => { if (m.type() === 'error' && !m.text().startsWith('Failed to load resource')) errors.push(m.text()); });
  page.on('response', r => { if (r.status() >= 400 && !r.url().endsWith('/favicon.ico')) errors.push(r.status() + ' ' + r.url()); });
  await page.goto(url, { waitUntil: 'load' });
  await new Promise(r => setTimeout(r, 1500));
  for (let i = 0; i < Number(clicks); i++) await page.click('#go');
  await new Promise(r => setTimeout(r, 300));
  const out = {};
  for (const id of ids) out[id] = await page.$eval('#' + id, el => el.textContent).catch(() => null);
  out.errors = errors;
  console.log(JSON.stringify(out));
  await page.close(); b.disconnect();
})().catch(e => { console.error(e); process.exit(1); });
