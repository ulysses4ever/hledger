// Browser tests for --receipt-reader: a camera button in the add form sends a
// receipt's photo to be read, and fills in what the person has not. This spec
// starts its own hledger-web, with a fake reader: a script which keeps the
// request it got and prints the answer the test prepared, which can be another
// one for a request to be thorough.
const { test, expect } = require('@playwright/test');
const fs = require('fs');
const os = require('os');
const path = require('path');
const { startServer } = require('./server');
const { watchViolations, watchPageErrors, expectNoViolations } = require('./helpers');

let server, URL, tmpdir, reader;

const READING = {
  amount: '37.36', date: '2025-02-10', payee: 'Corner Market',
  category: 'expenses:food:groceries', account: 'liabilities:card', note: 'milk, eggs',
};
const PNG = Buffer.from('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==', 'base64');
const FAILED = 'The receipt could not be read.';
const DOWN = 'The receipt reader is not working right now.';
const TOOBIG = 'The file is too big (the limit is 2 MB).';
const BUSY = 'Too many receipts are being read. Try again in a moment.';

test.beforeAll(async () => {
  // starting the server can take longer than the 30s hook timeout, eg on a cold stack
  test.setTimeout(120000);
  tmpdir = fs.mkdtempSync(path.join(os.tmpdir(), 'hledger-web-receipt-'));
  reader = path.join(tmpdir, 'reader.sh');
  fs.writeFileSync(reader, `#!/bin/sh
cat > "$0.request"
a="$0"; if grep -q '"thorough":true' "$0.request"; then a="$0.thorough"; fi
cat "$a.response"; exit "$(cat "$a.exit" 2>/dev/null || echo 0)"
`);
  fs.chmodSync(reader, 0o755);
  // the fixture has one asset account and no currencies: a card, and two to pick from
  const journal = path.join(tmpdir, 'receipt.journal');
  fs.writeFileSync(journal, fs.readFileSync(path.join(__dirname, 'fixture.journal'), 'utf8') + [
    '', 'commodity $1000.00', 'commodity 1000.00 EUR',
    'account assets:cash', 'account liabilities:card  ; last4:4242', '',
  ].join('\n'));
  ({ child: server, url: URL } = await startServer(
    ['-f', journal, '--serve', '--host', '127.0.0.1', '--port', '0', '--all-time', '--allow', 'add', '--receipt-reader', reader]));
});

test.afterAll(() => {
  try { if (server) process.kill(server.pid); } catch (e) { /* already gone */ }
  try { fs.rmSync(tmpdir, { recursive: true, force: true }); } catch (e) { /* fine */ }
});

// In every test, no page error and no policy violation.
let errors, violations;
test.beforeEach(async ({ page }) => {
  violations = await watchViolations(page);
  errors = watchPageErrors(page);
});
test.afterEach(async ({ page }) => {
  await expectNoViolations(page, violations);
  expect(errors).toEqual([]);
});

function readerAnswers(reading, code = 0, kind = '') {
  fs.writeFileSync(reader + kind + '.response', typeof reading === 'string' ? reading : JSON.stringify(reading));
  fs.writeFileSync(reader + kind + '.exit', String(code));
}
const thoroughReaderAnswers = (reading, code) => readerAnswers(reading, code, '.thorough');
const readerRequest = () => JSON.parse(fs.readFileSync(reader + '.request', 'utf8'));

// The form's controls.
const form = page => {
  const at = sel => page.locator('#addform ' + sel);
  return {
    amount: at('input[name=amount]').first(), currency: at('.currency-select').first(),
    date: at('input[name=date]'), payee: at('input[name=description]'), note: at('input[name=note]'),
    category: at('.category-select'), subcategory: at('select[name=account][data-row="1"]'),
    account: at('select[name=account][data-row="2"]'),
    kind: k => at(`.kind-option[data-kind=${k}]`), message: at('#receipt-message'),
    button: page.locator('#receipt-button'), again: at('#receipt-again'),
  };
};
const expectTinted = control => expect(control).toHaveClass(/from-receipt/);
const expectUntinted = control => expect(control).not.toHaveClass(/from-receipt/);

async function openForm(page) {
  await page.goto(URL + '/journal');
  await page.locator('body').press('a');
  await expect(page.locator('#addmodal')).toBeVisible();
  return form(page);
}

const choosePhoto = page =>
  page.locator('#receipt-file').setInputFiles({ name: 'receipt.png', mimeType: 'image/png', buffer: PNG });

// Scan a receipt read like this, and wait for the answer to be dealt with.
async function scan(page, reading, code) {
  readerAnswers(reading, code);
  const answered = page.waitForResponse('**/receipt');
  await choosePhoto(page);
  await answered;
  await expect(page.locator('#receipt-button')).toBeEnabled();
}

// Have the photo read again, like this, and wait for that answer.
async function scanAgain(page, reading, code) {
  thoroughReaderAnswers(reading, code);
  const answered = page.waitForResponse('**/receipt');
  await page.locator('#receipt-again').click();
  await answered;
  await expect(page.locator('#receipt-button')).toBeEnabled();
}
const QUICK = { ...READING, quick: true };

const setCookies = (page, cookies) =>
  page.context().addCookies(Object.entries(cookies).map(([name, value]) => ({ name, value: encodeURIComponent(value), url: URL })));

test('a scan fills the form', async ({ page }) => {
  const f = await openForm(page);
  await expect(f.button).toHaveAccessibleName('Scan a receipt');
  await expect(page.locator('#receipt-file')).toBeHidden();
  await scan(page, READING);
  await expect(f.amount).toHaveValue('37.36');
  await expect(f.date).toHaveValue('2025-02-10');
  await expect(page.locator('#datepicked')).toHaveValue('2025-02-10');
  await expect(f.payee).toHaveValue('Corner Market');
  await expect(f.note).toHaveValue('milk, eggs');
  await expect(f.category).toHaveValue('expenses:food');
  await expect(f.subcategory).toHaveValue('expenses:food:groceries');
  await expect(f.account).toHaveValue('liabilities:card');
  // the reader named no currency: the amount is in the default one
  await expect(f.currency).toHaveValue('$');
  for (const c of [f.amount, f.currency, f.date, f.payee, f.note, f.category, f.subcategory, f.account]) await expectTinted(c);
  await expect(f.message).toBeHidden();
  // a tint goes when its field is touched
  await f.payee.press('End');
  await f.payee.pressSequentially('s');
  await expectUntinted(f.payee);
  await expectTinted(f.note);
  // a row added is copied from the last one, but nothing in it was read
  await page.locator('#addrow').click();
  await expectTinted(f.account);
  await expectUntinted(page.locator('#addform select[name=account]').nth(2));
  // the form opened again starts clean
  await page.locator('#addmodal .close').click();
  await page.locator('body').press('a');
  await expect(f.payee).toHaveValue('');
  await expect(page.locator('#addform .from-receipt')).toHaveCount(0);
});

test('the add page has the button too, and the form filled there can be saved', async ({ page }) => {
  await page.goto(URL + '/add');
  await scan(page, { ...READING, payee: 'Corner Shop Saved' });
  await expect(form(page).payee).toHaveValue('Corner Shop Saved');
  await page.locator('#addform button[type=submit]').click();
  await page.goto(URL + '/journal');
  await expect(page.locator('#main-content')).toContainText('Corner Shop Saved');
});

test('what was typed is kept', async ({ page }) => {
  const f = await openForm(page);
  await f.amount.fill('5');
  await f.account.selectOption('assets:cash');
  await scan(page, { ...READING, currency: 'EUR' });
  await expect(f.payee).toHaveValue('Corner Market');
  await expect(f.amount).toHaveValue('5');
  await expect(f.currency).toHaveValue('$');   // what was typed was in this one
  await expect(f.account).toHaveValue('assets:cash');
  for (const c of [f.amount, f.currency, f.account]) await expectUntinted(c);
  for (const c of [f.date, f.payee, f.note, f.category, f.subcategory]) await expectTinted(c);
});

test('what was typed while the photo was being read is kept, and the button is busy meanwhile', async ({ page }) => {
  const f = await openForm(page);
  let answer;
  const held = new Promise(resolve => { answer = resolve; });
  await page.route('**/receipt', async route => { await held; await route.continue(); });
  readerAnswers(READING);
  await choosePhoto(page);
  await expect(f.button).toBeDisabled();
  await expect(f.button).toHaveClass(/busy/);
  await expect(f.button).toHaveAttribute('aria-busy', 'true');
  await f.note.fill('for the party');
  answer();
  await expect(f.payee).toHaveValue('Corner Market');
  await expect(f.note).toHaveValue('for the party');
  await expect(f.button).toBeEnabled();
  await expect(f.button).not.toHaveClass(/busy/);
  await expect(f.button).not.toHaveAttribute('aria-busy');
});

test('an answer that comes after the form was opened again is not for it', async ({ page }) => {
  const f = await openForm(page);
  let answer;
  const held = new Promise(resolve => { answer = resolve; });
  await page.route('**/receipt', async route => { await held; await route.continue(); });
  readerAnswers(READING);
  await choosePhoto(page);
  await expect(f.button).toBeDisabled();
  await page.locator('#addmodal .close').click();
  await page.locator('body').press('a');
  await expect(f.button).toBeEnabled();
  const answered = page.waitForResponse('**/receipt');
  answer();
  await (await answered).finished();
  await page.evaluate(() => new Promise(resolve => setTimeout(resolve)));   // (the page has dealt with it)
  await expect(f.payee).toHaveValue('');
  await expect(f.message).toBeHidden();
});

test('a payee, a date or a category picked is kept, as one typed is', async ({ page }) => {
  const f = await openForm(page);
  await f.payee.pressSequentially('luna');
  await page.locator('#addform .payee-matches li', { hasText: 'Cafe Luna' }).click();
  await expect(page.locator('#addform .payee-matches')).toBeHidden();
  await page.locator('#datepicked').evaluate(d => { d.value = '2025-02-15'; d.dispatchEvent(new Event('change', { bubbles: true })); });
  await f.category.selectOption('expenses:transport');
  await scan(page, READING);
  await expect(f.amount).toHaveValue('37.36');
  await expect(f.payee).toHaveValue('Cafe Luna');
  await expect(f.date).toHaveValue('2025-02-15');
  await expect(f.category).toHaveValue('expenses:transport');
  await expect(f.subcategory).toHaveValue('expenses:transport:transit');
  for (const c of [f.payee, f.date, f.category, f.subcategory]) await expectUntinted(c);
});

test('a category picked takes the subcategory read, if that is one of its own', async ({ page }) => {
  const f = await openForm(page);
  await f.category.selectOption('expenses:food');
  await scan(page, READING);
  await expect(f.category).toHaveValue('expenses:food');
  await expectUntinted(f.category);
  await expect(f.subcategory).toHaveValue('expenses:food:groceries');
  await expectTinted(f.subcategory);
});

test('a remembered category is cleared when the receipt gives none', async ({ page }) => {
  await setCookies(page, { addaccount1: 'expenses:food:dining', addaccount2: 'assets:cash' });
  const f = await openForm(page);
  await expect(f.category).toHaveValue('expenses:food');
  await scan(page, { amount: '37.36' });
  await expect(f.amount).toHaveValue('37.36');
  await expect(f.category).toHaveValue('');
  await expect(f.subcategory).toHaveValue('');
  // the remembered account stays
  await expect(f.account).toHaveValue('assets:cash');
  for (const c of [f.category, f.subcategory, f.account]) await expectUntinted(c);
});

test('a kind of entry the form opened with gives way to Expense; one picked stays', async ({ page }) => {
  await setCookies(page, { addkind: 'income' });
  const f = await openForm(page);
  await expect(f.kind('income')).toHaveAttribute('aria-pressed', 'true');
  await scan(page, READING);
  await expect(f.kind('expenses')).toHaveAttribute('aria-pressed', 'true');
  await expect(f.subcategory).toHaveValue('expenses:food:groceries');

  // picked: an income has no use for the category and the card
  await f.kind('income').click();
  await expectUntinted(f.category);
  await scan(page, { ...READING, amount: '8.00', payee: 'Corner Shop' });
  await expect(f.kind('income')).toHaveAttribute('aria-pressed', 'true');
  await expect(f.amount).toHaveValue('8.00');
  await expect(f.payee).toHaveValue('Corner Shop');
  await expect(f.category).toHaveValue('');
  await expect(f.account).toHaveValue('assets:bank:checking');

  // nor a transfer for the payee
  await page.locator('#addmodal .close').click();
  await page.locator('body').press('a');
  await f.kind('transfer').click();
  await scan(page, READING);
  await expect(f.kind('transfer')).toHaveAttribute('aria-pressed', 'true');
  await expect(f.amount).toHaveValue('37.36');
  await expect(f.date).toHaveValue('2025-02-10');
  await expect(f.note).toHaveValue('milk, eggs');
  await expect(f.payee).toHaveValue('');
  await expect(f.subcategory).toHaveValue('');
  await expect(f.account).toHaveValue('assets:bank:checking');
});

test('an account picked for a remembered kind of entry keeps that kind', async ({ page }) => {
  await setCookies(page, { addkind: 'transfer' });
  const f = await openForm(page);
  await f.subcategory.selectOption('assets:cash');
  await scan(page, READING);
  await expect(f.amount).toHaveValue('37.36');
  await expect(f.kind('transfer')).toHaveAttribute('aria-pressed', 'true');
  await expect(f.subcategory).toHaveValue('assets:cash');
});

test('an empty reading, and a failing reader, say so and leave the form as it was', async ({ page }) => {
  await setCookies(page, { addaccount1: 'expenses:food:dining' });
  const f = await openForm(page);
  await f.note.fill('for the party');
  const today = await f.date.inputValue();
  const expectUnchanged = async message => {
    await expect(f.message).toHaveText(message);
    await expect(f.message).toBeVisible();
    await expect(f.button).toBeEnabled();
    await expect(f.amount).toHaveValue('');
    await expect(f.date).toHaveValue(today);
    await expect(f.payee).toHaveValue('');
    await expect(f.note).toHaveValue('for the party');
    await expect(f.category).toHaveValue('expenses:food');
    await expect(page.locator('#addform .from-receipt')).toHaveCount(0);
  };
  await scan(page, { amount: '', date: '', payee: '' });
  await expectUnchanged(FAILED);
  await scan(page, READING, 1);
  await expectUnchanged(DOWN);
  // the message goes with the next attempt, and with the form opened again
  await scan(page, READING);
  await expect(f.message).toBeHidden();
  await expect(f.amount).toHaveValue('37.36');
  await scan(page, '{}');
  await expect(f.message).toBeVisible();
  await expect(f.amount).toHaveValue('37.36');
  await page.locator('#addmodal .close').click();
  await page.locator('body').press('a');
  await expect(f.message).toBeHidden();
});

test('each way a scan can fail says whether the photo is to blame', async ({ page }) => {
  const f = await openForm(page);
  // a 403 is tried again once, with a new token; the others are not
  for (const [status, message, times] of [[503, BUSY, 1], [400, FAILED, 1], [415, FAILED, 1], [500, DOWN, 1], [403, DOWN, 2], ['unreachable', DOWN, 1]]) {
    let posts = 0;
    await page.route('**/receipt', route => {
      posts++;
      return status === 'unreachable' ? route.abort() : route.fulfill({ status, json: { error: 'no' } });
    });
    await choosePhoto(page);
    await expect(f.message, String(status)).toHaveText(message);
    await expect(f.button).toBeEnabled();
    expect(posts, String(status)).toBe(times);
    await page.unroute('**/receipt');
  }
});

test('a page whose session has lapsed can still scan, and then save', async ({ page }) => {
  const f = await openForm(page);
  await page.context().clearCookies();
  await scan(page, { ...READING, payee: 'Corner Shop Lapsed' });
  await expect(f.payee).toHaveValue('Corner Shop Lapsed');
  await expect(f.message).toBeHidden();
  await page.locator('#addform button[type=submit]').click();
  await expect(page.locator('#message')).toContainText('Transaction added.');
  await expect(page.locator('#main-content')).toContainText('Corner Shop Lapsed');
});

test('a photo that does not get through is given up on after a minute', async ({ page }) => {
  await page.clock.install();
  const f = await openForm(page);
  await page.route('**/receipt', () => {});   // (no answer, ever)
  const sent = page.waitForRequest('**/receipt');
  await choosePhoto(page);
  await sent;
  await page.clock.fastForward(50000);
  await expect(f.button).toBeDisabled();
  await page.clock.fastForward(11000);
  await expect(f.button).toBeEnabled();
  await expect(f.message).toHaveText(DOWN);
});

test('a second scan replaces the first', async ({ page }) => {
  const f = await openForm(page);
  await scan(page, { ...READING, currency: 'EUR' });
  await expect(f.amount).toHaveValue('37.36');
  await expect(f.currency).toHaveValue('EUR');
  await expectTinted(f.currency);
  await scan(page, { amount: '12.00', payee: 'Corner Shop', category: 'expenses:transport:transit' });
  await expect(f.amount).toHaveValue('12.00');
  await expect(f.payee).toHaveValue('Corner Shop');
  await expect(f.subcategory).toHaveValue('expenses:transport:transit');
  // nothing of the first receipt is left beside the second's figures
  await expect(f.currency).toHaveValue('$');
  await expect(f.note).toHaveValue('');
  await expect(f.account).toHaveValue('assets:bank:checking');
  for (const c of [f.note, f.account]) await expectUntinted(c);
});

test('a quick reading can be tried again, thoroughly, with the same photo', async ({ page }) => {
  const f = await openForm(page);
  await expect(f.again).toBeHidden();
  await scan(page, READING);
  await expect(f.amount).toHaveValue('37.36');
  await expect(f.again).toBeHidden();   // (not a quick one)
  await scan(page, QUICK);
  await expect(f.again).toBeVisible();
  await expect(f.again).toHaveText('Try again with AI');
  await expect(f.amount).toHaveValue('37.36');
  const first = readerRequest();
  expect(first).not.toHaveProperty('thorough');
  // what is typed between the two is kept; the rest of the first reading gives way
  await f.payee.fill('Corner Bakery');
  await scanAgain(page, { amount: '12.00', payee: 'Corner Shop', category: 'expenses:transport:transit' });
  const second = readerRequest();
  expect(second.thorough).toBe(true);
  expect(second.image).toBe(first.image);
  expect(second.media_type).toBe(first.media_type);
  await expect(f.amount).toHaveValue('12.00');
  await expectTinted(f.amount);
  await expect(f.subcategory).toHaveValue('expenses:transport:transit');
  await expect(f.note).toHaveValue('');
  await expect(f.payee).toHaveValue('Corner Bakery');
  await expectUntinted(f.payee);
  await expect(f.again).toBeHidden();
  await expect(f.message).toBeHidden();
  expect(await page.evaluate(() => receiptPhoto)).toBeNull();
});

test('a second reading that is quick too can be tried again as well', async ({ page }) => {
  const f = await openForm(page);
  await scan(page, QUICK);
  const first = readerRequest();
  await scanAgain(page, { ...QUICK, amount: '12.00' });
  await expect(f.amount).toHaveValue('12.00');
  await expect(f.again).toBeVisible();
  await scanAgain(page, { ...READING, amount: '13.00' });
  await expect(f.amount).toHaveValue('13.00');
  expect(readerRequest().image).toBe(first.image);
  await expect(f.again).toBeHidden();
});

test('a second reading that fails leaves the first, and can be tried again', async ({ page }) => {
  const f = await openForm(page);
  await scan(page, QUICK);
  for (const [reading, code, message] of [[READING, 1, DOWN], [{}, 0, FAILED]]) {
    await scanAgain(page, reading, code);
    await expect(f.message).toHaveText(message);
    await expect(f.amount).toHaveValue('37.36');
    await expect(f.payee).toHaveValue('Corner Market');
    await expectTinted(f.payee);
    await expect(f.again).toBeVisible();
    await expect(f.again).toBeEnabled();
  }
  // a session that has lapsed meanwhile does not matter
  await page.context().clearCookies();
  await scanAgain(page, { ...READING, payee: 'Corner Shop' });
  await expect(f.payee).toHaveValue('Corner Shop');
  expect(readerRequest().thorough).toBe(true);
  await expect(f.message).toBeHidden();
  await expect(f.again).toBeHidden();
});

test('the photo of a quick reading is dropped with another photo, and with the form', async ({ page }) => {
  const f = await openForm(page);
  const kept = () => page.evaluate(() => receiptPhoto !== null);
  await scan(page, QUICK);
  expect(await kept()).toBe(true);
  // another photo, from the moment it is chosen, and though it cannot be read
  let answer;
  const held = new Promise(resolve => { answer = resolve; });
  await page.route('**/receipt', async route => { await held; await route.continue(); });
  readerAnswers(READING, 1);
  await choosePhoto(page);
  await expect(f.button).toBeDisabled();
  await expect(f.again).toBeHidden();
  expect(await kept()).toBe(false);
  answer();
  await expect(f.message).toHaveText(DOWN);
  await expect(f.again).toBeHidden();
  await page.unroute('**/receipt');
  // the form closed
  await scan(page, QUICK);
  await expect(f.again).toBeVisible();
  await page.locator('#addmodal .close').click();
  await expect.poll(kept).toBe(false);
  await page.locator('body').press('a');
  await expect(f.amount).toBeVisible();
  await expect(f.again).toBeHidden();
});

test('a quick answer that comes when the form is closed leaves no photo behind', async ({ page }) => {
  const f = await openForm(page);
  let answer;
  const held = new Promise(resolve => { answer = resolve; });
  await page.route('**/receipt', async route => { await held; await route.continue(); });
  readerAnswers(QUICK);
  await choosePhoto(page);
  await expect(f.button).toBeDisabled();
  await page.locator('#addmodal .close').click();
  const answered = page.waitForResponse('**/receipt');
  answer();
  await (await answered).finished();
  await page.evaluate(() => new Promise(resolve => setTimeout(resolve)));   // (the page has dealt with it)
  expect(await page.evaluate(() => receiptPhoto)).toBeNull();
});

test('the second reading is busy as a scan is, and leaves the focus on a button', async ({ page }) => {
  const f = await openForm(page);
  await scan(page, QUICK);
  let answer;
  const held = new Promise(resolve => { answer = resolve; });
  await page.route('**/receipt', async route => { await held; await route.continue(); });
  thoroughReaderAnswers(READING);
  await f.again.focus();
  await f.again.press('Enter');
  for (const b of [f.button, f.again]) await expect(b).toBeDisabled();
  await expect(f.button).toHaveAttribute('aria-busy', 'true');
  answer();
  await expect(f.button).toBeEnabled();
  await expect(f.again).toBeHidden();
  await expect(f.button).toBeFocused();   // (the one pressed is gone)
});

test('an amount is not filled beside another currency picked', async ({ page }) => {
  const f = await openForm(page);
  await f.currency.selectOption('EUR');
  // named, or left to be the default one
  for (const [currency, payee] of [['$', 'Corner Market'], [undefined, 'Corner Shop'], ['', 'Corner Bakery']]) {
    await scan(page, { ...READING, currency, payee });
    await expect(f.payee).toHaveValue(payee);
    await expect(f.date).toHaveValue('2025-02-10');
    await expect(f.subcategory).toHaveValue('expenses:food:groceries');
    await expect(f.currency).toHaveValue('EUR');
    await expectUntinted(f.currency);
    await expect(f.amount).toHaveValue('');
  }
  await scan(page, { ...READING, currency: 'EUR' });
  await expect(f.amount).toHaveValue('37.36');
});

test('what was entered is kept when the form is shown again after a rejected Save', async ({ page }) => {
  const f = await openForm(page);
  await f.amount.fill('5');
  await f.date.fill('2025-02-20');
  await f.payee.fill('Corner Bakery');
  await f.account.selectOption('assets:cash');
  await page.locator('#addform button[type=submit]').click();   // (without a category)
  await expect(page).toHaveURL(/\/add/);
  await expect(page.locator('#addform .has-error').first()).toBeVisible();
  await scan(page, READING);
  await expect(f.note).toHaveValue('milk, eggs');
  await expect(f.subcategory).toHaveValue('expenses:food:groceries');
  await expect(f.amount).toHaveValue('5');
  await expect(f.date).toHaveValue('2025-02-20');
  await expect(f.payee).toHaveValue('Corner Bakery');
  await expect(f.account).toHaveValue('assets:cash');
  for (const c of [f.amount, f.date, f.payee, f.account]) await expectUntinted(c);
});

test('the button used from the keyboard has the focus again afterwards, unless it went elsewhere', async ({ page }) => {
  const f = await openForm(page);
  for (const elsewhere of [false, true]) {
    let answer;
    const held = new Promise(resolve => { answer = resolve; });
    await page.route('**/receipt', async route => { await held; await route.continue(); });
    readerAnswers(READING);
    await f.button.focus();
    await choosePhoto(page);
    await expect(f.button).toBeDisabled();
    if (elsewhere) await f.note.focus();
    answer();
    await expect(f.button).toBeEnabled();
    await expect(elsewhere ? f.note : f.button).toBeFocused();
    await page.unroute('**/receipt');
  }
});

test('the busy button keeps still for those who prefer less motion', async ({ page }) => {
  const f = await openForm(page);
  const animation = () => f.button.evaluate(b => {
    b.classList.add('busy');
    return getComputedStyle(b, '::after').animationName;
  });
  expect(await animation()).toBe('receipt-busy');
  await page.emulateMedia({ reducedMotion: 'reduce' });
  expect(await animation()).toBe('none');
});

// The width and height a JPEG's frame header gives.
function jpegSize(bytes) {
  expect(bytes.readUInt16BE(0)).toBe(0xffd8);
  for (let i = 2; i < bytes.length; i += 2 + bytes.readUInt16BE(i + 2)) {
    const marker = bytes[i + 1];
    if (marker >= 0xc0 && marker <= 0xc3) return [bytes.readUInt16BE(i + 7), bytes.readUInt16BE(i + 5)];
  }
  throw new Error('no frame header');
}

test('a large photo is sent as a JPEG no wider than 1600', async ({ page }) => {
  const f = await openForm(page);
  readerAnswers(READING);
  await page.evaluate(async () => {
    const canvas = document.createElement('canvas');
    canvas.width = 3000; canvas.height = 2000;
    const c = canvas.getContext('2d');
    c.fillStyle = '#fff'; c.fillRect(0, 0, 3000, 2000);
    c.fillStyle = '#000'; c.font = '200px sans-serif'; c.fillText('TOTAL 37.36', 300, 1000);
    const blob = await new Promise(resolve => canvas.toBlob(resolve, 'image/png'));
    const files = new DataTransfer();
    files.items.add(new File([blob], 'large.png', { type: 'image/png' }));
    const input = document.getElementById('receipt-file');
    input.files = files.files;
    input.dispatchEvent(new Event('change', { bubbles: true }));
  });
  await expect(f.amount).toHaveValue('37.36');
  const request = JSON.parse(fs.readFileSync(reader + '.request', 'utf8'));
  expect(request.media_type).toBe('image/jpeg');
  expect(jpegSize(Buffer.from(request.image, 'base64'))).toEqual([1600, 1067]);
});

test('a file the browser cannot decode is sent as it is', async ({ page }) => {
  const f = await openForm(page);
  readerAnswers(READING);
  await page.locator('#receipt-file').setInputFiles({ name: 'odd.webp', mimeType: 'image/webp', buffer: Buffer.from('not an image') });
  await expect(f.amount).toHaveValue('37.36');
  const request = JSON.parse(fs.readFileSync(reader + '.request', 'utf8'));
  expect(request.media_type).toBe('image/webp');
  expect(Buffer.from(request.image, 'base64').toString()).toBe('not an image');
});

test('a PDF can be picked, and is sent as it is, without an attempt to draw it', async ({ page }) => {
  const f = await openForm(page);
  await expect(page.locator('#receipt-file')).toHaveAttribute('accept', 'image/*,application/pdf');
  await page.evaluate(() => {
    const decode = window.createImageBitmap;
    window.decoded = 0;
    window.createImageBitmap = (...args) => { window.decoded++; return decode(...args); };
  });
  readerAnswers(QUICK);
  const pdf = Buffer.from('%PDF-1.4\n% an invented receipt\n\x00\xff\n%%EOF\n', 'latin1');
  await page.locator('#receipt-file').setInputFiles({ name: 'receipt.pdf', mimeType: 'application/pdf', buffer: pdf });
  await expect(f.amount).toHaveValue('37.36');
  const expectPdf = request => {
    expect(request.media_type).toBe('application/pdf');
    expect(Buffer.from(request.image, 'base64').equals(pdf)).toBe(true);
  };
  expectPdf(readerRequest());
  expect(await page.evaluate(() => window.decoded)).toBe(0);
  // and so it is when it is tried again
  await scanAgain(page, { ...READING, amount: '12.00' });
  await expect(f.amount).toHaveValue('12.00');
  expectPdf(readerRequest());
});

test('a PDF that the browser has no type for is read as one', async ({ page }) => {
  const f = await openForm(page);
  readerAnswers(READING);
  const pdf = '%PDF-1.4\n% an invented receipt\n%%EOF\n';
  const sent = await page.evaluate(pdf => {
    const files = new DataTransfer();
    files.items.add(new File([pdf], 'receipt', { type: '' }));
    const input = document.getElementById('receipt-file');
    input.files = files.files;
    const type = input.files[0].type;
    input.dispatchEvent(new Event('change', { bubbles: true }));
    return type;
  }, pdf);
  expect(sent).toBe('');
  await expect(f.amount).toHaveValue('37.36');
  const request = readerRequest();
  expect(request.media_type).toBe('application/pdf');
  expect(Buffer.from(request.image, 'base64').toString()).toBe(pdf);
});

test('a file too big to send, and not a photo to make smaller, is not sent, and the form says so', async ({ page }) => {
  const f = await openForm(page);
  readerAnswers(READING);
  let posts = 0;
  page.on('request', r => { if (r.url().endsWith('/receipt')) posts++; });
  for (const [name, mimeType] of [['big.pdf', 'application/pdf'], ['odd.webp', 'image/webp']]) {
    await page.locator('#receipt-file').setInputFiles({ name, mimeType, buffer: Buffer.alloc(1900000, 'x') });
    await expect(f.message, name).toHaveText(TOOBIG);
    await expect(f.button).toBeEnabled();
    // (the message goes before the next one)
    await page.evaluate(() => receiptMessage(''));
  }
  expect(posts).toBe(0);
  // a photo as big is made smaller, and sent
  await page.locator('#receipt-file').setInputFiles({ name: 'big.png', mimeType: 'image/png', buffer: Buffer.concat([PNG, Buffer.alloc(2500000)]) });
  await expect(f.amount).toHaveValue('37.36');
  await expect(f.message).toBeHidden();
  expect(posts).toBe(1);
});

test.describe('on a phone', () => {
  test.use({ viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true });

  test('the button is in the dialog\'s header and the keypad closes after a fill', async ({ page }) => {
    await page.goto(URL + '/journal');
    await page.locator('#tabbar .tab-add').tap();
    const f = form(page);
    const pad = page.locator('#addform .calc-pad');
    await expect(pad).toBeVisible();
    // in the header, left of the close button and clear of the title
    const box = l => l.boundingBox();
    const header = await box(page.locator('#addmodal .modal-header'));
    const b = await box(f.button), close = await box(page.locator('#addmodal .modal-header .close'));
    expect(b.y).toBeGreaterThanOrEqual(header.y);
    expect(b.y + b.height).toBeLessThanOrEqual(header.y + header.height);
    expect(b.x + b.width).toBeLessThanOrEqual(close.x);
    // it opens the browser's chooser, which on a phone offers the camera
    const chooser = page.waitForEvent('filechooser');
    await f.button.tap();
    await chooser;
    // the pad may be open again by the time the answer comes
    await f.amount.tap();
    await expect(pad).toBeVisible();
    await scan(page, READING);
    await expect(f.amount).toHaveValue('37.36');
    await expect(pad).toBeHidden();
    // an amount keyed on the pad is kept, as one typed is
    await f.amount.tap();
    for (const k of ['clear', '5']) await pad.locator(`.calc-key[data-key="${k}"]`).tap();
    await expectUntinted(f.amount);
    await scan(page, { ...READING, amount: '8.00', payee: 'Corner Shop' });
    await expect(f.payee).toHaveValue('Corner Shop');
    await expect(f.amount).toHaveValue('5');
  });

  test('the button to try again is a finger\'s target, and fits a small screen', async ({ page }) => {
    await page.setViewportSize({ width: 320, height: 640 });
    const f = await openForm(page);
    await scan(page, QUICK);
    // alone, and beside the sentence of a second reading that failed
    for (const failed of [false, true]) {
      if (failed) await scanAgain(page, READING, 1);
      await expect(f.message).toBeVisible({ visible: failed });
      const b = await f.again.boundingBox();
      expect(b.height).toBeGreaterThanOrEqual(38);
      expect(b.x).toBeGreaterThanOrEqual(0);
      expect(b.x + b.width).toBeLessThanOrEqual(320);
      expect(await page.locator('#addmodal').evaluate(d => d.scrollWidth - d.clientWidth)).toBe(0);
      expect(await page.evaluate(() => document.documentElement.scrollWidth)).toBeLessThanOrEqual(320);
    }
  });
});

test('no button without a reader, nor where no new entry is made', async ({ page, baseURL }) => {
  for (const url of [baseURL + '/journal', baseURL + '/add', URL + '/transaction/1', URL + '/recurring-new']) {
    const response = await page.goto(url);
    expect(response.status(), url).toBe(200);
    await expect(page.locator('#addform'), url).toHaveCount(1);
    for (const id of ['button', 'file', 'message', 'again']) await expect(page.locator('#receipt-' + id), url).toHaveCount(0);
  }
});
