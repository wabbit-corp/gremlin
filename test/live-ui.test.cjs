// Optional browser integration test. Requires Playwright and Google Chrome.
// GREMLIN_BINARY may name a prebuilt executable; otherwise use cabal list-bin.
const {test} = require('node:test');
const assert = require('node:assert/strict');
const {execFile, execFileSync} = require('node:child_process');
const {promisify} = require('node:util');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const {chromium} = require('playwright');
const exec = promisify(execFile);
const binary = process.env.GREMLIN_BINARY || execFileSync('cabal', ['list-bin', 'exe:gremlin'], {encoding: 'utf8'}).trim();

test('live changes retain browser state and never reload the document', {timeout: 120000}, async () => {
  const fixture = fs.mkdtempSync(path.join(os.tmpdir(), 'gremlin-live-ui-'));
  const home = path.join(fixture, 'home');
  const repo = path.join(fixture, 'project-a');
  const other = path.join(fixture, 'project-b');
  fs.mkdirSync(home);
  const environment = {...process.env, HOME: home, GREMLIN_AGENT_ID: 'live-ui-test'};
  delete environment.GREMLIN_IDENTITY;
  delete environment.GREMLIN_REPO;
  delete environment.GREMLIN_SERVE_DAEMON;
  const run = async (directory, args, json = true) => {
    const {stdout} = await exec(binary, ['--repo', directory, ...(json ? ['--json'] : []), ...args],
      {env: environment, maxBuffer: 8 * 1024 * 1024});
    return json ? JSON.parse(stdout) : stdout;
  };
  let browser, context, started = false;
  try {
    for (const directory of [repo, other]) {
      fs.mkdirSync(directory);
      await exec('git', ['-C', directory, 'init', '-q']);
      await run(directory, ['init']);
    }
    for (let index = 0; index < 40; index++) {
      const directory = path.join(repo, 'docs', `folder-${String(index).padStart(2, '0')}`);
      fs.mkdirSync(directory, {recursive: true});
      fs.writeFileSync(path.join(directory, 'note.md'), '# A repository document\n');
    }
    const batchPath = path.join(fixture, 'issues.json');
    const issues = Array.from({length: 40}, (_, index) => ({
      name: `issue-${index}`, title: `Original issue ${index}`, tags: ['bug'],
      body: '# One focused concern\n\n' + 'This paragraph provides useful context.\n\n'.repeat(12)
    }));
    fs.writeFileSync(batchPath, JSON.stringify({version: 1, issues, relations: []}));
    const batch = await run(repo, ['issue', 'batch', batchPath]);
    const issue = batch.issues['issue-0'];
    const serve = await run(repo, ['serve', '--no-open'], false);
    started = true;
    const authentication = serve.match(/http:\/\/127\.0\.0\.1:\d+\/auth\?\S+/)[0];
    const origin = new URL(authentication).origin;
    browser = await chromium.launch({channel: 'chrome', headless: true});
    context = await browser.newContext({viewport: {width: 1200, height: 800}, reducedMotion: 'reduce'});
    await context.addInitScript(() => {
      window.testDocumentIdentity = crypto.randomUUID();
      window.testStreams = 0;
      window.testChanges = 0;
      const NativeEventSource = EventSource;
      window.EventSource = class extends NativeEventSource {
        constructor(...args) {
          super(...args);
          window.testStreams++;
          this.addEventListener('change', () => window.testChanges++);
        }
      };
    });
    const page = await context.newPage();
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    await page.goto(authentication);
    await page.waitForFunction(() => document.querySelector('script[data-revision]').dataset.repository);
    const repository = await page.locator('script[data-revision]').getAttribute('data-repository');
    await page.goto(`${origin}/?tag=bug&view=all&repo=${encodeURIComponent(repository)}`);
    await page.locator('.issue-card').first().waitFor();
    await page.locator('.theme-toggle').click();
    const initial = await page.evaluate(() => {
      document.querySelector('.sidebar').scrollTop = 200;
      window.scrollTo({top: 1000, behavior: 'instant'});
      window.testAnchor = [...document.querySelectorAll('.issue-card')]
        .find(node => node.getBoundingClientRect().bottom > 80);
      return {identity: testDocumentIdentity, y: scrollY, top: testAnchor.getBoundingClientRect().top,
        sidebar: document.querySelector('.sidebar').scrollTop, theme: document.documentElement.dataset.theme};
    });
    const created = await run(repo, ['issue', 'add', '--title', 'A new live issue', '--body', 'One focused problem.', '--tag', 'bug']);
    await page.getByRole('heading', {name: 'A new live issue', exact: true}).waitFor();
    const updated = await page.evaluate(() => ({identity: testDocumentIdentity,
      y: scrollY, top: testAnchor.getBoundingClientRect().top, sidebar: document.querySelector('.sidebar').scrollTop,
      theme: document.documentElement.dataset.theme, streams: testStreams}));
    assert.equal(updated.identity, initial.identity);
    assert.ok(Math.abs(updated.top - initial.top) < 2, JSON.stringify({initial, updated}));
    assert.equal(updated.sidebar, initial.sidebar);
    assert.equal(updated.theme, initial.theme);
    assert.equal(updated.streams, 1);
    assert.equal(new URL(page.url()).searchParams.get('tag'), 'bug');
    assert.equal(new URL(page.url()).searchParams.get('view'), 'all');
    await run(repo, ['issue', 'resolve', created.id]);
    await run(repo, ['issue', 'archive', created.id]);
    await page.waitForFunction(() => ![...document.querySelectorAll('.issue-card h3')].some(node => node.textContent === 'A new live issue'));
    assert.equal(await page.evaluate(() => testDocumentIdentity), initial.identity);

    // Typing in the filter narrows the listing in place and keeps the caret.
    await page.locator('.list-filter input[name=q]').fill('Original issue 1');
    await page.waitForFunction(() => new URL(location.href).searchParams.get('q') === 'Original issue 1' &&
      [...document.querySelectorAll('.issue-card h3')].every(node => node.textContent.startsWith('Original issue 1')));
    assert.equal(await page.evaluate(() => testDocumentIdentity), initial.identity);
    assert.equal(await page.evaluate(() => document.activeElement.name), 'q');
    assert.equal(new URL(page.url()).searchParams.get('tag'), 'bug');

    // Collapsed document folders survive live refreshes.
    await page.goto(`${origin}/docs?repo=${encodeURIComponent(repository)}`);
    const folderBefore = await page.evaluate(() => {
      window.testFolder = document.querySelector('.document-tree details details');
      testFolder.open = false;
      return {identity: testDocumentIdentity, revision: document.querySelector('script[data-revision]').dataset.revision};
    });
    await run(repo, ['issue', 'add', '--title', 'A change seen from the documents page', '--body', 'One focused problem.']);
    await page.waitForFunction(previous =>
      document.querySelector('script[data-revision]').dataset.revision !== previous, folderBefore.revision);
    const folderAfter = await page.evaluate(() => ({identity: testDocumentIdentity,
      connected: testFolder.isConnected, open: testFolder.open}));
    assert.equal(folderAfter.identity, folderBefore.identity);
    assert.equal(folderAfter.connected, true);
    assert.equal(folderAfter.open, false);

    await page.goto(`${origin}/issue/${issue}?repo=${encodeURIComponent(repository)}`);
    await page.locator('#comment-body').waitFor();
    const draft = 'An unfinished comment with several lines.\n'.repeat(15);
    await page.locator('#comment-body').fill(draft);
    await page.locator('.reject-disclosure summary').click();
    await page.locator('#reject-body').fill('An unfinished rejection explanation.');
    const draftState = await page.evaluate(() => {
      window.testTextarea = document.querySelector('#comment-body');
      testTextarea.style.height = '220px';
      testTextarea.focus();
      testTextarea.setSelectionRange(3, 9);
      testTextarea.scrollTop = 40;
      return {identity: testDocumentIdentity, action: document.querySelector('[data-live-key=comment-form] [name=action_id]').value};
    });
    await run(repo, ['issue', 'comment', issue, '--message', 'Another agent added context.']);
    await page.locator('.comment').filter({hasText: 'Another agent added context.'}).waitFor();
    const retained = await page.evaluate(() => ({identity: testDocumentIdentity, same: testTextarea === document.querySelector('#comment-body'),
      value: testTextarea.value, focused: document.activeElement === testTextarea, caret: [testTextarea.selectionStart, testTextarea.selectionEnd],
      height: testTextarea.style.height, scroll: testTextarea.scrollTop, streams: testStreams,
      action: document.querySelector('[data-live-key=comment-form] [name=action_id]').value}));
    assert.equal(retained.identity, draftState.identity);
    assert.equal(retained.same, true);
    assert.equal(retained.value, draft);
    assert.equal(retained.focused, true);
    assert.deepEqual(retained.caret, [3, 9]);
    assert.equal(retained.height, '220px');
    assert.equal(retained.scroll, 40);
    assert.equal(retained.action, draftState.action);
    assert.equal(retained.streams, 1);

    // A transient refresh failure retains the entire page and retries.
    let failed = false;
    await page.route('**/*', async route => {
      if (!failed && route.request().resourceType() === 'fetch') {
        failed = true;
        await route.fulfill({status: 503, body: 'temporary failure'});
      } else await route.continue();
    });
    await run(repo, ['issue', 'comment', issue, '--message', 'Recovered after a failed refresh.']);
    await page.locator('.comment').filter({hasText: 'Recovered after a failed refresh.'}).waitFor();
    assert.equal(failed, true);
    assert.equal(await page.locator('#comment-body').inputValue(), draft);
    await page.unroute('**/*');

    // A newer revision arriving during a slow request must not be lost when
    // its stale response finally completes; only one refresh runs at a time.
    let capture;
    const intercepted = new Promise(resolve => { capture = resolve; });
    let holding = false;
    await page.route('**/*', async route => {
      if (!holding && route.request().resourceType() === 'fetch') {
        holding = true;
        const response = await route.fetch();
        capture({route, response});
      } else await route.continue();
    });
    await run(repo, ['issue', 'comment', issue, '--message', 'First burst update.']);
    const held = await intercepted;
    const changes = await page.evaluate(() => testChanges);
    await run(repo, ['issue', 'comment', issue, '--message', 'Second burst update.']);
    await page.waitForFunction(previous => testChanges > previous, changes);
    await held.route.fulfill({response: held.response});
    await page.locator('.comment').filter({hasText: 'Second burst update.'}).waitFor();
    assert.equal(await page.locator('#comment-body').inputValue(), draft);
    assert.equal(await page.evaluate(() => testStreams), 1);
    await page.unroute('**/*');

    // Reconnect with missed updates: same document and same unfinished text.
    await context.setOffline(true);
    await run(repo, ['issue', 'comment', issue, '--message', 'A change while the browser was offline.']);
    await context.setOffline(false);
    await page.locator('.comment').filter({hasText: 'A change while the browser was offline.'}).waitFor({timeout: 15000});
    assert.equal(await page.evaluate(() => testDocumentIdentity), draftState.identity);
    assert.equal(await page.locator('#comment-body').inputValue(), draft);

    // A second tab changes the shared selection cookie, not this tab's repo.
    const otherServe = await run(other, ['serve', '--no-open'], false);
    const otherAuthentication = otherServe.match(/http:\/\/127\.0\.0\.1:\d+\/auth\?\S+/)[0];
    const second = await context.newPage();
    await second.goto(otherAuthentication);
    await run(repo, ['issue', 'comment', issue, '--message', 'Still looking at project A.']);
    await page.locator('.comment').filter({hasText: 'Still looking at project A.'}).waitFor();
    assert.equal(await page.locator('script[data-revision]').getAttribute('data-repository'), repository);
    assert.equal(await page.locator('#comment-body').inputValue(), draft);
    const forbidden = await context.request.post(`${origin}/issue/${issue}?repo=${encodeURIComponent(repository)}`,
      {headers: {Origin: 'https://untrusted.example'}});
    assert.equal(forbidden.status(), 403);
    assert.equal(await forbidden.text(), 'Invalid form origin.');
    await page.locator('#comment-body').fill('Submitted to project A, not project B.');
    assert.equal(new URL(await page.locator('[data-live-key=comment-form]').getAttribute('action'), origin).searchParams.get('repo'), repository);
    const [submitted] = await Promise.all([
      page.waitForResponse(response => response.request().method() === 'POST'),
      page.locator('[data-live-key=comment-form] button').click()
    ]);
    assert.equal(await submitted.request().headerValue('origin'), origin);
    assert.equal(submitted.status(), 303, submitted.status() === 303 ? undefined : await submitted.text());
    assert.equal(new URL(submitted.headers().location, origin).searchParams.get('repo'), repository);
    await page.locator('.comment').filter({hasText: 'Submitted to project A, not project B.'}).waitFor();
    const details = await run(repo, ['issue', 'show', issue]);
    assert.ok(details.comments.some(comment => comment.body === 'Submitted to project A, not project B.' && comment.actor === 'user'));

    // If another writer closes the issue, don't throw away a rejection draft.
    await page.locator('.reject-disclosure summary').click();
    await page.locator('#reject-body').fill('Keep this explanation even if the issue closes.');
    await run(repo, ['issue', 'edit', issue, '--status', 'cancelled']);
    await page.locator('.retained-draft').waitFor();
    assert.equal(await page.locator('#reject-body').inputValue(), 'Keep this explanation even if the issue closes.');
    assert.equal(await page.locator('.reject-form button').isDisabled(), true);
    assert.deepEqual(errors, []);
  } finally {
    await context?.close();
    await browser?.close();
    if (started) await run(repo, ['serve', '--stop'], false);
    fs.rmSync(fixture, {recursive: true, force: true});
  }
});
