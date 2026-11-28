// Optional regression: a large active queue must not hide the backlog.
const {test} = require('node:test');
const assert = require('node:assert/strict');
const {execFile, execFileSync} = require('node:child_process');
const {promisify} = require('node:util');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const {chromium} = require('playwright');
const exec = promisify(execFile);
const sourceBinary = process.env.GREMLIN_BINARY || execFileSync('cabal', ['list-bin', 'exe:gremlin'], {encoding: 'utf8'}).trim();

test('backlog and later pages remain reachable after the 300-issue cap', {timeout: 180000}, async () => {
  const fixture = fs.mkdtempSync(path.join(os.tmpdir(), 'gremlin-backlog-ui-'));
  const repo = path.join(fixture, 'repo'), home = path.join(fixture, 'home');
  const binary = path.join(fixture, 'gremlin');
  fs.copyFileSync(sourceBinary, binary);
  fs.chmodSync(binary, 0o755);
  fs.mkdirSync(repo); fs.mkdirSync(home);
  const env = {...process.env, HOME: home};
  for (const key of ['GREMLIN_REPO', 'GREMLIN_IDENTITY', 'GREMLIN_SERVE_DAEMON', 'GREMLIN_AGENT_ID']) delete env[key];
  const run = async (args, json = true) => {
    const result = await exec(binary, ['--repo', repo, ...(json ? ['--json'] : []), ...args], {env, maxBuffer: 8 * 1024 * 1024});
    return json ? JSON.parse(result.stdout) : result.stdout;
  };
  let browser, serving = false;
  try {
    await exec('git', ['-C', repo, 'init', '-q']);
    await run(['init']);
    const batchPath = path.join(fixture, 'issues.json');
    fs.writeFileSync(batchPath, JSON.stringify({version: 1, issues: Array.from({length: 302}, (_, index) =>
      ({name: `issue-${index}`, title: `Queue issue ${index}`, body: 'One focused concern.', tags: ['bug']})), relations: []}));
    const batch = await run(['issue', 'batch', batchPath]);
    // All but one issue rank ahead of backlog. Before the fix the final
    // backlog count linked to an absent #status-backlog element.
    const ready = Object.values(batch.issues).slice(0, 301);
    let cursor = 0;
    const edits = await Promise.allSettled(Array.from({length: 6}, async () => {
      while (cursor < ready.length) {
        const id = ready[cursor++];
        await run(['issue', 'edit', id, '--status', 'ready']);
      }
    }));
    for (const edit of edits) if (edit.status === 'rejected') throw edit.reason;
    const output = await run(['serve', '--no-open'], false);
    serving = true;
    browser = await chromium.launch({channel: 'chrome', headless: true});
    const page = await browser.newPage();
    await page.goto(output.match(/http:\/\/127\.0\.0\.1:\d+\/auth\?\S+/)[0]);
    await page.locator('.issue-card').first().waitFor();
    assert.equal(await page.locator('.issue-card').count(), 300);
    assert.equal(await page.locator('#status-backlog').count(), 0);
    await page.getByRole('navigation', {name: 'Issues by status'}).getByRole('link', {name: /Backlog/}).click();
    await page.getByRole('heading', {name: 'Backlog issues', exact: true}).waitFor();
    assert.equal(await page.locator('.issue-card').count(), 1);
    assert.equal(await page.locator('.issue-card .status').innerText(), 'Backlog');
    const sidebar = page.getByRole('navigation', {name: 'Views'});
    assert.equal(await sidebar.getByRole('link', {name: /Backlog/}).getAttribute('aria-current'), 'page');
    await sidebar.getByRole('link', {name: /Open work/}).click();
    await page.getByRole('navigation', {name: 'Issue pages'}).getByRole('link', {name: 'Next →'}).click();
    await page.locator('#status-backlog').waitFor();
    assert.equal(await page.locator('.issue-card').count(), 2);
    assert.match(await page.locator('.result-summary').first().innerText(), /301–302 of 302/);
    // Filtering a specific state preserves text/tag filters and resets pages.
    await sidebar.getByRole('link', {name: /Backlog/}).click();
    await page.locator('#list-filter-q').fill('no such issue');
    await page.getByRole('heading', {name: 'No matching issues', exact: true}).waitFor();
    assert.equal(await page.locator('.issue-card').count(), 0);
  } finally {
    await browser?.close();
    if (serving) await run(['serve', '--stop'], false);
    fs.rmSync(fixture, {recursive: true, force: true});
  }
});
