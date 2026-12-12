// End-to-end HTTP integration tests for Gremlin Web UI Markdown editor APIs,
// conflict detection (409), safe repository file writes, and embedded assets.
// Runs with Node's built-in fetch and test runner (no Playwright required).
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { execFile, execFileSync } = require('node:child_process');
const { promisify } = require('node:util');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');

const exec = promisify(execFile);
const binary =
  process.env.GREMLIN_BINARY ||
  execFileSync('cabal', ['list-bin', 'exe:gremlin'], { encoding: 'utf8' }).trim();

test('editor APIs, 409 conflicts, safe repo writes, doc creation, and assets', { timeout: 90000 }, async () => {
  const fixture = fs.mkdtempSync(path.join(os.tmpdir(), 'gremlin-editor-api-'));
  const home = path.join(fixture, 'home');
  const repo = path.join(fixture, 'project');
  const outsideFile = path.join(fixture, 'outside.md');
  fs.mkdirSync(home);
  fs.mkdirSync(repo);
  fs.writeFileSync(outsideFile, '# Secret outside repo\n');

  const env = { ...process.env, HOME: home, GREMLIN_AGENT_ID: 'editor-api-test' };
  delete env.GREMLIN_IDENTITY;
  delete env.GREMLIN_REPO;
  delete env.GREMLIN_SERVE_DAEMON;

  const run = async (args, json = true) => {
    const { stdout } = await exec(binary, ['--repo', repo, ...(json ? ['--json'] : []), ...args], {
      env,
      maxBuffer: 8 * 1024 * 1024,
    });
    return json ? JSON.parse(stdout) : stdout;
  };

  let started = false;
  try {
    await exec('git', ['-C', repo, 'init', '-q']);
    await run(['init']);

    // Seed a repo Markdown file, a symlink escape, a Gremlin doc, and an issue.
    fs.writeFileSync(
      path.join(repo, 'README.md'),
      '# Demo Readme\n\nInitial line.\n\n| A | B |\n| - | - |\n| 1 | 2 |\n'
    );
    fs.writeFileSync(path.join(repo, 'plain.txt'), 'not markdown\n');
    try {
      fs.symlinkSync(outsideFile, path.join(repo, 'escape.md'));
    } catch {
      // Symlinks may require elevated privileges on some platforms.
    }

    const xssDocFile = path.join(fixture, 'seed-doc.md');
    fs.writeFileSync(
      xssDocFile,
      '# Architecture\n\nMath: $E = mc^2$\n\n```html\n</script><script>alert(1)</script>\n```\n'
    );
    const createdDoc = await run([
      'doc',
      'add',
      'gremlin:/notes/arch.md',
      '--title',
      'Architecture',
      '--file',
      xssDocFile,
    ]);
    const createdIssue = await run([
      'issue',
      'add',
      '--title',
      'Editable issue',
      '--body',
      'Original issue body.\n',
    ]);

    const serveOut = await run(['serve', '--no-open'], false);
    started = true;
    const authUrl = serveOut.match(/http:\/\/127\.0\.0\.1:\d+\/auth\?\S+/)[0];
    const origin = new URL(authUrl).origin;

    // Authenticate and collect cookies.
    const authRes = await fetch(authUrl, { redirect: 'manual' });
    assert.equal(authRes.status, 303);
    const cookies = (authRes.headers.getSetCookie?.() || [authRes.headers.get('set-cookie')])
      .filter(Boolean)
      .map((c) => c.split(';')[0])
      .join('; ');
    assert.ok(cookies.includes('gremlin_token_'), 'Expected auth cookie');

    const get = (p) => fetch(`${origin}${p}`, { headers: { Cookie: cookies } });
    const postJson = (p, body, extraHeaders = {}) =>
      fetch(`${origin}${p}`, {
        method: 'POST',
        headers: {
          Cookie: cookies,
          Origin: origin,
          'Content-Type': 'application/json',
          Accept: 'application/json',
          ...extraHeaders,
        },
        body: JSON.stringify(body),
      });

    // 1. Embedded offline editor assets & CSP check.
    const jsRes = await get('/assets/editor.js');
    assert.equal(jsRes.status, 200);
    assert.match(jsRes.headers.get('content-type') || '', /javascript/);
    assert.ok((await jsRes.text()).length > 100000);

    const cssRes = await get('/assets/editor.css');
    assert.equal(cssRes.status, 200);
    assert.match(cssRes.headers.get('content-type') || '', /text\/css/);
    assert.match(cssRes.headers.get('content-security-policy') || '', /style-src 'self' 'unsafe-inline'/);

    const fontRes = await get('/assets/fonts/katex/KaTeX_Main-Regular.woff2');
    assert.equal(fontRes.status, 200);
    assert.match(fontRes.headers.get('content-type') || '', /font\/woff2/);

    const mmdRes = await get('/assets/mermaid.js');
    assert.equal(mmdRes.status, 200);
    assert.match(mmdRes.headers.get('content-type') || '', /javascript/);
    assert.ok((await mmdRes.text()).length > 1000000);

    const missingFont = await get('/assets/fonts/katex/does-not-exist.woff2');
    assert.equal(missingFont.status, 404);

    // 2. Document HTML page: bootstrap JSON escapes `</script>` cleanly and exposes csrf.
    const docPageRes = await get(`/doc/${createdDoc.id}`);
    assert.equal(docPageRes.status, 200);
    const docHtml = await docPageRes.text();
    const bootMatch = docHtml.match(
      /<script type='application\/json' class='editor-bootstrap'>([\s\S]*?)<\/script>/
    );
    assert.ok(bootMatch, 'Expected editor-bootstrap script tag on /doc/<id>');
    assert.ok(!bootMatch[1].includes('</script>'), 'Must escape </script> inside JSON bootstrap');
    const docBoot = JSON.parse(bootMatch[1]);
    assert.equal(docBoot.kind, 'doc');
    assert.ok(docBoot.content.includes('</script>'), 'Decoded JSON preserves literal </script>');
    const csrf = docBoot.csrf;
    const repoId = docBoot.repoId;
    assert.ok(csrf && repoId);

    // 3. GET & POST /api/doc/<id>: clean edit + stale revision 409 conflict + bad origin 403.
    const apiDoc1 = await (await get(`/api/doc/${createdDoc.id}?repo=${encodeURIComponent(repoId)}`)).json();
    assert.equal(apiDoc1.revision, docBoot.baseRevision);

    const badOrigin = await postJson(
      `/api/doc/${createdDoc.id}?repo=${encodeURIComponent(repoId)}`,
      { csrf, content: 'evil', base_revision: apiDoc1.revision },
      { Origin: 'https://evil.example' }
    );
    assert.equal(badOrigin.status, 403);

    const badCsrf = await postJson(`/api/doc/${createdDoc.id}?repo=${encodeURIComponent(repoId)}`, {
      csrf: 'wrong-token',
      content: 'evil',
      base_revision: apiDoc1.revision,
    });
    assert.equal(badCsrf.status, 403);

    const savedDoc = await postJson(`/api/doc/${createdDoc.id}?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      content: '# Architecture\n\nUpdated via web editor.\n',
      base_revision: apiDoc1.revision,
    });
    assert.equal(savedDoc.status, 200);
    const savedDocJson = await savedDoc.json();
    assert.equal(savedDocJson.ok, true);
    assert.notEqual(savedDocJson.revision, apiDoc1.revision);

    // Submitting with the stale revision returns 409 Conflict with latest content!
    const staleDoc = await postJson(`/api/doc/${createdDoc.id}?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      content: 'Conflicting write',
      base_revision: apiDoc1.revision,
    });
    assert.equal(staleDoc.status, 409);
    const staleDocJson = await staleDoc.json();
    assert.equal(staleDocJson.conflict, true);
    assert.equal(staleDocJson.current_revision, savedDocJson.revision);
    assert.equal(staleDocJson.current_content, '# Architecture\n\nUpdated via web editor.\n');

    // 4. Create a new Gremlin doc via GET /docs/new + POST /docs.
    const newDocPage = await get(`/docs/new?repo=${encodeURIComponent(repoId)}`);
    assert.equal(newDocPage.status, 200);
    const createRes = await fetch(`${origin}/docs?repo=${encodeURIComponent(repoId)}`, {
      method: 'POST',
      redirect: 'manual',
      headers: {
        Cookie: cookies,
        Origin: origin,
        'Content-Type': 'application/x-www-form-urlencoded',
      },
      body: new URLSearchParams({
        csrf,
        path: 'notes/design.md',
        title: 'Design Notes',
        tags: 'design, web',
        content: '# Design Notes\n\nCreated from browser.\n',
      }).toString(),
    });
    assert.equal(createRes.status, 303);
    assert.match(createRes.headers.get('location') || '', /^\/doc\/[0-9a-f]+/);

    // 5. GET & POST /api/file: atomic save, 409 conflict, and path/symlink guards!
    const fileRes = await get(`/api/file?path=README.md&repo=${encodeURIComponent(repoId)}`);
    assert.equal(fileRes.status, 200);
    const fileJson = await fileRes.json();
    assert.equal(fileJson.editable, true);
    assert.ok(fileJson.sha256);

    const saveFile = await postJson(`/api/file?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      path: 'README.md',
      content: '# Demo Readme\n\nEdited cleanly in Gremlin.\n',
      base_sha256: fileJson.sha256,
    });
    assert.equal(saveFile.status, 200);
    const saveFileJson = await saveFile.json();
    assert.equal(saveFileJson.ok, true);
    assert.equal(
      fs.readFileSync(path.join(repo, 'README.md'), 'utf8'),
      '# Demo Readme\n\nEdited cleanly in Gremlin.\n'
    );

    // Concurrent on-disk change triggers 409 Conflict with current disk content!
    const staleFile = await postJson(`/api/file?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      path: 'README.md',
      content: 'Stale overwrite attempt',
      base_sha256: fileJson.sha256,
    });
    assert.equal(staleFile.status, 409);
    const staleFileJson = await staleFile.json();
    assert.equal(staleFileJson.conflict, true);
    assert.equal(staleFileJson.current_sha256, saveFileJson.sha256);
    assert.equal(staleFileJson.current_content, '# Demo Readme\n\nEdited cleanly in Gremlin.\n');

    // Reject path traversal, non-Markdown, .git, and symlink escape!
    for (const badPath of ['../outside.md', 'plain.txt', '.git/HEAD', 'escape.md']) {
      const blocked = await postJson(`/api/file?repo=${encodeURIComponent(repoId)}`, {
        csrf,
        path: badPath,
        content: 'pwned',
        base_sha256: 'anything',
      });
      assert.ok(
        blocked.status === 400 || blocked.status === 403 || blocked.status === 404,
        `Expected rejection for ${badPath}, got ${blocked.status}`
      );
    }
    assert.equal(fs.readFileSync(outsideFile, 'utf8'), '# Secret outside repo\n');

    // 6. GET & POST /api/issue/<id>/body: clean save + 409 conflict!
    const issueApi1 = await (
      await get(`/api/issue/${createdIssue.id}?repo=${encodeURIComponent(repoId)}`)
    ).json();
    assert.equal(issueApi1.body, 'Original issue body.\n');

    const saveIssue = await postJson(
      `/api/issue/${createdIssue.id}/body?repo=${encodeURIComponent(repoId)}`,
      {
        csrf,
        title: issueApi1.title,
        body: 'Updated issue description with $x^2 + y^2 = z^2$.\n',
        base_revision: issueApi1.revision,
      }
    );
    assert.equal(saveIssue.status, 200);
    const saveIssueJson = await saveIssue.json();
    assert.equal(saveIssueJson.ok, true);

    const staleIssue = await postJson(
      `/api/issue/${createdIssue.id}/body?repo=${encodeURIComponent(repoId)}`,
      {
        csrf,
        title: issueApi1.title,
        body: 'Stale issue edit',
        base_revision: issueApi1.revision,
      }
    );
    assert.equal(staleIssue.status, 409);
    const staleIssueJson = await staleIssue.json();
    assert.equal(staleIssueJson.conflict, true);
    assert.equal(staleIssueJson.current_body, 'Updated issue description with $x^2 + y^2 = z^2$.\n');

    // 7. POST /api/issues (explicit save from draft issue drawer).
    const createdViaApi = await postJson(`/api/issues?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      title: 'Drafted from selection',
      body: 'Quoted paragraph.\n',
      status: 'backlog',
      tags: 'follow-up, ui',
    });
    assert.equal(createdViaApi.status, 200);
    const createdViaApiJson = await createdViaApi.json();
    assert.equal(createdViaApiJson.ok, true);
    assert.ok(createdViaApiJson.id && createdViaApiJson.short_id);

    // 8. Revision history endpoints for Gremlin docs, issues, and Git repo files!
    const docHistRes = await get(`/api/doc/${createdDoc.id}/history?repo=${encodeURIComponent(repoId)}`);
    assert.equal(docHistRes.status, 200);
    const docHist = await docHistRes.json();
    assert.equal(docHist.revisions.length, 2, 'Expected doc.add + doc.edit revisions');
    assert.equal(docHist.revisions[0].operation, 'doc.edit');
    assert.equal(docHist.revisions[1].operation, 'doc.add');

    const issueHistRes = await get(`/api/issue/${createdIssue.id}/history?repo=${encodeURIComponent(repoId)}`);
    assert.equal(issueHistRes.status, 200);
    const issueHist = await issueHistRes.json();
    assert.equal(issueHist.revisions.length, 2, 'Expected issue.add + issue.edit revisions');

    await exec('git', ['-C', repo, 'config', 'user.email', 'test@example.com']);
    await exec('git', ['-C', repo, 'config', 'user.name', 'Test User']);
    await exec('git', ['-C', repo, 'add', 'README.md']);
    await exec('git', ['-C', repo, 'commit', '-q', '-m', 'Add README']);

    const fileHistRes = await get(`/api/file/history?path=README.md&repo=${encodeURIComponent(repoId)}`);
    assert.equal(fileHistRes.status, 200);
    const fileHist = await fileHistRes.json();
    assert.equal(fileHist.revisions.length, 1);
    const revSha = fileHist.revisions[0].revision;
    const fileRevRes = await get(
      `/api/file/revision?path=README.md&sha=${encodeURIComponent(revSha)}&repo=${encodeURIComponent(repoId)}`
    );
    assert.equal(fileRevRes.status, 200);
    const fileRev = await fileRevRes.json();
    assert.equal(fileRev.content, '# Demo Readme\n\nEdited cleanly in Gremlin.\n');

    // 9. Image upload (magic bytes verified) & safe asset serving!
    // Valid 1x1 transparent PNG:
    const pngBase64 =
      'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNkYAAAAAYAAjCB0C8AAAAASUVORK5CYII=';
    const uploadRes = await postJson(`/api/file/upload-image?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      doc_path: 'README.md',
      filename: 'diagram.png',
      data_base64: `data:image/png;base64,${pngBase64}`,
    });
    assert.equal(uploadRes.status, 200);
    const uploadJson = await uploadRes.json();
    assert.equal(uploadJson.ok, true);
    assert.match(uploadJson.relative_path, /^assets\/images\/diagram-[0-9a-f]+\.png$/);

    const assetRes = await get(uploadJson.preview_url);
    assert.equal(assetRes.status, 200);
    assert.equal(assetRes.headers.get('content-type'), 'image/png');

    // Spoofed non-image bytes must be rejected with 422!
    const badImg = await postJson(`/api/file/upload-image?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      doc_path: 'README.md',
      filename: 'evil.png',
      data_base64: Buffer.from('<svg onload=alert(1)></svg>').toString('base64'),
    });
    assert.equal(badImg.status, 422);

    // Path traversal on asset serving must be rejected!
    const badAsset = await get(`/api/file/asset?path=../outside.md&repo=${encodeURIComponent(repoId)}`);
    assert.ok(badAsset.status === 400 || badAsset.status === 404);

    // 10. SSR callout rendering check (> [!WARNING] and > [!NOTE]-).
    const calloutDocFile = path.join(fixture, 'callouts.md');
    fs.writeFileSync(
      calloutDocFile,
      '> [!WARNING] Watch out\n> Important detail\n\n> [!NOTE]- Click to expand\n> Hidden body\n'
    );
    const calloutDoc = await run([
      'doc',
      'add',
      'gremlin:/notes/callouts.md',
      '--title',
      'Callouts',
      '--file',
      calloutDocFile,
    ]);
    const calloutHtml = await (await get(`/doc/${calloutDoc.id}?repo=${encodeURIComponent(repoId)}`)).text();
    assert.match(calloutHtml, /class='callout callout-warning'/);
    assert.match(calloutHtml, /<details class='callout callout-note'>/);

    // 11. Unlinked Mentions discovery + 1-click POST /api/unlinked/link.
    const unlinkedSrcFile = path.join(fixture, 'unlinked-src.md');
    fs.writeFileSync(
      unlinkedSrcFile,
      '# Follow-up Notes\n\nWe should revisit Architecture before shipping.\n'
    );
    const unlinkedSrcDoc = await run([
      'doc',
      'add',
      'gremlin:/notes/follow-up.md',
      '--title',
      'Follow-up Notes',
      '--file',
      unlinkedSrcFile,
    ]);
    const targetDocHtml = await (await get(`/doc/${createdDoc.id}?repo=${encodeURIComponent(repoId)}`)).text();
    const bootstrapMatch = targetDocHtml.match(
      /<script type='application\/json' class='editor-bootstrap'>([\s\S]*?)<\/script>/
    );
    assert.ok(bootstrapMatch, 'Expected editor-bootstrap script on doc page');
    const targetCfg = JSON.parse(bootstrapMatch[1]);
    const mention = (targetCfg.unlinkedMentions || []).find(
      (m) => m.sourceId === unlinkedSrcDoc.id && m.sourceKind === 'doc'
    );
    assert.ok(mention, 'Expected unlinked mention of Architecture from follow-up doc');
    assert.equal(mention.matchTerm, 'Architecture');

    const linkRes = await postJson(`/api/unlinked/link?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      source_kind: mention.sourceKind,
      source_id: mention.sourceId,
      match_term: mention.matchTerm,
      target_ref: mention.targetLinkRef,
    });
    assert.equal(linkRes.status, 200);
    const linkJson = await linkRes.json();
    assert.equal(linkJson.ok, true);

    const afterSrc = await (await get(`/api/doc/${unlinkedSrcDoc.id}?repo=${encodeURIComponent(repoId)}`)).json();
    assert.match(afterSrc.content, /\[Architecture\]\(gremlin:\/notes\/arch\.md\)/);

    // 12. Margin reviews are disabled by default (reviews.enabled = false), and work end-to-end when enabled!
    assert.equal(targetCfg.reviewsEnabled, false, 'Margin reviews must be disabled by default');
    const disabledRevRes = await get(
      `/api/reviews?target_kind=doc&target_id=${encodeURIComponent(createdDoc.id)}&repo=${encodeURIComponent(repoId)}`
    );
    assert.equal(disabledRevRes.status, 403);

    await run(['config', 'set', 'reviews.enabled', 'true'], false);

    const openRev = await postJson(`/api/reviews?repo=${encodeURIComponent(repoId)}`, {
      csrf,
      target_kind: 'doc',
      target_id: createdDoc.id,
      quote: 'Math: $E = mc^2$',
      prefix: '# Architecture\n\n',
      suffix: '\n\n```html',
      body: 'Please also explain units for $E$ and $m$.',
    });
    assert.equal(openRev.status, 200);
    const openRevJson = await openRev.json();
    assert.equal(openRevJson.ok, true);
    assert.ok(openRevJson.id);
    assert.equal(openRevJson.reviews.length, 1);

    // AI coding agent reads open margin reviews via CLI JSON
    const cliReviews = await run(['review', 'list', '--target', createdDoc.id]);
    assert.equal(cliReviews.length, 1);
    assert.equal(cliReviews[0].id, openRevJson.id);
    assert.equal(cliReviews[0].status, 'open');

    // Reply via Web API
    const replyRev = await postJson(
      `/api/reviews/${openRevJson.id}/reply?repo=${encodeURIComponent(repoId)}`,
      { csrf, body: 'Good catch — adding SI units now.' }
    );
    assert.equal(replyRev.status, 200);
    const replyRevJson = await replyRev.json();
    assert.equal(replyRevJson.reviews[0].replies.length, 1);

    // Agent resolves via CLI
    const resolvedCli = await run([
      'review',
      'resolve',
      openRevJson.short_id,
      '--note',
      'Clarified SI units in section 1',
    ]);
    assert.equal(resolvedCli.status, 'resolved');

    // Reopen via Web API
    const reopenRev = await postJson(
      `/api/reviews/${openRevJson.id}/reopen?repo=${encodeURIComponent(repoId)}`,
      { csrf }
    );
    assert.equal(reopenRev.status, 200);
    const reopenRevJson = await reopenRev.json();
    assert.equal(reopenRevJson.reviews[0].status, 'open');
  } finally {
    if (started) {
      await run(['serve', '--stop'], false).catch(() => {});
    }
    fs.rmSync(fixture, { recursive: true, force: true });
  }
});
