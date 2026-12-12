import { build } from 'esbuild';
import fs from 'node:fs';
import path from 'node:path';
import zlib from 'node:zlib';
import { fileURLToPath } from 'node:url';

const root = path.dirname(fileURLToPath(import.meta.url));
const repoRoot = path.resolve(root, '..');
const assetsDir = path.join(repoRoot, 'assets');
const katexFontSrc = path.join(root, 'node_modules', 'katex', 'dist', 'fonts');
const katexFontDest = path.join(assetsDir, 'fonts', 'katex');
const katexLicenseSrc = path.join(root, 'node_modules', 'katex', 'LICENSE');
const katexLicenseDest = path.join(assetsDir, 'fonts', 'KATEX-LICENSE.txt');
const mermaidDistSrc = path.join(root, 'node_modules', 'mermaid', 'dist', 'mermaid.min.js');
const mermaidGzDest = path.join(assetsDir, 'mermaid.js.gz');
const mermaidLicenseSrc = path.join(root, 'node_modules', 'mermaid', 'LICENSE');
const mermaidLicenseDest = path.join(assetsDir, 'MERMAID-LICENSE.txt');
const katexCssPath = path.join(root, 'node_modules', 'katex', 'dist', 'katex.min.css');
const editorCssPath = path.join(root, 'src', 'editor.css');

function requireAsset(filePath, label) {
  if (!fs.existsSync(filePath)) {
    throw new Error(`Missing required build asset (${label}): ${filePath}`);
  }
}

requireAsset(katexFontSrc, 'KaTeX fonts directory');
requireAsset(katexLicenseSrc, 'KaTeX LICENSE');
requireAsset(katexCssPath, 'KaTeX CSS');
requireAsset(mermaidDistSrc, 'Mermaid minified bundle');
requireAsset(mermaidLicenseSrc, 'Mermaid LICENSE');
requireAsset(editorCssPath, 'Editor stylesheet');

fs.mkdirSync(katexFontDest, { recursive: true });
fs.copyFileSync(katexLicenseSrc, katexLicenseDest);
const rawMermaid = fs.readFileSync(mermaidDistSrc);
const gzMermaid = zlib.gzipSync(rawMermaid, { level: 9 });
fs.writeFileSync(mermaidGzDest, gzMermaid);
fs.copyFileSync(mermaidLicenseSrc, mermaidLicenseDest);

// Copy only modern .woff2 KaTeX fonts (supported by every modern browser,
// keeping the embedded single-binary footprint compact).
for (const existing of fs.readdirSync(katexFontDest)) {
  if (existing.endsWith('.woff2')) {
    fs.unlinkSync(path.join(katexFontDest, existing));
  }
}
let fontCount = 0;
let fontBytes = 0;
for (const file of fs.readdirSync(katexFontSrc)) {
  if (!file.endsWith('.woff2')) continue;
  const src = path.join(katexFontSrc, file);
  const dst = path.join(katexFontDest, file);
  fs.copyFileSync(src, dst);
  fontCount += 1;
  fontBytes += fs.statSync(dst).size;
}
if (fontCount === 0) {
  throw new Error(`No .woff2 KaTeX fonts found in ${katexFontSrc}`);
}

// Bundle JS with esbuild into a single IIFE script loaded via <script defer>.
await build({
  entryPoints: [path.join(root, 'src', 'index.js')],
  outfile: path.join(assetsDir, 'editor.js'),
  bundle: true,
  minify: true,
  format: 'iife',
  target: ['es2020'],
  sourcemap: false,
  legalComments: 'none',
  define: {
    'process.env.NODE_ENV': '"production"',
  },
});

// Combine KaTeX CSS (rewritten to /assets/fonts/katex/*.woff2 only) with
// custom Live Preview editor styles and minify through esbuild.
let katexCss = fs.readFileSync(katexCssPath, 'utf8');
// Strip legacy .woff and .ttf fallback src entries so browsers never request missing assets.
katexCss = katexCss.replace(
  /src:url\(fonts\/([^)]+\.woff2)\) format\("woff2"\),url\(fonts\/[^)]+\.woff\) format\("woff"\),url\(fonts\/[^)]+\.ttf\) format\("truetype"\)/g,
  'src:url(/assets/fonts/katex/$1) format("woff2")'
);
// Fallback replacement in case KaTeX CSS uses slightly different formatting.
katexCss = katexCss.replace(/url\(fonts\//g, 'url(/assets/fonts/katex/');

const customCss = fs.readFileSync(editorCssPath, 'utf8');
const combinedCss = `${katexCss}\n${customCss}`;

const cssResult = await build({
  stdin: {
    contents: combinedCss,
    resolveDir: root,
    loader: 'css',
  },
  outfile: path.join(assetsDir, 'editor.css'),
  bundle: false,
  minify: true,
  write: true,
  legalComments: 'none',
});

if (cssResult.errors.length > 0) {
  throw new Error(`CSS build failed: ${cssResult.errors.map((e) => e.text).join('; ')}`);
}

const jsSize = fs.statSync(path.join(assetsDir, 'editor.js')).size;
const cssSize = fs.statSync(path.join(assetsDir, 'editor.css')).size;
console.log(
  `Built assets/editor.js (${(jsSize / 1024).toFixed(1)} KiB), ` +
    `assets/editor.css (${(cssSize / 1024).toFixed(1)} KiB), ` +
    `and ${fontCount} KaTeX woff2 fonts (${(fontBytes / 1024).toFixed(1)} KiB).`
);
