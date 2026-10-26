// Loaded synchronously in <head> so a saved theme applies before the first
// paint. live.js owns the toggle button and persists later choices.
try {
  const stored = localStorage.getItem('gremlin-theme');
  if (stored === 'light' || stored === 'dark') document.documentElement.dataset.theme = stored;
} catch {} // Storage may be disabled in a private/locked-down browser.
