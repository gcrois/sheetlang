// Clipboard exchange uses tab-separated results for other apps, retaining the
// formula source and origin for pastes inside this worksheet session.
import { addr, cols, shift } from './book.mjs';

export function clipboard(grid, context) {
  let copy;
  // Firefox targets the document body for a focused, non-editable grid.
  document.oncopy = (e) => {
    if (document.activeElement !== grid) return;
    const {
      book,
      area: [x, y, r, b],
    } = context();
    const rows = [],
      source = [];
    for (let j = y; j <= b; j++) {
      const values = [],
        texts = [];
      for (let i = x; i <= r; i++) {
        const id = addr(i, j);
        values.push(book.state.values[id] ?? '');
        texts.push(book.raw(id));
      }
      rows.push(values.join('\t'));
      source.push(texts);
    }
    const text = rows.join('\n');
    copy = { text, source, x, y, values: rows.map((row) => row.split('\t')) };
    e.clipboardData.setData('text/plain', text);
    e.clipboardData.setData('application/x-night-shift', 'cells');
    e.preventDefault();
  };
  grid.addEventListener('keydown', (e) => {
    if (copy && (e.ctrlKey || e.metaKey) && e.shiftKey && e.key.toLowerCase() === 'v') {
      e.preventDefault();
      insert(copy.values, false);
    }
  });
  document.onpaste = (e) => {
    if (document.activeElement !== grid) return;
    e.preventDefault();
    const text = e.clipboardData.getData('text/plain').replace(/\r/g, '');
    const own = copy?.text === text && e.clipboardData.getData('application/x-night-shift');
    insert(
      own
        ? copy.source
        : text
            .replace(/\n$/, '')
            .split('\n')
            .map((row) => row.split('\t')),
      own,
    );
  };
  function insert(rows, own) {
    const {
      area: [x, y, r, b],
      paste,
      say,
      book,
    } = context();
    if (y + rows.length > book.rows || x + rows[0].length > cols.length)
      return say('Paste exceeds the worksheet.');
    const h = rows.length,
      w = rows[0].length;
    if (rows.some((a) => a.length !== w)) return say('Paste a rectangular range.');
    const tile = (b - y + 1) % h === 0 && (r - x + 1) % w === 0;
    const right = tile ? r : x + w - 1,
      bottom = tile ? b : y + h - 1;
    const entries = [];
    try {
      for (let j = y; j <= bottom; j++)
        for (let i = x; i <= right; i++) {
          const a = (j - y) % h,
            c = (i - x) % w;
          const value = shift(rows[a][c], i - (own ? copy.x : x) - c, j - (own ? copy.y : y) - a);
          entries.push([addr(i, j), value]);
        }
      paste(entries, [x, y], [right, bottom]);
    } catch (err) {
      say(err.message);
    }
  }
}
