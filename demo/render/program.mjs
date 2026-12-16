const frames = new WeakMap();

// Keep the component, GPU program and CSS animations alive across value changes.
export function program(host, spec, text) {
  let cell = frames.get(host);
  if (cell && (!spec || cell.spec.some((part, i) => spec[i] !== part))) {
    cell.port.close();
    cell.frame.remove();
    frames.delete(host);
    cell = null;
  }
  if (!spec) return;
  if (!cell) {
    const frame = document.createElement('iframe');
    frame.sandbox = 'allow-scripts';
    frame.title = `${spec[0]} cell`;
    frame.src = new URL('./frame.html', import.meta.url).href;
    frame.referrerPolicy = 'no-referrer';
    const { port1, port2 } = new MessageChannel();
    frame.addEventListener(
      'load',
      () => {
        frame.contentWindow?.postMessage(spec, '*', [port2]);
      },
      { once: true },
    );
    host.append(frame);
    cell = { spec, frame, port: port1 };
    frames.set(host, cell);
  }
  if (cell.text === text) return;
  cell.text = text;
  let value = text;
  try {
    value = JSON.parse(text);
  } catch {
    /* Non-JSON SheetLang values use their display text. */
  }
  cell.port.postMessage(value);
}
