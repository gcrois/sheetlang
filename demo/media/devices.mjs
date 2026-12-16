// No device is opened by a formula. Each button owns its stream/context and
// invalidates any outstanding permission request when stopped.
export const width = 32,
  height = 24;
export function synthetic(t) {
  const luma = Uint8Array.from({ length: width * height }, (_, i) => {
    const x = (i % width) - 16,
      y = Math.floor(i / width) - 12;
    const a = Math.hypot(x + 7 * Math.cos(t), y + 5 * Math.sin(t));
    const b = Math.hypot(x - 7 * Math.cos(t), y - 5 * Math.sin(t));
    return Math.round(127 + 62 * Math.sin(a - t * 3) + 62 * Math.sin(b + t * 2));
  });
  const samples = Int32Array.from({ length: 64 }, (_, i) =>
    Math.round((55 + 43 * Math.sin(t * 2)) * Math.sin(i / 5 + t * 4)),
  );
  return { luma, samples };
}
export function devices(report) {
  const $ = (id) => document.getElementById(id);
  const video = document.createElement('video'),
    capture = document.createElement('canvas');
  video.muted = true;
  video.playsInline = true;
  capture.width = width;
  capture.height = height;
  const ctx = capture.getContext('2d', { willReadFrequently: true });
  const active = new Map();
  function stop(id) {
    const item = active.get(id);
    if (!item) return;
    active.delete(id);
    item.stream?.getTracks().forEach((t) => t.stop());
    item.context?.close().catch(() => {});
    if (id === 'camera') {
      video.pause();
      video.srcObject = null;
    }
    $(id).textContent = item.label;
    $(id).setAttribute('aria-pressed', 'false');
  }
  async function toggle(id) {
    if (active.has(id)) return stop(id);
    const item = { label: $(id).textContent };
    active.set(id, item);
    $(id).textContent = 'Cancel';
    report('');
    try {
      if (id !== 'camera') {
        const audio = (item.context = new AudioContext());
        await audio.resume();
        if (active.get(id) !== item) return;
        if (id === 'sound') {
          item.gain = audio.createGain();
          item.gain.gain.value = 0;
          item.osc = audio.createOscillator();
          item.osc.connect(item.gain).connect(audio.destination);
          item.osc.start();
        }
      }
      if (id !== 'sound') {
        if (!navigator.mediaDevices?.getUserMedia)
          throw Error('Capture unavailable. Use localhost or HTTPS.');
        const stream = await navigator.mediaDevices.getUserMedia({
          video: id === 'camera',
          audio: id === 'microphone',
        });
        if (active.get(id) !== item) {
          stream.getTracks().forEach((t) => t.stop());
          return;
        }
        item.stream = stream;
        stream.getTracks().forEach(
          (t) =>
            (t.onended = () => {
              if (active.get(id) === item) stop(id);
            }),
        );
        if (id === 'camera') {
          video.srcObject = stream;
          await video.play();
        } else {
          item.analyser = item.context.createAnalyser();
          item.analyser.fftSize = 128;
          item.context.createMediaStreamSource(stream).connect(item.analyser);
        }
      }
      if (active.get(id) !== item) return;
      $(id).textContent = id === 'sound' ? 'Mute' : id === 'camera' ? 'Stop camera' : 'Stop mic';
      $(id).setAttribute('aria-pressed', 'true');
    } catch (e) {
      if (active.get(id) !== item) return;
      stop(id);
      report(`${id}: ${e.message || e.name}. ${id === 'sound' ? 'Muted.' : 'Using synthetic input.'}`);
    }
  }
  for (const id of ['camera', 'microphone', 'sound']) $(id).onclick = () => toggle(id);
  const shutdown = () => [...active.keys()].forEach(stop);
  addEventListener('pagehide', shutdown);
  document.addEventListener('visibilitychange', () => {
    if (document.hidden) shutdown();
  });
  return {
    shutdown,
    read(t) {
      const frame = synthetic(t);
      if (active.get('camera')?.stream && video.readyState >= 2) {
        ctx.drawImage(video, 0, 0, width, height);
        const rgba = ctx.getImageData(0, 0, width, height).data;
        frame.luma = frame.luma.map(
          (_, i) => (rgba[4 * i] * 3 + rgba[4 * i + 1] * 6 + rgba[4 * i + 2]) / 10,
        );
      }
      const mic = active.get('microphone')?.analyser;
      if (mic) {
        const wave = new Float32Array(64);
        mic.getFloatTimeDomainData(wave);
        frame.samples = Int32Array.from(wave, (v) => Math.round(v * 127));
      }
      return frame;
    },
    play(hz, gain) {
      const audio = active.get('sound');
      if (!audio?.osc) return;
      const now = audio.context.currentTime;
      audio.osc.frequency.setTargetAtTime(Math.max(40, Math.min(hz, 1600)), now, 0.025);
      const volume = audio.gain.gain;
      volume.cancelScheduledValues(now);
      volume.setTargetAtTime(Math.max(0, Math.min(gain, 100)) * 0.0004, now, 0.018);
      volume.setTargetAtTime(0, now + 0.22, 0.05);
    },
  };
}
