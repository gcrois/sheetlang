import { phrase, rate, block } from './live.mjs';

function ribbons(ctx, t) {
  ctx.fillStyle = '#080e28';
  ctx.fillRect(0, 0, 960, 540);
  ctx.save();
  ctx.globalCompositeOperation = 'lighter';
  ctx.translate(480, 270);
  for (let i = 0; i < 42; i++) {
    const phase = t * 0.047 + i * 0.092;
    ctx.strokeStyle = `hsla(${i * 6 + t * 2 + 160},95%,58%,.68)`;
    ctx.lineWidth = 3;
    ctx.beginPath();
    ctx.ellipse(
      155 * Math.sin(phase),
      70 * Math.cos(phase * 2),
      245,
      68 + 45 * Math.sin(phase * 3),
      0.72 * Math.sin(phase + i * 0.03),
      0,
      Math.PI * 2,
    );
    ctx.stroke();
  }
  ctx.restore();
}
export function ports(kind, onBlock, run, stop) {
  const $ = (id) => document.getElementById(id),
    button = $('capture'),
    video = document.createElement('video'),
    canvas = document.createElement('canvas');
  const ctx = canvas.getContext('2d', { willReadFrequently: true }),
    audio = kind === 'signal';
  video.muted = true;
  video.playsInline = true;
  let device,
    output,
    monitor,
    scheduled = 0;
  const report = (text) => ($('deviceStatus').textContent = text);
  const label = audio ? 'mic' : 'camera';
  const listeners = document.querySelectorAll('[data-listen]');
  function mute() {
    output?.close().catch(() => {});
    output = null;
    scheduled = 0;
    monitor = null;
    for (const btn of listeners) btn.setAttribute('aria-pressed', 'false');
  }
  function release() {
    mute();
    const old = device;
    device = null;
    old?.stream?.getTracks().forEach((track) => track.stop());
    old?.context?.close().catch(() => {});
    video.pause();
    video.srcObject = null;
    for (const btn of listeners) btn.disabled = false;
    button.textContent = 'Use ' + label;
    button.setAttribute('aria-pressed', 'false');
    report('Synthetic input');
  }
  button.onclick = async () => {
    if (device) return release();
    mute();
    for (const btn of listeners) btn.disabled = true;
    const current = (device = {});
    button.textContent = 'Cancel';
    report('Requesting ' + label + '…');
    try {
      const stream = await navigator.mediaDevices.getUserMedia(
        audio
          ? {
              audio: {
                channelCount: 1,
                echoCancellation: false,
                noiseSuppression: false,
                autoGainControl: false,
              },
            }
          : { video: { width: { ideal: 3840 }, height: { ideal: 2160 }, resizeMode: 'none' } },
      );
      if (current !== device) {
        stream.getTracks().forEach((track) => track.stop());
        return;
      }
      current.stream = stream;
      const track = stream.getTracks()[0];
      track.onended = () => {
        if (current === device) release();
      };
      if (audio) {
        const context = (current.context = new AudioContext({ sampleRate: track.getSettings().sampleRate }));
        await context.resume();
        await context.audioWorklet.addModule(new URL('pcm.js', import.meta.url));
        if (current !== device) return;
        const capture = new AudioWorkletNode(context, 'capture', { processorOptions: { block } });
        capture.port.onmessage = ({ data }) => {
          if (current !== device) return;
          capture.port.postMessage(1);
          current.pcm = data;
          onBlock();
        };
        // The worklet writes no audio to its output. Only Listen can play a cell.
        current.source = context.createMediaStreamSource(stream);
        current.source.connect(capture).connect(context.destination);
      } else {
        video.srcObject = stream;
        await video.play();
      }
      if (current !== device) return;
      for (const btn of listeners) btn.disabled = false;
      button.textContent = 'Stop ' + label;
      button.setAttribute('aria-pressed', 'true');
      report(
        audio
          ? `Mic · ${current.context.sampleRate} Hz · mono`
          : `Camera · ${video.videoWidth} × ${video.videoHeight}`,
      );
    } catch (e) {
      if (current === device) {
        release();
        report(`${e.name} · using synthetic input`);
      }
    }
  };
  for (const btn of listeners)
    btn.onclick = async () => {
      const id = btn.dataset.listen,
        same = monitor === id;
      mute();
      if (same) return;
      let context;
      try {
        context = output = new AudioContext();
        await context.resume();
        if (context !== output) return;
        monitor = id;
        btn.setAttribute('aria-pressed', 'true');
        run();
      } catch (e) {
        if (context && context !== output) return;
        mute();
        report('Playback unavailable: ' + e.name);
      }
    };
  function shutdown() {
    stop();
    release();
  }
  addEventListener('pagehide', shutdown);
  document.addEventListener('visibilitychange', () => {
    if (document.hidden) shutdown();
  });
  release();
  return {
    mute,
    get externalClock() {
      return !!device?.pcm;
    },
    interval: audio ? (1000 * block) / rate : 0,
    feed(sheet, t) {
      if (audio) {
        if (device?.pcm) sheet.audio_block(device.pcm, device.context.sampleRate);
        else sheet.audio_block(phrase(t), rate);
      } else if (kind === 'light') {
        const camera = video.readyState >= 2 && video.srcObject && video.videoWidth && video.videoHeight;
        const w = camera ? video.videoWidth : 960,
          h = camera ? video.videoHeight : 540;
        if (canvas.width !== w || canvas.height !== h) {
          canvas.width = w;
          canvas.height = h;
        }
        if (camera) ctx.drawImage(video, 0, 0);
        else ribbons(ctx, t / 4);
        sheet.video_frame(w, new Uint8Array(ctx.getImageData(0, 0, w, h).data.buffer));
      }
    },
    listen(sheet) {
      if (!monitor) return;
      const pcm = sheet.cell_audio(monitor);
      if (!pcm) return;
      const hz = Number(sheet.get_value(monitor).match(/(\d+) Hz/)[1]);
      const now = output.currentTime;
      if (scheduled > now + 0.4) return;
      const source = output.createBufferSource(),
        gain = output.createGain();
      gain.gain.value = 0.08;
      source.connect(gain).connect(output.destination);
      // Firefox snapshots the buffer when assigned, before start().
      const buffer = output.createBuffer(1, pcm.length, hz);
      buffer.copyToChannel(pcm, 0);
      source.buffer = buffer;
      if (scheduled < now) scheduled = now + 0.12;
      source.start(scheduled);
      scheduled += pcm.length / hz;
    },
  };
}
