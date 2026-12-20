/* Optional Web Audio cues for events that pass in the rehearsal. */
(() => {
  'use strict';

  const ferryVerbs = new Set(['cross-ferry', 'row-to-landing', 'row-to-quay', 'ride-to-quay']);
  let engine = null;

  async function enable() {
    const Audio = window.AudioContext || window.webkitAudioContext;
    if (!Audio) return false;
    try {
      if (!engine) {
        const context = new Audio();
        const output = context.createGain();
        output.gain.value = 0;
        output.connect(context.destination);
        engine = {context, output, ready: false, lastCue: new Map(), water: null};
      }
      const requested = engine;
      await requested.context.resume();
      if (engine !== requested || requested.context.state !== 'running') return false;
      requested.output.gain.setTargetAtTime(0.63, requested.context.currentTime, 0.012);
      requested.ready = true;
      return true;
    } catch {
      return false;
    }
  }

  function disable() {
    const previous = engine;
    engine = null;
    if (!previous) return;
    const {context, output} = previous;
    const close = () => context.close().catch(() => {});
    if (context.state === 'running') {
      output.gain.setTargetAtTime(0, context.currentTime, 0.006);
      window.setTimeout(close, 36);
    } else {
      close();
    }
  }

  function cueFor(event, project) {
    const resident = project?.residents?.find(resident => resident.id === event.who);
    const authored = resident?.rules?.find(rule => rule.id === event.rule);
    if (authored) {
      for (const effect of authored.effects || []) {
        if ((effect.set ?? effect.add ?? 0) <= 0) continue;
        if (effect.scope === 'say' && effect.key === 'bell') return bell;
        if (effect.scope === 'say' && effect.key === 'answer') return answer;
        if (effect.scope === 'world' && effect.key === 'lantern') return windowLight;
      }
    } else {
      if (event.verb === 'ring-bell') return bell;
      if (event.verb === 'answer-bell') return answer;
      if (event.verb === 'light-window' || event.verb === 'light-late') return windowLight;
    }
    if (ferryVerbs.has(event.verb) && event.from !== event.to) return ferry;
    return null;
  }

  function play(event, project) {
    const audio = engine;
    if (!audio?.ready || audio.context.state !== 'running' || event?.status !== 'ok') return false;
    const cue = cueFor(event, project);
    const now = audio.context.currentTime;
    if (!cue || now - (audio.lastCue.get(cue) ?? -Infinity) < 0.12) return false;
    audio.lastCue.set(cue, now);
    cue(audio, now + 0.008);
    return true;
  }

  function sound(audio, source, at, length, level, filter = null) {
    const volume = audio.context.createGain();
    const end = at + length;
    volume.gain.setValueAtTime(0, at);
    volume.gain.linearRampToValueAtTime(level, at + 0.015);
    volume.gain.exponentialRampToValueAtTime(0.0001, end - 0.012);
    volume.gain.linearRampToValueAtTime(0, end);
    if (filter) source.connect(filter).connect(volume);
    else source.connect(volume);
    volume.connect(audio.output);
    source.onended = () => {
      source.disconnect();
      filter?.disconnect();
      volume.disconnect();
    };
    source.start(at);
    source.stop(end);
  }

  function tone(audio, at, hz, length, level, finishHz = hz) {
    const source = audio.context.createOscillator();
    source.frequency.setValueAtTime(hz, at);
    source.frequency.exponentialRampToValueAtTime(finishHz, at + length);
    sound(audio, source, at, length, level);
  }

  function bell(audio, at) {
    tone(audio, at, 392, 0.88, 0.102);
    tone(audio, at, 787, 0.54, 0.041);
    tone(audio, at, 1061, 0.31, 0.021);
    tone(audio, at, 1592, 0.16, 0.010);
  }

  function answer(audio, at) {
    tone(audio, at, 294, 0.23, 0.073, 374);
    tone(audio, at, 588, 0.18, 0.014, 748);
    tone(audio, at + 0.15, 440, 0.28, 0.081, 354);
    tone(audio, at + 0.15, 880, 0.22, 0.015, 708);
  }

  function ferry(audio, at) {
    const {context} = audio;
    if (!audio.water) {
      audio.water = context.createBuffer(1, Math.ceil(context.sampleRate * 0.28), context.sampleRate);
      const values = audio.water.getChannelData(0);
      let seed = 45;
      for (let i = 0; i < values.length; i++) {
        seed = (Math.imul(1664525, seed) + 1013904223) >>> 0;
        values[i] = seed / 2147483648 - 1;
      }
    }
    for (const [delay, frequency, gain] of [[0, 418, 0.12], [0.23, 295, 0.065]]) {
      const source = context.createBufferSource();
      source.buffer = audio.water;
      const filter = context.createBiquadFilter();
      filter.type = 'bandpass';
      filter.frequency.value = frequency;
      filter.Q.value = 0.55;
      sound(audio, source, at + delay, 0.27, gain, filter);
    }
    tone(audio, at, 157, 0.17, 0.043, 112);
  }

  function windowLight(audio, at) {
    tone(audio, at, 523.25, 0.34, 0.066);
    tone(audio, at + 0.09, 659.25, 0.60, 0.064);
    tone(audio, at + 0.093, 1318.5, 0.23, 0.018);
  }

  window.ItonamiSound = Object.freeze({enable, disable, play});
})();
