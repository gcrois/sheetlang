// Derive the lesson from the same history as the grid so it survives seeking, Undo and reload.
export function lesson(book) {
  const { mission, state, complete, won } = book;
  const { start, guide, starter } = mission;
  const { tick, edits, beats, values, formulas } = state;
  const rule = formulas[start];
  if (won) return { text: mission.success };
  if (edits.some(edit => edit.at > 0 && edit.entries.some(([id]) => id === start))) {
    return { text: 'That edit only affects future beats. Rewind keeps your work and tests it from the start.', cue: 'rewind' };
  }
  if (starter) {
    if (!book.raw(start)) return tick
      ? { text: 'Rewind to try a starter rule from beat zero.', cue: 'rewind' }
      : { text: guide, action: `Try ${starter}` };
    if (rule === starter) {
      if (!tick) return { text: mission.experiment, cue: 'run' };
      if (complete || beats.some(beat => beat.miss)) return { text: mission.discovery, action: `Edit ${start}` };
      return { text: mission.experiment };
    }
    if (beats.some(beat => beat.miss))
      return { text: 'Check the first red beat below. Compare the actual number with the target, then adjust your rule and Rewind.', action: `Edit ${start}` };
    return { text: tick ? 'Green means a match. Gray beats give the machine time to start.' : 'Press Run to test your rule from the beginning.', cue: !tick ? 'run' : undefined };
  }
  if (!rule) {
    if (book.raw(start)) return { text: 'A number stays put. Start with = to copy a different value every beat.', action: 'Replace with a rule' };
    if (!tick) return { text: guide, cue: 'step', action: 'Start a rule in D3' };
    return { text: 'The 2 fell through the gap at D3. Start a rule, click the box just left of D3, then press Enter. Rewind will bring the 2 back.', action: 'Start a rule in D3' };
  }
  if (!tick) return { text: 'Your rule is wired in. Step once: does D3 catch the 2 from C3?', cue: 'step' };
  if (beats.some(beat => beat.miss) || (tick === 1 && values.D3 !== '2'))
    return { text: 'The signal slipped. D3 needs the previous value on its left, not the value on its right. Edit the rule, then Rewind.', action: 'Edit D3' };
  return { text: tick === 1 ? 'Caught it! Press Run. Each green mark means the right number made it to G3.' : 'Run all 21 beats. After G3, the numbers wrap around to A3.', cue: 'run' };
}
