import init, { Sheet } from './pkg/sheetlang.js';

const $ = id => document.getElementById(id);
const buttons = document.querySelectorAll('#choices button');
const wait = ms => new Promise(resolve => setTimeout(resolve, ms));

let ready;
async function test(patch) {
  buttons.forEach(button => {
    button.disabled = true;
    button.setAttribute('aria-pressed', button.textContent === patch);
  });
  document.body.classList.remove('open');
  $('message').textContent = 'Tuning the radio…';
  let sheet;
  try {
    ready ??= init();
    await ready;
    sheet = new Sheet();
    for (const cell of ['A1', 'B1', 'C1']) sheet.execute_command(`${cell} := 0`);
    sheet.set_formula('C1', 'B1');
    if (patch === '7') sheet.execute_command('B1 := 7');
    else sheet.set_formula('B1', patch.slice(1));

    const digits = [];
    for (const [beat, digit] of [7, 2, 9, 0, 0].entries()) {
      if (beat) sheet.tick();
      sheet.execute_command(`A1 := ${digit}`);
      $('beat').textContent = `Beat ${beat}`;
      for (const [id, cell] of [['radio', 'A1'], ['relay', 'B1'], ['lock', 'C1']]) {
        $(id).textContent = sheet.get_value(cell);
      }
      if (beat >= 2) digits.push($('lock').textContent);
      $('message').textContent = beat < 2 ? 'Waiting for the first digit…' : `Door heard: ${digits.join(' · ')}`;
      await wait(550);
    }
    const code = digits.join('');
    document.body.classList.toggle('open', code === '729');
    $('message').textContent = code === '729'
      ? '729 · Click! The cat is in. You just wrote your first SheetLang rule.'
      : code === '777' ? '777 · A number never changes. Try a rule that listens to the radio.'
        : '000 · The relay and door are listening to each other. Who’s listening to A1?';
  } catch (error) {
    ready = undefined;
    $('message').textContent = 'Couldn’t run the radio. Try again in a browser with WebAssembly enabled.';
    console.error(error);
  } finally {
    sheet?.free();
    buttons.forEach(button => button.disabled = false);
  }
}
for (const button of buttons) button.onclick = () => test(button.textContent);
