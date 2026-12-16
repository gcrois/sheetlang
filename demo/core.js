'use strict';

// Only the two .sheet programs use this adapter. The browser sends terminal
// commands and reads the resulting view; no JS update rule or frame history.
let Sheet, program = null;
const programs = {
  loom: {w:32, h:32, speed:16, action:'Drag to cut a hole',
    info:'The Mod button writes to #[0,35] live. Try replacing west + north with west + 2 * north. Keep the helper addresses and the 32 × 32 view intact.'},
  echo: {w:52, h:30, speed:8, action:'Click to flip one bit',
    info:'Change the neighborhood counts in {1,2,5,7}. Both directions call this function. Keep the 52 × 30 × 2 tensor and clock cells.'},
};

async function loadPrograms() {
  const wasm = await import('./pkg/sheetlang.js');
  await wasm.default();
  Sheet = wasm.Sheet;
  await Promise.all(Object.entries(programs).map(async ([id, spec]) => {
    const response = await fetch(`programs/${id}.sheet`);
    if (!response.ok) throw Error(`Cannot load ${id}.sheet`);
    spec.original = spec.source = await response.text();
  }));
}

function command(sheet, line) {
  // execute_command, unlike Sheet.tick(), drains the automatic effects queue.
  function check(result) {
    if (result.type === 'batch') return result.results.forEach(check);
    if (result.type === 'error') throw Error(result.message);
    if (result.type !== 'output') throw Error('Expected an executable SheetLang statement.');
    if (result.text.startsWith('Error:')) throw Error(result.text);
  }
  check(sheet.execute_command(line));
}

function compileProgram(id, source) {
  const sheet = new Sheet();
  try {
    source.split('\n').forEach((line,i) => {
      if (!line.trim() || line.trimStart().startsWith('//')) return;
      try { command(sheet,line); }
      catch (e) { throw Error(`Line ${i+1}: ${e.message}`); }
    });
    const {w,h} = programs[id];
    const active = sheet.ui_snapshot().tensors.find(t => t.is_active);
    const shape = id === 'loom' ? [w,h] : [w,h,2];
    if (active.shape.join() !== shape.join()) throw Error(`Expected an active tensor of shape [${shape}]`);
    return {sheet, id, plane:0, cells:[]};
  } catch (e) {
    sheet.free();
    throw e;
  }
}

function useProgram(next) {
  program?.sheet.free();
  program = next;
  const active = !!program;
  document.body.classList.toggle('core', active);
  $('coreTools').hidden = $('source').hidden = !active;
  $('brushes').hidden = $('clear').hidden = $('undo').hidden = active;
  $('topology').disabled = $('dimensions').disabled = active;
  if (!active) return;
  $('action').textContent = programs[program.id].action;
  $('dial').title = program.id === 'echo' ? 'Switch tensor plane' : 'Change one cell: #[0,35] := 2, 3, 5 or 7';
  $('dial').textContent = 'Plane A ⇄';
  readProgram();
}

function shortValue(cell) {
  return cell.value?.startsWith('effect') ? 'effect' : (cell.value ?? '·');
}

function readProgram() {
  const {sheet,id} = program;
  program.cells = sheet.ui_cells(0,0,world.w,world.h);
  state = new Grid();
  formulas = new Grid();
  for (const {col,row,formula,value} of program.cells) {
    if (formula && formula !== '0') formulas.set(col,row,1);
    // Effects are first-class values. Show the writing front in amber.
    if (value?.startsWith('effect')) state.set(col,row,9);
    else if (Number(value) > 0) state.set(col,row,Number(value));
  }
  if (id === 'echo') {
    // The clock lives on plane A even while the user is inspecting B.
    const [time, direction] = program.plane === 0 ? sheet.ui_cells(53,0,1,2) :
      sheet.ui_active_state().filter(c => c.coord === '#[53,0,0]' || c.coord === '#[53,1,0]');
    program.status = `Clock ${time?.value} ${direction?.value === '1' ? '← reverse' : '→ forward'}`;
    if (tick && time?.value === '0') play(false);
  } else {
    program.mod = Number(sheet.get_value('A36'));
    $('dial').textContent = `Mod ${program.mod} ⇄`;
    program.status = `${formulas.size.toLocaleString()} / 1,024 printers`;
  }
}

function tickProgram() {
  try {
    command(program.sheet,'tick');
    tick++;
    readProgram();
  } catch (e) {
    play(false);
    program.status = e.message;
  }
  render();
}

function editProgram(start,end) {
  const {id,sheet,plane} = program;
  if (id === 'loom') {
    const span = (a,b) => `${Math.min(a,b)}:${Math.max(a,b)}`;
    const region = `#[${span(start.x,end.x)},${span(start.y,end.y)}]`;
    command(sheet,`${region} = 0`);
    command(sheet,`${region} := 0`);
  } else {
    const {x,y} = end;
    const value = program.cells[y*world.w+x].value;
    command(sheet,`#[${x},${y},${plane}] := ${value === '1' ? 0 : 1}`);
  }
  readProgram();
}

$('dial').onclick = () => {
  if (program.id === 'loom') {
    const next = {2:3, 3:5, 5:7, 7:2}[program.mod] ?? 2;
    command(program.sheet,`#[0,35] := ${next}`);
  } else {
    program.plane = 1-program.plane;
    command(program.sheet,`view axes [0,1] offset [0,0,${program.plane}]`);
    $('dial').textContent = program.plane ? 'Plane B ⇄' : 'Plane A ⇄';
  }
  readProgram();
  render();
};

let resumeProgram = false;
$('source').onclick = () => {
  resumeProgram = running;
  play(false);
  const spec = programs[program.id];
  $('filename').textContent = `${program.id}.sheet`;
  $('sourceInfo').textContent = spec.info;
  $('script').value = spec.source;
  $('scriptError').textContent = '';
  $('programDialog').showModal();
};
$('closeSource').onclick = () => $('programDialog').close();
$('programDialog').onclose = () => { if (resumeProgram) play(true); };
$('original').onclick = () => { $('script').value = programs[program.id].original; };
$('run').onclick = () => {
  const source = $('script').value;
  try {
    const next = compileProgram(program.id, source);
    programs[program.id].source = source;
    resumeProgram = false;
    $('programDialog').close();
    reset(next);
    home();
  } catch (e) { $('scriptError').textContent = e.message; }
};
