# SheetLang playground

[Night Shift](https://sheetlang-night-shift.pages.dev/) opens on the playable tutorial. The sandbox is at `play.html`; old `/?example=…` links still work.

From the repository root, using the Rust interpreter:

```sh
wasm-pack build --target web --out-dir demo/pkg
pnpm --dir web install --frozen-lockfile
node web/build-render.mjs
uv run --no-project python -m http.server 5190 --bind 127.0.0.1 --directory demo
# Open http://127.0.0.1:5190/
node --test demo/grid.test.cjs demo/programs.test.mjs demo/puzzles/*.test.mjs
```

For the public Pages site, run `uv run tools/night_site.py` on macOS after the builds above. It stages `target/night-site/` with 1200×630 share images, static Open Graph and Twitter tags, and a Pages worker to select the right HTML for `?example=`, `?sheet=` and `?demo=` links. Add featured links to `cards` in `tools/night_site.py`. The original terminal lives in a separate Pages project.

`demo/pkg` is generated, not checked in. Without it the original JavaScript sandbox still runs. Use HTTP, not `file://`, for WASM and program loading.

## Render library

Start with the [HTML + CSS](http://127.0.0.1:5190/render/?demo=html), [shader](http://127.0.0.1:5190/render/?demo=shader) or [React](http://127.0.0.1:5190/render/?demo=react) demo. These are immediate worksheets importing only `render` and its `std` dependency. The editor shows B cells as unquoted strings so you can paste multiline source. Apply rebuilds the sheet. Moving A1 updates D1 without replacing its renderer, so React state and animations survive. E1 reads the underlying value.

In a live worksheet, use ordinary quoted strings and formulas:

```text
A1    42
B1    =fragment("<b>{{value}}</b>","b { color: coral }")
B2    =fragment("<i> Hz</i>","i { color: teal }")
C1    =present(A1,stitch(B1,B2))
D1    =shader(A1,"return vec4(uv,0.5+0.5*sin(time+value),1.0);")
E1    =react(A1,"return h('b',null,value);","b { color: gold }")
```

`html(value,markup,css)` binds `{{value}}` in text nodes and `var(--value)` in CSS. `shader` accepts a WebGL 2 fragment body with `uv`, `resolution`, `time` (seconds) and `value`. `react` accepts a JavaScript function body with `React`, `h` (`createElement`) and `value`, not JSX. The React bundle is built locally from `web` dependencies into `demo/pkg/react.js`. Custom renderers run in separate sandboxed frames, not the editor. Use trusted programs only; frame isolation does not limit CPU or GPU use.

## Live sheets

Follow **Live sheets** from the playground. The clock starts automatically; sound, mic and camera start off. The worksheet is the signal path. Select a cell to inspect its value and formula, or type a replacement while it runs. Each reference reads the previous beat. Saved edits and library imports are separate for each sheet; Undo, Rewind and reload restart from code, not captured media.

- [Dub reactor](http://127.0.0.1:5190/puzzles/?sheet=signal): compare **Input** with **Output**. Set C5 to 0 to cut the echo, then 80 for a long tail. Each beat carries 1,024 mono samples (about 21 ms at the synthetic source’s 48 kHz). The twelve-beat echo takes 256 ms. **Use mic** switches to the microphone clock. Use headphones before monitoring a live mic.
- [Light leaks](http://127.0.0.1:5190/puzzles/?sheet=light): change C3 to 255 to keep trails indefinitely. Select a picture and click **Full size** to freeze a copy at its original resolution. **Use camera** replaces the animated ribbons with camera frames.
- [Pinwheel](http://127.0.0.1:5190/puzzles/?sheet=kinetic): set C10 to 2 or 3, or edit the drawing function in A10. The 81 cells pass ordinary numbers to their neighbors, not drawings.

Device input needs localhost or HTTPS and browser permission. Pause silences playback but leaves capture active. Stop the mic or camera to return to synthetic input. Hiding the page releases devices and pauses the clock. Click **Run** to restart.

## Custom renderers in the worksheet

The playground’s **Editable worksheets** menu opens these sheets in the same grid as the audio and video examples. Click a cell to read or change its formula. Changes save locally; **Reset** restores the original sheet.

- [Control room](http://127.0.0.1:5190/puzzles/?sheet=studio): A1 draws two HTML/CSS fragments, B1 runs a React component and C1 runs a shader. Edit A3 to change the clock speed, or inspect the source in row 4. Select B1 and click again to hold the reading. D2 still adds the three underlying numbers.
- [Chroma loop](http://127.0.0.1:5190/puzzles/?sheet=ring): each row reads its left neighbor, with B reading K across the seam.
- [Polar lights](http://127.0.0.1:5190/puzzles/?sheet=globe): a band crossing the top or bottom returns on the opposite meridian. Try `:=30` in B4 to inject a pulse without replacing the formula.

In both folded sheets, `A1 = embed(B4:K13,B1)` draws a matrix of hues. Drag A1 to rotate or select it and click **Expand 3D**. Change B1 to `=sphere`, `=tube(180)` or `=(u,v) => torus(u,v+2*u)`. The shape maps angles from −180 to 180 degrees to integer `[x,y,z]` coordinates, with 1000 units per radius. A2 still sums the original matrix. Inspect or fork the `render` library to change the shapes themselves.

The same functions supply geometry for [Helix](http://127.0.0.1:5190/play.html?example=helix&view=3d) and [Polar bloom](http://127.0.0.1:5190/play.html?example=bloom&view=3d) in the playground. In **3D**, click **ƒ** beside the projection control to replace the embedding while the simulation runs. The topology menu controls neighbor rules independently of the drawing.

## Night Shift · eleven puzzles

Visit [the game](http://127.0.0.1:5190/puzzles/) or follow **Puzzles** from the playground. Rebuild WASM as above if upgrading from the original demo: the editor uses `Sheet.clear_cell` to remove state and behavior without disturbing other cells. Gold sockets and white workspace cells are editable. The editor handles A1 translation on fill, including `$` locks. Blue cells are readable, but player writes to them (including mixed-range pastes) are rejected atomically. The game accepts expressions, not terminal commands or effects.

Select and type a number to replace a cell, `=expression` to install a persistent rule or `:=number` to seed its current value. Try `=(x) => (y) => x+y` in A15, `=A15(7)` in B15 and `=B15(4)` in C15. Step three beats to see a function, a closure and its result. **Rewind** restarts with your edits, **Reset** restores the original puzzle, and clicking a recorded beat branches from that point. Undo history is per visit. To preserve closures, arrays and partial application, local saves replay the timed edits in WASM rather than parsing printed values. The versioned storage key leaves previous numeric-puzzle saves untouched.

`puzzles/missions.mjs` defines the protected circuits and independent expected output traces. Checks compare the actual WASM values on every scored beat; warm-up beats are unscored. `puzzles/book.test.mjs` contains spoilers: one playable solution per puzzle, evaluated by WASM.

## Two clocks, one interpreter

`mode temporal` is the default on ordinary tensors. All formulas read the previous beat together. `mode immediate` resolves the active tensor’s dependencies on each edit, memoizing a cell once per recalculation. Only the chosen branch of an `if` runs; cycles are errors, not feedback. Effects require temporal mode. The evaluator limits nested evaluation to 96 levels; it is not a sandbox. Imported sheets are immediate. A relative reference in a library lambda still reads at the caller’s position, using the caller’s clock.

## Library sheets and imports

The built-ins are immutable `src/*.sheet` programs. A names the function, B defines it, C computes an example and D documents it. `std` is the prelude. `matrix` and `render` import `std`; `dsp` and `image` import `matrix`; `audio` imports `dsp`. Names resolve to ordinary first-class values, not JS helpers. `render` attaches drawing instructions with `__paint`; references read the underlying value. Rebuild WASM after changing a built-in.

A terminal session (one engine has one shared import environment):

```text
import matrix
mode immediate
A1 = dot([2,3],[4,5])
fork matrix experiment
use experiment
B3 = (a,b) => sum(a)+sum(b)
use sheet
import experiment
import matrix
```

A1 starts at 23, stays there while editing the fork, changes to 14 on `import experiment`, then returns to 23. `use` selects a tensor; `import` changes which implementation provides its symbols. Inside a module its own functions are lexical; dependencies use the current imports.

[Ghost channel](http://127.0.0.1:5190/puzzles/#ghost) is a receiver with no editable signal path. Click an import or **ƒx Library**, follow underlined calls, **Duplicate** a module, edit B or C, and **Save** to recompute the copy. **Import** pins that revision in the current puzzle and rewinds, keeping worksheet edits. Undo restores the previous binding and beat. Other puzzles and earlier saves do not silently change. Copies are stored locally. Type two letters or Ctrl Space in a worksheet formula for suggestions; ↑/↓ cycle, Tab accepts, Escape dismisses. The effect function `tick` is excluded in puzzles.

## [Media lab](http://127.0.0.1:5190/media/)

Five editable patches use the same Rust interpreter and can select saved library copies in the import row. Try **Light organ** with Sound enabled: a feedback counter scans image rows and a pentatonic scale turns brightness into pitch. Switching to immediate mode reports the A3 cycle. Replace A3 with `=12` to listen to a single row.

The host submits a 32×24 luminance matrix and a 64-sample signed waveform together at 10 Hz. `camera()` and `mic()` read these ports. Inputs are synthetic until explicitly enabled. B1 returns a `display` descriptor (matrix, 3×3 weights, divisor, bias); WebGL 2 runs the convolution, with a clamped-edge CPU fallback. B2 returns `speaker(hz,gain)` for a smoothed sine oscillator with a maximum gain of 0.04. This is control-rate synthesis, not per-sample SheetLang audio processing. No microphone signal is routed directly to the speakers. Sound starts muted. Device access needs localhost or HTTPS, browser support and permission. **Stop all**, leaving the page or hiding the tab releases the devices. No captured data is uploaded or saved. Media patch edits are session-only.

## Rust/WASM examples

The `.sheet` files in `programs/` run line-by-line in the same interpreter as Studio. `core.js` submits `tick` (including automatic effects), reads `ui_cells` and sends edits as SheetLang commands. Neither simulation uses the sandbox's `evolve()` or undo stack. The fixed planar view shows the program's active tensor; helper coordinates can lie outside this window. **Source** edits the local program and restarts it. Keep its view dimensions and control addresses. Edits persist only until reload. Like the terminal, this executes your code locally without a time or memory limit; use trusted scripts.

- **Self-mending loom:** let it grow. Drag a rectangle to replace its formulas and values with zero. The cells above and to the left rewrite the missing formulas. If you remove the top-left seed there is no upstream printer for that cell; Reset restores it. **Mod** writes a single number to `#[0,35]`.
- **Time reversal:** the update on a pair of planes is `(A,B) → (F(A) XOR B,A)`. Its inverse is `(A,B) → (B,F(B) XOR A)`, regardless of whether F itself can be reversed. The program changes direction at 36 and the viewer pauses at 0. Click to flip a bit; switch planes to inspect the second field. There's no recording.

## JavaScript sandbox

The other examples use a small set of built-in rules, not the interpreter. All open on the plane by default. With WASM built, Torus and Sphere also support **3D**. Projection and topology are independent; **U** toggles projection without changing the rules. The last choice is remembered across compatible examples for this session.
