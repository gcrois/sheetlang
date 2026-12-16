# /// script
# requires-python = ">=3.12"
# dependencies = ["pillow>=11"]
# ///
"""Build the public playground and its link cards. Run with uv run tools/night_site.py."""

from dataclasses import dataclass
from html import escape
from pathlib import Path
import json
import re
from shutil import copyfile, rmtree
from urllib.parse import urlsplit, parse_qsl

from posters import poster

ROOT = Path(__file__).resolve().parents[1]
SOURCE = ROOT / 'demo'
OUT = ROOT / 'target/night-site'
BASE = 'https://sheetlang-night-shift.pages.dev'


@dataclass(frozen=True)
class Card:
    url: str
    name: str
    hook: str
    description: str
    art: str


cards = [
    Card('/', 'Night Shift', 'A spreadsheet puzzle game',
         'A cat is locked out on the roof. Fix the radio in 30 seconds, then take on eleven broken machines. No coding experience needed.', 'cat'),
    Card('/puzzles/', 'Night Shift', '11 machines to fix by sunrise',
         'Three signals go around a track. One keeps disappearing. Fix the broken relay in the first of eleven spreadsheet puzzles.', 'cat'),
    Card('/play', 'SheetLang Playground', 'Paint the rules. Press play.',
         'Draw on a living grid, fold it into a globe or watch a spreadsheet repair itself.', 'bloom'),
    Card('/play?example=loom', 'Self-mending Loom', 'Cut a hole. It grows back.',
         'Tear through the pattern and watch the cells write their missing neighbors back into existence.', 'loom'),
    Card('/play?example=echo', 'Time Reversal', 'No recording. No undo stack.',
         'Watch chaos run backward at beat 36. Flip one bit and see what happens to the past.', 'echo'),
    Card('/play?example=bloom&view=3d', 'Polar Bloom', 'Draw on a living planet.',
         'Spin a spherical grid and paint waves of color across its poles.', 'bloom'),
    Card('/play?example=helix&view=3d', 'Helix', 'A spreadsheet tied in a loop.',
         'Follow four ribbons of color around a twisted 3D grid. Draw on it while it runs.', 'helix'),
    Card('/puzzles/?sheet=signal', 'Dub Reactor', 'Turn a cell into an echo.',
         'Listen to a spreadsheet process sound in real time. Change one number to stretch the echo.', 'signal'),
    Card('/puzzles/?sheet=light', 'Light Leaks', 'Catch light in a spreadsheet.',
         'Paint with moving ribbons of light and change how long each frame lingers.', 'light'),
    Card('/puzzles/?sheet=studio', 'Control Room', 'Three views. One live clock.',
         'HTML, React and a shader running side by side inside an editable worksheet.', 'signal'),
    Card('/puzzles/?sheet=kinetic', 'Pinwheel', '81 cells in motion.',
         'Change a single number and watch a wave of spinning needles travel across the grid.', 'kinetic'),
    Card('/puzzles/?sheet=ring', 'Chroma Loop', 'Follow color around the seam.',
         'A live matrix wrapped around a 3D ring. Change its shape with a formula.', 'helix'),
    Card('/puzzles/?sheet=globe', 'Polar Lights', 'A sphere made of cells.',
         'Spin the sphere, inject a pulse and see it cross the poles.', 'bloom'),
    Card('/render/', 'Render Lab', 'A cell can draw anything.',
         'Experiment with HTML, shaders and React inside a working spreadsheet.', 'shader'),
    Card('/render/?demo=shader', 'Liquid Contours', 'One cell paints every pixel.',
         'Slide A1 to warp a field of waves, then edit the shader right in the sheet.', 'shader'),
    Card('/media/', 'Media Lab', 'What does a picture sound like?',
         'Five playable patches turn pixels into sound and light. Try the light organ with sound enabled.', 'signal'),
]


def page(card: Card) -> str:
    url = urlsplit(card.url)
    path = url.path.lstrip('/')
    source = SOURCE / (path + ('index.html' if url.path.endswith('/') else '.html'))
    title = card.name + ' · SheetLang'
    image = f'{BASE}/cards/{slug(card)}.png'
    alt = f'{card.name} — {card.hook}'
    tags = {
        'description': card.description, 'theme-color': '#191739',
        'og:type': 'website', 'og:site_name': 'SheetLang', 'og:url': BASE + card.url,
        'og:title': title, 'og:description': card.description, 'og:image': image,
        'og:image:type': 'image/png', 'og:image:width': '1200', 'og:image:height': '630', 'og:image:alt': alt,
        'twitter:card': 'summary_large_image', 'twitter:title': title, 'twitter:description': card.description,
        'twitter:image': image, 'twitter:image:alt': alt,
    }
    head = [f'<title>{escape(title)}</title>']
    for key, value in tags.items():
        attr = 'property' if key.startswith('og:') else 'name'
        head.append(f'<meta {attr}="{key}" content="{escape(value)}">')
    html = re.sub(r'\s*<meta name="description"[^>]+>', '', source.read_text())
    return re.sub(r'<title>.*?</title>', '\n  '.join(head), html, count=1)


def slug(card: Card) -> str:
    return card.name.lower().replace(' ', '-') if card.url != '/puzzles/' else 'puzzles'


def build() -> None:
    if OUT.exists():
        rmtree(OUT)
    for src in SOURCE.rglob('*'):
        if src.suffix not in {'.html', '.css', '.js', '.mjs', '.wasm', '.sheet'} or '.test.' in src.name:
            continue
        dest = OUT / src.relative_to(SOURCE)
        dest.parent.mkdir(parents=True, exist_ok=True)
        copyfile(src, dest)
    (OUT / 'cards').mkdir()
    routes: dict[str, dict[str, str]] = {}
    for card in cards:
        poster(card.name, card.hook, card.art).save(OUT / f'cards/{slug(card)}.png', optimize=True)
        url = urlsplit(card.url)
        if url.query:
            key, value = parse_qsl(url.query)[0]
            dest = OUT / 'previews' / slug(card) / 'index.html'
            routes.setdefault(url.path, {})[f'{key}={value}'] = f'/previews/{slug(card)}/'
        else:
            dest = OUT / (url.path.lstrip('/') + ('index.html' if url.path.endswith('/') else '.html'))
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_text(page(card))
    # Pages otherwise ignores the query when choosing static HTML. Keep the browser URL
    # intact so asset paths and the demo's own controls work exactly as before.
    worker = Path(__file__).with_name('previews.js').read_text()
    (OUT / '_worker.js').write_text(f'const routes = {json.dumps(routes)};\n' + worker)
    (OUT / '_routes.json').write_text(json.dumps({'version': 1, 'include': list(routes), 'exclude': []}))


if __name__ == '__main__':
    build()
