"""Pixel-art share images. Artwork is drawn at 400 × 210, then scaled without smoothing."""
from colorsys import hsv_to_rgb
from math import atan2, comb, cos, hypot, pi, sin, sqrt
from pathlib import Path
from random import Random

from PIL import Image, ImageDraw, ImageFont

FONTS = Path('/System/Library/Fonts/Supplemental')
MINT, GOLD, WHITE, INK = '#83ffdc', '#ffc36b', '#fff5dc', '#100f2b'
# Five columns, seven bits per column, least significant bit at the top.
LETTERS = dict(zip('ABCDEFGHIJKLMNOPQRSTUVWXYZ-', [
    '7e1111117e', '7f49494936', '3e41414122', '7f4141221c', '7f49494941', '7f09090901',
    '3e41414979', '7f0808087f', '41417f4141', '204040403f', '7f08142241', '7f40404040',
    '7f020c027f', '7f0204087f', '3e4141413e', '7f09090906', '3e4151215e', '7f09192946',
    '2649494932', '01017f0101', '3f4040403f', '1f2040201f', '7f2018207f', '6314081463',
    '0304780403', '6151494543', '0808080808',
], strict=True))


def letters(d: ImageDraw.ImageDraw, text: str, y: int, size: float, color: str) -> None:
    for offset, fill in [(4, INK), (2, '#a34e81' if color == GOLD else '#7861bb'), (0, color)]:
        for i, ch in enumerate(text.upper()):
            for col, bits in enumerate(bytes.fromhex(LETTERS[ch])):
                for row in range(7):
                    if bits & 1 << row:
                        x = 24 + (6 * i + col) * size
                        top = y + row * size + offset
                        d.rectangle((round(x), round(top), round(x + size) - 1, round(top + size) - 1), fill)


def skyline(d: ImageDraw.ImageDraw) -> None:
    rng = Random(73)
    for y in range(210):
        t = (y / 210) ** 2
        d.line((0, y, 400, y), (16 + int(99*t), 16 + int(67*t), 49 + int(161*t)))
    for _ in range(160):
        x, y = rng.randrange(400), rng.randrange(170)
        if x < 231 and 12 < y < 164:
            continue
        d.point((x, y), rng.choice([WHITE, '#827fc4', '#9086e1']))
    for x, y in [(191, 25), (240, 64), (366, 83), (275, 18), (387, 121)]:
        d.line((x-2, y, x+2, y), MINT)
        d.line((x, y-3, x, y+3), MINT)
    for base, fill in [(173, '#413a87'), (187, '#262356'), (205, INK)]:
        x = -4
        while x < 400:
            top, w = base - rng.randrange(14), rng.randrange(9, 24)
            d.rectangle((x, top, x+w, 210), fill)
            if rng.random() > .6:
                d.rectangle((x+3, top-4, x+w-3, top), fill)
                d.line((x+5, top-10, x+5, top), fill)
            for dx in range(x+2, x+w-2, 5):
                for dy in range(top+3, 210, 6):
                    if rng.random() > .68:
                        d.rectangle((dx, dy, dx+1, dy+2), rng.choice(['#6250a4', '#7166ba', GOLD]))
            x += w + rng.randrange(1, 5)


CAT = [
    '  oo         oo        ',
    '  ooo       ooo        ',
    '  opoo     oopo        ',
    '  oppoororopppo        ',
    '  ooooororooooo        ',
    ' oooooororoooooo       ',
    ' ooooooooooooooo    cc ',
    ' roow#ooooow#oor   ccc ',
    ' ooo##oowoo##ooo   oo  ',
    ' roo##ww#ww##oor   rr  ',
    ' ooppww#w#wwppoo   oo  ',
    '  oowwwwwwwwwoo    oo  ',
    '   mmmmmmmmmmm     rr  ',
    '   oowwwgwwwoo     oo  ',
    '   oowwwwwwwoor    oo  ',
    '  roowwwwwwwooorr  rr  ',
    '  ooowwwwwwwooooo  oo  ',
    '  rooowwwwwoooorooooo  ',
    '  ooooowwwooooorooo    ',
    '  wwwworrrowwww        ',
]


def rooftop(d: ImageDraw.ImageDraw) -> None:
    d.ellipse((333, 17, 370, 54), WHITE)
    d.ellipse((343, 11, 374, 44), '#151538')
    for r in [8, 15, 22]:
        for start in [-40, 140]:
            d.arc((247-r, 46-r, 247+r, 46+r), start, start+80, MINT, 2)
    d.polygon([(247, 46), (230, 145), (264, 145)], '#736bb5')
    for y in range(75, 141, 14):
        w = (y-45)//7
        d.polygon([(247-w, y), (247+w, y), (247, y+11)], '#312a63')
    d.ellipse((244, 43, 250, 49), MINT)
    d.rectangle((220, 156, 400, 210), INK)
    for i, digit in enumerate('7?9'):
        x = 234 + i*48
        d.rectangle((x, 140, x+45, 179), '#3b2a30' if i == 1 else '#222456', GOLD if i == 1 else '#858ad7', 2)
        d.text((x+23, 158), digit, GOLD if i == 1 else MINT, ImageFont.truetype(FONTS/'Arial Black.ttf', 26), anchor='mm')
    d.rectangle((322, 176, 328, 182), GOLD)
    colors = dict(zip('orcpwm#g', [GOLD, '#e47946', WHITE, '#fd897f', '#fff0c5', MINT, INK, '#fff176'], strict=True))
    for j, row in enumerate(CAT):
        for i, ch in enumerate(row):
            if ch != ' ':
                x, y = 273+4*i, 60+4*j
                d.rectangle((x, y, x+3, y+3), colors[ch])


def hue(t: float) -> tuple[int, int, int]:
    r, g, b = hsv_to_rgb(t % 1, .65, 1)
    return round(255*r), round(255*g), round(255*b)


def display(d: ImageDraw.ImageDraw, art: str) -> None:
    if art == 'cat':
        rooftop(d)
        return
    for y in range(-72, 73, 4):
        for x in range(-72, 73, 4):
            r, a = hypot(x, y), atan2(y, x)
            i, j = x//4 + 18, y//4 + 18
            u, v = x+307, y+100
            if art == 'bloom':
                if r > 71:
                    continue
                h = sqrt(71**2-r*r)
                t = .68 + .19*sin(h/6 + 3*a + sin(y/9)) + .09*cos(x/12)
            elif art == 'helix':
                if not 31 < r < 72:
                    continue
                t = a*2/pi + r/33
            elif art == 'signal':
                if abs(y) > 9+49*abs(sin(x/12)*cos(x/26)):
                    continue
                t = .53 + abs(y)/110
            elif art == 'loom':
                if abs(x-10)+abs(y+1) < 27 or not comb(i+j, i) % 5:
                    continue
                t = .13 - .006*j
            elif art == 'echo':
                if not (-56 <= x < 56 and (-x+54)%56 < 52-abs(y)):
                    continue
                t = .43 + (x+72)/660
            elif art == 'kinetic':
                if i%4 or j%4:
                    continue
                angle = r/18+a
                d.line((u, v, u+11*cos(angle), v+11*sin(angle)), hue(angle/8), 3)
                continue
            else:
                t = .68 + .2*sin(.15*y + 1.6*sin(x/17+y/29) + cos(r/11))
                if art == 'shader' and t < .58:
                    continue
            d.rectangle((u, v, u+2, v+2), hue(t))


def poster(name: str, hook: str, art: str) -> Image.Image:
    image = Image.new('RGB', (400, 210))
    d = ImageDraw.Draw(image)
    skyline(d)
    display(d, art)
    lines = name.split()
    size = min(6.0, 194/(6*max(map(len, lines))-1))
    y = round(89 - (7*size*len(lines) + 10*(len(lines)-1))/2)
    for i, word in enumerate(lines):
        letters(d, word, y, size, GOLD if i else WHITE)
        y += round(7*size) + 10
    out = image.resize((1200, 630), Image.Resampling.NEAREST)
    high = ImageDraw.Draw(out)
    for x, y in [(0, 2), (1, 2), (1, 1), (2, 1), (2, 0), (1, 0), (0, 0)]:
        high.rectangle((72+x*14, 58+y*14, 83+x*14, 69+y*14), MINT)
    high.text((132, 48), 'SheetLang', MINT, ImageFont.truetype(FONTS/'Arial Bold.ttf', 47))
    high.text((72, 458), hook, WHITE, ImageFont.truetype(FONTS/'Arial Bold.ttf', 39), anchor='lm')
    return out
