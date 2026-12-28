"""Germany '91 pictures for the site, wiki and dashboard.

The Iron Curtain look has no photographs of its own, so it borrows the
dashboard's aircraft art (bfweb/public/images/aircraft) and gives it the
look's cold, floodlit treatment: a duotone from night concrete to chalk,
lifted by a floodlight from above. Out come

- faceoff.jpg: an F-15C (NATO, flying right) meeting a MiG-29A (Pact, flying
  left) across the border, the hero picture;
- one card picture per aircraft in CARDS.

Usage: python scripts/germany91_art.py [--hero-only] <out dir> [<out dir> ...]
The site and wiki take everything, the dashboard only the hero:

  python scripts/germany91_art.py bfsite/public/media/germany91 bfwiki/public/media/germany91
  python scripts/germany91_art.py --hero-only bfweb/public/media/germany91

Needs Pillow. Rerun it after changing the art or the treatment.
"""

import sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFilter, ImageOps

ROOT = Path(__file__).resolve().parent.parent
ART = ROOT / 'bfweb' / 'public' / 'images' / 'aircraft'

# Night concrete -> steel -> floodlit chalk (shared/servers/themes.css, .srv-curtain).
SHADOW, MID, LIGHT = (16, 18, 20), (84, 90, 97), (238, 235, 226)

# Card name -> art file. NATO first, then the Pact, as on the page.
CARDS = {
    'f-15c': 'F-15C.jpg',
    'f-16c': 'F-16C_50.jpg',
    'a-10a': 'A-10A.jpg',
    'ah-64d': 'AH-64D_BLK_II.jpg',
    'mig-29a': 'MiG-29A.jpg',
    'su-27': 'Su-27.jpg',
    'su-25t': 'Su-25T.jpg',
    'mi-24p': 'Mi-24P.jpg',
}


def treat(im: Image.Image) -> Image.Image:
    """The Iron Curtain treatment: duotone, contrast, a floodlight from above."""
    g = ImageOps.autocontrast(im.convert('L'), cutoff=1)
    g = ImageOps.colorize(g, black=SHADOW, mid=MID, white=LIGHT, midpoint=110)
    w, h = g.size
    # Floodlight: brighter at the top centre, falling off to the edges.
    mask = Image.new('L', (w, h), 0)
    ImageDraw.Draw(mask).ellipse((-w * 0.1, -h * 0.9, w * 1.1, h * 0.9), fill=255)
    mask = mask.filter(ImageFilter.GaussianBlur(h / 5))
    dark = Image.blend(g, Image.new('RGB', (w, h), SHADOW), 0.45)
    return Image.composite(g, dark, mask)


def fit(path: Path, height: int) -> Image.Image:
    im = Image.open(path).convert('RGB')
    return im.resize((round(im.width * height / im.height), height), Image.LANCZOS)


def faceoff() -> Image.Image:
    """F-15C from the left, MiG-29A from the right, a border post between."""
    w, h, inset, post = 3000, 1000, 350, 40
    left, right = fit(ART / 'F-15C.jpg', h), fit(ART / 'MiG-29A.jpg', h)
    canvas = Image.new('RGB', (w, h), SHADOW)
    # Each jet sits off-centre in its art, so with the art pushed outwards
    # the noses stop short of the middle.
    canvas.paste(left.crop((inset, 0, inset + w // 2, h)), (0, 0))
    canvas.paste(right.crop((right.width - w // 2 - inset, 0, right.width - inset, h)), (w // 2, 0))
    canvas = treat(canvas)
    # The border post: black and yellow, the look's --post and --post-ink.
    d = ImageDraw.Draw(canvas)
    x0, x1 = (w - post) // 2, (w + post) // 2
    d.rectangle((x0, 0, x1, h), fill=(18, 18, 18))
    for y in range(-post, h, post * 2):
        d.polygon([(x0, y), (x1, y + post), (x1, y + post * 2), (x0, y + post)], fill=(232, 185, 35))
    return canvas


def main(args: list[str]) -> None:
    hero_only = '--hero-only' in args
    outs = [a for a in args if a != '--hero-only']
    if not outs:
        sys.exit(__doc__)
    pics = {'faceoff': faceoff()}
    if not hero_only:
        for name, src in CARDS.items():
            pics[name] = treat(fit(ART / src, 440))
    for out in map(Path, outs):
        out.mkdir(parents=True, exist_ok=True)
        for name, im in pics.items():
            im.save(out / f'{name}.jpg', quality=78, optimize=True, progressive=True)
        print(out, ', '.join(sorted(pics)))


if __name__ == '__main__':
    main(sys.argv[1:])
