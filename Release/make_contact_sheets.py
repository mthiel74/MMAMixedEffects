from pathlib import Path
import sys

from PIL import Image, ImageDraw


root = (Path(sys.argv[1]).resolve() if len(sys.argv) > 1 else
        Path(__file__).resolve().parent / "RenderedV12Final")
for folder in sorted(path for path in root.iterdir() if path.is_dir()):
    pages = sorted(folder.glob("page-*.png"))
    if not pages:
        continue
    thumbs = []
    for index, path in enumerate(pages, 1):
        image = Image.open(path).convert("RGB")
        image.thumbnail((300, 425))
        tile = Image.new("RGB", (320, 465), "white")
        tile.paste(image, ((320 - image.width) // 2, 25))
        ImageDraw.Draw(tile).text((10, 5), f"{folder.name} — page {index}", fill="black")
        thumbs.append(tile)
    columns = min(4, len(thumbs))
    rows = (len(thumbs) + columns - 1) // columns
    sheet = Image.new("RGB", (columns * 320, rows * 465), (225, 225, 225))
    for index, tile in enumerate(thumbs):
        sheet.paste(tile, ((index % columns) * 320, (index // columns) * 465))
    sheet.save(root / f"{folder.name}-contact.png")
