# Called by scripts/build_assets.R --pictures. Draws the pictures with Microsoft Edge. Pictures of the
# app are the unchanged files of portfolio/screenshots.
import csv
import hashlib
import shutil
import sys
from pathlib import Path

from playwright.sync_api import sync_playwright

ROOT = Path(__file__).resolve().parent.parent
DRAFTS = Path(sys.argv[1])
OUT = ROOT / "portfolio" / "images"
# Name, draft, width, height, scale, picture of the app in it.
PICTURES = [
    ("thumbnail", "thumbnail.html", 1600, 900, 1, "overview.png"),
    ("social", "social.html", 1200, 630, 1, "overview.png"),
    ("methodology", "methodology.svg", 1200, 690, 4 / 3, ""),
]
# True if a line of text leaves the picture. The picture of the app may be cropped, words may not.
OUTSIDE = """[...document.querySelectorAll('h1, p, strong, span')].some(e => {
  const r = e.getBoundingClientRect();
  return r.left < 0 || r.top < 0 || r.right > innerWidth || r.bottom > innerHeight;
})"""


def md5(path):
    return hashlib.md5(path.read_bytes()).hexdigest()


OUT.mkdir(parents=True, exist_ok=True)
shutil.copytree(ROOT / "portfolio" / "screenshots", DRAFTS / "screenshots", dirs_exist_ok=True)
rows = []
with sync_playwright() as p:
    browser = p.chromium.launch(channel="msedge")
    for name, draft, width, height, scale, shot in PICTURES:
        page = browser.new_page(viewport={"width": width, "height": height}, device_scale_factor=scale)
        page.goto((DRAFTS / draft).as_uri())
        if draft.endswith(".html"):
            if page.evaluate("[...document.images].some(i => !i.naturalWidth)"):
                sys.exit(f"{name}: a picture is missing")
            if page.evaluate(OUTSIDE):
                sys.exit(f"{name}: some words are cut off")
        page.screenshot(path=OUT / f"{name}.png")
        shot_md5 = md5(ROOT / "portfolio" / "screenshots" / shot) if shot else ""
        rows.append([name, md5(DRAFTS / draft), shot, shot_md5, md5(OUT / f"{name}.png")])
        print(f"Drawn: portfolio/images/{name}.png")
    browser.close()
shutil.copyfile(DRAFTS / "methodology.svg", OUT / "methodology.svg")

with open(OUT / "images.csv", "w", newline="\n", encoding="utf-8") as f:
    table = csv.writer(f, lineterminator="\n")
    table.writerow(["name", "source_md5", "screenshot", "screenshot_md5", "png_md5"])
    table.writerows(rows)
