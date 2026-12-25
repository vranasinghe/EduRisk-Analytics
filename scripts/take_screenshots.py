# Take the pictures of the README from the running app. Nothing is drawn or edited afterwards.
# Usage: start the app with scripts/run_app.R, then: python scripts/take_screenshots.py [port]
# Needs Python with Playwright and Microsoft Edge.
import csv
import hashlib
import sys
from pathlib import Path

from playwright.sync_api import sync_playwright

ROOT = Path(__file__).resolve().parent.parent
OUT = ROOT / "portfolio" / "screenshots"
PORT = sys.argv[1] if len(sys.argv) > 1 else "4173"


def estimate(page):
    page.get_by_role("button", name="Estimate", exact=True).click()
    page.get_by_text("No estimate yet").wait_for(state="hidden")


def compare(page):
    page.get_by_role("tab", name="All models compared").click()


# File name, page of the app, action on the page.
SHOTS = [
    ("overview", "Overview", None),
    ("costs", "Costs", None),
    ("predict", "Predict", estimate),
    ("models", "Models", compare),
    ("limits", "Limits", None),
]


def app_files():
    files = [ROOT / "app.R"]
    for folder in ("dashboard", "www"):
        files += [f for f in (ROOT / folder).rglob("*") if f.is_file()]
    return sorted(files, key=lambda f: f.relative_to(ROOT).as_posix())


OUT.mkdir(parents=True, exist_ok=True)
with sync_playwright() as p:
    browser = p.chromium.launch(channel="msedge")
    page = browser.new_page(viewport={"width": 1440, "height": 900}, device_scale_factor=2)
    page.goto(f"http://127.0.0.1:{PORT}")
    for name, tab, action in SHOTS:
        page.locator(f'.navbar .nav-link[data-value="{tab}"]').click()
        page.wait_for_timeout(1500)
        if action:
            action(page)
        # Wait until R has finished and every chart is there.
        page.wait_for_function("!document.documentElement.classList.contains('shiny-busy')")
        page.wait_for_function("!document.querySelector('.recalculating')")
        page.evaluate("window.scrollTo(0, 0)")
        page.mouse.move(1439, 1)
        page.wait_for_timeout(1500)
        page.screenshot(path=OUT / f"{name}.png")
    browser.close()

# The app that the pictures show. A test fails if the app changes afterwards.
with open(OUT / "app_files.csv", "w", newline="\n", encoding="utf-8") as f:
    table = csv.writer(f, lineterminator="\n")
    table.writerow(["file", "md5"])
    for path in app_files():
        table.writerow([path.relative_to(ROOT).as_posix(), hashlib.md5(path.read_bytes()).hexdigest()])
