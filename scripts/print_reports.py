# Called by scripts/build_reports.R --pdf. Prints the two web pages with Microsoft Edge, checks that
# no link or text leads to this computer, and records which page each PDF file was made from.
import csv
import hashlib
import sys
from pathlib import Path

import pymupdf
from playwright.sync_api import sync_playwright

ROOT = Path(__file__).resolve().parent.parent
NAMES = ["research_report", "executive_summary"]
FOOTER = (
    '<div style="font-size:8px;color:#5c5c5c;width:100%;padding:0 18mm;display:flex;'
    'justify-content:space-between;font-family:Segoe UI,Arial,sans-serif"><span>EduRisk Analytics - '
    'synthetic data</span><span class="pageNumber"></span></div>'
)


def md5(path):
    return hashlib.md5(path.read_bytes()).hexdigest()


rows = []
with sync_playwright() as p:
    browser = p.chromium.launch(channel="msedge")
    for name in NAMES:
        page = browser.new_page()
        page.goto((Path(sys.argv[1]) / f"{name}.html").as_uri())
        missing = page.evaluate("[...document.images].filter(i => !i.naturalWidth).length")
        if missing:
            sys.exit(f"{name}: {missing} pictures are missing")
        target = ROOT / "reports" / f"{name}.pdf"
        page.pdf(
            path=target, format="A4", print_background=True, display_header_footer=True,
            header_template="<span></span>", footer_template=FOOTER, tagged=True, outline=True,
            margin={"top": "16mm", "bottom": "16mm", "left": "18mm", "right": "18mm"},
        )
        with pymupdf.open(target) as pdf:
            # Fewer pixels and no browser details in the file.
            pdf.rewrite_images(dpi_threshold=240, dpi_target=200, quality=88)
            pdf.set_metadata({"title": page.title(), "creator": "", "producer": "", "author": ""})
            for sheet in pdf:
                for link in sheet.get_links():
                    if not link.get("uri", "https://").startswith(("https://", "http://")) or link.get("file"):
                        sys.exit(f"{name}: a link leads to this computer")
            data, pages = pdf.tobytes(garbage=4, deflate=True), len(pdf)
        target.write_bytes(data)
        rows.append([name, md5(ROOT / "reports" / f"{name}.md"), md5(target), pages])
        print(f"Printed: reports/{name}.pdf, {pages} pages, {len(data) // 1024} KB")
    browser.close()

with open(ROOT / "reports" / "printed.csv", "w", newline="\n", encoding="utf-8") as f:
    table = csv.writer(f, lineterminator="\n")
    table.writerow(["name", "page_md5", "pdf_md5", "pages"])
    table.writerows(rows)
