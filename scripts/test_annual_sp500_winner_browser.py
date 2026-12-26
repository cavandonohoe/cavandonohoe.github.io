"""Check the actual built page in Chromium at desktop and mobile widths."""
import argparse
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import shutil
from threading import Thread

from playwright.sync_api import sync_playwright


def review(site_dir, chrome, screenshots):
    screenshots.mkdir(parents=True, exist_ok=True)
    handler = partial(SimpleHTTPRequestHandler, directory=str(site_dir))
    with ThreadingHTTPServer(("127.0.0.1", 0), handler) as server:
        Thread(target=server.serve_forever, daemon=True).start()
        url = f"http://127.0.0.1:{server.server_port}/annual_sp500_winner.html"
        try:
            with sync_playwright() as pw:
                browser = pw.chromium.launch(executable_path=chrome, args=["--no-sandbox"])
                for name, width, height in (("desktop", 1440, 1000), ("mobile", 390, 844)):
                    page = browser.new_page(
                        viewport={"width": width, "height": height},
                        device_scale_factor=1,
                        is_mobile=name == "mobile",
                        has_touch=name == "mobile",
                    )
                    page.goto(url, wait_until="domcontentloaded", timeout=60_000)
                    # Verify both interactive widgets and the standalone card HTML.
                    page.wait_for_function(
                        """() => {
                            const plots = [...document.querySelectorAll('.plotly.html-widget')];
                            return plots.length === 3 &&
                              plots.every(plot => plot.querySelector('svg.main-svg')) &&
                              document.querySelectorAll('table.dataTable').length >= 3;
                        }""",
                        timeout=60_000,
                    )
                    for group in ("rotation-summary", "hold-summary"):
                        element = page.locator("#" + group)
                        element.wait_for(state="visible")
                        element.scroll_into_view_if_needed()
                        element.screenshot(path=str(screenshots / f"{name}-{group}.png"))
                        metrics = element.evaluate(
                            """e => ({
                              display: getComputedStyle(e).display,
                              columns: getComputedStyle(e).gridTemplateColumns,
                              width: innerWidth,
                              left: e.getBoundingClientRect().left,
                              right: e.getBoundingClientRect().right,
                              cards: [...e.querySelectorAll('.sp500-metric-card')].map(c => ({
                                visible: c.getBoundingClientRect().height > 0,
                                fits: c.scrollWidth <= c.clientWidth + 1,
                                text: c.innerText
                              }))
                            })"""
                        )
                        count = 1 if name == "mobile" else 3
                        assert metrics["display"] == "grid", metrics
                        assert len(metrics["columns"].split()) == count, metrics
                        assert abs(metrics["width"] - width) <= 1, metrics
                        assert metrics["left"] >= -1 and metrics["right"] <= width + 1, metrics
                        assert len(metrics["cards"]) == 3, metrics
                        assert all(c["visible"] and c["fits"] and c["text"] for c in metrics["cards"]), metrics
                        print(f"{name} {group}: verified {count} columns, three visible cards")
                    # Capture the real page around each summary and the widget status.
                    page.locator("#rotation-summary").scroll_into_view_if_needed()
                    page.screenshot(path=str(screenshots / f"{name}-page.png"))
                    print(f"{name}: three rendered Plotly charts, three rendered DataTables")
                    page.close()
                browser.close()
        finally:
            server.shutdown()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("site_dir", type=Path)
    parser.add_argument("--chrome", default="")
    parser.add_argument("--screenshots", type=Path, required=True)
    args = parser.parse_args()
    chrome = args.chrome or shutil.which("google-chrome") or shutil.which("chromium")
    if not chrome:
        parser.error("Chromium executable was not found")
    review(args.site_dir.resolve(), chrome, args.screenshots)
