"""Check the actual built page in Chromium at desktop and mobile widths."""
import argparse
import csv
import json
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import shutil
from threading import Thread

from playwright.sync_api import TimeoutError as PlaywrightTimeout, sync_playwright


def check_sticky_header(page, table, wrapper, viewport_name, table_id, screenshots, picks):
    """Verify the real, sortable header sticks, follows horizontal scroll and releases."""
    head_selector = ".dataTables_scrollHead, .dt-scroll-head"
    body_selector = ".dataTables_scrollBody, .dt-scroll-body"
    head = wrapper.locator(head_selector)
    body = wrapper.locator(body_selector)
    middle_row = table.locator("tbody tr").nth(len(picks) // 2)
    middle_row.evaluate("""e => window.scrollTo({
        top: scrollY + e.getBoundingClientRect().top
          - document.querySelector('.navbar-fixed-top').getBoundingClientRect().bottom - 90,
        behavior: 'instant'
    })""")
    page.wait_for_function("""id => {
        const w = document.getElementById(id + '_wrapper');
        const h = w.querySelector('.dataTables_scrollHead, .dt-scroll-head');
        const nav = document.querySelector('.navbar-fixed-top').getBoundingClientRect();
        const r = h.getBoundingClientRect(), p = h.parentElement.getBoundingClientRect();
        return getComputedStyle(h).position === 'sticky' && Math.abs(r.top - nav.bottom) <= 2
          && r.bottom < p.bottom - 1;
    }""", arg=table_id, timeout=10_000)
    page.screenshot(path=str(screenshots / f"{viewport_name}-{table_id}-sticky.png"))

    if body.evaluate("e => e.scrollWidth > e.clientWidth + 1"):
        body.evaluate("e => {e.scrollLeft = e.scrollWidth}")
        page.wait_for_function("""id => {
            const w = document.getElementById(id + '_wrapper');
            const h = w.querySelector('.dataTables_scrollHead, .dt-scroll-head');
            const b = w.querySelector('.dataTables_scrollBody, .dt-scroll-body');
            return b.scrollLeft > 0 && Math.abs(h.scrollLeft - b.scrollLeft) <= 1;
        }""", arg=table_id, timeout=10_000)
        assert head.evaluate("""e => {
            const b = e.parentElement.querySelector('.dataTables_scrollBody, .dt-scroll-body');
            const h = e.querySelector('th:last-child').getBoundingClientRect();
            const c = b.querySelector('tbody tr:first-child td:last-child').getBoundingClientRect();
            const nav = document.querySelector('.navbar-fixed-top').getBoundingClientRect();
            return Math.abs(h.right - c.right) <= 2
              && Math.abs(e.getBoundingClientRect().top - nav.bottom) <= 2;
        }"""), (viewport_name, table_id, "sticky header misaligned")
        if table_id == "DataTables_Table_1":
            page.screenshot(path=str(screenshots / f"{viewport_name}-{table_id}-sticky-right.png"))
        body.evaluate("e => {e.scrollLeft = 0}")
        page.wait_for_function("""id => {
            const w = document.getElementById(id + '_wrapper');
            return w.querySelector('.dataTables_scrollHead, .dt-scroll-head').scrollLeft === 0;
        }""", arg=table_id, timeout=10_000)

    # Sorting is still available without returning to the top of the table.
    if table_id == "DataTables_Table_0":
        year_header = head.locator("th").first
        for year in (picks[-1]["holding_year"], picks[0]["holding_year"]):
            year_header.click()
            page.wait_for_function("""args => {
                const cell = document.querySelector('#' + args.id + ' tbody tr:first-child td:first-child');
                return cell && cell.textContent.trim() === args.year;
            }""", arg={"id": table_id, "year": year}, timeout=10_000)

    # A sticky element must stop at its own table boundary, never cover the next section.
    # On a very tall viewport, the final table may be too close to the end of the page
    # to scroll fully above the navigation bar; test release whenever it is reachable.
    release_target = head.evaluate("""e => {
        const end = scrollY + e.parentElement.getBoundingClientRect().bottom;
        const nav = document.querySelector('.navbar-fixed-top').getBoundingClientRect().bottom;
        const requested = end - nav + 30;
        const maxScroll = document.documentElement.scrollHeight - innerHeight;
        window.scrollTo({top: requested, behavior: 'instant'});
        return {reachable: requested <= maxScroll + 1};
    }""")
    if release_target["reachable"]:
        page.wait_for_function("""id => {
            const h = document.getElementById(id + '_wrapper')
              .querySelector('.dataTables_scrollHead, .dt-scroll-head');
            const r = h.getBoundingClientRect();
            const nav = document.querySelector('.navbar-fixed-top').getBoundingClientRect();
            return r.bottom <= nav.bottom + 1
              && r.bottom <= h.parentElement.getBoundingClientRect().bottom + 1;
        }""", arg=table_id, timeout=10_000)
    assert head.evaluate("""e => e.getBoundingClientRect().bottom
        <= e.parentElement.getBoundingClientRect().bottom + 1"""), (viewport_name, table_id)
    print(f"{viewport_name} {table_id}: header sticks, aligns, and is bounded by the table", flush=True)


def review(site_dir, chrome, screenshots):
    screenshots.mkdir(parents=True, exist_ok=True)
    analysis = Path(__file__).resolve().parents[1] / "analysis" / "annual-sp500-winner"
    with (analysis / "company_names.csv").open() as file:
        names = {row["ticker"]: row["purchase_company"] for row in csv.DictReader(file)}
    with (analysis / "results" / "next_close_annual.csv").open() as file:
        picks = list(csv.DictReader(file))
    with (analysis / "results" / "calendar_annual.csv").open() as file:
        calendar_returns = list(csv.DictReader(file))
    candidate = json.loads((analysis / "results" / "summary.json").read_text())["latest_year_candidate"]
    results = analysis / "results"

    def result_rows(filename):
        with (results / filename).open() as file:
            return list(csv.DictReader(file))

    funded_prefix = "biweekly" if (results / "biweekly_summary.json").exists() else "biweekly_estimate"
    funded_monthly = result_rows(f"{funded_prefix}_monthly.csv")
    funded_annual = result_rows(f"{funded_prefix}_annual.csv")
    rolling = result_rows("rolling_five_year_estimate.csv")
    industry = result_rows("industry_rotation_annual.csv")
    crashes = result_rows("technology_crashes.csv")
    first_name = names[picks[0]["ticker"]]
    last_name = names[picks[-1]["ticker"]]
    candidate_label = f'{names[candidate["ticker"]]} ({candidate["ticker"]})'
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
                    try:
                        page.wait_for_function(
                            """() => {
                                const plots = [...document.querySelectorAll('.plotly.html-widget')];
                                const tables = Array.from({length: 6}, (_, i) =>
                                  document.querySelector('#DataTables_Table_' + i));
                                return plots.length === 6 &&
                                  plots.every(plot => plot.querySelector('svg.main-svg')) &&
                                  tables.every(table => table && table.querySelector('tbody tr'));
                            }""",
                            timeout=60_000,
                        )
                    except PlaywrightTimeout:
                        print(f"{name}: widget readiness failure: " + str(page.evaluate(
                            """() => ({
                                plots: [...document.querySelectorAll('.plotly.html-widget')]
                                  .map(p => ({id: p.id, rendered: !!p.querySelector('svg.main-svg')})),
                                tables: [...document.querySelectorAll('table.dataTable[id]')].map(t => t.id)
                            })"""
                        )), flush=True)
                        page.screenshot(path=str(screenshots / f"{name}-widget-readiness.png"))
                        raise

                    # Compare every new chart's rendered numerical series against its source CSV.
                    research_charts = (
                        ("#strategy-3-biweekly-contributions-with-annual-rotation", funded_monthly,
                         {"Winner rotation": "strategy_value", "SPY": "spy_value",
                          "Total contributed": "contributions"}, "biweekly-growth"),
                        ("#rolling-five-year-funded-returns", rolling,
                         {"Winner rotation": "xirr", "SPY": "spy_xirr"}, "rolling-five-year"),
                        ("#does-the-prior-year-winning-industry-outperform", industry,
                         {"Prior-year winner": "winner_return", "Broad market": "market_return"},
                         "industry-rotation"),
                    )
                    for section, rows, expected_series, screenshot in research_charts:
                        widget = page.locator(section + " .plotly.html-widget")
                        assert widget.count() == 1, (name, section, "missing or duplicate chart")
                        widget.scroll_into_view_if_needed()
                        series = widget.evaluate("e => e.data.map(t => ({name: t.name, y: [...t.y]}))")
                        assert {trace["name"] for trace in series} == set(expected_series), (name, section, series)
                        for trace in series:
                            col = expected_series[trace["name"]]
                            assert len(trace["y"]) == len(rows), (name, section, trace["name"])
                            for value, row in zip(trace["y"], rows):
                                expected = float(row[col])
                                assert abs(value - expected) <= max(1e-10, abs(expected) * 1e-10), (
                                    name, section, col, value, expected)
                        widget.screenshot(path=str(screenshots / f"{name}-{screenshot}.png"))
                        print(f"{name} {screenshot}: validated all rendered series against source CSV", flush=True)
                    # The annual returns chart must not render crowded in-bar labels.
                    chart = page.locator("#calendar-year-returns .plotly.html-widget")
                    chart.scroll_into_view_if_needed()
                    traces = chart.evaluate("""e => e.data.map(t => ({
                        type: t.type, mode: t.mode, name: t.name, years: t.x, returns: t.y,
                        textposition: t.textposition, hovertemplate: t.hovertemplate,
                        customdata: t.customdata
                    }))""")
                    chart.screenshot(path=str(screenshots / f"{name}-calendar-returns.png"))
                    print(f"{name} chart traces: {[(t.get('name'), t.get('type'), t.get('mode'), t.get('textposition')) for t in traces]}", flush=True)
                    assert len(traces) == 2, traces
                    winner = next(t for t in traces if t.get("type") == "bar")
                    spy = next(t for t in traces if t.get("type") == "scatter")
                    assert winner["name"] == "Prior-year winner", winner
                    assert spy["name"] == "SPY" and spy["mode"] == "lines+markers", spy
                    years = [int(row["holding_year"]) for row in calendar_returns]
                    assert winner["years"] == spy["years"] == years
                    for trace, col in ((winner, "net_return"), (spy, "spy_return")):
                        assert len(trace["returns"]) == len(years)
                        assert all(abs(v - float(r[col])) < 1e-10
                                   for v, r in zip(trace["returns"], calendar_returns))
                    assert len(winner["customdata"]) == len(years)
                    assert all(names[row["ticker"]] in label and row["ticker"] in label
                               for label, row in zip(winner["customdata"], calendar_returns))
                    assert chart.locator(".bartext").count() == 0
                    bars = chart.locator(".barlayer .point path")
                    assert bars.count() == len(years)
                    if name == "desktop":
                        bar = bars.first.bounding_box()
                        assert bar is not None
                        page.mouse.move(bar["x"] + bar["width"] / 2, bar["y"] + bar["height"] / 2)
                        page.wait_for_function(
                            """name => {
                                const hover = document.querySelector('#calendar-year-returns .hoverlayer');
                                return hover && hover.textContent.includes(name)
                                  && hover.textContent.includes('SPY');
                            }""",
                            arg=first_name,
                            timeout=10_000,
                        )
                        chart.screenshot(path=str(screenshots / f"{name}-calendar-returns-tooltip.png"))
                        page.mouse.move(0, 0)
                    print(f"{name}: {len(years)} unlabeled bars and SPY benchmark line, verified returns")
                    # All data must be in ordinary table cells (no responsive child rows).
                    expected_headers = (
                        ["Year", "Company", "Ticker", "Prior-year return", "Calendar return",
                         "Next-close return", "SPY return", "Calendar value", "Next-close value",
                         "SPY value"],
                        ["Year", "Company", "Ticker", "Current holding", "Current ticker",
                         "Contributed", "Equity value", "Cash value", "Ending value", "ROI",
                         "SPY equivalent", "Corporate actions"],
                        ["Year", "New purchase", "Ticker", "Contributed", "Winner portfolio",
                         "Winner ROI", "SPY portfolio", "SPY ROI"],
                        ["Year", "Company", "Ticker", "Contributed", "Winner portfolio",
                         "Winner ROI", "SPY portfolio", "SPY ROI"],
                        ["Year", "Industry", "Prior-year return", "Winner return", "Market",
                         "Healthcare", "Technology"],
                        ["Trigger", "Peak", "Trough", "Recovery", "Technology", "Chips",
                         "Healthcare", "Market"],
                    )
                    table_rows = (picks, picks, picks, funded_annual, industry, crashes)
                    for i, (headers, rows) in enumerate(zip(expected_headers, table_rows)):
                        table_id = f"DataTables_Table_{i}"
                        table = page.locator("#" + table_id)
                        wrapper = page.locator("#" + table_id + "_wrapper")
                        scroller = wrapper.locator(".dataTables_scrollBody, .dt-scroll-body")
                        header = wrapper.locator(".dataTables_scrollHead th, .dt-scroll-head th")
                        assert header.all_text_contents() == headers, (name, table_id, header.all_text_contents())
                        assert table.locator("tbody tr").count() == len(rows), (name, table_id)
                        if i < 4:
                            assert table.locator("tbody tr").first.get_by_text(first_name, exact=True).is_visible()
                            assert table.locator("tbody").get_by_text(last_name, exact=True).count() >= 1
                        elif i == 4:
                            years = [row["year"] for row in rows]
                            assert table.locator("tbody tr td:first-child").all_text_contents() == years
                        else:
                            # Verify each source peak/trough pair is present regardless of trigger sort.
                            cells = table.locator("tbody tr").evaluate_all(
                                "rows => rows.map(r => [r.cells[1].textContent, r.cells[2].textContent])"
                            )
                            assert sorted(cells) == sorted([row["peak"], row["trough"]] for row in rows)
                        assert table.locator("tbody tr.child, .dtr-control, .dtr-hidden").count() == 0
                        cell_counts = table.locator("tbody tr").evaluate_all(
                            "rows => rows.map(r => [...r.cells].filter(c => getComputedStyle(c).display !== 'none').length)"
                        )
                        assert cell_counts == [len(headers)] * len(rows), (name, table_id, cell_counts)
                        scroll = scroller.evaluate("e => ({width: e.clientWidth, scroll: e.scrollWidth})")
                        assert scroll["width"] <= width + 1, (name, table_id, scroll)
                        if name == "mobile":
                            assert scroll["scroll"] > scroll["width"], (name, table_id, scroll)
                            wrapper.locator("thead").first.scroll_into_view_if_needed()
                            if i == 1:
                                page.screenshot(path=str(screenshots / "mobile-purchases-left.png"))
                            scroller.evaluate("e => {e.scrollLeft = e.scrollWidth}")
                            last_cell = table.locator("tbody tr").first.locator("td").last
                            assert last_cell.evaluate("""e => {
                                const s = e.closest('.dataTables_scrollBody, .dt-scroll-body');
                                const r = e.getBoundingClientRect(), p = s.getBoundingClientRect();
                                return s.scrollLeft > 0 && r.right <= p.right + 2 && r.right > p.left;
                            }"""), (name, table_id, "rightmost column unreachable")
                            if i == 1:
                                page.screenshot(path=str(screenshots / "mobile-purchases-right.png"))
                            scroller.evaluate("e => {e.scrollLeft = 0}")
                        print(f"{name} {table_id}: all {len(headers)} columns and {len(rows)} rows accessible without expanding")
                        if i < 5:  # Short crash table need not have a scrollable vertical sticky phase.
                            check_sticky_header(page, table, wrapper, name, table_id, screenshots, rows)
                        if i >= 3:
                            wrapper.scroll_into_view_if_needed()
                            page.screenshot(path=str(screenshots / f"{name}-{table_id}-research.png"))
                    assert candidate_label in page.locator("#who-would-be-next").inner_text()
                    dimensions = page.evaluate("""() => ({
                        width: innerWidth, layout: document.documentElement.clientWidth,
                        scroll: document.documentElement.scrollWidth,
                        overflow: [...document.querySelectorAll('body *')]
                          .filter(e => {
                            const r = e.getBoundingClientRect();
                            return r.width > 0 && r.right > document.documentElement.clientWidth + 1;
                          }).sort((a,b) => b.getBoundingClientRect().right-a.getBoundingClientRect().right)
                          .slice(0,12).map(e => ({
                            tag: e.tagName, id: e.id, cls: String(e.className).slice(0,100),
                            right: e.getBoundingClientRect().right
                          }))
                    })""")
                    assert abs(dimensions["width"] - width) <= 1, dimensions
                    assert dimensions["scroll"] <= width + 1, dimensions
                    page.locator(".plotly.html-widget").first.scroll_into_view_if_needed()
                    page.locator(".plotly.html-widget").first.screenshot(
                        path=str(screenshots / f"{name}-growth-chart.png"))
                    for group in ("rotation-summary", "hold-summary", "biweekly-summary"):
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
                        details = element.locator(".sp500-metric-growth")
                        rates = element.locator(".sp500-metric-annualized")
                        assert details.count() == 3
                        assert rates.count() == (3 if group == "rotation-summary" else 2)
                        for field in [*details.all(), *rates.all()]:
                            assert field.is_visible() and field.inner_text().strip()
                            assert field.evaluate("e => e.scrollWidth <= e.clientWidth + 1")
                        assert all("%" in rate.inner_text() for rate in rates.all())
                        assert all("%" in detail.inner_text() for detail in details.all()[:len(rates.all())])
                        if group == "hold-summary":
                            assert "annual deposits of" in details.last.inner_text()
                            assert "%" not in details.last.inner_text()
                        if group == "biweekly-summary":
                            assert "deposits of" in details.last.inner_text()
                            assert "%" not in details.last.inner_text()
                        print(f"{name} {group}: growth and annualized rates visible without overflow")
                        print(f"{name} {group}: verified {count} columns, three visible cards")
                    # Capture the real page around each summary and the widget status.
                    page.locator("#rotation-summary").scroll_into_view_if_needed()
                    page.screenshot(path=str(screenshots / f"{name}-page.png"))
                    print(f"{name}: six rendered Plotly charts, six rendered DataTables")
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
