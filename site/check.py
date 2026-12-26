"""Browser checks for the isolated Rhizome layout playground."""
import shutil
import sys

from playwright.sync_api import expect, sync_playwright


def check_desktop(page, layout, names, focus):
    expect(page.locator(".readout code")).to_have_text(
        f"(rhizome:switch-layout (rhizome:current-output) :{layout})"
    )
    expect(page.locator(".tile .title")).to_have_text(names)
    expect(page.locator(".tile.focused .title")).to_have_text(focus)
    expect(page.locator(".dock [aria-pressed=true]")).to_have_text(focus)
    assert page.evaluate("document.documentElement.scrollWidth <= innerWidth")
    assert page.locator(".pane").evaluate_all(
        "panes => panes.every(p => p.scrollHeight <= p.clientHeight && p.scrollWidth <= p.clientWidth)"
    )


def press(page, name):
    page.get_by_role("button", name=name, exact=True).click()


url = sys.argv[1].rstrip("/")
windows = ["Editor", "Viewer", "Terminal", "Notes"]
with sync_playwright() as pw:
    browser = pw.chromium.launch(executable_path=shutil.which("chromium"))
    errors = []
    for width in (1440, 1024, 768, 390, 320):
        page = browser.new_page(viewport={"width": width, "height": 900})
        page.on("pageerror", lambda exc: errors.append(str(exc)))
        page.on("response", lambda res: errors.append(res.url) if res.status >= 400 else None)
        page.goto(url, wait_until="domcontentloaded")
        page.evaluate("document.fonts.ready")
        page.evaluate("Promise.all([...document.images].map(i => i.decode()))")
        page.get_by_role("link", name="Try the layouts").click()
        check_desktop(page, "even", windows, "Editor")
        press(page, "Focus Notes")
        press(page, "Master stack")
        check_desktop(page, "master-stack", ["Editor", "Notes"], "Notes")
        press(page, "Terminal")
        press(page, "Focus Editor")
        check_desktop(page, "master-stack", ["Editor", "Terminal"], "Editor")
        press(page, "Monocle")
        press(page, "Viewer")
        check_desktop(page, "monocle", ["Viewer"], "Viewer")
        page.reload(wait_until="domcontentloaded")
        check_desktop(page, "monocle", ["Viewer"], "Viewer")
        other = browser.new_page()
        other.goto(url, wait_until="domcontentloaded")
        check_desktop(other, "even", windows, "Editor")
        other.close()
        press(page, "Reset")
        check_desktop(page, "even", windows, "Editor")
        assert not errors, errors
        page.close()
        print("PASS", width)
    browser.close()
