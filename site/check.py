"""Exercise the public walkthrough in independent Chromium sessions."""
import shutil
import sys

from playwright.sync_api import expect, sync_playwright


url = sys.argv[1].rstrip("/")
with sync_playwright() as playwright:
    browser = playwright.chromium.launch(executable_path=shutil.which("chromium"))
    errors = []
    for width in (1440, 375, 320):
        page = browser.new_page(viewport={"width": width, "height": 850})
        page.on("pageerror", lambda exc: errors.append(str(exc)))
        page.on("response", lambda r: errors.append(r.url) if r.status >= 400 else None)
        page.goto(url, wait_until="domcontentloaded")
        page.evaluate("document.fonts.ready")
        page.get_by_role("link", name="Try the demo").click()
        expect(page.locator(".stop")).to_contain_text("type-error")
        assert all("\n" not in line for line in page.locator(".source li").all_text_contents())
        page.get_by_role("button", name="Inspect frame").click()
        expect(page.locator("dd")).to_have_text(["12", "NIL"])
        page.get_by_role("button", name="Show restarts").click()
        expect(page.locator(".inspection h3")).to_have_text("USE-WEIGHT")
        other = browser.new_page()
        other.goto(url, wait_until="domcontentloaded")
        expect(other.locator(".inspection h3")).to_have_text("TYPE-ERROR")
        other.close()
        page.reload(wait_until="domcontentloaded")
        for weight, expected in [(3, 36), (5, 60), (2, 24)]:
            page.get_by_role("button", name=f"Use {weight}").click()
            expect(page.locator("output")).to_have_text(f"Recovered: {expected}")
            expect(page.locator(".resumed")).to_contain_text("use-weight")
            page.get_by_role("button", name="Try another weight").click()
        page.get_by_role("button", name="Reset").click()
        expect(page.locator(".inspection h3")).to_have_text("TYPE-ERROR")
        for editor in ["Neovim", "Vim", "VS Code & Devin", "Emacs"]:
            page.get_by_text(editor, exact=True).click()
            expect(page.locator("details[open] summary")).to_have_text(editor)
            assert page.evaluate("document.documentElement.scrollWidth <= innerWidth")
        assert not errors, errors
        page.close()
    browser.close()
print("PASS: frame, restarts, session isolation, reload, reset, editor guides and widths")
