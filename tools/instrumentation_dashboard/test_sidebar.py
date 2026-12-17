"""Browser regression for trace pickers on analysis pages."""

import os
from pathlib import Path
import shutil
from tempfile import TemporaryDirectory
from threading import Thread
import unittest

import h5py
from werkzeug.serving import WSGIRequestHandler, make_server

from dashboard import create_dashboard
from test_fixtures import records, trace

try:
    from playwright.sync_api import expect, sync_playwright
except ImportError:
    sync_playwright = None


class QuietRequests(WSGIRequestHandler):
    def log_request(self, *args):
        pass


@unittest.skipUnless(sync_playwright, "Install with uv sync --group browser")
class SidebarTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if "VAHANA_DASHBOARD_TRACE_DIR" not in os.environ:
            raise unittest.SkipTest("Run via run_tests.py for trace fixtures")
        playwright = cls.enterClassContext(sync_playwright())
        bundled = Path(playwright.chromium.executable_path)
        executable = next(
            (p for p in (shutil.which("chromium"),
                         shutil.which("chromium-browser"), str(bundled))
             if p and Path(p).is_file()),
            None,
        )
        if executable is None:
            raise unittest.SkipTest(
                "Run uv run --group browser playwright install chromium",
            )
        cls.browser = playwright.chromium.launch(executable_path=executable)
        cls.addClassCleanup(cls.browser.close)

        directory = Path(cls.enterClassContext(TemporaryDirectory()))
        data, attrs = records(trace("InstrumentationExample"))
        params = "-".join(f"param{i}-same" for i in range(10))
        for nodes in (1, 2):
            path = directory / f"demo-nodes{nodes}-tasks3-{params}.h5"
            with h5py.File(path, "w") as output:
                group = output.create_group("instrumentation")
                group.attrs.update(attrs)
                group.create_dataset("events", data=data)

        app = create_dashboard(directory)
        server = make_server("127.0.0.1", 0, app.server, threaded=True,
                             request_handler=QuietRequests)
        worker = Thread(target=server.serve_forever, daemon=True)
        worker.start()
        cls.addClassCleanup(server.server_close)
        cls.addClassCleanup(worker.join, 5)
        cls.addClassCleanup(server.shutdown)
        cls.url = f"http://127.0.0.1:{server.server_port}"

    def test_trace_pickers_stay_docked_on_desktop_with_many_parameters(self):
        page = self.browser.new_page(viewport={"width": 1280, "height": 720})
        self.addCleanup(page.close)
        page.goto(self.url)
        panel = page.locator("#parameter-controls")
        first = page.locator("#trace-1")
        second = page.locator("#trace-2")
        nav = page.locator(".dashboard aside nav")
        fields = page.locator("#fixed-fields")
        summary = page.locator("#trace-summary")

        def go_to(name, section):
            nav.get_by_text(name, exact=True).click()
            expect(page.locator(section)).to_be_visible()

        def expect_docked(height=720):
            expect(panel).to_have_attribute("data-quick", "visible")
            expect(first).to_be_in_viewport(ratio=0.95)
            expect(second).to_be_in_viewport(ratio=0.95)
            expect(nav).to_have_attribute("data-quick-scroll", "")
            nav_box, panel_box = nav.bounding_box(), panel.bounding_box()
            self.assertEqual(panel_box["x"], 0)
            self.assertLessEqual(nav_box["y"] + nav_box["height"],
                                 panel_box["y"])
            self.assertLessEqual(panel_box["y"] + panel_box["height"], height)

        expect(fields.locator(":scope > div")).to_have_count(11)
        expect(panel).to_have_css("position", "static")
        go_to("Filters", "#filters-page")
        expect_docked()
        for element in (fields, nav):
            self.assertTrue(element.evaluate(
                "el => el.scrollHeight > el.clientHeight",
            ))
        fields.locator(".dash-dropdown-trigger").last.click()
        shared_option = page.get_by_role("option", name="same", exact=True)
        expect(shared_option).to_be_in_viewport(ratio=0.95)
        shared_option.click()
        page.keyboard.press("Escape")
        expect(shared_option).to_be_hidden()

        second.locator(".dash-dropdown-trigger").click()
        page.get_by_role("option", name="2", exact=True).click()
        expect(summary).to_contain_text("demo-nodes2-tasks3")

        page.set_viewport_size({"width": 900, "height": 720})
        expect(panel).to_have_css("position", "static")
        expect(second).to_be_visible()
        expect(summary).to_contain_text("demo-nodes2-tasks3")
        page.set_viewport_size({"width": 1280, "height": 720})
        expect_docked()

        go_to("Plots", "#plots-page")
        expect_docked()
        page.set_viewport_size({"width": 1280, "height": 400})
        expect_docked(400)
        go_to("Traces", "#traces-page")
        expect(panel).to_have_css("position", "static")
        expect(summary).to_contain_text("demo-nodes2-tasks3")
