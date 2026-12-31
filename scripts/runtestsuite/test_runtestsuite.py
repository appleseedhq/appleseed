import os
import subprocess
import tempfile
import unittest
from types import SimpleNamespace
from unittest.mock import patch

import runtestsuite


class AppleseedVersionTests(unittest.TestCase):
    def setUp(self):
        self.args = SimpleNamespace(tool_path="path with spaces/appleseed.cli",
                                    skip_rendering=False)

    @patch("runtestsuite.subprocess.check_output", return_value="appleseed 2.1\n")
    def test_version_query(self, query):
        self.assertEqual(runtestsuite.get_appleseed_version(self.args), "appleseed 2.1")
        query.assert_called_once_with(
            [self.args.tool_path, "--version"],
            stderr=subprocess.STDOUT, timeout=10, encoding="utf-8", errors="replace")

    @patch("runtestsuite.subprocess.check_output", return_value=" \n")
    def test_empty_output(self, query):
        self.assertEqual(runtestsuite.get_appleseed_version(self.args), "N/A (no version output)")

    @patch("runtestsuite.subprocess.check_output")
    def test_failed_query(self, query):
        for error in (OSError(),
                      subprocess.CalledProcessError(1, self.args.tool_path),
                      subprocess.TimeoutExpired(self.args.tool_path, 10)):
            with self.subTest(error=type(error)):
                query.side_effect = error
                self.assertEqual(runtestsuite.get_appleseed_version(self.args),
                                 "N/A (version query failed)")

    @patch("runtestsuite.subprocess.check_output")
    def test_skip_rendering_does_not_query_tool(self, query):
        self.args.skip_rendering = True
        self.assertEqual(runtestsuite.get_appleseed_version(self.args), "N/A (rendering skipped)")
        query.assert_not_called()

    @patch("runtestsuite.git_information", return_value=("hash", "title", "commit"))
    @patch("runtestsuite.utils.get_python_version", return_value="Python version")
    @patch("runtestsuite.subprocess.check_output", return_value="appleseed <dev> & test\n")
    def test_version_appears_escaped_in_report(self, query, python_version, git):
        template_dir = os.path.dirname(os.path.realpath(runtestsuite.__file__))
        with tempfile.TemporaryDirectory() as directory:
            path = os.path.join(directory, "report.html")
            writer = runtestsuite.ReportWriter(template_dir)
            writer.open(self.args, path)
            writer.file.close()
            with open(path, "r") as report:
                text = report.read()
            self.assertIn("appleseed Version", text)
            self.assertIn("<pre>appleseed &lt;dev&gt; &amp; test</pre>", text)
            self.assertNotIn("{appleseed-version}", text)
            query.assert_called_once()


if __name__ == "__main__":
    unittest.main()
