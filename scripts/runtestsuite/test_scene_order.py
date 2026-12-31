import os
import unittest
from unittest.mock import patch

import runtestsuite


def unordered_walk(directory):
    dirnames = ["z scenes", "a scenes"]
    yield directory, dirnames, ["z.appleseed", "a.appleseed"]
    # Match os.walk's top-down traversal: the caller can reorder dirnames
    # before we visit the children.
    for dirname in dirnames:
        yield os.path.join(directory, dirname), [], ["3.appleseed", "1.appleseed"]


class SceneOrderTests(unittest.TestCase):
    @patch("runtestsuite.os.walk", side_effect=unordered_walk)
    def test_recursive_order(self, walk):
        entries = list(runtestsuite.walk("tests", True))
        self.assertEqual(
            [path for path, _, _ in entries],
            ["tests", os.path.join("tests", "a scenes"), os.path.join("tests", "z scenes")])
        self.assertEqual(entries[0][1], ["a scenes", "z scenes"])
        self.assertEqual(entries[0][2], ["a.appleseed", "z.appleseed"])
        for _, _, files in entries[1:]:
            self.assertEqual(files, ["1.appleseed", "3.appleseed"])

    @patch("runtestsuite.os.walk", side_effect=unordered_walk)
    def test_non_recursive_order(self, walk):
        self.assertEqual(
            list(runtestsuite.walk("tests", False)),
            [("tests", ["a scenes", "z scenes"], ["a.appleseed", "z.appleseed"])])


if __name__ == "__main__":
    unittest.main()
