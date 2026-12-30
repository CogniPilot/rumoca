# SPDX-License-Identifier: Apache-2.0
"""Offline GeoNames lookup, cache and failure behaviour."""

import io
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch
import zipfile

from places import Places


def archive():
    rows = [
        (1, "Santo André", "Santo Andre", "", "BR", "27", 10000),
        (2, "Santo André", "Santo Andre", "", "PT", "19", 5000),
        (3, "Tokyo", "Tokyo", "東京,Edo", "JP", "40", 9000000),
        (4, "Lafayette", "Lafayette", "", "US", "IN", 70000),
        (5, "Lafayette", "Lafayette", "", "US", "LA", 130000),
    ]
    data = "".join(
        f"{i}\t{name}\t{ascii_name}\t{aliases}\t1.25\t-50.5\tP\tPPL\t{country}\t\t{region}"
        f"\t\t\t\t{population}\t\t\t\t2026-01-01\n"
        for i, name, ascii_name, aliases, country, region, population in rows)
    buffer = io.BytesIO()
    with zipfile.ZipFile(buffer, "w") as z:
        z.writestr("cities1000.txt", data)
    return buffer.getvalue()


class PlacesTest(unittest.TestCase):
    def setUp(self):
        cache = tempfile.TemporaryDirectory()
        self.addCleanup(cache.cleanup)
        self.root = Path(cache.name)
        self.places = Places(self.root)

    @patch("places._download")
    def test_lazy_offline_reuse_and_labels(self, download):
        download.return_value = archive()
        self.assertEqual(self.places.search("  "), [])
        download.assert_not_called()
        expected = dict(name="Santo André", country="BR", latitude=1.25, longitude=-50.5)
        self.assertEqual(self.places.search("santo andr")[0], expected)
        self.assertEqual(self.places.search("Santo André, pt")[0]["country"], "PT")
        self.assertEqual(Places(self.root).search("東京")[0]["name"], "Tokyo")
        download.assert_called_once()

    def test_cached_archive_filters_regions_and_never_sends_queries(self):
        (self.root / "cities1000.zip").write_bytes(archive())
        with patch("places._download") as download:
            self.assertEqual(len(self.places.search("Lafayette")), 2)
            self.assertEqual(len(self.places.search("lafayette, in")), 1)
            self.assertEqual(self.places.search("Lafayette, XX"), [])
            download.assert_not_called()

    def test_network_and_archive_failures_allow_retry_without_partial_cache(self):
        for failure in [OSError("offline"), b"not a zip"]:
            places = Places(self.root)
            with self.assertLogs(level="WARNING"), patch("places._download") as download:
                if isinstance(failure, bytes):
                    download.return_value = failure
                else:
                    download.side_effect = failure
                self.assertEqual(places.search("Tokyo"), [])
                self.assertEqual(places.search("Ko"), [])
                download.assert_called_once()
                self.assertFalse(places.path.exists())
        with patch("places._download", return_value=archive()):
            self.assertEqual(self.places.search("Tokyo")[0]["country"], "JP")


if __name__ == "__main__":
    unittest.main()
