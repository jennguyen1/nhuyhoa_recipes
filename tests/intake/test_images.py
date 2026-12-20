"""Tests for WebP conversion, EXIF/GPS stripping, orientation, and warning handling."""

import io
import tempfile
import unittest
from pathlib import Path

from PIL import Image

from scripts.intake.images import ingest_recipe_photos, process_image_bytes


def _make_jpeg_with_exif(width: int, height: int, orientation: int = 6) -> bytes:
    img = Image.new("RGB", (width, height), color=(180, 90, 60))
    exif = Image.Exif()
    exif[271] = "TestPhone"
    exif[274] = orientation  # Orientation = Rotate 90 CW (270 CCW in raw)
    exif[34853] = {1: "N", 2: (10.0, 20.0, 30.0)}  # GPSInfo
    buf = io.BytesIO()
    img.save(buf, format="JPEG", exif=exif.tobytes())
    return buf.getvalue()


class ImageTests(unittest.TestCase):
    def test_resizes_transposes_orientation_and_strips_exif(self) -> None:
        raw = _make_jpeg_with_exif(2400, 1200, orientation=6)
        with tempfile.TemporaryDirectory() as tmp:
            dest = Path(tmp) / "pho-bo" / "1.webp"
            process_image_bytes(raw, dest)

            with Image.open(dest) as out:
                self.assertEqual(out.format, "WEBP")
                # 2400x1200 transposed by orientation=6 becomes 1200x2400, then scaled to 800x1600
                self.assertEqual(out.size, (800, 1600))
                self.assertEqual(len(out.getexif()), 0)

    def test_does_not_upscale_small_image(self) -> None:
        img = Image.new("RGBA", (400, 300), color=(40, 120, 80, 200))
        buf = io.BytesIO()
        img.save(buf, format="PNG")
        with tempfile.TemporaryDirectory() as tmp:
            dest = Path(tmp) / "small" / "1.webp"
            process_image_bytes(buf.getvalue(), dest)
            with Image.open(dest) as out:
                self.assertEqual(out.format, "WEBP")
                self.assertEqual(out.size, (400, 300))

    def test_ingest_recipe_photos_skips_corrupt_and_saves_valid(self) -> None:
        valid_jpeg = _make_jpeg_with_exif(800, 600, orientation=1)
        payloads = {
            "bad-id": b"not-an-image",
            "good-id": valid_jpeg,
        }
        with tempfile.TemporaryDirectory() as tmp:
            saved, warnings = ingest_recipe_photos(
                "com-tam",
                ["bad-id", "good-id"],
                lambda fid: payloads[fid],
                Path(tmp),
            )
            self.assertEqual(len(saved), 1)
            self.assertEqual(saved[0].name, "1.webp")
            self.assertTrue(saved[0].exists())
            self.assertEqual(len(warnings), 1)
            self.assertIn("bad-id", warnings[0])


if __name__ == "__main__":
    unittest.main()
