"""Tests for WebP conversion, EXIF/GPS stripping, orientation, and warning handling."""

import io
import tempfile
import unittest
from pathlib import Path

from PIL import Image

from scripts.intake.images import (
    audit_images_root,
    ingest_recipe_photos,
    next_image_index,
    process_image_bytes,
    save_local_recipe_photos,
)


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

    def test_audit_images_root_flags_orphans_loose_empty_and_misnamed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            # Valid recipe folder with canonical files + non-conforming entries
            pho_dir = root / "pho-bo"
            pho_dir.mkdir()
            (pho_dir / "1.webp").write_bytes(b"ok")
            (pho_dir / "0.webp").write_bytes(b"bad-zero")
            (pho_dir / "photo.jpg").write_bytes(b"bad-ext")
            (pho_dir / "nested").mkdir()

            # Empty directory for an existing recipe
            (root / "banh-mi").mkdir()

            # Orphaned directory not in DB
            orphan_dir = root / "stale-orphan"
            orphan_dir.mkdir()
            (orphan_dir / "1.webp").write_bytes(b"orphan")

            # Loose file directly under images_root
            (root / "loose.webp").write_bytes(b"loose")

            audit = audit_images_root(root, {"pho-bo", "banh-mi"})
            self.assertEqual([p.name for p in audit.orphaned_dirs], ["stale-orphan"])
            self.assertEqual([p.name for p in audit.loose_files], ["loose.webp"])
            self.assertEqual([p.name for p in audit.empty_dirs], ["banh-mi"])
            self.assertEqual(
                [p.name for p in audit.non_conforming_entries],
                ["0.webp", "nested", "photo.jpg"],
            )

    def test_audit_images_root_handles_missing_root(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            audit = audit_images_root(Path(tmp) / "missing", {"pho-bo"})
            self.assertEqual(audit.orphaned_dirs, [])
            self.assertEqual(audit.loose_files, [])
            self.assertEqual(audit.empty_dirs, [])
            self.assertEqual(audit.non_conforming_entries, [])

    def test_ingest_and_local_photos_append_after_existing_index(self) -> None:
        valid_jpeg = _make_jpeg_with_exif(600, 400, orientation=1)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            target_dir = root / "pho-bo"
            target_dir.mkdir()
            (target_dir / "1.webp").write_bytes(b"existing-1")
            self.assertEqual(next_image_index(target_dir), 2)

            saved, warnings = ingest_recipe_photos(
                "pho-bo",
                ["id-a"],
                lambda _fid: valid_jpeg,
                root,
            )
            self.assertEqual(warnings, [])
            self.assertEqual([p.name for p in saved], ["2.webp"])

            local_src = root / "source.jpg"
            local_src.write_bytes(valid_jpeg)
            planned = save_local_recipe_photos("pho-bo", [local_src], root, dry_run=True)
            self.assertEqual([p.name for p in planned], ["3.webp"])
            self.assertFalse(planned[0].exists())

            written = save_local_recipe_photos("pho-bo", [local_src], root)
            self.assertEqual([p.name for p in written], ["3.webp"])
            self.assertTrue(written[0].exists())


if __name__ == "__main__":
    unittest.main()
