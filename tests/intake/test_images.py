"""Tests for WebP conversion, EXIF/GPS stripping, orientation, and warning handling."""

import contextlib
import io
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from PIL import Image

from scripts.intake import add_photo
from scripts.intake.images import (
    apply_local_recipe_photos,
    audit_images_root,
    delete_local_recipe_photo,
    ingest_recipe_photos,
    next_image_index,
    process_image_bytes,
)


def _make_jpeg_with_exif(
    width: int,
    height: int,
    orientation: int = 6,
    color: tuple[int, int, int] = (180, 90, 60),
) -> bytes:
    img = Image.new("RGB", (width, height), color=color)
    exif = Image.Exif()
    exif[271] = "TestPhone"
    exif[274] = orientation  # Orientation = Rotate 90 CW (270 CCW in raw)
    exif[34853] = {1: "N", 2: (10.0, 20.0, 30.0)}  # GPSInfo
    buf = io.BytesIO()
    img.save(buf, format="JPEG", exif=exif.tobytes())
    return buf.getvalue()


def _make_asymmetric_png_bytes(width: int = 40, height: int = 20) -> bytes:
    """Create a PNG with a red top-left block so CW rotation direction is testable."""
    img = Image.new("RGB", (width, height), color=(20, 40, 200))
    for x in range(10):
        for y in range(10):
            img.putpixel((x, y), (240, 20, 20))
    buf = io.BytesIO()
    img.save(buf, format="PNG")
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
            planned = apply_local_recipe_photos("pho-bo", [local_src], root, dry_run=True).saved_paths
            self.assertEqual([p.name for p in planned], ["3.webp"])
            self.assertFalse(planned[0].exists())

            written = apply_local_recipe_photos("pho-bo", [local_src], root).saved_paths
            self.assertEqual([p.name for p in written], ["3.webp"])
            self.assertTrue(written[0].exists())

    def test_process_image_bytes_rotates_clockwise_after_exif_transpose(self) -> None:
        raw = _make_asymmetric_png_bytes(40, 20)
        with tempfile.TemporaryDirectory() as tmp:
            dest_90 = Path(tmp) / "r90.webp"
            process_image_bytes(raw, dest_90, rotate_cw=90)
            with Image.open(dest_90) as out90:
                self.assertEqual(out90.size, (20, 40))
                # Top-left (0, 0) rotated 90 CW moves to top-right (19, 0)
                r, g, b = out90.getpixel((17, 2))
                self.assertGreater(r, 180)
                self.assertLess(b, 80)

            dest_180 = Path(tmp) / "r180.webp"
            process_image_bytes(raw, dest_180, rotate_cw=180)
            with Image.open(dest_180) as out180:
                self.assertEqual(out180.size, (40, 20))
                r, g, b = out180.getpixel((37, 17))
                self.assertGreater(r, 180)
                self.assertLess(b, 80)

            dest_270 = Path(tmp) / "r270.webp"
            process_image_bytes(raw, dest_270, rotate_cw=270)
            with Image.open(dest_270) as out270:
                self.assertEqual(out270.size, (20, 40))
                r, g, b = out270.getpixel((2, 37))
                self.assertGreater(r, 180)
                self.assertLess(b, 80)

            with self.assertRaises(ValueError):
                process_image_bytes(raw, Path(tmp) / "bad.webp", rotate_cw=45)

    def test_slot_replace_overwrites_target_slot_only(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src_a = root / "a.jpg"
            src_b = root / "b.jpg"
            src_new = root / "new.jpg"
            src_a.write_bytes(_make_jpeg_with_exif(120, 80, orientation=1, color=(10, 20, 30)))
            src_b.write_bytes(_make_jpeg_with_exif(120, 80, orientation=1, color=(40, 50, 60)))
            src_new.write_bytes(_make_jpeg_with_exif(80, 120, orientation=1, color=(200, 10, 10)))

            apply_local_recipe_photos("banh-bao", [src_a, src_b], root)
            first_bytes = (root / "banh-bao" / "1.webp").read_bytes()

            dry = apply_local_recipe_photos("banh-bao", [src_new], root, slot=2, dry_run=True)
            self.assertEqual([p.name for p in dry.saved_paths], ["2.webp"])
            self.assertEqual([p.name for p in dry.replaced_paths], ["2.webp"])
            self.assertEqual(dry.removed_paths, [])
            with Image.open(root / "banh-bao" / "2.webp") as before:
                self.assertEqual(before.size, (120, 80))
                self.assertLess(before.getpixel((60, 40))[0], 80)

            res = apply_local_recipe_photos("banh-bao", [src_new], root, slot=2, rotate_cw=90)
            self.assertEqual([p.name for p in res.replaced_paths], ["2.webp"])
            self.assertEqual((root / "banh-bao" / "1.webp").read_bytes(), first_bytes)
            with Image.open(root / "banh-bao" / "2.webp") as after:
                self.assertEqual(after.size, (120, 80))
                r, g, b = after.getpixel((60, 40))
                self.assertGreater(r, 150)
                self.assertLess(g, 60)
                self.assertLess(b, 60)

            with self.assertRaises(FileNotFoundError):
                apply_local_recipe_photos("banh-bao", [src_new], root, slot=3)
            with self.assertRaises(ValueError):
                apply_local_recipe_photos("banh-bao", [src_new, src_a], root, slot=2)

    def test_replace_all_overwrites_and_prunes_trailing_slots(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src_1 = root / "1.jpg"
            src_2 = root / "2.jpg"
            src_3 = root / "3.jpg"
            src_rep = root / "rep.jpg"
            for src in (src_1, src_2, src_3):
                src.write_bytes(_make_jpeg_with_exif(100, 80, orientation=1))
            src_rep.write_bytes(_make_jpeg_with_exif(90, 90, orientation=1, color=(20, 200, 20)))

            apply_local_recipe_photos("pho-bo", [src_1, src_2, src_3], root)
            non_canonical = root / "pho-bo" / "notes.txt"
            non_canonical.write_text("keep-me", encoding="utf-8")

            dry = apply_local_recipe_photos("pho-bo", [src_rep], root, replace_all=True, dry_run=True)
            self.assertEqual([p.name for p in dry.saved_paths], ["1.webp"])
            self.assertEqual([p.name for p in dry.replaced_paths], ["1.webp"])
            self.assertEqual([p.name for p in dry.removed_paths], ["2.webp", "3.webp"])
            self.assertTrue((root / "pho-bo" / "3.webp").exists())

            res = apply_local_recipe_photos("pho-bo", [src_rep], root, replace_all=True)
            self.assertEqual([p.name for p in res.saved_paths], ["1.webp"])
            self.assertEqual([p.name for p in res.removed_paths], ["2.webp", "3.webp"])
            self.assertTrue((root / "pho-bo" / "1.webp").exists())
            self.assertFalse((root / "pho-bo" / "2.webp").exists())
            self.assertFalse((root / "pho-bo" / "3.webp").exists())
            self.assertTrue(non_canonical.exists())
            with Image.open(root / "pho-bo" / "1.webp") as img:
                self.assertEqual(img.size, (90, 90))

    def test_batch_failure_leaves_existing_files_untouched_and_cleans_stage(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            good = root / "good.jpg"
            bad = root / "bad.jpg"
            good.write_bytes(_make_jpeg_with_exif(100, 80, orientation=1))
            bad.write_bytes(b"corrupt-image-bytes")

            # New folder batch failure leaves no files or empty directory behind
            with self.assertRaises(Exception):
                apply_local_recipe_photos("new-dish", [good, bad], root)
            self.assertFalse((root / "new-dish").exists())

            # Existing folder replace_all failure preserves existing 1.webp and 2.webp
            apply_local_recipe_photos("existing-dish", [good, good], root)
            orig_1 = (root / "existing-dish" / "1.webp").read_bytes()
            orig_2 = (root / "existing-dish" / "2.webp").read_bytes()
            with self.assertRaises(Exception):
                apply_local_recipe_photos("existing-dish", [good, bad], root, replace_all=True)
            self.assertEqual((root / "existing-dish" / "1.webp").read_bytes(), orig_1)
            self.assertEqual((root / "existing-dish" / "2.webp").read_bytes(), orig_2)
            self.assertEqual(
                sorted(p.name for p in (root / "existing-dish").iterdir()),
                ["1.webp", "2.webp"],
            )

            # Empty or oversized file rejected during pre-flight even in dry_run
            empty_file = root / "empty.jpg"
            empty_file.write_bytes(b"")
            with self.assertRaises(ValueError):
                apply_local_recipe_photos("existing-dish", [empty_file], root, dry_run=True)

            with mock.patch("scripts.intake.images.MAX_IMAGE_BYTES", 10):
                with self.assertRaises(ValueError):
                    apply_local_recipe_photos("existing-dish", [good], root, dry_run=True)

    def test_add_photo_cli_slot_replace_all_and_rotate(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src_1 = root / "s1.jpg"
            src_2 = root / "s2.jpg"
            src_1.write_bytes(_make_jpeg_with_exif(100, 60, orientation=1))
            src_2.write_bytes(_make_jpeg_with_exif(80, 50, orientation=1))

            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                rc = add_photo.main(
                    ["Pho Bo", str(src_1), str(src_2), "--images-root", str(root)]
                )
            self.assertEqual(rc, 0)
            self.assertIn("Saved ", out.getvalue())

            out_slot = io.StringIO()
            with contextlib.redirect_stdout(out_slot):
                rc = add_photo.main(
                    [
                        "pho-bo",
                        str(src_1),
                        "--images-root",
                        str(root),
                        "--slot",
                        "2",
                        "--rotate",
                        "90",
                        "--dry-run",
                    ]
                )
            self.assertEqual(rc, 0)
            self.assertIn("Planned replace ", out_slot.getvalue())

            out_rep = io.StringIO()
            with contextlib.redirect_stdout(out_rep):
                rc = add_photo.main(
                    [
                        "pho-bo",
                        str(src_2),
                        "--images-root",
                        str(root),
                        "--replace-all",
                        "--rotate",
                        "270",
                    ]
                )
            self.assertEqual(rc, 0)
            self.assertIn("Replaced ", out_rep.getvalue())
            self.assertIn("Removed ", out_rep.getvalue())
            with Image.open(root / "pho-bo" / "1.webp") as img:
                self.assertEqual(img.size, (50, 80))

    def test_delete_slot_renumbers_remaining_and_prunes_empty_dir(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src_1 = root / "s1.jpg"
            src_2 = root / "s2.jpg"
            src_3 = root / "s3.jpg"
            src_1.write_bytes(_make_jpeg_with_exif(100, 80, orientation=1, color=(10, 20, 200)))
            src_2.write_bytes(_make_jpeg_with_exif(100, 80, orientation=1, color=(200, 10, 10)))
            src_3.write_bytes(_make_jpeg_with_exif(100, 80, orientation=1, color=(10, 200, 10)))

            apply_local_recipe_photos("bun-bo", [src_1, src_2, src_3], root)
            bytes_1 = (root / "bun-bo" / "1.webp").read_bytes()
            bytes_3 = (root / "bun-bo" / "3.webp").read_bytes()

            dry = delete_local_recipe_photo("bun-bo", 2, root, dry_run=True)
            self.assertEqual([p.name for p in dry.removed_paths], ["2.webp"])
            self.assertEqual([(a.name, b.name) for a, b in dry.renamed_paths], [("3.webp", "2.webp")])
            self.assertIsNone(dry.removed_dir)
            self.assertTrue((root / "bun-bo" / "3.webp").exists())

            out_del = io.StringIO()
            with contextlib.redirect_stdout(out_del):
                rc = add_photo.main(
                    ["bun-bo", "--images-root", str(root), "--delete-slot", "2"]
                )
            self.assertEqual(rc, 0)
            self.assertIn("Removed ", out_del.getvalue())
            self.assertIn("Renamed ", out_del.getvalue())
            self.assertEqual((root / "bun-bo" / "1.webp").read_bytes(), bytes_1)
            self.assertEqual((root / "bun-bo" / "2.webp").read_bytes(), bytes_3)
            self.assertFalse((root / "bun-bo" / "3.webp").exists())

            # Delete slot 2 -> leaves only 1.webp; then dry-run & delete slot 1 removes empty dir
            delete_local_recipe_photo("bun-bo", 2, root)
            dry_last = delete_local_recipe_photo("bun-bo", 1, root, dry_run=True)
            self.assertEqual(dry_last.removed_dir, root / "bun-bo")
            self.assertTrue((root / "bun-bo").is_dir())

            out_last = io.StringIO()
            with contextlib.redirect_stdout(out_last):
                rc = add_photo.main(
                    ["bun-bo", "--images-root", str(root), "--delete-slot", "1"]
                )
            self.assertEqual(rc, 0)
            self.assertIn("Removed empty dir ", out_last.getvalue())
            self.assertFalse((root / "bun-bo").exists())

    def test_delete_slot_preserves_dir_with_non_canonical_files_and_validates(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src_1 = root / "s1.jpg"
            src_1.write_bytes(_make_jpeg_with_exif(100, 80, orientation=1))
            apply_local_recipe_photos("cha-gio", [src_1], root)
            notes = root / "cha-gio" / "notes.txt"
            notes.write_text("keep", encoding="utf-8")

            res = delete_local_recipe_photo("cha-gio", 1, root)
            self.assertIsNone(res.removed_dir)
            self.assertTrue(notes.exists())
            self.assertFalse((root / "cha-gio" / "1.webp").exists())

            with self.assertRaises(FileNotFoundError):
                delete_local_recipe_photo("cha-gio", 1, root)
            with self.assertRaises(ValueError):
                delete_local_recipe_photo("cha-gio", 0, root)
            with contextlib.redirect_stderr(io.StringIO()):
                with self.assertRaises(SystemExit):
                    add_photo.main(["cha-gio", str(src_1), "--delete-slot", "1"])
                with self.assertRaises(SystemExit):
                    add_photo.main(["cha-gio", "--delete-slot", "1", "--rotate", "90"])
                with self.assertRaises(SystemExit):
                    add_photo.main(["cha-gio"])

    def test_ingest_rejects_invalid_slug_and_process_rejects_empty_or_oversized(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with self.assertRaises(ValueError):
                ingest_recipe_photos("../escape", ["id-1"], lambda _fid: b"x", root)
            with self.assertRaises(ValueError):
                process_image_bytes(b"", root / "empty.webp")
            with self.assertRaises(ValueError):
                process_image_bytes(b"x" * 20, root / "big.webp", max_bytes=10)


if __name__ == "__main__":
    unittest.main()
