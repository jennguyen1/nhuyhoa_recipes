"""Drive photo conversion to EXIF-stripped WebP and orphan directory checks."""

from __future__ import annotations

import io
import re
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Iterable, Sequence

MAX_LONG_EDGE = 1600
WEBP_QUALITY = 82
MAX_IMAGE_BYTES = 25 * 1024 * 1024
MAX_IMAGE_PIXELS = 40_000_000
_CANONICAL_WEBP_RE = re.compile(r"^[1-9]\d*\.webp$")


@dataclass(frozen=True)
class ImageAuditResult:
    """Issues detected when auditing `images_root` against known `db_slugs`."""

    orphaned_dirs: list[Path]
    loose_files: list[Path]
    empty_dirs: list[Path]
    non_conforming_entries: list[Path]


def process_image_bytes(
    raw_bytes: bytes,
    dest_path: Path,
    *,
    max_long_edge: int = MAX_LONG_EDGE,
    quality: int = WEBP_QUALITY,
    max_bytes: int = MAX_IMAGE_BYTES,
) -> Path:
    """Validate, transpose EXIF orientation, resize, strip EXIF, and save as WebP."""
    if not raw_bytes:
        raise ValueError("Image payload is empty.")
    if len(raw_bytes) > max_bytes:
        raise ValueError(
            f"Image exceeds max allowed size ({len(raw_bytes)} > {max_bytes} bytes)."
        )

    from PIL import Image, ImageOps

    try:
        import pillow_heif

        pillow_heif.register_heif_opener()
    except ImportError:
        pass

    Image.MAX_IMAGE_PIXELS = MAX_IMAGE_PIXELS

    dest_path.parent.mkdir(parents=True, exist_ok=True)
    tmp_path = dest_path.with_suffix(".webp.tmp")

    try:
        with Image.open(io.BytesIO(raw_bytes)) as opened:
            transposed = ImageOps.exif_transpose(opened)
            has_alpha = transposed.mode in ("RGBA", "LA") or (
                transposed.mode == "P" and "transparency" in transposed.info
            )
            converted = transposed.convert("RGBA" if has_alpha else "RGB")
            converted.thumbnail(
                (max_long_edge, max_long_edge),
                Image.Resampling.LANCZOS,
            )
            # Omit `exif` so GPS/camera metadata is stripped from output WebP.
            converted.save(tmp_path, format="WEBP", quality=quality, method=6)
        tmp_path.replace(dest_path)
    except Exception:
        if tmp_path.exists():
            tmp_path.unlink()
        raise

    return dest_path


def next_image_index(target_dir: Path) -> int:
    """Return the next 1-based `<n>.webp` index for `target_dir`."""
    if not target_dir.is_dir():
        return 1
    existing_indices = [
        int(entry.stem)
        for entry in target_dir.iterdir()
        if entry.is_file() and _CANONICAL_WEBP_RE.match(entry.name)
    ]
    return max(existing_indices) + 1 if existing_indices else 1


def ingest_recipe_photos(
    slug: str,
    photo_file_ids: Iterable[str],
    download_fn: Callable[[str], bytes],
    images_root: Path,
) -> tuple[list[Path], list[str]]:
    """Download and convert recipe photos into `images_root/<slug>/<n>.webp`.

    Appends after any existing `<n>.webp` files. Failed downloads or
    corrupt/unsupported images log warnings and are skipped so the recipe
    itself is still ingested.
    """
    saved_paths: list[Path] = []
    warnings: list[str] = []
    target_dir = images_root / slug
    next_index = next_image_index(target_dir)

    for file_id in photo_file_ids:
        dest_path = target_dir / f"{next_index}.webp"
        try:
            raw_bytes = download_fn(file_id)
            process_image_bytes(raw_bytes, dest_path)
            saved_paths.append(dest_path)
            next_index += 1
        except Exception as exc:
            warnings.append(
                f"Photo '{file_id}' for '{slug}' skipped ({type(exc).__name__}: {exc})."
            )

    return saved_paths, warnings


def save_local_recipe_photos(
    slug: str,
    source_paths: Sequence[Path],
    images_root: Path,
    *,
    dry_run: bool = False,
) -> list[Path]:
    """Convert local image files into `images_root/<slug>/<n>.webp`."""
    if not re.fullmatch(r"[a-z0-9-]+", slug):
        raise ValueError(f"Invalid recipe slug: {slug!r}")
    if not source_paths:
        raise ValueError("Provide at least one image file.")

    for src in source_paths:
        if not src.is_file():
            raise FileNotFoundError(f"Image file not found: {src}")

    target_dir = images_root / slug
    next_index = next_image_index(target_dir)
    planned_paths = [
        target_dir / f"{next_index + offset}.webp"
        for offset in range(len(source_paths))
    ]
    if dry_run:
        return planned_paths

    saved_paths: list[Path] = []
    for src, dest_path in zip(source_paths, planned_paths):
        process_image_bytes(src.read_bytes(), dest_path)
        saved_paths.append(dest_path)
    return saved_paths


def audit_images_root(
    images_root: Path, db_slugs: set[str]
) -> ImageAuditResult:
    """Inspect `images_root` for unlinked, empty, loose, or misnamed assets."""
    if not images_root.exists():
        return ImageAuditResult(
            orphaned_dirs=[],
            loose_files=[],
            empty_dirs=[],
            non_conforming_entries=[],
        )

    orphaned_dirs: list[Path] = []
    loose_files: list[Path] = []
    empty_dirs: list[Path] = []
    non_conforming_entries: list[Path] = []

    for entry in sorted(images_root.iterdir()):
        if not entry.is_dir():
            loose_files.append(entry)
            continue

        children = sorted(entry.iterdir())
        if entry.name not in db_slugs:
            orphaned_dirs.append(entry)
        elif not children:
            empty_dirs.append(entry)

        for child in children:
            if not child.is_file() or not _CANONICAL_WEBP_RE.match(child.name):
                non_conforming_entries.append(child)

    return ImageAuditResult(
        orphaned_dirs=orphaned_dirs,
        loose_files=loose_files,
        empty_dirs=empty_dirs,
        non_conforming_entries=non_conforming_entries,
    )


def find_orphaned_image_dirs(
    images_root: Path, db_slugs: set[str]
) -> list[Path]:
    """Return `images_root/<slug>/` directories whose name is not in `db_slugs`."""
    return audit_images_root(images_root, db_slugs).orphaned_dirs
