"""Drive photo conversion to EXIF-stripped WebP and orphan directory checks."""

from __future__ import annotations

import io
from pathlib import Path
from typing import Callable, Iterable

MAX_LONG_EDGE = 1600
WEBP_QUALITY = 82
MAX_IMAGE_BYTES = 25 * 1024 * 1024
MAX_IMAGE_PIXELS = 40_000_000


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


def ingest_recipe_photos(
    slug: str,
    photo_file_ids: Iterable[str],
    download_fn: Callable[[str], bytes],
    images_root: Path,
) -> tuple[list[Path], list[str]]:
    """Download and convert recipe photos into `images_root/<slug>/<n>.webp`.

    Failed downloads or corrupt/unsupported images log warnings and are skipped
    so the recipe itself is still ingested.
    """
    saved_paths: list[Path] = []
    warnings: list[str] = []
    target_dir = images_root / slug
    next_index = 1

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


def find_orphaned_image_dirs(
    images_root: Path, db_slugs: set[str]
) -> list[Path]:
    """Return `images_root/<slug>/` directories whose name is not in `db_slugs`."""
    if not images_root.exists():
        return []
    return sorted(
        entry
        for entry in images_root.iterdir()
        if entry.is_dir() and entry.name not in db_slugs
    )
