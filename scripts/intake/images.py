"""Drive photo conversion to EXIF-stripped WebP and orphan directory checks."""

from __future__ import annotations

import io
import logging
import re
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Iterable, Sequence
from uuid import uuid4

logger = logging.getLogger(__name__)
_DECODERS_INITIALIZED = False

MAX_LONG_EDGE = 1600
WEBP_QUALITY = 82
MAX_IMAGE_BYTES = 25 * 1024 * 1024
MAX_IMAGE_PIXELS = 40_000_000
VALID_ROTATIONS_CW = (0, 90, 180, 270)
_CANONICAL_WEBP_RE = re.compile(r"^[1-9]\d*\.webp$")


@dataclass(frozen=True)
class ImageAuditResult:
    """Issues detected when auditing `images_root` against known `db_slugs`."""

    orphaned_dirs: list[Path]
    loose_files: list[Path]
    empty_dirs: list[Path]
    non_conforming_entries: list[Path]


@dataclass(frozen=True)
class LocalPhotoResult:
    """Result of applying local photo additions, replacements, or deletions for one recipe."""

    saved_paths: list[Path]
    replaced_paths: list[Path]
    removed_paths: list[Path]
    renamed_paths: tuple[tuple[Path, Path], ...] = ()
    removed_dir: Path | None = None


def _ensure_image_decoders():
    """Initialize Pillow pixel limit and optional HEIF opener once per process."""
    global _DECODERS_INITIALIZED
    from PIL import Image, ImageOps

    if not _DECODERS_INITIALIZED:
        Image.MAX_IMAGE_PIXELS = MAX_IMAGE_PIXELS
        try:
            import pillow_heif

            pillow_heif.register_heif_opener()
        except ImportError:
            logger.warning(
                "pillow-heif is not installed; HEIC/HEIF photos cannot be decoded."
            )
        _DECODERS_INITIALIZED = True
    return Image, ImageOps


def _validate_slug(slug: str) -> None:
    if not re.fullmatch(r"[a-z0-9-]+", slug):
        raise ValueError(f"Invalid recipe slug: {slug!r}")


def process_image_bytes(
    raw_bytes: bytes,
    dest_path: Path,
    *,
    max_long_edge: int = MAX_LONG_EDGE,
    quality: int = WEBP_QUALITY,
    max_bytes: int = MAX_IMAGE_BYTES,
    rotate_cw: int = 0,
) -> Path:
    """Validate, transpose EXIF orientation, optionally rotate CW, resize, strip EXIF, and save as WebP."""
    if rotate_cw not in VALID_ROTATIONS_CW:
        raise ValueError(
            f"Unsupported clockwise rotation {rotate_cw!r}; expected one of {VALID_ROTATIONS_CW}."
        )
    if not raw_bytes:
        raise ValueError("Image payload is empty.")
    if len(raw_bytes) > max_bytes:
        raise ValueError(
            f"Image exceeds max allowed size ({len(raw_bytes)} > {max_bytes} bytes)."
        )

    Image, ImageOps = _ensure_image_decoders()

    dest_path.parent.mkdir(parents=True, exist_ok=True)
    tmp_path = dest_path.with_suffix(".webp.tmp")

    try:
        with Image.open(io.BytesIO(raw_bytes)) as opened:
            transposed = ImageOps.exif_transpose(opened)
            if rotate_cw == 90:
                transposed = transposed.transpose(Image.Transpose.ROTATE_270)
            elif rotate_cw == 180:
                transposed = transposed.transpose(Image.Transpose.ROTATE_180)
            elif rotate_cw == 270:
                transposed = transposed.transpose(Image.Transpose.ROTATE_90)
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


def _canonical_webp_files(target_dir: Path) -> list[tuple[int, Path]]:
    if not target_dir.is_dir():
        return []
    entries = [
        (int(entry.stem), entry)
        for entry in target_dir.iterdir()
        if entry.is_file() and _CANONICAL_WEBP_RE.match(entry.name)
    ]
    entries.sort(key=lambda item: item[0])
    return entries


def next_image_index(target_dir: Path) -> int:
    """Return the next 1-based `<n>.webp` index for `target_dir`."""
    existing = _canonical_webp_files(target_dir)
    return existing[-1][0] + 1 if existing else 1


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
    _validate_slug(slug)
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


def apply_local_recipe_photos(
    slug: str,
    source_paths: Sequence[Path],
    images_root: Path,
    *,
    slot: int | None = None,
    replace_all: bool = False,
    rotate_cw: int = 0,
    dry_run: bool = False,
) -> LocalPhotoResult:
    """Validate, stage, and apply local photo additions or replacements."""
    _validate_slug(slug)
    if not source_paths:
        raise ValueError("Provide at least one image file.")
    if slot is not None and replace_all:
        raise ValueError("Cannot combine slot replacement with replace_all.")
    if rotate_cw not in VALID_ROTATIONS_CW:
        raise ValueError(
            f"Unsupported clockwise rotation {rotate_cw!r}; expected one of {VALID_ROTATIONS_CW}."
        )

    for src in source_paths:
        if not src.is_file():
            raise FileNotFoundError(f"Image file not found: {src}")
        file_size = src.stat().st_size
        if file_size == 0:
            raise ValueError(f"Image file is empty: {src}")
        if file_size > MAX_IMAGE_BYTES:
            raise ValueError(
                f"Image exceeds max allowed size ({file_size} > {MAX_IMAGE_BYTES} bytes): {src}"
            )

    target_dir = images_root / slug
    existing_entries = _canonical_webp_files(target_dir)

    if slot is not None:
        if slot < 1:
            raise ValueError(f"Slot must be >= 1 (got {slot}).")
        if len(source_paths) != 1:
            raise ValueError("--slot requires exactly one image file.")
        dest_path = target_dir / f"{slot}.webp"
        if not dest_path.is_file():
            raise FileNotFoundError(
                f"Slot {slot} does not exist for '{slug}': {dest_path}"
            )
        planned_paths = [dest_path]
        replaced_paths = [dest_path]
        removed_paths: list[Path] = []
    elif replace_all:
        planned_paths = [
            target_dir / f"{idx}.webp"
            for idx in range(1, len(source_paths) + 1)
        ]
        existing_indices = {idx for idx, _ in existing_entries}
        replaced_paths = [
            path
            for idx, path in enumerate(planned_paths, start=1)
            if idx in existing_indices
        ]
        removed_paths = [
            path for idx, path in existing_entries if idx > len(source_paths)
        ]
    else:
        start_index = existing_entries[-1][0] + 1 if existing_entries else 1
        planned_paths = [
            target_dir / f"{start_index + offset}.webp"
            for offset in range(len(source_paths))
        ]
        replaced_paths = []
        removed_paths = []

    if dry_run:
        return LocalPhotoResult(
            saved_paths=planned_paths,
            replaced_paths=replaced_paths,
            removed_paths=removed_paths,
        )

    created_dir = not target_dir.exists()
    target_dir.mkdir(parents=True, exist_ok=True)
    staged_paths: list[Path] = []
    try:
        for idx, src in enumerate(source_paths):
            stage_path = target_dir / f".stage-{idx}-{uuid4().hex[:8]}.webp"
            process_image_bytes(src.read_bytes(), stage_path, rotate_cw=rotate_cw)
            staged_paths.append(stage_path)

        for stage_path, dest_path in zip(staged_paths, planned_paths):
            stage_path.replace(dest_path)
        for stale_path in removed_paths:
            stale_path.unlink()
    except Exception:
        for stage_path in staged_paths:
            if stage_path.exists():
                stage_path.unlink()
        if created_dir and target_dir.is_dir() and not any(target_dir.iterdir()):
            target_dir.rmdir()
        raise

    return LocalPhotoResult(
        saved_paths=planned_paths,
        replaced_paths=replaced_paths,
        removed_paths=removed_paths,
    )


def save_local_recipe_photos(
    slug: str,
    source_paths: Sequence[Path],
    images_root: Path,
    *,
    slot: int | None = None,
    replace_all: bool = False,
    rotate_cw: int = 0,
    dry_run: bool = False,
) -> list[Path]:
    """Convert local image files into `images_root/<slug>/<n>.webp`."""
    return apply_local_recipe_photos(
        slug,
        source_paths,
        images_root,
        slot=slot,
        replace_all=replace_all,
        rotate_cw=rotate_cw,
        dry_run=dry_run,
    ).saved_paths


def delete_local_recipe_photo(
    slug: str,
    slot: int,
    images_root: Path,
    *,
    dry_run: bool = False,
) -> LocalPhotoResult:
    """Delete `<slot>.webp`, renumber higher slots down, and remove empty slug dir."""
    _validate_slug(slug)
    if slot < 1:
        raise ValueError(f"Slot must be >= 1 (got {slot}).")

    target_dir = images_root / slug
    slot_path = target_dir / f"{slot}.webp"
    if not slot_path.is_file():
        raise FileNotFoundError(
            f"Slot {slot} does not exist for '{slug}': {slot_path}"
        )

    existing_entries = _canonical_webp_files(target_dir)
    remaining = [path for idx, path in existing_entries if idx != slot]
    target_paths = [
        target_dir / f"{new_idx}.webp"
        for new_idx in range(1, len(remaining) + 1)
    ]
    renamed_paths = tuple(
        (src, dst) for src, dst in zip(remaining, target_paths) if src != dst
    )
    will_be_empty_dir = not remaining and all(
        entry == slot_path for entry in target_dir.iterdir()
    )
    removed_dir = target_dir if will_be_empty_dir else None

    if dry_run:
        return LocalPhotoResult(
            saved_paths=[],
            replaced_paths=[],
            removed_paths=[slot_path],
            renamed_paths=renamed_paths,
            removed_dir=removed_dir,
        )

    slot_path.unlink()
    for src_path, dst_path in renamed_paths:
        src_path.replace(dst_path)

    if not any(target_dir.iterdir()):
        target_dir.rmdir()
        removed_dir = target_dir
    else:
        removed_dir = None

    return LocalPhotoResult(
        saved_paths=[],
        replaced_paths=[],
        removed_paths=[slot_path],
        renamed_paths=renamed_paths,
        removed_dir=removed_dir,
    )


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
