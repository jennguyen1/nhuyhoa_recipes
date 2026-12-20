"""Local CLI helper to convert, append, replace, or delete recipe photos."""

from __future__ import annotations

import argparse
import sys
from pathlib import Path
from typing import Sequence

from .images import apply_local_recipe_photos, delete_local_recipe_photo
from .slugify import slugify_recipe_title


def main(argv: Sequence[str] | None = None) -> int:
    """Convert, append, replace, or delete `public/images/<slug>/<n>.webp` photos."""
    parser = argparse.ArgumentParser(
        prog="python -m scripts.intake.add_photo",
        description=(
            "Convert local photo(s) to EXIF-stripped WebP and append, replace, or delete "
            "them under public/images/<slug>/<n>.webp for an existing recipe."
        ),
    )
    parser.add_argument(
        "recipe",
        help="Recipe slug (e.g. 'banh-flan-ca-phe') or recipe title.",
    )
    parser.add_argument(
        "photos",
        nargs="*",
        type=Path,
        help="One or more local image files (.jpg, .png, .heic, .webp, etc.); omit with --delete-slot.",
    )
    parser.add_argument(
        "--images-root",
        type=Path,
        default=Path("public/images"),
        help="Root directory for per-slug WebP folders (default: public/images).",
    )
    mode_group = parser.add_mutually_exclusive_group()
    mode_group.add_argument(
        "--slot",
        type=int,
        default=None,
        help="Replace existing <N>.webp slot (requires 1 photo and existing <N>.webp).",
    )
    mode_group.add_argument(
        "--replace-all",
        action="store_true",
        help="Replace all existing <n>.webp photos (1..k) and remove trailing slots (>k).",
    )
    mode_group.add_argument(
        "--delete-slot",
        type=int,
        default=None,
        help="Delete existing <N>.webp slot, renumber higher slots down, and prune empty slug dir.",
    )
    parser.add_argument(
        "--rotate",
        type=int,
        choices=(90, 180, 270),
        default=0,
        help="Extra clockwise rotation in degrees applied after EXIF transposition (90, 180, 270).",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Validate inputs and print planned destination changes without writing or deleting files.",
    )
    args = parser.parse_args(argv)

    slug = slugify_recipe_title(args.recipe)
    if not slug:
        parser.error("Recipe argument produced an empty slug.")

    if args.delete_slot is not None:
        if args.photos:
            parser.error("--delete-slot does not take photo file arguments.")
        if args.rotate != 0:
            parser.error("--rotate cannot be used with --delete-slot.")
    elif not args.photos:
        parser.error("Provide at least one photo file (or use --delete-slot).")

    try:
        if args.delete_slot is not None:
            result = delete_local_recipe_photo(
                slug,
                args.delete_slot,
                args.images_root,
                dry_run=args.dry_run,
            )
        else:
            result = apply_local_recipe_photos(
                slug,
                args.photos,
                args.images_root,
                slot=args.slot,
                replace_all=args.replace_all,
                rotate_cw=args.rotate,
                dry_run=args.dry_run,
            )
    except Exception as exc:
        print(f"Error: {exc}", file=sys.stderr)
        return 1

    replaced_set = set(result.replaced_paths)
    for dest_path in result.saved_paths:
        if dest_path in replaced_set:
            label = "Planned replace" if args.dry_run else "Replaced"
        else:
            label = "Planned" if args.dry_run else "Saved"
        print(f"{label} {dest_path}")

    for rem_path in result.removed_paths:
        label = "Planned remove" if args.dry_run else "Removed"
        print(f"{label} {rem_path}")

    for src_path, dst_path in result.renamed_paths:
        label = "Planned rename" if args.dry_run else "Renamed"
        print(f"{label} {src_path} -> {dst_path}")

    if result.removed_dir is not None:
        label = "Planned remove empty dir" if args.dry_run else "Removed empty dir"
        print(f"{label} {result.removed_dir}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
