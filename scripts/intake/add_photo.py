"""Local CLI helper to convert and append photos for an existing recipe."""

from __future__ import annotations

import argparse
import sys
from pathlib import Path
from typing import Sequence

from .images import save_local_recipe_photos
from .slugify import slugify_recipe_title


def main(argv: Sequence[str] | None = None) -> int:
    """Convert local image files to `public/images/<slug>/<n>.webp`."""
    parser = argparse.ArgumentParser(
        prog="python -m scripts.intake.add_photo",
        description=(
            "Convert local photo(s) to EXIF-stripped WebP and append them under "
            "public/images/<slug>/<n>.webp for an existing recipe."
        ),
    )
    parser.add_argument(
        "recipe",
        help="Recipe slug (e.g. 'banh-flan-ca-phe') or recipe title.",
    )
    parser.add_argument(
        "photos",
        nargs="+",
        type=Path,
        help="One or more local image files (.jpg, .png, .heic, .webp, etc.).",
    )
    parser.add_argument(
        "--images-root",
        type=Path,
        default=Path("public/images"),
        help="Root directory for per-slug WebP folders (default: public/images).",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Validate inputs and print destination paths without writing files.",
    )
    args = parser.parse_args(argv)

    slug = slugify_recipe_title(args.recipe)
    if not slug:
        parser.error("Recipe argument produced an empty slug.")

    try:
        paths = save_local_recipe_photos(
            slug,
            args.photos,
            args.images_root,
            dry_run=args.dry_run,
        )
    except Exception as exc:
        print(f"Error: {exc}", file=sys.stderr)
        return 1

    action = "Planned" if args.dry_run else "Saved"
    for dest_path in paths:
        print(f"{action} {dest_path}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
