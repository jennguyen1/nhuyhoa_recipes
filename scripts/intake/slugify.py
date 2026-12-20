"""Canonical recipe title slugification matching `src/lib/recipes.ts`."""

from __future__ import annotations

import re
import unicodedata

_TRAILING_PAREN_RE = re.compile(r"\s+\([^()]*\)$")
_NON_ALNUM_RUN_RE = re.compile(r"[^a-z0-9]+")


def slugify_recipe_title(title: str) -> str:
    """Convert a recipe title into its canonical URL and image-folder slug.

    Must stay byte-for-byte aligned with `slugifyRecipeTitle` in `src/lib/recipes.ts`:
    1. Trim leading/trailing whitespace.
    2. Strip a single trailing ` (...)` note at the end of the title.
    3. Unicode NFD decomposition and strip combining marks (`\\u0300-\\u036f`).
    4. Map `đ` / `Đ` to `d` and lowercase.
    5. Strip straight and curly apostrophes (`'` / `’`).
    6. Replace `&` with ` and `.
    7. Collapse non-`[a-z0-9]` runs to `-` and trim leading/trailing `-`.
    """
    stripped = title.strip()
    without_trailing_paren = _TRAILING_PAREN_RE.sub("", stripped)
    nfd = unicodedata.normalize("NFD", without_trailing_paren)
    without_marks = "".join(
        ch for ch in nfd if not (0x0300 <= ord(ch) <= 0x036F)
    )
    normalized = (
        without_marks.replace("đ", "d")
        .replace("Đ", "D")
        .lower()
        .replace("'", "")
        .replace("’", "")
        .replace("&", " and ")
    )
    return _NON_ALNUM_RUN_RE.sub("-", normalized).strip("-")
