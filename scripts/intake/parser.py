"""Google Sheet row validation, text normalization, and Drive ref parsing."""

from __future__ import annotations

import os
import re
from dataclasses import dataclass
from typing import Mapping
from urllib.parse import parse_qs, urlparse

from .slugify import slugify_recipe_title

INGREDIENT_COLUMNS: tuple[tuple[str, str], ...] = (
    ("Ingredients - Meat", "meat"),
    ("Ingredients - Veggie", "veggie"),
    ("Ingredients - Fruit", "fruit"),
    ("Ingredients - Other", "other"),
)

_INGREDIENT_PREFIX_RE = re.compile(r"^[-*•]+\s+")
_INSTRUCTION_PREFIX_RE = re.compile(r"^(?:\d+[.)]|[-*•]+)\s+")
_URL_DRIVE_ID_RE = re.compile(r"^[A-Za-z0-9_-]{10,}$")
_BARE_DRIVE_ID_RE = re.compile(r"^[A-Za-z0-9_-]{20,}$")
_DRIVE_PATH_ID_RE = re.compile(r"/(?:file/d|d)/([A-Za-z0-9_-]{10,})")
_DRIVE_HOSTS = frozenset({"drive.google.com", "docs.google.com"})


@dataclass(frozen=True)
class ParsedRecipe:
    """Normalized recipe ready for MotherDuck insertion and photo download."""

    timestamp: str
    recipe: str
    slug: str
    meal_type: str
    youtube: str
    tags: tuple[str, ...]
    ingredients: tuple[tuple[str, str], ...]
    instructions: tuple[str, ...]
    photo_file_ids: tuple[str, ...]
    invalid_photo_refs: tuple[str, ...] = ()
    ingredient_details: tuple[tuple[str, str, str | None, str | None], ...] = ()


@dataclass(frozen=True)
class ParsedPhotoUpdate:
    """Photo-only addition for an existing MotherDuck recipe."""

    timestamp: str
    recipe: str
    slug: str
    photo_file_ids: tuple[str, ...]
    invalid_photo_refs: tuple[str, ...] = ()
    has_ignored_text_fields: bool = False


@dataclass(frozen=True)
class RowParseResult:
    """Outcome of validating and parsing one Form Responses row."""

    status: str  # "parsed" | "parsed_photo_update" | "skip_*"
    reason: str = ""
    recipe: ParsedRecipe | None = None
    photo_update: ParsedPhotoUpdate | None = None


def _clean_str(value: object) -> str:
    if value is None:
        return ""
    return str(value).strip()


def load_trusted_emails(raw_value: str | None = None) -> set[str]:
    """Load lowercase trusted submitter emails from arg or `TRUSTED_SUBMITTER_EMAILS`."""
    raw = os.environ.get("TRUSTED_SUBMITTER_EMAILS", "") if raw_value is None else raw_value
    return {
        item.strip().lower()
        for item in re.split(r"[,;\r\n]+", raw)
        if item.strip()
    }


def normalize_tag(value: str) -> str:
    """Normalize a tag identically to `normalizeTag` in `src/lib/recipes.ts`."""
    return re.sub(r"\s+", "-", value.strip().lower())


def parse_tags(raw: object) -> tuple[str, ...]:
    """Split comma/newline-delimited tags, normalize, and deduplicate in order."""
    text = _clean_str(raw)
    if not text:
        return ()

    seen: set[str] = set()
    tags: list[str] = []
    for part in re.split(r"[,\r\n]+", text):
        normalized = normalize_tag(part)
        if normalized and normalized not in seen:
            seen.add(normalized)
            tags.append(normalized)
    return tuple(tags)


def _parse_lines(raw: object, prefix_re: re.Pattern[str]) -> tuple[str, ...]:
    """Split newline-delimited entries, strip a leading marker, and drop blanks."""
    text = _clean_str(raw)
    if not text:
        return ()

    lines: list[str] = []
    for raw_line in re.split(r"\r?\n", text):
        cleaned = prefix_re.sub("", raw_line.strip()).strip()
        if cleaned:
            lines.append(cleaned)
    return tuple(lines)


def parse_ingredient_lines(raw: object) -> tuple[str, ...]:
    """Split newline-delimited ingredients, strip pasted bullets, and drop blanks."""
    return _parse_lines(raw, _INGREDIENT_PREFIX_RE)


def parse_ingredient_entry(raw_line: str) -> tuple[str, str | None, str | None]:
    """Parse `ingredient | amount unit` into `(item, amount, unit)`.

    When no `|` separator is present, returns `(raw_line, None, None)`.
    """
    if "|" not in raw_line:
        return raw_line.strip(), None, None

    item_part, rhs_part = raw_line.split("|", 1)
    item = item_part.strip()
    rhs = rhs_part.strip()
    if not rhs:
        return item, None, None

    parts = rhs.split(None, 1)
    amount = parts[0].strip() or None
    unit = parts[1].strip() if len(parts) > 1 and parts[1].strip() else None
    return item, amount, unit


def parse_instruction_lines(raw: object) -> tuple[str, ...]:
    """Split newline-delimited steps, strip pasted numbers/bullets, and drop blanks."""
    return _parse_lines(raw, _INSTRUCTION_PREFIX_RE)


def extract_drive_file_id(ref: str) -> str | None:
    """Extract a Google Drive file ID from common Form upload URLs or bare IDs."""
    token = ref.strip()
    if not token:
        return None
    if _BARE_DRIVE_ID_RE.match(token):
        return token

    parsed = urlparse(token)
    hostname = (parsed.hostname or "").lower()
    if parsed.scheme == "https" and hostname in _DRIVE_HOSTS:
        query_id = parse_qs(parsed.query).get("id")
        if query_id and _URL_DRIVE_ID_RE.match(query_id[0]):
            return query_id[0]
        match = _DRIVE_PATH_ID_RE.search(parsed.path)
        if match:
            return match.group(1)
    return None


def parse_drive_file_ids(raw: object) -> tuple[tuple[str, ...], tuple[str, ...]]:
    """Parse `'Photo(s)'` cell into `(valid_file_ids, invalid_refs)`."""
    text = _clean_str(raw)
    if not text:
        return (), ()

    file_ids: list[str] = []
    invalid: list[str] = []
    seen: set[str] = set()
    for part in re.split(r"[,\r\n]+", text):
        ref = part.strip()
        if not ref:
            continue
        file_id = extract_drive_file_id(ref)
        if file_id:
            if file_id not in seen:
                seen.add(file_id)
                file_ids.append(file_id)
        else:
            invalid.append(ref)
    return tuple(file_ids), tuple(invalid)


_TEXT_UPDATE_COLUMNS: tuple[str, ...] = (
    "Recipe Type",
    "Recipe Tags",
    "Ingredients - Meat",
    "Ingredients - Veggie",
    "Ingredients - Fruit",
    "Ingredients - Other",
    "Instructions",
)


def _validate_photo_update_row(
    row: Mapping[str, object],
    recipe_name: str,
    slug: str,
    existing_slugs: set[str],
) -> RowParseResult:
    if slug not in existing_slugs:
        return RowParseResult(
            status="skip_recipe_not_found",
            reason=f"Cannot update '{slug}': recipe does not exist in database.",
        )

    photo_ids, invalid_photo_refs = parse_drive_file_ids(row.get("Photo(s)"))
    if not photo_ids:
        detail = (
            f" Invalid photo refs: {', '.join(invalid_photo_refs)}."
            if invalid_photo_refs
            else ""
        )
        return RowParseResult(
            status="skip_update_requires_photos",
            reason=(
                "Update mode currently supports photo additions only; "
                f"provide at least one valid Drive link in 'Photo(s)'.{detail}"
            ),
        )

    has_ignored_text_fields = any(_clean_str(row.get(col)) for col in _TEXT_UPDATE_COLUMNS)
    return RowParseResult(
        status="parsed_photo_update",
        photo_update=ParsedPhotoUpdate(
            timestamp=_clean_str(row.get("Timestamp")),
            recipe=recipe_name,
            slug=slug,
            photo_file_ids=photo_ids,
            invalid_photo_refs=invalid_photo_refs,
            has_ignored_text_fields=has_ignored_text_fields,
        ),
    )


def validate_and_parse_row(
    row: Mapping[str, object],
    trusted_emails: set[str],
    existing_slugs: set[str],
) -> RowParseResult:
    """Validate gate rules and reshape one Sheet row into a recipe or photo update."""
    email = _clean_str(row.get("Email Address")).lower()
    if not email or email not in trusted_emails:
        return RowParseResult(
            status="skip_invalid_email",
            reason="Email Address is missing or not in trusted allowlist.",
        )

    mode = _clean_str(row.get("New or Update")).lower()
    if mode not in ("new", "update"):
        return RowParseResult(
            status="skip_unsupported_mode",
            reason=(
                f"New or Update is {_clean_str(row.get('New or Update'))!r}; "
                "expected 'New' or 'Update'."
            ),
        )

    recipe_name = _clean_str(row.get("Recipe Name"))
    if not recipe_name:
        return RowParseResult(
            status="skip_invalid_recipe",
            reason="Recipe Name is empty.",
        )

    slug = slugify_recipe_title(recipe_name)
    if not slug:
        return RowParseResult(
            status="skip_invalid_recipe",
            reason="Recipe Name produces an empty slug.",
        )

    if mode == "update":
        return _validate_photo_update_row(row, recipe_name, slug, existing_slugs)

    if slug in existing_slugs:
        return RowParseResult(
            status="skip_duplicate_slug",
            reason=f"Slug '{slug}' already exists.",
        )

    meal_type = _clean_str(row.get("Recipe Type")).lower()
    if not meal_type:
        return RowParseResult(
            status="skip_invalid_recipe",
            reason="Recipe Type is empty.",
        )

    ingredients: list[tuple[str, str]] = []
    ingredient_details: list[tuple[str, str, str | None, str | None]] = []
    for col_name, i_type in INGREDIENT_COLUMNS:
        for raw_item in parse_ingredient_lines(row.get(col_name)):
            item, amount, unit = parse_ingredient_entry(raw_item)
            if item:
                ingredients.append((i_type, item))
                ingredient_details.append((i_type, item, amount, unit))

    instructions = parse_instruction_lines(row.get("Instructions"))
    if not ingredients and not instructions:
        return RowParseResult(
            status="skip_invalid_recipe",
            reason="New recipe has no ingredients and no instructions.",
        )

    photo_ids, invalid_photo_refs = parse_drive_file_ids(row.get("Photo(s)"))

    return RowParseResult(
        status="parsed",
        recipe=ParsedRecipe(
            timestamp=_clean_str(row.get("Timestamp")),
            recipe=recipe_name,
            slug=slug,
            meal_type=meal_type,
            youtube="",
            tags=parse_tags(row.get("Recipe Tags")),
            ingredients=tuple(ingredients),
            ingredient_details=tuple(ingredient_details),
            instructions=instructions,
            photo_file_ids=photo_ids,
            invalid_photo_refs=invalid_photo_refs,
        ),
    )
