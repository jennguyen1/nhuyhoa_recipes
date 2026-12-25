"""Export recipes from MotherDuck into a JSON file for Astro static builds."""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path
from typing import Any, Sequence

from scripts.intake.db import DBConnection, connect_motherduck
from scripts.intake.slugify import slugify_recipe_title

DEFAULT_OUTPUT_PATH = Path("src/data/recipes.json")
INGREDIENT_CATEGORIES = ("meat", "veggie", "fruit", "other")


def _clean_text(value: object) -> str:
    if value is None:
        return ""
    return str(value).strip()


def _as_int_sort_key(value: object, fallback_index: int) -> tuple[int, int]:
    try:
        return (int(str(value).strip()), fallback_index)
    except (TypeError, ValueError):
        return (fallback_index, fallback_index)


def fetch_recipes(conn: DBConnection) -> list[dict[str, Any]]:
    """Query all 4 MotherDuck tables and return normalized Recipe objects."""
    recipe_rows = conn.execute(
        "SELECT recipe, meal_type, youtube FROM recipes ORDER BY recipe"
    ).fetchall()
    tag_rows = conn.execute(
        "SELECT recipe, tag FROM tags ORDER BY recipe, tag"
    ).fetchall()
    ingredient_rows = conn.execute(
        "SELECT recipe, i_type, ingredients, amount, unit FROM ingredients ORDER BY recipe, i_type, ingredients"
    ).fetchall()
    instruction_rows = conn.execute(
        "SELECT recipe, idx, instructions FROM instructions ORDER BY recipe, idx"
    ).fetchall()

    recipes_by_name: dict[str, dict[str, Any]] = {}
    seen_slugs: dict[str, str] = {}

    for row in recipe_rows:
        title = _clean_text(row[0] if len(row) > 0 else "")
        if not title:
            continue
        slug = slugify_recipe_title(title)
        if not slug:
            raise ValueError(f"Recipe title produced an empty slug: {title!r}")
        if slug in seen_slugs:
            raise ValueError(
                f"Duplicate recipe slug {slug!r} for {seen_slugs[slug]!r} and {title!r}"
            )
        seen_slugs[slug] = title

        meal_type = _clean_text(row[1] if len(row) > 1 else "")
        youtube = _clean_text(row[2] if len(row) > 2 else "")

        entry: dict[str, Any] = {
            "slug": slug,
            "title": title,
            "meal_type": meal_type,
            "tags": [],
            "images": [],
            "ingredients": {cat: [] for cat in INGREDIENT_CATEGORIES},
            "instructions": [],
        }
        if youtube:
            entry["youtube"] = youtube
        recipes_by_name[title] = entry

    for row in tag_rows:
        name = _clean_text(row[0] if len(row) > 0 else "")
        tag = _clean_text(row[1] if len(row) > 1 else "")
        if name in recipes_by_name and tag:
            recipes_by_name[name]["tags"].append(tag)

    ingredient_details_by_name: dict[str, dict[str, list[dict[str, str]]]] = {}
    has_any_amount_or_unit: set[str] = set()
    for row in ingredient_rows:
        name = _clean_text(row[0] if len(row) > 0 else "")
        raw_type = _clean_text(row[1] if len(row) > 1 else "").lower()
        item = _clean_text(row[2] if len(row) > 2 else "")
        amount = _clean_text(row[3] if len(row) > 3 else "")
        unit = _clean_text(row[4] if len(row) > 4 else "")
        if name not in recipes_by_name or not item:
            continue
        if raw_type in INGREDIENT_CATEGORIES:
            category = raw_type
        else:
            print(
                f"Warning: unknown ingredient category {raw_type!r} for {name!r}; "
                "mapping to 'other'.",
                file=sys.stderr,
            )
            category = "other"
        recipes_by_name[name]["ingredients"][category].append(item)
        detail: dict[str, str] = {"item": item}
        if amount:
            detail["amount"] = amount
            has_any_amount_or_unit.add(name)
        if unit:
            detail["unit"] = unit
            has_any_amount_or_unit.add(name)
        details_bucket = ingredient_details_by_name.setdefault(
            name, {cat: [] for cat in INGREDIENT_CATEGORIES}
        )
        details_bucket[category].append(detail)

    for name in has_any_amount_or_unit:
        recipes_by_name[name]["ingredient_details"] = ingredient_details_by_name[name]

    instructions_by_name: dict[str, list[tuple[tuple[int, int], str]]] = {}
    for pos, row in enumerate(instruction_rows):
        name = _clean_text(row[0] if len(row) > 0 else "")
        idx_val = row[1] if len(row) > 1 else pos
        step = _clean_text(row[2] if len(row) > 2 else "")
        if name in recipes_by_name and step:
            instructions_by_name.setdefault(name, []).append(
                (_as_int_sort_key(idx_val, pos), step)
            )

    for name, items in instructions_by_name.items():
        items.sort(key=lambda pair: pair[0])
        recipes_by_name[name]["instructions"] = [step for _, step in items]

    return list(recipes_by_name.values())


def write_recipes_json(recipes: Sequence[dict[str, Any]], output_path: Path) -> None:
    """Write exported recipes atomically to UTF-8 JSON."""
    output_path.parent.mkdir(parents=True, exist_ok=True)
    tmp_path = output_path.with_suffix(f"{output_path.suffix}.tmp")
    tmp_path.write_text(
        json.dumps(list(recipes), indent=2, ensure_ascii=False) + "\n",
        encoding="utf-8",
    )
    tmp_path.replace(output_path)


def export_recipes(
    output_path: Path = DEFAULT_OUTPUT_PATH,
    db_name: str = "md:recipes",
) -> int:
    """Connect to MotherDuck, export all recipes to JSON, and return count."""
    conn = connect_motherduck(db_name=db_name)
    try:
        recipes = fetch_recipes(conn)
    finally:
        conn.close()

    write_recipes_json(recipes, output_path)
    return len(recipes)


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Export recipes from MotherDuck into JSON for Astro builds."
    )
    parser.add_argument(
        "--output",
        type=Path,
        default=DEFAULT_OUTPUT_PATH,
        help=f"Output JSON path (default: {DEFAULT_OUTPUT_PATH}).",
    )
    parser.add_argument(
        "--db",
        default="md:recipes",
        help="MotherDuck database URI (default: md:recipes).",
    )
    args = parser.parse_args(argv)

    count = export_recipes(output_path=args.output, db_name=args.db)
    print(f"Exported {count} recipes to {args.output}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
