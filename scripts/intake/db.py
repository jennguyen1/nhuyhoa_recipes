"""MotherDuck / DuckDB persistence with explicit columns and transactions."""

from __future__ import annotations

import os
from typing import Protocol, Sequence

from .parser import ParsedRecipe
from .slugify import slugify_recipe_title

TABLE_INSERT_SQL: dict[str, str] = {
    "recipes": "INSERT INTO recipes (recipe, meal_type, youtube) VALUES (?, ?, ?)",
    "tags": "INSERT INTO tags (recipe, tag) VALUES (?, ?)",
    "ingredients": "INSERT INTO ingredients (recipe, i_type, ingredients, amount, unit) VALUES (?, ?, ?, ?, ?)",
    "instructions": "INSERT INTO instructions (recipe, idx, instructions) VALUES (?, ?, ?)",
}


class DBConnection(Protocol):
    """Minimal DB connection interface satisfied by DuckDB and SQLite."""

    def execute(self, query: str, parameters: Sequence[object] = ...) -> object: ...


def get_motherduck_token() -> str:
    """Resolve MotherDuck token from env without exposing it in errors."""
    token = (
        os.environ.get("MOTHERDUCK_TOKEN")
        or os.environ.get("motherduck_token")
        or ""
    ).strip()
    if not token:
        raise RuntimeError(
            "Missing MotherDuck token: set MOTHERDUCK_TOKEN in the environment."
        )
    return token


def connect_motherduck(db_name: str = "md:recipes", token: str | None = None):
    """Open a MotherDuck connection passing token via config, never URI string."""
    import duckdb  # Lazy import so unit tests/dry parsing do not require duckdb.

    resolved_token = token if token is not None else get_motherduck_token()
    return duckdb.connect(db_name, config={"motherduck_token": resolved_token})


def fetch_existing_recipe_names(conn: DBConnection) -> list[str]:
    """Return all existing `recipe` primary names from the `recipes` table."""
    cursor = conn.execute("SELECT recipe FROM recipes")
    rows = cursor.fetchall()
    return [str(row[0]) for row in rows if row and row[0] is not None]


def fetch_existing_slugs(conn: DBConnection) -> set[str]:
    """Return canonical slugs for all recipes currently stored in MotherDuck."""
    return {
        slug
        for name in fetch_existing_recipe_names(conn)
        if (slug := slugify_recipe_title(name))
    }


def insert_recipe_atomic(conn: DBConnection, recipe: ParsedRecipe) -> None:
    """Insert a recipe across all 4 tables inside a single atomic transaction."""
    conn.execute("BEGIN")
    try:
        conn.execute(
            TABLE_INSERT_SQL["recipes"],
            [recipe.recipe, recipe.meal_type, recipe.youtube],
        )
        for tag in recipe.tags:
            conn.execute(TABLE_INSERT_SQL["tags"], [recipe.recipe, tag])
        if recipe.ingredient_details:
            for i_type, item, amount, unit in recipe.ingredient_details:
                conn.execute(
                    TABLE_INSERT_SQL["ingredients"],
                    [recipe.recipe, i_type, item, amount, unit],
                )
        else:
            for i_type, item in recipe.ingredients:
                conn.execute(
                    TABLE_INSERT_SQL["ingredients"],
                    [recipe.recipe, i_type, item, None, None],
                )
        for idx, step in enumerate(recipe.instructions, start=1):
            conn.execute(
                TABLE_INSERT_SQL["instructions"],
                [recipe.recipe, idx, step],
            )
        conn.execute("COMMIT")
    except Exception:
        conn.execute("ROLLBACK")
        raise
