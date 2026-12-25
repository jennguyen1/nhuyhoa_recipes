"""Unit tests for scripts.export_recipes using an in-memory SQLite DB."""

from __future__ import annotations

import json
import os
import sqlite3
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from scripts.export_recipes import export_recipes, fetch_recipes, write_recipes_json


def _make_db() -> sqlite3.Connection:
    conn = sqlite3.connect(":memory:")
    conn.execute("CREATE TABLE recipes (recipe TEXT, meal_type TEXT, youtube TEXT)")
    conn.execute("CREATE TABLE tags (recipe TEXT, tag TEXT)")
    conn.execute(
        "CREATE TABLE ingredients (recipe TEXT, i_type TEXT, ingredients TEXT, amount TEXT, unit TEXT)"
    )
    conn.execute(
        "CREATE TABLE instructions (recipe TEXT, idx INTEGER, instructions TEXT)"
    )
    return conn


class ExportRecipesTests(unittest.TestCase):
    def test_fetch_recipes_groups_tables_and_sorts_instructions(self) -> None:
        conn = _make_db()
        try:
            conn.execute(
                "INSERT INTO recipes VALUES (?, ?, ?)",
                ("Phở Bò (Beef)", "dinner", "qelKNMHsHPQ"),
            )
            conn.execute(
                "INSERT INTO recipes VALUES (?, ?, ?)",
                ("Green Salad", "lunch", ""),
            )
            conn.executemany(
                "INSERT INTO tags VALUES (?, ?)",
                [
                    ("Phở Bò (Beef)", "soup"),
                    ("Phở Bò (Beef)", "vietnamese"),
                    ("Green Salad", "quick"),
                ],
            )
            conn.executemany(
                "INSERT INTO ingredients VALUES (?, ?, ?, ?, ?)",
                [
                    ("Phở Bò (Beef)", "meat", "1 lb beef brisket", "1", "lb"),
                    ("Phở Bò (Beef)", "veggie", "1 onion", None, None),
                    ("Phở Bò (Beef)", "other", "fish sauce", "1.5", "tbsp"),
                    ("Phở Bò (Beef)", "spice", "star anise", "1-2", "pods"),
                    ("Green Salad", "fruit", "1 apple", None, None),
                ],
            )
            conn.executemany(
                "INSERT INTO instructions VALUES (?, ?, ?)",
                [
                    ("Phở Bò (Beef)", 2, "Simmer broth."),
                    ("Phở Bò (Beef)", 1, "Char ginger and onion."),
                    ("Green Salad", 1, "Toss everything together."),
                ],
            )

            recipes = fetch_recipes(conn)
        finally:
            conn.close()

        self.assertEqual(len(recipes), 2)
        salad, pho = recipes

        self.assertEqual(salad["slug"], "green-salad")
        self.assertNotIn("youtube", salad)
        self.assertEqual(salad["ingredients"]["fruit"], ["1 apple"])
        self.assertEqual(salad["tags"], ["quick"])
        self.assertEqual(salad["instructions"], ["Toss everything together."])
        self.assertEqual(salad["images"], [])
        self.assertNotIn("ingredient_details", salad)

        self.assertEqual(pho["slug"], "pho-bo")
        self.assertEqual(pho["youtube"], "qelKNMHsHPQ")
        self.assertEqual(pho["tags"], ["soup", "vietnamese"])
        self.assertEqual(pho["ingredients"]["meat"], ["1 lb beef brisket"])
        self.assertEqual(pho["ingredients"]["veggie"], ["1 onion"])
        self.assertEqual(pho["ingredients"]["other"], ["fish sauce", "star anise"])
        self.assertEqual(
            pho["ingredient_details"]["other"],
            [
                {"item": "fish sauce", "amount": "1.5", "unit": "tbsp"},
                {"item": "star anise", "amount": "1-2", "unit": "pods"},
            ],
        )
        self.assertEqual(
            pho["instructions"],
            ["Char ginger and onion.", "Simmer broth."],
        )

    def test_fetch_recipes_rejects_duplicate_slugs(self) -> None:
        conn = _make_db()
        try:
            conn.executemany(
                "INSERT INTO recipes VALUES (?, ?, ?)",
                [
                    ("Chicken Soup (Mom)", "dinner", ""),
                    ("Chicken Soup (Dad)", "dinner", ""),
                ],
            )
            with self.assertRaisesRegex(ValueError, "Duplicate recipe slug"):
                fetch_recipes(conn)
        finally:
            conn.close()

    def test_fetch_recipes_rejects_empty_slug(self) -> None:
        conn = _make_db()
        try:
            conn.execute(
                "INSERT INTO recipes VALUES (?, ?, ?)",
                ("!!!", "dinner", ""),
            )
            with self.assertRaisesRegex(ValueError, "empty slug"):
                fetch_recipes(conn)
        finally:
            conn.close()

    def test_export_recipes_requires_motherduck_token(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "recipes.json"
            with patch.dict(os.environ, {}, clear=True):
                with self.assertRaisesRegex(RuntimeError, "MOTHERDUCK_TOKEN"):
                    export_recipes(output_path=out)
            self.assertFalse(out.exists())

    def test_write_recipes_json_writes_utf8_array(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "nested" / "recipes.json"
            payload = [{"slug": "pho-bo", "title": "Phở Bò"}]
            write_recipes_json(payload, out)
            loaded = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(loaded, payload)
            self.assertFalse(out.with_suffix(".json.tmp").exists())


if __name__ == "__main__":
    unittest.main()
