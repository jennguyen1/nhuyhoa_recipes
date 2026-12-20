"""Tests for canonical recipe title slugification."""

import unittest

from scripts.intake.slugify import slugify_recipe_title


class SlugifyTests(unittest.TestCase):
    def test_vietnamese_diacritics_and_d_stroke(self) -> None:
        self.assertEqual(
            slugify_recipe_title("Phở Bò Đậm Đà"),
            "pho-bo-dam-da",
        )
        self.assertEqual(
            slugify_recipe_title("Đậu Hũ Kho"),
            "dau-hu-kho",
        )

    def test_strips_only_trailing_parenthetical(self) -> None:
        self.assertEqual(
            slugify_recipe_title("Thịt Kho Tàu (Caramelized Pork Belly & Eggs)"),
            "thit-kho-tau",
        )
        self.assertEqual(
            slugify_recipe_title("Gỏi Cuốn (Fresh Herb & Shrimp Spring Rolls)  "),
            "goi-cuon",
        )
        self.assertEqual(
            slugify_recipe_title("Chicken (Spicy) Soup"),
            "chicken-spicy-soup",
        )

    def test_apostrophes_and_ampersands(self) -> None:
        self.assertEqual(slugify_recipe_title("Mom's Phở"), "moms-pho")
        self.assertEqual(slugify_recipe_title("Mom’s Phở"), "moms-pho")
        self.assertEqual(slugify_recipe_title("Mac & Cheese"), "mac-and-cheese")
        self.assertEqual(slugify_recipe_title("Mac&Cheese"), "mac-and-cheese")

    def test_empty_or_punctuation_only(self) -> None:
        self.assertEqual(slugify_recipe_title("   "), "")
        self.assertEqual(slugify_recipe_title("!!! ---"), "")


if __name__ == "__main__":
    unittest.main()
