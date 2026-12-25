"""Tests for Google Sheet row parsing and validation."""

import unittest

from scripts.intake.parser import (
    load_trusted_emails,
    parse_drive_file_ids,
    parse_ingredient_entry,
    parse_ingredient_lines,
    parse_instruction_lines,
    parse_tags,
    validate_and_parse_row,
)


def _base_row(**overrides: str) -> dict[str, str]:
    row = {
        "Timestamp": "2026-12-19 10:00:00",
        "Email Address": "Cook@Example.com",
        "New or Update": "New",
        "Recipe Name": "Phở Bò (Quick)",
        "Recipe Type": "Dinner",
        "Recipe Tags": "Vietnamese, Soup, Stir-Fry, Weeknight Dinner",
        "Photo(s)": "https://drive.google.com/open?id=1AbCdEfGhIjKlMnOp",
        "Ingredients - Meat": "- 1 lb beef flank\n\n* 2 marrow bones",
        "Ingredients - Veggie": "1 charred onion\r\n• 1 bunch cilantro",
        "Ingredients - Fruit": "",
        "Ingredients - Other": "2 tbsp fish sauce",
        "Instructions": "1. Char onion and ginger.\r\n\r\n2) Simmer broth for 45 minutes.",
    }
    row.update(overrides)
    return row


class ParserTests(unittest.TestCase):
    def test_load_trusted_emails(self) -> None:
        emails = load_trusted_emails("One@Example.com, two@example.com\n")
        self.assertEqual(emails, {"one@example.com", "two@example.com"})

    def test_parse_tags_preserves_hyphens_and_deduplicates(self) -> None:
        tags = parse_tags("Vietnamese, Stir-Fry, Vietnamese, Weeknight Dinner\nSpicy")
        self.assertEqual(
            tags,
            ("vietnamese", "stir-fry", "weeknight-dinner", "spicy"),
        )

    def test_parse_ingredients_and_instructions_strip_prefixes(self) -> None:
        self.assertEqual(
            parse_ingredient_lines("- chicken\r\n\r\n* garlic\n• ginger"),
            ("chicken", "garlic", "ginger"),
        )
        self.assertEqual(
            parse_instruction_lines("1. Boil water\n\n2) Add noodles\n- Serve hot"),
            ("Boil water", "Add noodles", "Serve hot"),
        )

    def test_parse_ingredient_entry_pipe_separator(self) -> None:
        self.assertEqual(
            parse_ingredient_entry("garlic | 1-2 cloves"),
            ("garlic", "1-2", "cloves"),
        )
        self.assertEqual(
            parse_ingredient_entry("fish sauce | 1.5 tbsp"),
            ("fish sauce", "1.5", "tbsp"),
        )
        self.assertEqual(
            parse_ingredient_entry("chicken drumsticks | 2"),
            ("chicken drumsticks", "2", None),
        )
        self.assertEqual(
            parse_ingredient_entry("cilantro (to taste)"),
            ("cilantro (to taste)", None, None),
        )

    def test_parse_drive_file_ids(self) -> None:
        ids, invalid = parse_drive_file_ids(
            "https://drive.google.com/open?id=1AbCdEfGhIjKlMnOp, "
            "https://drive.google.com/file/d/2ZyXwVuTsRqPoNmLk/view?usp=sharing, "
            "https://example.com/file/d/9NotGoogleHost123/view, "
            "http://drive.google.com/open?id=8InsecureScheme12, "
            "not-a-valid-url"
        )
        self.assertEqual(ids, ("1AbCdEfGhIjKlMnOp", "2ZyXwVuTsRqPoNmLk"))
        self.assertEqual(
            invalid,
            (
                "https://example.com/file/d/9NotGoogleHost123/view",
                "http://drive.google.com/open?id=8InsecureScheme12",
                "not-a-valid-url",
            ),
        )

    def test_validate_and_parse_valid_row(self) -> None:
        result = validate_and_parse_row(
            _base_row(),
            trusted_emails={"cook@example.com"},
            existing_slugs=set(),
        )
        self.assertEqual(result.status, "parsed")
        assert result.recipe is not None
        self.assertEqual(result.recipe.slug, "pho-bo")
        self.assertEqual(result.recipe.meal_type, "dinner")
        self.assertEqual(result.recipe.youtube, "")
        self.assertEqual(
            result.recipe.ingredients,
            (
                ("meat", "1 lb beef flank"),
                ("meat", "2 marrow bones"),
                ("veggie", "1 charred onion"),
                ("veggie", "1 bunch cilantro"),
                ("other", "2 tbsp fish sauce"),
            ),
        )
        self.assertEqual(
            result.recipe.instructions,
            ("Char onion and ginger.", "Simmer broth for 45 minutes."),
        )
        self.assertEqual(result.recipe.photo_file_ids, ("1AbCdEfGhIjKlMnOp",))

    def test_gate_and_duplicate_slug_rejections(self) -> None:
        untrusted = validate_and_parse_row(
            _base_row(**{"Email Address": "stranger@example.com"}),
            trusted_emails={"cook@example.com"},
            existing_slugs=set(),
        )
        self.assertEqual(untrusted.status, "skip_invalid_email")

        update_missing = validate_and_parse_row(
            _base_row(**{"New or Update": "Update"}),
            trusted_emails={"cook@example.com"},
            existing_slugs=set(),
        )
        self.assertEqual(update_missing.status, "skip_recipe_not_found")

        update_no_photos = validate_and_parse_row(
            _base_row(**{"New or Update": "Update", "Photo(s)": ""}),
            trusted_emails={"cook@example.com"},
            existing_slugs={"pho-bo"},
        )
        self.assertEqual(update_no_photos.status, "skip_update_requires_photos")

        bad_mode = validate_and_parse_row(
            _base_row(**{"New or Update": "Delete"}),
            trusted_emails={"cook@example.com"},
            existing_slugs=set(),
        )
        self.assertEqual(bad_mode.status, "skip_unsupported_mode")

        dup_slug = validate_and_parse_row(
            _base_row(**{"Recipe Name": "Pho Bo"}),
            trusted_emails={"cook@example.com"},
            existing_slugs={"pho-bo"},
        )
        self.assertEqual(dup_slug.status, "skip_duplicate_slug")

        empty_body = validate_and_parse_row(
            _base_row(
                **{
                    "Ingredients - Meat": "",
                    "Ingredients - Veggie": "",
                    "Ingredients - Fruit": "",
                    "Ingredients - Other": "",
                    "Instructions": "",
                }
            ),
            trusted_emails={"cook@example.com"},
            existing_slugs=set(),
        )
        self.assertEqual(empty_body.status, "skip_invalid_recipe")

    def test_validate_photo_only_update_row(self) -> None:
        clean_update = validate_and_parse_row(
            _base_row(
                **{
                    "New or Update": "Update",
                    "Recipe Type": "",
                    "Recipe Tags": "",
                    "Ingredients - Meat": "",
                    "Ingredients - Veggie": "",
                    "Ingredients - Fruit": "",
                    "Ingredients - Other": "",
                    "Instructions": "",
                }
            ),
            trusted_emails={"cook@example.com"},
            existing_slugs={"pho-bo"},
        )
        self.assertEqual(clean_update.status, "parsed_photo_update")
        assert clean_update.photo_update is not None
        self.assertEqual(clean_update.photo_update.slug, "pho-bo")
        self.assertFalse(clean_update.photo_update.has_ignored_text_fields)

        text_ignored_update = validate_and_parse_row(
            _base_row(**{"New or Update": "Update"}),
            trusted_emails={"cook@example.com"},
            existing_slugs={"pho-bo"},
        )
        self.assertEqual(text_ignored_update.status, "parsed_photo_update")
        assert text_ignored_update.photo_update is not None
        self.assertTrue(text_ignored_update.photo_update.has_ignored_text_fields)


if __name__ == "__main__":
    unittest.main()
